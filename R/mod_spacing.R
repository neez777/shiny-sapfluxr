#' Spacing correction module UI
#'
#' @param id Module namespace identifier.
#' @keywords internal
#' @noRd
mod_spacing_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::fluidRow(
    shiny::column(
      4,
      shinydashboard::box(
        width = NULL,
        title = "Settings",
        status = "primary",
        solidHeader = TRUE,
        shiny::radioButtons(
          ns("model"),
          label_help("Offset model", paste(
            "How the offset changes over the record. Segments: one offset for each",
            "stretch between zero-flow days, for a probe that stays put or moves",
            "suddenly. Gradient: the offsets measured on the zero-flow days are",
            "joined by straight lines, for a probe that slowly drifts."
          )),
          choices = c(
            "Segments (constant offset between breaks)" = "segment",
            "Gradient (offset changes between zero-flow days)" = "gradient"
          ),
          selected = "segment"
        ),
        shiny::conditionalPanel(
          condition = "input.model == 'gradient'",
          ns = ns,
          shiny::radioButtons(
            ns("edge"),
            label_help("Before the first and after the last zero-flow day", paste(
              "There is nothing to join the offset to there. Keep using the nearest",
              "day's offset, or leave the velocities uncorrected."
            )),
            choices = c(
              "Keep the nearest day's offset" = "extend",
              "No correction" = "zero"
            ),
            selected = "extend"
          )
        ),
        shiny::radioButtons(
          ns("math"),
          label_help("Correction method", paste(
            "How the offset is taken off. Burgess rescales the velocity as well as",
            "shifting it, as Burgess et al. (2001) derived for a needle that is out",
            "of place. Linear subtracts the offset. Needle distances from Tmax",
            "works out where the needles are from their times to peak at zero flow,",
            "then recalculates HRM for those distances."
          )),
          choices = c(
            "Burgess (a Vh + b)" = "burgess",
            "Linear (Vh - offset)" = "linear",
            "Needle distances from Tmax (Ren et al. 2017)" = "tmax_geometry"
          ),
          selected = "burgess"
        ),
        help_text(
          "Needle distances from Tmax needs raw temperature traces and an independently measured thermal diffusivity (k), and ignores the model."
        ),
        shiny::conditionalPanel(
          condition = "input.model == 'segment' && input.math != 'tmax_geometry'",
          ns = ns,
          shiny::tags$h5("Segments", style = "border-bottom: 1px solid #ddd; margin-top: 15px;"),
          help_text(
            "Each segment's offset is a percentile of its readings: 0 is the lowest",
            "reading; 5 sets aside the lowest 5% as outliers (95% of readings lie",
            "above it). The calculated offset is shown by each sensor. Type an",
            "offset to use your own; leave it blank to keep the calculated one."
          ),
          shiny::uiOutput(ns("segments_ui"))
        ),
        shiny::actionButton(
          ns("run"),
          "Correct",
          icon = shiny::icon("play"),
          class = "btn-primary"
        )
      )
    ),
    shiny::column(
      8,
      shiny::uiOutput(ns("banner")),
      # Before correcting, the offset plot is open and the corrections plot
      # closed; once corrected, the other way round (see the server).
      shiny::div(id = ns("offset_box"), shinydashboard::box(
        width = NULL,
        title = "Zero-flow offset",
        status = "info",
        solidHeader = TRUE,
        collapsible = TRUE,
        plot_controls(
          sensors = plot_sensors_input(ns("offset_layout")),
          elements = plot_elements_input(ns("offset_elements"))
        ),
        plotly::plotlyOutput(ns("offset_plot"), height = "460px"),
        help_text(
          "The offset the chosen model takes off, before you correct. Segments:",
          "each segment between zero-flow days is offset by the chosen",
          "percentile of its readings (0: its lowest velocity, the marked point)",
          "or by the offset you typed. Gradient: the offsets measured on the",
          "zero-flow days (diamonds) are joined by lines. The plot follows the",
          "settings on the left."
        )
      )),
      corrections_box_ui(ns, collapsed = TRUE),
      shinydashboard::box(
        width = NULL,
        title = "Offsets",
        status = "info",
        solidHeader = TRUE,
        DT::DTOutput(ns("offsets")),
        shiny::uiOutput(ns("distances_ui"))
      )
    )
  )
}

#' Spacing correction module server
#'
#' @param id Module namespace identifier.
#' @param project Reactive value holding the sapflow object.
#' @param status Reactive returning pipeline status.
#' @keywords internal
#' @noRd
mod_spacing_server <- function(id, project, status) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$banner <- shiny::renderUI({
      step_banner(step_state(status(), "correct_spacing"), "Spacing correction")
    })

    # The segments, from the analysis alone, so that their inputs are drawn
    # again only when the segments themselves change.
    segment_layout <- shiny::reactiveVal(NULL)
    shiny::observe({
      layout <- spacing_segment_layout(project())
      if (!identical(layout, shiny::isolate(segment_layout()))) segment_layout(layout)
    })

    output$segments_ui <- shiny::renderUI({
      layout <- segment_layout()
      if (is.null(layout) || nrow(layout$segments) == 0L) {
        return(help_text("Find the zero-flow days to see the segments."))
      }
      start <- spacing_segment_start(shiny::isolate(project()), layout)
      pv <- tryCatch(shiny::isolate(preview()), error = function(e) NULL)
      calculated <- if (is.list(pv) && !inherits(pv, "preview_error")) pv$segments
      segment_inputs(ns, layout, start, calculated)
    })

    # Percentile and typed offsets, as entered.
    segment_settings <- shiny::reactive({
      layout <- segment_layout()
      if (is.null(layout)) return(NULL)
      n <- nrow(layout$segments)
      default <- analysis_setting(project(), "spacing.segment_percentile") %||% 0
      pct <- vapply(seq_len(n), function(i) {
        num_or_null(input[[paste0("seg_pct_", i)]]) %||% default
      }, numeric(1))
      manual <- lapply(stats::setNames(nm = layout$sensors), function(s) {
        vapply(seq_len(n), function(i) {
          num_or_null(input[[paste0("seg_off_", s, "_", i)]]) %||% NA_real_
        }, numeric(1))
      })
      list(percentile = pct, manual = manual, default = default)
    })

    shiny::observeEvent(input$run, {
      segment <- identical(input$model, "segment") && !identical(input$math, "tmax_geometry")
      seg <- if (segment) segment_args(segment_settings()) else list()
      args <- c(list(
        model = input$model,
        math = input$math,
        edge = if (identical(input$model, "gradient")) input$edge else NULL
      ), seg)
      run_step(project, "correct_spacing", args, label = "Spacing correction")
    })

    # The offset the settings would remove, on a copy of the analysis.
    preview <- shiny::reactive({
      x <- project()
      shiny::req(x, !is.null(x$zero_flow), !identical(input$math, "tmax_geometry"))
      model <- input$model %||% "segment"
      seg <- if (identical(model, "segment")) segment_args(segment_settings()) else list()
      tryCatch(
        spacing_offset_preview(x, model, input$edge %||% "extend",
                               segment_percentile = seg$segment_percentile,
                               segment_offsets = seg$segment_offsets),
        error = function(e) structure(list(message = conditionMessage(e)), class = "preview_error")
      )
    })

    # Each sensor's calculated offset beside its box, while the boxes are on
    # screen (so the preview is not run for other pages).
    shiny::observe({
      hidden <- session$clientData[[paste0("output_", ns("segments_ui"), "_hidden")]]
      if (!isFALSE(hidden)) return()
      pv <- preview()
      layout <- shiny::isolate(segment_layout())
      seg <- if (!inherits(pv, "preview_error")) pv$segments
      if (is.null(seg) || is.null(layout) || nrow(seg) == 0L) return()
      for (k in seq_len(nrow(seg))) {
        s <- seg$sensor_position[k]
        shiny::updateNumericInput(
          session, paste0("seg_off_", s, "_", seg$segment[k]),
          label = segment_offset_label(s, seg$calculated[k])
        )
      }
    })

    # Open the box the user needs next: the offset before correcting, the
    # corrections after. Only a change of state moves them, so a box the
    # user opened or closed stays that way.
    corrected <- shiny::reactive({
      x <- project()
      !is.null(x) && is.data.frame(x$velocity) && "vh_spacing_cm_hr" %in% names(x$velocity)
    })
    shown_state <- shiny::reactiveVal(FALSE)
    shiny::observe({
      done <- corrected()
      if (identical(done, shiny::isolate(shown_state()))) return()
      shown_state(done)
      session$sendCustomMessage("box-collapse", list(id = ns("offset_box"), collapsed = done))
      session$sendCustomMessage("box-collapse",
                                list(id = ns("corrections_box"), collapsed = !done))
    })

    offset_zoom <- follow_time_zoom(session, ns("offset_plot"))
    output$offset_plot <- render_plotly({
      x <- project()
      shiny::req(x)
      shiny::validate(shiny::need(
        !is.null(x$zero_flow),
        "Find the zero-flow days to see the offset each model removes."
      ))
      shiny::validate(shiny::need(
        !identical(input$math, "tmax_geometry"),
        "Needle distances from Tmax does not use an offset model."
      ))
      model <- input$model %||% "segment"
      preview <- preview()
      shiny::validate(shiny::need(!inherits(preview, "preview_error"), preview$message))
      p <- offset_plotly(
        preview$data, model = model, minima = preview$minima,
        anchors = preview$anchors, breaks = preview$breaks,
        layout = input$offset_layout %||% "separate",
        source = ns("offset_plot"),
        filename = paste0(x$tree$tree_id %||% "tree", "_zero_flow_offset")
      )
      p <- apply_plot_elements(p, input$offset_elements)
      apply_time_zoom(p, offset_zoom$range())
    })

    corrections_box_server(
      input, output, session, project,
      column = "vh_spacing_cm_hr", focus = "Spacing corrected",
      waiting = "Run spacing correction to see the corrections plot.",
      subtitle = "HRM heat velocity before and after spacing correction",
      marks = shiny::reactive(zero_flow_marks(project())),
      filename = "spacing_correction"
    )

    output$offsets <- DT::renderDT({
      x <- project()
      shiny::req(x)
      vel <- x$velocity
      needed <- c("sensor_position", "zero_offset_cm_hr", "spacing_a", "spacing_b")
      shiny::validate(
        shiny::need(
          !is.null(vel) && all(needed %in% names(vel)),
          "Run spacing correction to see offsets."
        )
      )
      tbl <- spacing_offsets_table(x)
      shiny::validate(shiny::need(nrow(tbl) > 0, "No HRM velocity rows are available."))
      app_table(tbl)
    })

    output$distances_ui <- shiny::renderUI({
      x <- project()
      shiny::req(x)
      dist_tbl <- if (!is.null(x$tree) && !is.null(x$tree$spacing)) {
        x$tree$spacing$distances
      } else {
        NULL
      }
      if (is.null(dist_tbl) || !is.data.frame(dist_tbl) || nrow(dist_tbl) == 0) {
        return(NULL)
      }
      shiny::tagList(
        shiny::tags$hr(),
        shiny::tags$h5("Needle distances"),
        DT::DTOutput(ns("distances"))
      )
    })

    output$distances <- DT::renderDT({
      x <- project()
      shiny::req(x)
      dist_tbl <- if (!is.null(x$tree) && !is.null(x$tree$spacing)) {
        x$tree$spacing$distances
      } else {
        NULL
      }
      shiny::req(is.data.frame(dist_tbl), nrow(dist_tbl) > 0)
      app_table(dist_tbl)
    })
  })
}

#' The offset a spacing model would remove, without recording a step
#'
#' Runs `sapfluxr::correct_spacing()` with the linear maths on a copy of the
#' analysis: the offset is the same whichever maths is chosen.
#'
#' @param x A `sapflow` object after `find_zero_flow()`.
#' @param model `"segment"` or `"gradient"`.
#' @param edge For the gradient model: `"extend"` or `"zero"`.
#' @return List with `data` (`datetime`, `sensor_position`, `before`: HRM
#'   before spacing correction, `offset`; cm/hr), `minima` (segment model:
#'   each segment's lowest reading, `datetime`, `sensor_position`, `value`),
#'   `anchors` and `breaks`.
#' @keywords internal
#' @noRd
spacing_offset_preview <- function(x, model = c("segment", "gradient"), edge = "extend",
                                   segment_percentile = NULL, segment_offsets = NULL) {
  model <- match.arg(model)
  y <- suppressWarnings(sapfluxr::correct_spacing(
    x, model = model, math = "linear", edge = edge,
    segment_percentile = if (identical(model, "segment")) segment_percentile,
    segment_offsets = if (identical(model, "segment")) segment_offsets
  ))
  v <- y$velocity
  method <- x$zero_flow$reference$method %||% "HRM"
  v <- v[v$method %in% method & v$sensor_position %in% c("outer", "inner") &
           !is.na(v$datetime), , drop = FALSE]
  offset <- v$zero_offset_cm_hr
  before <- ifelse(is.na(offset), v$vh_spacing_cm_hr, v$vh_spacing_cm_hr + offset)
  d <- data.frame(datetime = v$datetime, sensor_position = v$sensor_position,
                  before = before, offset = offset, stringsAsFactors = FALSE)

  minima <- NULL
  breaks <- x$zero_flow$breaks
  if (identical(model, "segment")) {
    tz <- x$tree$site$tz %||% "UTC"
    cuts <- as.numeric(as.POSIXct(as.character(sort(breaks)), tz = tz))
    # Segments end at midnight starting each break date, as in correct_spacing().
    seg <- findInterval(as.numeric(d$datetime), cuts, left.open = TRUE)
    groups <- split(seq_len(nrow(d)), list(d$sensor_position, seg), drop = TRUE)
    rows <- lapply(groups, function(i) {
      i <- i[is.finite(d$before[i])]
      if (length(i) == 0L) return(NULL)
      j <- i[which.min(d$before[i])]
      data.frame(datetime = d$datetime[j], sensor_position = d$sensor_position[j],
                 value = d$before[j], stringsAsFactors = FALSE)
    })
    minima <- do.call(rbind, rows)
  }
  list(data = d, minima = minima, anchors = x$zero_flow$anchors, breaks = breaks,
       segments = y$tree$spacing$segments)
}

#' The segments of the segment model, from the zero-flow breaks
#'
#' As `correct_spacing()` forms them: from the first reading to midnight
#' starting each break date (site time) and on to the last reading; breaks
#' outside the record are dropped.
#'
#' @param x A `sapflow` object or `NULL`.
#' @return `NULL` before zero-flow days are found, else a list of
#'   `segments` (data frame of `segment`, `first` and `last` reading times)
#'   and `sensors` (those with HRM readings).
#' @keywords internal
#' @noRd
spacing_segment_layout <- function(x) {
  if (is.null(x) || is.null(x$zero_flow) || !is.data.frame(x$velocity)) return(NULL)
  method <- x$zero_flow$reference$method %||% "HRM"
  v <- x$velocity
  v <- v[v$method %in% method & v$sensor_position %in% c("outer", "inner") &
           !is.na(v$datetime), c("datetime", "sensor_position"), drop = FALSE]
  if (nrow(v) == 0L) return(NULL)
  tz <- x$tree$site$tz %||% "UTC"
  first <- min(v$datetime)
  last <- max(v$datetime)
  cuts <- as.POSIXct(as.character(sort(unique(x$zero_flow$breaks))), tz = tz)
  cuts <- cuts[cuts >= first & cuts < last]
  seg <- findInterval(as.numeric(v$datetime), as.numeric(cuts), left.open = TRUE) + 1L
  n <- length(cuts) + 1L
  times <- split(v$datetime, factor(seg, levels = seq_len(n)))
  pick <- function(f) {
    out <- lapply(times, function(t) if (length(t)) f(t) else as.POSIXct(NA))
    as.POSIXct(unlist(out), origin = "1970-01-01", tz = tz)
  }
  list(
    segments = data.frame(segment = seq_len(n), first = pick(min), last = pick(max)),
    sensors = intersect(c("outer", "inner"), unique(v$sensor_position))
  )
}

#' The percentile and typed offsets to start the segment inputs with
#'
#' Those of the last segment-model correction when it had the same segments,
#' else the percentile from the settings and no typed offsets.
#'
#' @param x A `sapflow` object.
#' @param layout From `spacing_segment_layout()`.
#' @return List of `percentile` (one per segment) and `manual` (by sensor,
#'   one per segment, `NA` for none).
#' @keywords internal
#' @noRd
spacing_segment_start <- function(x, layout) {
  n <- nrow(layout$segments)
  default <- analysis_setting(x, "spacing.segment_percentile") %||% 0
  out <- list(percentile = rep(default, n),
              manual = lapply(stats::setNames(nm = layout$sensors), function(s) rep(NA_real_, n)))
  last <- x$tree$spacing$segments
  if (!is.data.frame(last) || nrow(last) == 0L || max(last$segment) != n) return(out)
  for (s in layout$sensors) {
    rows <- last[last$sensor_position == s, , drop = FALSE]
    if (nrow(rows) == 0L) next
    out$percentile[rows$segment] <- rows$percentile
    out$manual[[s]][rows$segment] <- rows$manual
  }
  out
}

#' The label of a segment's offset box
#'
#' @param sensor `"outer"` or `"inner"`.
#' @param calculated The calculated offset, cm/hr.
#' @return Label text.
#' @keywords internal
#' @noRd
segment_offset_label <- function(sensor, calculated) {
  name <- if (identical(sensor, "outer")) "Outer" else "Inner"
  if (length(calculated) == 1L && is.finite(calculated)) {
    sprintf("%s (calc. %.1f)", name, calculated)
  } else {
    name
  }
}

#' Inputs for each segment's percentile and typed offsets
#'
#' @param ns Namespace function.
#' @param layout From `spacing_segment_layout()`.
#' @param start From `spacing_segment_start()`.
#' @param calculated Optional segment table of a preview (`segment`,
#'   `sensor_position`, `calculated`), for the labels.
#' @return UI tags.
#' @keywords internal
#' @noRd
segment_inputs <- function(ns, layout, start, calculated = NULL) {
  seg <- layout$segments
  width <- if (length(layout$sensors) == 2L) 4L else 6L
  calc_of <- function(s, i) {
    if (!is.data.frame(calculated)) return(NA_real_)
    v <- calculated$calculated[calculated$sensor_position == s & calculated$segment == i]
    if (length(v)) v[[1]] else NA_real_
  }
  rows <- lapply(seq_len(nrow(seg)), function(i) {
    when <- if (is.na(seg$first[i])) "no readings" else paste(
      format(seg$first[i], "%d %b %Y"), "to", format(seg$last[i], "%d %b %Y")
    )
    shiny::div(
      style = "margin-bottom: 4px;",
      shiny::tags$strong(sprintf("Segment %d", i)),
      shiny::tags$span(style = "color: #777; font-size: 0.9em;", paste0(" ", when)),
      shiny::fluidRow(
        shiny::column(width, shiny::numericInput(
          ns(paste0("seg_pct_", i)), "Percentile", value = start$percentile[i],
          min = 0, max = 100, step = 1, width = "100%"
        )),
        lapply(layout$sensors, function(s) {
          shiny::column(width, shiny::numericInput(
            ns(paste0("seg_off_", s, "_", i)), segment_offset_label(s, calc_of(s, i)),
            value = start$manual[[s]][i], step = 0.1, width = "100%"
          ))
        })
      )
    )
  })
  shiny::tagList(rows)
}

#' The segment arguments for correct_spacing()
#'
#' Only what differs from the settings, so the script stays short: one
#' percentile when every segment has the same, and only sensors with a typed
#' offset.
#'
#' @param settings From the page: `percentile` (one per segment), `manual`
#'   (by sensor) and `default` (the settings' percentile).
#' @return List with `segment_percentile` and `segment_offsets` where set.
#' @keywords internal
#' @noRd
segment_args <- function(settings) {
  if (is.null(settings) || length(settings$percentile) == 0L) return(list())
  out <- list()
  pct <- settings$percentile
  if (length(unique(pct)) == 1L) {
    if (!isTRUE(all.equal(pct[[1]], settings$default))) out$segment_percentile <- pct[[1]]
  } else {
    out$segment_percentile <- pct
  }
  typed <- Filter(function(o) any(is.finite(o)), settings$manual)
  if (length(typed)) out$segment_offsets <- typed
  out
}

#' The offsets table shown after spacing correction
#'
#' The segment model gives one row per segment and sensor. The gradient model
#' interpolates the offset between zero-flow anchors, so each reading has its
#' own; it gives one row per anchor instead: the offset removed there and the
#' corrections at that time. Tmax geometry gives one row per sensor.
#'
#' @param x A `sapflow` object after `correct_spacing()`.
#' @return Data frame with plain headings (no rows when there is no HRM).
#' @keywords internal
#' @noRd
spacing_offsets_table <- function(x) {
  tz <- x$tree$site$tz %||% "UTC"
  segments <- x$tree$spacing$segments
  if (is.data.frame(segments) && nrow(segments) > 0L) {
    return(segment_table(segments, tz))
  }
  vel <- x$velocity
  hrm <- vel[vel$method == "HRM" & !is.na(vel$datetime), , drop = FALSE]
  hrm <- hrm[order(match(hrm$sensor_position, c("outer", "inner")), hrm$datetime), ,
             drop = FALSE]
  if (nrow(hrm) == 0L) return(data.frame())

  anchors <- x$zero_flow$anchors
  if (identical(x$tree$spacing$model, "gradient") && is.data.frame(anchors) &&
      nrow(anchors) > 0L) {
    anchors <- anchors[order(anchors$timestamp), , drop = FALSE]
    rows <- lapply(unique(hrm$sensor_position), function(s) {
      h <- hrm[hrm$sensor_position == s, , drop = FALSE]
      # The reading nearest each anchor carries the corrections used there.
      t <- as.numeric(h$datetime)
      i <- pmax(findInterval(as.numeric(anchors$timestamp), t), 1L)
      nxt <- pmin(i + 1L, length(t))
      i <- ifelse(abs(t[nxt] - as.numeric(anchors$timestamp)) <
                    abs(t[i] - as.numeric(anchors$timestamp)), nxt, i)
      data.frame(
        Sensor = s,
        Anchor = format(anchors$timestamp, "%Y-%m-%d %H:%M", tz = tz),
        Approach = anchors$approach,
        `Offset (cm/hr)` = round(anchors$vh_value, 3),
        a = round(h$spacing_a[i], 4),
        `b (cm/hr)` = round(h$spacing_b[i], 4),
        check.names = FALSE
      )
    })
    return(do.call(rbind, rows))
  }

  # A constant correction per sensor (Tmax geometry): one row per run of
  # identical corrections.
  key <- paste(hrm$sensor_position, hrm$zero_offset_cm_hr, hrm$spacing_a,
               hrm$spacing_b, sep = "\r")
  run <- cumsum(c(TRUE, key[-1] != key[-length(key)]))
  first <- !duplicated(run)
  last <- !duplicated(run, fromLast = TRUE)
  data.frame(
    Sensor = hrm$sensor_position[first],
    `First reading` = format(hrm$datetime[first], "%Y-%m-%d %H:%M", tz = tz),
    `Last reading` = format(hrm$datetime[last], "%Y-%m-%d %H:%M", tz = tz),
    `Offset (cm/hr)` = round(hrm$zero_offset_cm_hr[first], 3),
    a = round(hrm$spacing_a[first], 4),
    `b (cm/hr)` = round(hrm$spacing_b[first], 4),
    check.names = FALSE
  )
}

#' The segments as shown after correcting
#'
#' @param segments `x$tree$spacing$segments`.
#' @param tz Site time zone.
#' @return Data frame with plain headings.
#' @keywords internal
#' @noRd
segment_table <- function(segments, tz) {
  data.frame(
    Segment = segments$segment,
    Sensor = segments$sensor_position,
    `First reading` = format(segments$first_reading, "%Y-%m-%d %H:%M", tz = tz),
    `Last reading` = format(segments$last_reading, "%Y-%m-%d %H:%M", tz = tz),
    Readings = segments$n_readings,
    `Minimum (cm/hr)` = round(segments$minimum, 2),
    Percentile = segments$percentile,
    `Calculated (cm/hr)` = segments$calculated,
    `Typed (cm/hr)` = segments$manual,
    `Offset used (cm/hr)` = segments$offset,
    check.names = FALSE
  )
}

#' Times to mark on the corrections plot
#'
#' @param x A `sapflow` object or `NULL`.
#' @return The zero-flow anchor times (`POSIXct`) where there are any, else the
#'   segment breaks (`Date`), else `NULL`.
#' @keywords internal
#' @noRd
zero_flow_marks <- function(x) {
  zf <- if (!is.null(x)) x$zero_flow else NULL
  if (is.null(zf)) return(NULL)
  ts <- if (is.data.frame(zf$anchors)) zf$anchors$timestamp else NULL
  ts <- ts[!is.na(ts)]
  if (length(ts) > 0L) return(sort(ts))
  br <- zf$breaks[!is.na(zf$breaks)]
  if (length(br) > 0L) sort(br) else NULL
}
