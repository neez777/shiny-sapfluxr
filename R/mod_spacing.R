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
          "Offset model",
          choices = c(
            "Segments (constant offset between breaks)" = "segment",
            "Gradient (offset changes between anchors)" = "gradient"
          ),
          selected = "segment"
        ),
        shiny::conditionalPanel(
          condition = "input.model == 'gradient'",
          ns = ns,
          shiny::radioButtons(
            ns("edge"),
            "Outside anchor range",
            choices = c(
              "Extend the nearest anchor" = "extend",
              "No correction" = "zero"
            ),
            selected = "extend"
          )
        ),
        shiny::radioButtons(
          ns("math"),
          "Correction method",
          choices = c(
            "Burgess (a Vh + b)" = "burgess",
            "Linear (Vh - offset)" = "linear",
            "Needle distances from Tmax (Forster 2020)" = "tmax_geometry"
          ),
          selected = "burgess"
        ),
        help_text(
          "Needle distances from Tmax needs raw temperature traces and an independently measured thermal diffusivity (k), and ignores the model."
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
          "each segment between zero-flow days is offset by its lowest velocity",
          "(the marked point). Gradient: the offset is joined between the",
          "zero-flow anchors (diamonds). It follows the model and range settings",
          "on the left."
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

    shiny::observeEvent(input$run, {
      args <- list(
        model = input$model,
        math = input$math,
        edge = if (identical(input$model, "gradient")) input$edge else NULL
      )
      run_step(project, "correct_spacing", args, label = "Spacing correction")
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
    output$offset_plot <- plotly::renderPlotly({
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
      preview <- tryCatch(
        spacing_offset_preview(x, model, input$edge %||% "extend"),
        error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e)))
      )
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
      hrm <- vel[vel$method == "HRM", , drop = FALSE]
      shiny::validate(
        shiny::need(nrow(hrm) > 0, "No HRM velocity rows are available.")
      )
      key_part <- function(v) ifelse(is.na(v), "<NA>", as.character(v))
      key <- paste(
        key_part(hrm$sensor_position),
        key_part(hrm$zero_offset_cm_hr),
        key_part(hrm$spacing_a),
        key_part(hrm$spacing_b),
        sep = "\r"
      )
      groups <- split(seq_len(nrow(hrm)), key)
      rows <- lapply(groups, function(idx) {
        sub <- hrm[idx, , drop = FALSE]
        dts <- sub$datetime[!is.na(sub$datetime)]
        first_dt <- if (length(dts) > 0) min(dts) else hrm$datetime[NA_integer_]
        last_dt <- if (length(dts) > 0) max(dts) else hrm$datetime[NA_integer_]
        data.frame(
          sensor_position = sub$sensor_position[1],
          first_datetime = first_dt,
          last_datetime = last_dt,
          zero_offset_cm_hr = sub$zero_offset_cm_hr[1],
          spacing_a = sub$spacing_a[1],
          spacing_b = sub$spacing_b[1],
          stringsAsFactors = FALSE
        )
      })
      tbl <- do.call(rbind, rows)
      ord <- order(tbl$sensor_position, tbl$first_datetime)
      tbl <- tbl[ord, , drop = FALSE]
      rownames(tbl) <- NULL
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
spacing_offset_preview <- function(x, model = c("segment", "gradient"), edge = "extend") {
  model <- match.arg(model)
  y <- suppressWarnings(sapfluxr::correct_spacing(x, model = model, math = "linear",
                                                  edge = edge))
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
  list(data = d, minima = minima, anchors = x$zero_flow$anchors, breaks = breaks)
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
