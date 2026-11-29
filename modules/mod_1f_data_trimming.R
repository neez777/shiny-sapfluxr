#' Data Trimming Module
#'
#' One availability timeline per loaded data source, plus a row showing where
#' every source has data. The user drags across the timeline to choose the period
#' to analyse (or types the dates, or takes the longest period every source
#' shares). The period snaps to whole local days (midnight to midnight) in the
#' analysis time zone, so no analysed day starts or ends part-way through.
#'
#' @param id Module ID
#' @param sources Reactive: named list of the loaded sources after clock
#'   alignment but before trimming (names are the labels shown)
#' @param source_vars Reactive: named character vector, the variable each source
#'   has in the generated script (same names as `sources`)
#' @param tz Reactive: the analysis time zone (NULL when no site location is set)
#' @param trim_days reactiveVal: the chosen days, written by this module
#' @param has_weather_vpd Reactive: TRUE when the weather source carries VPD
#' @param code_tracker Code tracker
#' @return list(applied = reactive)

# Compact a set of days into the shortest R expression
compress_dates <- function(d) {
  d <- sort(unique(as.Date(d)))
  if (length(d) == 0L) return("as.Date(character(0))")
  group <- cumsum(c(TRUE, diff(as.numeric(d)) != 1))
  parts <- vapply(split(d, group), function(g) {
    if (length(g) == 1L) sprintf("as.Date(\"%s\")", g)
    else sprintf("seq(as.Date(\"%s\"), as.Date(\"%s\"), by = \"day\")", min(g), max(g))
  }, character(1))
  if (length(parts) == 1L) parts[[1]] else sprintf("c(%s)", paste(parts, collapse = ",\n  "))
}

# Runs of consecutive days: one row per run with its first and last day
day_runs <- function(days) {
  days <- sort(unique(as.Date(days)))
  if (length(days) == 0L) {
    return(data.frame(start = as.Date(character(0)), end = as.Date(character(0))))
  }
  grp <- cumsum(c(TRUE, diff(as.numeric(days)) != 1))
  runs <- lapply(split(days, grp), function(g) data.frame(start = min(g), end = max(g)))
  do.call(rbind, runs)
}

# Turn a plotly axis value (string, or milliseconds since 1970) into a Date
plotly_axis_date <- function(x) {
  if (is.null(x) || length(x) == 0L) return(as.Date(NA))
  if (is.numeric(x)) {
    return(as.Date(as.POSIXct(x / 1000, origin = "1970-01-01", tz = "UTC")))
  }
  as.Date(substr(as.character(x), 1, 10))
}

# Palette: one colour per source row (the overlap row is green)
timeline_colours <- c("#d62728", "#1f77b4", "#ff7f0e", "#8c564b", "#9467bd")

# The shaded band that marks the chosen period across every row
selection_shape <- function(rng) {
  if (is.null(rng) || anyNA(rng)) return(list())
  list(list(
    type = "rect", xref = "x", yref = "paper",
    x0 = format(rng[1]), x1 = format(rng[2] + 1), y0 = 0, y1 = 1,
    fillcolor = "rgba(44,160,44,0.18)", line = list(color = "#2ca02c", width = 1.5),
    layer = "below"
  ))
}

# UI ----
dataTrimmingUI <- function(id) {
  ns <- NS(id)

  tagList(
    uiOutput(ns("empty_note")),
    fluidRow(
      column(
        width = 12,
        box(
          width = NULL,
          title = "Data Availability",
          status = "info",
          solidHeader = TRUE,
          p(class = "help-text",
            "Each row shows when that source has data. The bottom row shows where",
            "every source has data at once. Drag across the timeline to choose the",
            "period to analyse; it snaps to whole days. Use the toolbar's zoom tool",
            "to look closer, or the buttons below."),
          plotly::plotlyOutput(ns("timeline"), height = "auto"),
          div(
            style = "display: flex; flex-wrap: wrap; gap: 6px; margin-top: 8px;",
            actionButton(ns("zoom_selection"), "Zoom to Selection",
                         icon = icon("search-plus"), class = "btn-default btn-sm"),
            actionButton(ns("zoom_all"), "Show All Data",
                         icon = icon("expand"), class = "btn-default btn-sm")
          ),
          uiOutput(ns("legend_note"))
        )
      )
    ),
    fluidRow(
      column(
        width = 6,
        box(
          width = NULL,
          title = "Analysis Period",
          status = "primary",
          solidHeader = TRUE,
          dateRangeInput(ns("period"), "First and last day to analyse:",
                         start = NULL, end = NULL, format = "yyyy-mm-dd", weekstart = 1),
          div(
            style = "display: flex; flex-wrap: wrap; gap: 6px;",
            actionButton(ns("select_common"), "Longest Period Every Source Shares",
                         icon = icon("calendar-check"), class = "btn-primary btn-sm"),
            actionButton(ns("clear_selection"), "Clear", icon = icon("eraser"),
                         class = "btn-default btn-sm")
          ),
          uiOutput(ns("selection_summary"))
        )
      ),
      column(
        width = 6,
        box(
          width = NULL,
          title = "Options and Apply",
          status = "primary",
          solidHeader = TRUE,
          sliderInput(ns("min_complete"), "A source counts as complete on a day when it has at least:",
                      min = 50, max = 100, value = 90, step = 5, post = "% of its readings"),
          checkboxInput(ns("skip_incomplete"),
                        "Within the period, keep only days when every source is complete",
                        value = FALSE),
          actionButton(ns("apply"), "Apply Selected Days", icon = icon("scissors"),
                       class = "btn-success", style = "width: 100%;"),
          actionButton(ns("use_all"), "Use All Data (No Trimming)", icon = icon("undo"),
                       class = "btn-default", style = "width: 100%; margin-top: 6px;"),
          uiOutput(ns("apply_status"))
        )
      )
    )
  )
}

# Server ----
dataTrimmingServer <- function(id, sources, source_vars, tz, trim_days,
                               has_weather_vpd = reactive(FALSE), code_tracker = TRUE) {
  moduleServer(id, function(input, output, session) {

    period <- reactiveVal(NULL)   # c(first day, last day), or NULL
    applied <- reactiveVal(FALSE)

    loaded <- reactive({
      Filter(Negate(is.null), sources())
    })

    output$empty_note <- renderUI({
      if (length(loaded()) == 0L) {
        div(class = "alert alert-warning", icon("exclamation-triangle"),
            " No data are loaded yet. Load data on the pages above first.")
      }
    })

    availability <- reactive({
      s <- loaded()
      req(length(s) > 0)
      tryCatch(sapfluxr::summarise_data_availability(s, tz = tz()),
               error = function(e) {
                 showNotification(paste("Could not summarise availability:", e$message),
                                  type = "error")
                 NULL
               })
    })

    extent <- reactive({
      av <- availability()
      req(av, nrow(av) > 0)
      range(av$date)
    })

    # Days on which every source is complete, and the runs they form
    common_days <- reactive({
      av <- availability()
      req(av)
      sapfluxr::select_common_days(av, min_completeness = input$min_complete)
    })

    # ---- Period selection ------------------------------------------------------------
    set_period <- function(first, last, update_input = TRUE) {
      if (is.na(first) || is.na(last)) return(invisible())
      rng <- sort(as.Date(c(first, last)))
      ext <- extent()
      rng[1] <- max(rng[1], ext[1])
      rng[2] <- min(rng[2], ext[2])
      if (rng[1] > rng[2]) return(invisible())
      cur <- period()
      if (!is.null(cur) && identical(cur, rng)) return(invisible())
      period(rng)
      if (update_input) {
        updateDateRangeInput(session, "period", start = rng[1], end = rng[2],
                             min = ext[1], max = ext[2])
      }
    }

    # Keep the date picker within the data
    observe({
      ext <- extent()
      updateDateRangeInput(session, "period", min = ext[1], max = ext[2])
    })

    observeEvent(input$period, {
      p <- input$period
      if (length(p) == 2L && !anyNA(p)) set_period(p[1], p[2], update_input = FALSE)
    }, ignoreInit = TRUE)

    # Dragging across the timeline: snap to whole days
    observeEvent(plotly::event_data("plotly_brushed", source = "trim_timeline"), {
      b <- plotly::event_data("plotly_brushed", source = "trim_timeline")
      if (is.null(b) || is.null(b$x) || length(b$x) < 2L) return()
      set_period(plotly_axis_date(min(b$x)), plotly_axis_date(max(b$x)))
    })

    observeEvent(input$select_common, {
      d <- common_days()
      if (length(d) == 0L) {
        showNotification(
          "No day has every source complete. Lower the threshold, or choose the period by hand.",
          type = "warning", duration = 8)
        return()
      }
      runs <- day_runs(d)
      len <- as.numeric(runs$end - runs$start)
      best <- runs[which.max(len), ]
      set_period(best$start, best$end)
    })

    observeEvent(input$clear_selection, {
      period(NULL)
      updateDateRangeInput(session, "period", start = NA, end = NA)
    })

    # The days the period stands for (optionally only the fully complete ones)
    chosen <- reactive({
      rng <- period()
      if (is.null(rng)) return(as.Date(character(0)))
      days <- seq(rng[1], rng[2], by = "day")
      if (isTRUE(input$skip_incomplete)) days <- days[days %in% common_days()]
      days
    })

    output$selection_summary <- renderUI({
      rng <- period()
      if (is.null(rng)) {
        return(p(class = "help-text", style = "margin-top: 8px;",
                 "No period selected. Drag across the timeline, or type the dates."))
      }
      span <- seq(rng[1], rng[2], by = "day")
      n_common <- sum(span %in% common_days())
      n_chosen <- length(chosen())
      msg <- sprintf("%d days from %s to %s.", length(span), rng[1], rng[2])
      note <- if (n_common < length(span)) {
        sprintf("%d of these days %s at least one source below %d%% complete.",
                length(span) - n_common,
                if (length(span) - n_common == 1L) "has" else "have", input$min_complete)
      } else "Every source is complete on every day of this period."
      tagList(
        p(style = "margin-top: 8px; margin-bottom: 2px;", strong(msg)),
        p(class = "help-text", style = "margin-top: 0;", note),
        if (isTRUE(input$skip_incomplete) && n_chosen != length(span)) {
          p(class = "help-text", sprintf("%d days will be kept.", n_chosen))
        }
      )
    })

    # ---- Timeline -----------------------------------------------------------------
    # Runs of complete days (solid) and of days with some but not enough data (pale)
    segments <- reactive({
      av <- availability()
      req(av)
      thr <- input$min_complete
      labels <- unique(av$source)
      rows <- lapply(seq_along(labels), function(i) {
        a <- av[av$source == labels[i], , drop = FALSE]
        status <- ifelse(!is.na(a$completeness) & a$completeness >= thr, "complete",
                         ifelse(a$n > 0, "partial", "gap"))
        out <- lapply(c("complete", "partial"), function(st) {
          r <- day_runs(a$date[status == st])
          if (nrow(r) == 0L) return(NULL)
          data.frame(row = labels[i], status = st, start = r$start, end = r$end,
                     colour = timeline_colours[(i - 1L) %% length(timeline_colours) + 1L],
                     stringsAsFactors = FALSE)
        })
        do.call(rbind, out)
      })
      seg <- do.call(rbind, rows)

      common <- day_runs(common_days())
      if (nrow(common) > 0L) {
        seg <- rbind(seg, data.frame(row = "All sources", status = "complete",
                                     start = common$start, end = common$end,
                                     colour = "#2ca02c", stringsAsFactors = FALSE))
      }
      list(seg = seg, rows = c(labels, "All sources"))
    })

    output$timeline <- plotly::renderPlotly({
      s <- segments()
      seg <- s$seg
      ext <- extent()
      rows <- s$rows

      p <- plotly::plot_ly(source = "trim_timeline")
      if (!is.null(seg) && nrow(seg) > 0L) {
        for (key in unique(paste(seg$row, seg$status, sep = "|"))) {
          d <- seg[paste(seg$row, seg$status, sep = "|") == key, , drop = FALSE]
          partial <- d$status[1] == "partial"
          n_days <- as.numeric(d$end - d$start) + 1
          p <- plotly::add_segments(
            p, data = d, x = ~format(start), xend = ~format(end + 1), y = ~row, yend = ~row,
            line = list(width = 18, color = if (partial) paste0(d$colour[1], "59") else d$colour[1]),
            showlegend = FALSE, hoverinfo = "text",
            text = sprintf("%s<br>%s: %s to %s (%d day%s)", d$row,
                           if (partial) "Partly covered" else "Complete",
                           d$start, d$end, n_days, ifelse(n_days == 1, "", "s")))
        }
      }

      p <- plotly::layout(
        p,
        dragmode = "select", selectdirection = "h",
        showlegend = FALSE,
        xaxis = list(type = "date", title = "", showgrid = TRUE, gridcolor = "#eeeeee",
                     range = c(format(ext[1] - 1), format(ext[2] + 2))),
        yaxis = list(title = "", type = "category", categoryorder = "array",
                     categoryarray = rev(rows), fixedrange = TRUE, showgrid = FALSE),
        shapes = selection_shape(isolate(period())),
        margin = list(l = 110, r = 20, t = 10, b = 40),
        height = 90 + 50 * length(rows)
      )
      p <- plotly::config(p, displaylogo = FALSE,
                          modeBarButtonsToRemove = c("lasso2d", "autoScale2d", "toggleSpikelines"))
      p <- plotly::event_register(p, "plotly_brushed")
      p
    })

    # Update the shaded band without redrawing (and losing the zoom)
    observeEvent(period(), {
      plotly::plotlyProxy("timeline", session) |>
        plotly::plotlyProxyInvoke("relayout", list(shapes = selection_shape(period())))
    }, ignoreNULL = FALSE, ignoreInit = TRUE)

    observeEvent(input$zoom_selection, {
      rng <- period()
      req(rng)
      pad <- max(2, round(as.numeric(rng[2] - rng[1]) * 0.05))
      plotly::plotlyProxy("timeline", session) |>
        plotly::plotlyProxyInvoke("relayout", list(
          xaxis.range = list(format(rng[1] - pad), format(rng[2] + 1 + pad))))
    })

    observeEvent(input$zoom_all, {
      ext <- extent()
      plotly::plotlyProxy("timeline", session) |>
        plotly::plotlyProxyInvoke("relayout", list(
          xaxis.range = list(format(ext[1] - 1), format(ext[2] + 2))))
    })

    output$legend_note <- renderUI({
      s <- segments()
      p(class = "help-text", style = "margin-top: 8px;",
        "Solid bars: days with enough data. Pale bars: days with some data but below the",
        sprintf("%d%% threshold. Blank: no data. The green band marks the chosen period.",
                input$min_complete))
    })

    # ---- Apply -----------------------------------------------------------------------
    observeEvent(input$apply, {
      days <- chosen()
      if (length(days) == 0L) {
        showNotification("Select a period first (drag across the timeline).", type = "warning")
        return()
      }
      trim_days(days)
      applied(TRUE)

      if (!isTRUE(code_tracker)) {
        vars <- source_vars()[names(loaded())]
        zone <- if (is.null(tz())) "NULL" else "analysis_tz"
        lines <- vapply(unname(vars), function(v) {
          sprintf("%s <- sapfluxr::trim_to_days(%s, trim_dates, tz = %s)", v, v, zone)
        }, character(1))
        if (isTRUE(has_weather_vpd()) && "weather" %in% vars) {
          lines <- c(lines,
                     sprintf("weather_vpd <- sapfluxr::trim_to_days(weather_vpd, trim_dates, tz = %s)", zone),
                     "daily_vpd  <- sapfluxr::calculate_daily_vpd_minima(weather_vpd)")
        }
        code_tracker$add_step(
          step_name = "Trim to Selected Days",
          code = paste0(
            "# Keep whole local days (midnight to midnight) chosen on the Data Trimming page\n",
            "trim_dates <- ", compress_dates(days), "\n",
            paste(lines, collapse = "\n")),
          description = sprintf("%d days, %s to %s", length(days), min(days), max(days))
        )
      }
      showNotification(sprintf("Trimmed to %d whole days.", length(days)),
                       type = "message", duration = 5)
    })

    observeEvent(input$use_all, {
      trim_days(NULL)
      applied(FALSE)
      if (!isTRUE(code_tracker)) code_tracker$remove_steps_named("Trim to Selected Days")
      showNotification("No trimming: all data will be used.", type = "message", duration = 4)
    })

    output$apply_status <- renderUI({
      if (!isTRUE(applied())) {
        return(p(class = "help-text", style = "margin-top: 8px;",
                 icon("info-circle"), " All loaded data are in use (no trimming applied)."))
      }
      d <- trim_days()
      div(style = "margin-top: 8px; padding: 8px 12px; background: #dff0d8; border-radius: 4px; color: #3c763d;",
          icon("check-circle"), sprintf(" Trimmed to %d days, %s to %s.", length(d), min(d), max(d)))
    })

    list(applied = applied)
  })
}
