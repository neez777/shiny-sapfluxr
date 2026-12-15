# Data trimming: an availability timeline per source, a period chosen by
# dragging across it or typing dates, and whole local days kept across every
# source with sapfluxr::trim_to_days().

# Palette: one colour per source row (the overlap row is green).
timeline_colours <- c("#d62728", "#1f77b4", "#ff7f0e", "#8c564b", "#9467bd")

#' Runs of consecutive days
#'
#' Groups a vector of dates into contiguous runs, returning one row per run
#' with its first and last day.
#'
#' @param days Vector of `Date` values (or values coercible to `Date`).
#' @return A data frame with columns `start` and `end` (`Date`).
#' @keywords internal
#' @noRd
day_runs <- function(days) {
  days <- sort(unique(as.Date(days)))
  if (length(days) == 0L) {
    return(data.frame(start = as.Date(character(0)), end = as.Date(character(0))))
  }
  grp <- cumsum(c(TRUE, diff(as.numeric(days)) != 1))
  runs <- lapply(split(days, grp), function(g) data.frame(start = min(g), end = max(g)))
  do.call(rbind, unname(runs))
}

#' Convert a plotly axis value to a Date
#'
#' Handles both ISO date strings and numeric timestamps in milliseconds since
#' 1970-01-01 UTC.
#'
#' @param x Value from a plotly event (character or numeric).
#' @return A `Date` scalar (or `as.Date(NA)` when empty or unparseable).
#' @keywords internal
#' @noRd
plotly_axis_date <- function(x) {
  if (is.null(x) || length(x) == 0L || all(is.na(x))) return(as.Date(NA))
  if (is.numeric(x)) {
    return(as.Date(as.POSIXct(x / 1000, origin = "1970-01-01", tz = "UTC")))
  }
  as.Date(substr(as.character(x), 1, 10), optional = TRUE)
}

#' Shaded selection band for the availability timeline
#'
#' @param rng Length-2 `Date` vector `c(first, last)`, or `NULL`.
#' @return A list of plotly layout shapes (empty when no period is selected).
#' @keywords internal
#' @noRd
selection_shape <- function(rng) {
  if (is.null(rng) || anyNA(rng)) return(list())
  list(list(
    type = "rect", xref = "x", yref = "paper",
    x0 = format(rng[1]), x1 = format(rng[2] + 1), y0 = 0, y1 = 1,
    fillcolor = "rgba(44,160,44,0.18)", line = list(color = "#2ca02c", width = 1.5),
    layer = "below"
  ))
}

#' Days a cleaned dendrometer record flags as unusable
#'
#' `sapfluxr::clean_dendro()` marks readings `"SUSPECT"` on days when the
#' sensor was not following the stem (not responding, settling in). The
#' timeline shows those days lighter: there are data, but they are likely
#' not usable.
#'
#' @param sources Named list of loaded sources, labelled as on the timeline.
#' @param tz Time zone of the calendar days, or `NULL` for the data's own.
#' @return Data frame of `source`, `date` and `reason`; no rows when nothing
#'   is flagged.
#' @keywords internal
#' @noRd
flagged_series_days <- function(sources, tz = NULL) {
  out <- data.frame(source = character(), date = as.Date(character()),
                    reason = character(), stringsAsFactors = FALSE)
  for (nm in names(sources)) {
    d <- sources[[nm]]
    if (!is.data.frame(d) || !all(c("quality_flag", "datetime") %in% names(d))) next
    bad <- d[d$quality_flag %in% "SUSPECT", , drop = FALSE]
    if (nrow(bad) == 0L) next
    zone <- tz %||% attr(d$datetime, "tzone") %||% "UTC"
    day <- as.Date(bad$datetime, tz = zone)
    reason <- if ("flag_reason" %in% names(bad)) bad$flag_reason else rep(NA_character_, nrow(bad))
    first <- !duplicated(day)
    out <- rbind(out, data.frame(source = nm, date = day[first], reason = reason[first],
                                 stringsAsFactors = FALSE))
  }
  out
}

#' Hover text for a flagged run of days
#'
#' @param reason The flag reason from `sapfluxr::clean_dendro()`.
#' @return Character scalar.
#' @keywords internal
#' @noRd
timeline_flag_text <- function(reason) {
  if (length(reason) != 1L || is.na(reason)) reason <- ""
  switch(
    reason,
    "not responding" = "Data, likely not usable: sensor not responding (daily swing within its resolution)",
    "settling in" = "Data, likely not usable: sensor settling in (no regular daily cycle yet)",
    "Data, likely not usable"
  )
}

#' Help text explaining flagged dendrometer days
#'
#' @return Character scalar.
#' @keywords internal
#' @noRd
timeline_flag_help <- function() {
  paste(
    "The Sensor checks on the Dendrometer page flag days when the sensor was not following the stem.",
    "Not responding: the daily swing stayed within the sensor's resolution for a week or more,",
    "as when the band is loose or the logger stopped recording.",
    "Settling in: after installation or a gap, the band beds in and the record ramps rather",
    "than cycling each day.",
    "The readings are kept, but these days are left out of the dendrometer's zero-flow test",
    "and of its tree water deficit. Hover over a bar for the reason."
  )
}

#' Rename source entries to readable display labels
#'
#' @param sources Named list of loaded sources.
#' @return The same list with standard source names replaced by display labels.
#' @keywords internal
#' @noRd
label_sources <- function(sources) {
  labels <- c(
    heat_pulse = "Heat pulse",
    weather = "Weather",
    dendrometer = "Dendrometer",
    soil_moisture = "Soil moisture"
  )
  nms <- names(sources)
  mapped <- unname(labels[nms])
  names(sources) <- ifelse(is.na(mapped), nms, mapped)
  sources
}

#' Trim days page UI
#'
#' Shows one availability timeline per loaded source plus a combined row, lets
#' the user drag across the timeline or enter dates to choose whole days to
#' analyse, and applies trimming across every source.
#'
#' @param id Module id.
#' @return A `shiny.tag.list`.
#' @keywords internal
#' @noRd
mod_trim_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::uiOutput(ns("empty_note")),
    shiny::fluidRow(
      shiny::column(
        width = 12,
        shinydashboard::box(
          width = NULL,
          title = "Data availability",
          status = "info",
          solidHeader = TRUE,
          help_text(
            "Each row shows when that source has data. The bottom row shows where",
            "every source has data at once. Drag across the timeline to choose the",
            "period to analyse; it snaps to whole days. Use the toolbar's zoom tool",
            "to look closer, or the buttons below."
          ),
          plotly::plotlyOutput(ns("timeline"), height = "auto"),
          shiny::div(
            style = "display: flex; flex-wrap: wrap; gap: 6px; margin-top: 8px;",
            shiny::actionButton(ns("zoom_selection"), "Zoom to selection",
                                icon = shiny::icon("search-plus"), class = "btn-default btn-sm"),
            shiny::actionButton(ns("zoom_all"), "Show all data",
                                icon = shiny::icon("expand"), class = "btn-default btn-sm")
          ),
          shiny::uiOutput(ns("legend_note"))
        )
      )
    ),
    shiny::fluidRow(
      shiny::column(
        width = 6,
        shinydashboard::box(
          width = NULL,
          title = "Analysis period",
          status = "primary",
          solidHeader = TRUE,
          shiny::dateRangeInput(ns("period"), "First and last day to analyse:",
                                start = NULL, end = NULL, format = "yyyy-mm-dd", weekstart = 1),
          shiny::div(
            style = "display: flex; flex-wrap: wrap; gap: 6px;",
            shiny::actionButton(ns("select_common"), "Longest period every source shares",
                                icon = shiny::icon("calendar-check"), class = "btn-primary btn-sm"),
            shiny::actionButton(ns("clear_selection"), "Clear",
                                icon = shiny::icon("eraser"), class = "btn-default btn-sm")
          ),
          shiny::uiOutput(ns("selection_summary"))
        )
      ),
      shiny::column(
        width = 6,
        shinydashboard::box(
          width = NULL,
          title = "Options and apply",
          status = "primary",
          solidHeader = TRUE,
          shiny::sliderInput(ns("min_complete"),
                             "A source counts as complete on a day when it has at least:",
                             min = 50, max = 100, value = 90, step = 5,
                             post = "% of its readings"),
          shiny::checkboxInput(ns("skip_incomplete"),
                               "Within the period, keep only days when every source is complete",
                               value = FALSE),
          shiny::actionButton(ns("apply"), "Apply selected days",
                              icon = shiny::icon("cut"), class = "btn-success",
                              style = "width: 100%;"),
          shiny::actionButton(ns("use_all"), "Use all data (no trimming)",
                              icon = shiny::icon("undo"), class = "btn-default",
                              style = "width: 100%; margin-top: 6px;"),
          shiny::uiOutput(ns("apply_status"))
        )
      )
    )
  )
}

#' A warning when the selected period is not the one applied
#'
#' @param applied Applied days (`Date`), or `NULL` when untrimmed.
#' @param period Selected period (two `Date`s), or `NULL`.
#' @param chosen Days the selection would keep.
#' @return A warning tag, or `NULL` when the selection is applied (or there
#'   is none).
#' @keywords internal
#' @noRd
trim_pending_note <- function(applied, period, chosen) {
  if (is.null(period) || length(chosen) == 0L) return(NULL)
  if (!is.null(applied) && identical(sort(as.Date(applied)), sort(as.Date(chosen)))) return(NULL)
  text <- if (is.null(applied)) {
    "This period is selected but not applied: press Apply to trim to it."
  } else {
    "The selection differs from the days applied: press Apply to trim to it."
  }
  shiny::div(
    class = "alert alert-warning",
    style = "margin-top: 8px; padding: 6px 10px;",
    shiny::icon("triangle-exclamation"), " ", text
  )
}

#' Trim days page server
#'
#' @param id Module id.
#' @param sources Reactive named list with entries `heat_pulse`, `weather`,
#'   `dendrometer`, and `soil_moisture` (entries may be `NULL`).
#' @param site Reactive: `NULL` or `list(latitude, longitude, timezone, tz)`.
#' @return Reactive: the same named list, each non-`NULL` source trimmed with
#'   `sapfluxr::trim_to_days()` when days have been applied, with attribute
#'   `"days"` (the `Date` vector, or `NULL` when untrimmed).
#' @keywords internal
#' @noRd
mod_trim_server <- function(id, sources, site) {
  shiny::moduleServer(id, function(input, output, session) {
    src <- session$ns("timeline")
    timeline_ready <- plotly_ready(session, "timeline", src)
    period <- shiny::reactiveVal(NULL)
    days <- shiny::reactiveVal(NULL)

    loaded <- shiny::reactive({
      Filter(Negate(is.null), sources())
    })

    output$empty_note <- shiny::renderUI({
      if (length(loaded()) == 0L) {
        shiny::div(class = "alert alert-warning", shiny::icon("exclamation-triangle"),
                   " No data are loaded yet. Load data on the pages above first.")
      }
    })

    availability <- shiny::reactive({
      s <- loaded()
      shiny::req(length(s) > 0L)
      tz <- if (is.null(site())) NULL else site()$tz
      labelled <- label_sources(s)
      result <- capture_conditions(function() {
        sapfluxr::summarise_data_availability(labelled, tz = tz)
      })
      if (!is.null(result$error)) {
        notify(paste("Could not summarise availability:", result$error), "error")
        return(NULL)
      }
      result$value
    })

    extent <- shiny::reactive({
      av <- availability()
      shiny::req(av, nrow(av) > 0L)
      range(av$date)
    })

    common_days <- shiny::reactive({
      av <- availability()
      shiny::req(av)
      result <- capture_conditions(function() {
        sapfluxr::select_common_days(av, min_completeness = input$min_complete)
      })
      if (!is.null(result$error)) {
        notify(result$error, "error")
        return(as.Date(character(0)))
      }
      # A day flagged as likely not usable (the dendrometer's sensor checks)
      # is not one every source shares, however complete it is.
      fl <- tryCatch(flagged(), error = function(e) NULL)
      d <- result$value
      if (!is.null(fl) && nrow(fl) > 0L) d <- d[!d %in% fl$date]
      d
    })

    # New or realigned data (a new file, site or clock offset): the trimmed
    # days are site dates, so they are kept wherever the data still reach
    # them, and cleared only when none are left.
    shiny::observeEvent(sources(), {
      d <- days()
      if (is.null(d)) return()
      ext <- tryCatch(extent(), error = function(e) NULL)
      kept <- if (is.null(ext)) d[0] else d[d >= ext[1] & d <= ext[2]]
      if (length(kept) == 0L) {
        days(NULL)
        notify(paste("The data changed and none of the trimmed days are in them now,",
                     "so the trim was cleared. Trim again on the Trim days page."),
               "warning", duration = 10)
      } else if (length(kept) < length(d)) {
        days(kept)
        notify(sprintf("The data changed: the trim keeps the %d of %d days still in the data.",
                       length(kept), length(d)), "warning", duration = 8)
      } else {
        notify(sprintf("The data changed: still trimmed to %s to %s.",
                       format(min(d)), format(max(d))), "message", duration = 5)
      }
    }, ignoreInit = TRUE)

    # Period selection --------------------------------------------------------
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
        shiny::updateDateRangeInput(session, "period", start = rng[1], end = rng[2],
                                    min = ext[1], max = ext[2])
      }
    }

    shiny::observe({
      ext <- extent()
      shiny::updateDateRangeInput(session, "period", min = ext[1], max = ext[2])
    })

    shiny::observeEvent(input$period, {
      p <- input$period
      if (length(p) == 2L && !anyNA(p)) set_period(p[1], p[2], update_input = FALSE)
    }, ignoreInit = TRUE)

    shiny::observeEvent(plotly_event("plotly_brushed", source = src), {
      b <- plotly_event("plotly_brushed", source = src)
      if (is.null(b) || is.null(b$x) || length(b$x) < 2L) return()
      set_period(plotly_axis_date(min(b$x)), plotly_axis_date(max(b$x)))
    })

    shiny::observeEvent(input$select_common, {
      d <- common_days()
      if (length(d) == 0L) {
        notify(
          paste("No day has every source complete and unflagged. Lower the threshold,",
                "or choose the period by hand."),
          "warning", duration = 8
        )
        return()
      }
      runs <- day_runs(d)
      len <- as.numeric(runs$end - runs$start)
      best <- runs[which.max(len), , drop = FALSE]
      set_period(best$start, best$end)
    })

    shiny::observeEvent(input$clear_selection, {
      period(NULL)
      shiny::updateDateRangeInput(session, "period", start = NA, end = NA)
    })

    chosen <- shiny::reactive({
      rng <- period()
      if (is.null(rng)) return(as.Date(character(0)))
      span <- seq(rng[1], rng[2], by = "day")
      if (isTRUE(input$skip_incomplete)) span <- span[span %in% common_days()]
      span
    })

    output$selection_summary <- shiny::renderUI({
      rng <- period()
      if (is.null(rng)) {
        return(help_text(style = "margin-top: 8px;",
                         "No period selected. Drag across the timeline, or type the dates."))
      }
      span <- seq(rng[1], rng[2], by = "day")
      n_common <- sum(span %in% common_days())
      n_chosen <- length(chosen())
      n_incomplete <- length(span) - n_common
      msg <- sprintf("%d %s from %s to %s.", length(span),
                     if (length(span) == 1L) "day" else "days",
                     format(rng[1]), format(rng[2]))
      note <- if (n_incomplete > 0L) {
        sprintf(paste("%d of these days %s at least one source below %d%% complete",
                      "or flagged as likely not usable."),
                n_incomplete, if (n_incomplete == 1L) "has" else "have",
                input$min_complete)
      } else {
        "Every source is complete on every day of this period."
      }
      shiny::tagList(
        shiny::p(style = "margin-top: 8px; margin-bottom: 2px;", shiny::strong(msg)),
        help_text(style = "margin-top: 0;", note),
        if (isTRUE(input$skip_incomplete) && n_chosen != length(span)) {
          help_text(sprintf("%d %s will be kept.", n_chosen,
                            if (n_chosen == 1L) "day" else "days"))
        }
      )
    })

    flagged <- shiny::reactive({
      s <- loaded()
      shiny::req(length(s) > 0L)
      flagged_series_days(label_sources(s), tz = if (is.null(site())) NULL else site()$tz)
    })

    # Timeline ----------------------------------------------------------------
    segments <- shiny::reactive({
      av <- availability()
      shiny::req(av)
      thr <- input$min_complete
      labels <- unique(av$source)
      fl <- flagged()
      rows <- lapply(seq_along(labels), function(i) {
        a <- av[av$source == labels[i], , drop = FALSE]
        status <- ifelse(!is.na(a$completeness) & a$completeness >= thr, "complete",
                         ifelse(a$n > 0, "partial", "gap"))
        f <- fl[fl$source == labels[i], , drop = FALSE]
        hit <- match(a$date, f$date)
        is_flagged <- !is.na(hit) & a$n > 0
        reason <- f$reason[hit]
        if (length(status) == length(is_flagged)) status[is_flagged] <- "suspect"
        colour <- timeline_colours[(i - 1L) %% length(timeline_colours) + 1L]
        out <- lapply(c("complete", "partial"), function(st) {
          r <- day_runs(a$date[status == st])
          if (nrow(r) == 0L) return(NULL)
          data.frame(row = labels[i], status = st, start = r$start, end = r$end,
                     colour = colour, reason = NA_character_, stringsAsFactors = FALSE)
        })
        # Flagged days, one run per reason.
        for (why in unique(reason[is_flagged])) {
          r <- day_runs(a$date[is_flagged & reason %in% why])
          if (nrow(r) == 0L) next
          out[[length(out) + 1L]] <- data.frame(
            row = labels[i], status = "suspect", start = r$start, end = r$end,
            colour = colour, reason = why %||% NA_character_, stringsAsFactors = FALSE
          )
        }
        do.call(rbind, out)
      })
      seg <- do.call(rbind, rows)

      common <- day_runs(common_days())
      if (nrow(common) > 0L) {
        seg <- rbind(seg, data.frame(row = "All sources", status = "complete",
                                     start = common$start, end = common$end,
                                     colour = "#2ca02c", reason = NA_character_,
                                     stringsAsFactors = FALSE))
      }
      list(seg = seg, rows = c(labels, "All sources"))
    })

    output$timeline <- plotly::renderPlotly({
      timeline_ready$redrawing()
      s <- segments()
      seg <- s$seg
      ext <- extent()
      rows <- s$rows

      has_seg <- !is.null(seg) && nrow(seg) > 0L
      # With bars to draw, start with no trace: an empty starting trace sits
      # on the date and source axes as numbers, and plotly warns that it
      # cannot show them with the bars' text. With none, plotly needs a type.
      p <- if (has_seg) {
        plotly::plot_ly(source = src, height = 90 + 50 * length(rows))
      } else {
        plotly::plot_ly(source = src, type = "scatter", mode = "lines",
                        height = 90 + 50 * length(rows))
      }
      if (has_seg) {
        keys <- paste(seg$row, seg$status, seg$reason, sep = "|")
        for (key in unique(keys)) {
          d <- seg[keys == key, , drop = FALSE]
          partial <- d$status[1] == "partial"
          suspect <- d$status[1] == "suspect"
          n_days <- as.numeric(d$end - d$start) + 1
          label <- if (suspect) {
            timeline_flag_text(d$reason[1])
          } else if (partial) "Partly covered" else "Complete"
          # Partly covered days are lighter; flagged days lighter still.
          alpha <- if (suspect) "33" else if (partial) "59" else ""
          p <- plotly::add_segments(
            p, data = d, mode = "lines", x = ~format(start), xend = ~format(end + 1), y = ~row, yend = ~row,
            line = list(width = 18, color = paste0(d$colour[1], alpha)),
            showlegend = FALSE, hoverinfo = "text",
            text = sprintf("%s<br>%s: %s to %s (%d day%s)", d$row, label,
                           format(d$start), format(d$end), n_days,
                           ifelse(n_days == 1, "", "s"))
          )
        }
      }

      p <- plotly::layout(
        p,
        dragmode = "select", selectdirection = "h",
        showlegend = FALSE,
        xaxis = list(type = "date", title = "", showgrid = TRUE, gridcolor = "#eeeeee",
                     range = c(format(ext[1] - 1), format(ext[2] + 2))),
        yaxis = list(title = "", type = "category", categoryorder = "array",
                     categoryarray = rev(rows), fixedrange = TRUE, showgrid = FALSE,
                     automargin = TRUE),
        shapes = selection_shape(shiny::isolate(period())),
        margin = list(l = 110, r = 20, t = 10, b = 40)
      )
      p <- plotly::config(p, displaylogo = FALSE,
                          modeBarButtonsToRemove = c("lasso2d", "autoScale2d", "toggleSpikelines"))
      p <- plotly::event_register(p, "plotly_afterplot")
      plotly::event_register(p, "plotly_brushed")
    })

    # Update the green selection band without redrawing or resetting the zoom,
    # once the browser has drawn the timeline and its page is shown.
    shiny::observe({
      rng <- period()
      shiny::req(length(loaded()) > 0L, timeline_ready$ready())
      plotly::plotlyProxy("timeline", session) |>
        plotly::plotlyProxyInvoke("relayout", list(shapes = selection_shape(rng)))
    })

    shiny::observeEvent(input$zoom_selection, {
      rng <- period()
      shiny::req(rng, timeline_ready$ready())
      pad <- max(2, round(as.numeric(rng[2] - rng[1]) * 0.05))
      plotly::plotlyProxy("timeline", session) |>
        plotly::plotlyProxyInvoke("relayout", list(
          xaxis.range = list(format(rng[1] - pad), format(rng[2] + 1 + pad))
        ))
    })

    shiny::observeEvent(input$zoom_all, {
      shiny::req(timeline_ready$ready())
      ext <- extent()
      plotly::plotlyProxy("timeline", session) |>
        plotly::plotlyProxyInvoke("relayout", list(
          xaxis.range = list(format(ext[1] - 1), format(ext[2] + 2))
        ))
    })

    output$legend_note <- shiny::renderUI({
      has_flags <- nrow(flagged()) > 0L
      segments()
      shiny::tagList(
        help_text(
          style = "margin-top: 8px;",
          "Solid bars: days with enough data. Pale bars: days with some data but below the",
          sprintf("%d%% threshold. Blank: no data. The green band marks the chosen period.",
                  input$min_complete)
        ),
        if (has_flags) {
          help_text(label_help(
            "Faintest bars: dendrometer days with data that are likely not usable.",
            timeline_flag_help()
          ))
        }
      )
    })

    # Apply -------------------------------------------------------------------
    shiny::observeEvent(input$apply, {
      d <- chosen()
      if (length(d) == 0L) {
        msg <- if (is.null(period())) {
          "Select a period first (drag across the timeline)."
        } else {
          "No complete days fall within this period. Untick the option or lower the threshold."
        }
        notify(msg, "warning")
        return()
      }
      days(d)
      notify(sprintf("Trimmed to %d whole %s.", length(d),
                     if (length(d) == 1L) "day" else "days"),
             "message", duration = 5)
    })

    shiny::observeEvent(input$use_all, {
      days(NULL)
      notify("No trimming: all data will be used.", "message", duration = 4)
    })

    output$apply_status <- shiny::renderUI({
      d <- days()
      note <- trim_pending_note(d, period(), chosen())
      if (is.null(d)) {
        return(shiny::tagList(
          note,
          help_text(style = "margin-top: 8px;", shiny::icon("info-circle"),
                    " All loaded data are in use (no trimming applied).")
        ))
      }
      shiny::tagList(
        note,
        shiny::div(
          style = "margin-top: 8px; padding: 8px 12px; background: #dff0d8; border-radius: 4px; color: #3c763d;",
          shiny::icon("check-circle"),
          sprintf(" Trimmed to %d %s, %s to %s.", length(d),
                  if (length(d) == 1L) "day" else "days",
                  format(min(d)), format(max(d)))
        )
      )
    })

    shiny::reactive({
      s <- sources()
      d <- days()
      if (is.null(d)) return(structure(s, days = NULL))
      tz <- if (is.null(site())) NULL else site()$tz
      out <- lapply(s, function(src_data) {
        if (is.null(src_data)) return(NULL)
        result <- capture_conditions(function() {
          sapfluxr::trim_to_days(src_data, dates = d, tz = tz)
        })
        if (!report_conditions(result)) return(src_data)
        result$value
      })
      structure(out, days = d)
    })
  })
}
