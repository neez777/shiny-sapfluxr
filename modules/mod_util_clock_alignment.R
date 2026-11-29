#' Clock Alignment Module
#'
#' Lets the user check, and if needed correct, what a data source's clock reads.
#' It shows 48 hours of the source on the analysis time axis with night shaded and
#' solar noon marked. Sliding the offset moves the data against the sun. The
#' slider starts at the format default (local standard time, or UTC for TOMST
#' loggers) and the data check suggests an offset from the diurnal cycle.
#'
#' @param id Module ID
#' @param source Reactive: the source before alignment (heat_pulse_data,
#'   vh_results, weather_data or a single-series logger_series), or NULL
#' @param site_location Reactive: NULL or list(latitude, longitude, timezone, analysis_tz)
#' @param default_clock "local" (clock reads local standard time) or "UTC"
#' @param step_name,data_var Code-tracker step name and the variable the
#'   generated script aligns
#' @param code_tracker Code tracker
#' @return list(aligned = reactive, offset = reactive, applied = reactive)

# UI ----
clockAlignmentUI <- function(id) {
  ns <- NS(id)

  tagList(
    uiOutput(ns("gate")),
    conditionalPanel(
      condition = "output.ready",
      ns = ns,
      fluidRow(
        column(
          width = 4,
          sliderInput(
            ns("offset"), "Logger clock reads (hours from UTC):",
            min = -12, max = 14, value = 0, step = 0.25, post = " h"
          ),
          dateInput(ns("start_date"), "Show two days from:"),
          div(
            style = "display: flex; flex-wrap: wrap; gap: 6px; margin-bottom: 10px;",
            actionButton(ns("use_suggestion"), "Use Data Suggestion",
                         icon = icon("magic"), class = "btn-default btn-sm"),
            actionButton(ns("reset_default"), "Format Default",
                         icon = icon("undo"), class = "btn-default btn-sm")
          ),
          actionButton(ns("apply"), "Apply This Offset", icon = icon("check"),
                       class = "btn-success", style = "width: 100%;")
        ),
        column(width = 8, plotOutput(ns("plot"), height = "400px"))
      ),
      uiOutput(ns("status"))
    )
  )
}

# Server ----
clockAlignmentServer <- function(id, source, site_location, default_clock = "local",
                                 step_name, data_var, code_tracker = TRUE) {
  moduleServer(id, function(input, output, session) {

    applied_offset <- reactiveVal(NULL)

    ready <- reactive(!is.null(source()) && !is.null(site_location()))
    output$ready <- reactive(ready())
    outputOptions(output, "ready", suspendWhenHidden = FALSE)

    output$gate <- renderUI({
      if (is.null(source())) {
        return(p(class = "help-text", icon("info-circle"), " Load data to check its clock."))
      }
      if (is.null(site_location())) {
        return(div(
          style = "padding: 8px 12px; background: #fcf8e3; border-radius: 4px; color: #8a6d3b;",
          icon("exclamation-triangle"),
          " Set the site location on the Tree Details page to check and align this clock.",
          " Until then the data keep the time labels they were read with."
        ))
      }
      NULL
    })

    analysis_tz <- reactive(site_location()$analysis_tz)

    # default_clock may be a fixed string or a function (TOMST files are UTC, others local)
    clock_kind <- function() if (is.function(default_clock)) default_clock() else default_clock

    default_offset <- reactive({
      req(site_location())
      if (identical(clock_kind(), "UTC")) 0 else sapfluxr::standard_utc_offset(analysis_tz())
    })

    # What is in force: the user's applied offset, else the format default
    current_offset <- reactive({
      req(ready())
      applied_offset() %||% default_offset()
    })

    # New data or a new site: back to the format default
    observeEvent(list(source(), site_location()), {
      applied_offset(NULL)
      if (ready()) updateSliderInput(session, "offset", value = default_offset())
    }, ignoreNULL = FALSE)

    # The aligned data other modules consume
    aligned <- reactive({
      src <- source()
      req(src)
      loc <- site_location()
      if (is.null(loc)) return(src)
      tryCatch(
        sapfluxr::apply_clock_offset(src, current_offset(), loc$analysis_tz),
        error = function(e) {
          showNotification(paste("Clock alignment failed:", e$message), type = "error")
          src
        }
      )
    })

    # Record the in-force alignment in the reproducible script
    observe({
      req(ready())
      source()  # also re-record when the data are replaced
      off <- current_offset()
      if (isTRUE(code_tracker)) return()
      var <- if (is.function(data_var)) data_var() else data_var
      code_tracker$add_step(
        step_name = step_name,
        code = sprintf(paste0(
          "# The logger clock reads %s; move it to the analysis time zone\n",
          "%s <- sapfluxr::apply_clock_offset(%s, utc_offset = %s, tz = analysis_tz)"),
          sapfluxr::format_utc_offset(off), var, var, format(off)),
        description = sprintf("Clock %s -> %s", sapfluxr::format_utc_offset(off),
                              isolate(analysis_tz()))
      )
    })

    # ---- Two days to look at -------------------------------------------------
    # Default: the first pair of consecutive days with good coverage
    observeEvent(list(source(), site_location()), {
      req(ready())
      av <- tryCatch(sapfluxr::summarise_data_availability(list(x = source())),
                     error = function(e) NULL)
      day <- NULL
      if (!is.null(av) && nrow(av) > 0) {
        good <- av$date[!is.na(av$completeness) & av$completeness >= 90]
        # Logger series (dendrometer, soil): use days with a typical daily change, so
        # not flat ones (a sensor not yet attached reads a constant 0) or ones with
        # a settling step
        src <- source()
        if (inherits(src, "logger_series") && any(!is.na(src$value_raw))) {
          day_of <- as.Date(src$datetime, tz = lubridate::tz(src$datetime))
          rng <- tapply(src$value_raw, day_of, function(v) {
            v <- v[!is.na(v)]
            if (length(v)) diff(range(v)) else NA_real_
          })
          typical <- stats::median(rng[!is.na(rng) & rng > 0])
          if (is.finite(typical)) {
            moving <- as.Date(names(rng)[!is.na(rng) & rng >= 0.3 * typical & rng <= 3 * typical])
            if (length(intersect(good, moving)) > 0) good <- intersect(good, moving)
          }
        }
        pair <- good[(good + 1) %in% good]
        day <- if (length(pair)) pair[1] else if (length(good)) good[1] else min(av$date)
      }
      if (!is.null(day)) {
        updateDateInput(session, "start_date", value = day, min = min(av$date), max = max(av$date))
      }
    }, ignoreNULL = FALSE)

    probes <- new.env()
    default_configs <- function() {
      if (is.null(probes$probe)) {
        probes$probe <- sapfluxr::load_probe_config("symmetrical")
        probes$wood <- sapfluxr::load_wood_properties()
      }
      probes
    }

    # The face-value clock (read as UTC) matches estimate_clock_offset()
    face_of <- function(dt) lubridate::force_tz(dt, "UTC")

    # The signal used both to draw the window and to check the clock
    signal_all <- reactive({
      src <- source()
      req(src, input$start_date)
      start <- as.POSIXct(format(input$start_date), tz = "UTC")

      if (inherits(src, "heat_pulse_data")) {
        # Quick HRM on a week from the start date, with default probe and wood
        label_tz <- lubridate::tz(src$diagnostics$datetime)
        if (is.na(label_tz) || !nzchar(label_tz)) label_tz <- "UTC"
        as_label <- function(t) as.POSIXct(format(t, "%Y-%m-%d %H:%M:%S"), tz = label_tz)
        sub <- sapfluxr::subset_heat_pulse_data(src, as_label(start - 86400),
                                                as_label(start + 7 * 86400))
        if (nrow(sub$diagnostics) < 10) return(NULL)
        cfg <- default_configs()
        withProgress(message = "Calculating HRM for the clock check", value = 0.5, {
          invisible(utils::capture.output(vh <- suppressMessages(suppressWarnings(
            sapfluxr::calc_heat_pulse_velocity(
              sub, methods = "HRM", probe_config = cfg$probe, wood_properties = cfg$wood,
              confirm_parameters = FALSE, show_progress = FALSE, fill_missing_pulses = FALSE)
          ))))
        })
        o <- vh[vh$sensor_position == "outer" & is.finite(vh$Vh_cm_hr_raw), ]
        return(list(datetime = o$datetime, value = o$Vh_cm_hr_raw, signal = "sap_flow",
                    label = "HRM velocity, outer (cm/hr)", estimate = TRUE))
      }

      if (inherits(src, "vh_results")) {
        o <- src[src$sensor_position == "outer" & is.finite(src$Vh_cm_hr_raw), ]
        return(list(datetime = o$datetime, value = o$Vh_cm_hr_raw, signal = "sap_flow",
                    label = "Logger HRM velocity, outer (cm/hr)", estimate = TRUE))
      }

      if (inherits(src, "logger_series")) {
        variable <- attr(src, "variable")
        has_temp <- any(!is.na(src$temp_c))
        if (has_temp) {
          # Soil temperature lags the sun, so the check is off for soil moisture
          # Draw the reading too, so the plot shows the data being aligned; the
          # temperature panel is the one that gives the clock check
          checked <- !identical(variable, "soil_moisture")
          reading <- if (any(!is.na(src$value_raw))) {
            list(datetime = src$datetime, value = src$value_raw,
                 label = if (identical(variable, "soil_moisture")) "Soil moisture (raw)"
                         else "Dendrometer (raw)")
          } else NULL
          return(list(datetime = src$datetime, value = src$temp_c, signal = "air_temperature",
                      label = "Logger temp. (°C)",
                      estimate = checked, display = reading))
        }
        return(list(datetime = src$datetime, value = src$value_raw,
                    signal = "dendrometer", label = "Reading (raw units)",
                    estimate = identical(variable, "dendrometer")))
      }

      # Weather and other data frames: VPD if present, else air temperature
      if ("vpd_kpa" %in% names(src)) {
        return(list(datetime = src$datetime, value = src$vpd_kpa, signal = "vpd",
                    label = "VPD (kPa)", estimate = TRUE))
      }
      if ("air_temp_c" %in% names(src)) {
        return(list(datetime = src$datetime, value = src$air_temp_c,
                    signal = "air_temperature", label = "Air temperature (°C)",
                    estimate = TRUE))
      }
      NULL
    })

    estimate <- reactive({
      sig <- signal_all()
      loc <- site_location()
      if (is.null(sig) || !isTRUE(sig$estimate) || is.null(loc)) return(NULL)
      tryCatch(
        sapfluxr::estimate_clock_offset(sig$datetime, sig$value, loc$latitude,
                                        loc$longitude, sig$signal),
        error = function(e) NULL
      )
    })

    observeEvent(input$use_suggestion, {
      est <- estimate()
      if (is.null(est) || is.na(est$utc_offset)) {
        showNotification("The data check could not suggest an offset for this window.",
                         type = "warning")
        return()
      }
      updateSliderInput(session, "offset", value = est$utc_offset)
    })

    observeEvent(input$reset_default, {
      updateSliderInput(session, "offset", value = default_offset())
    })

    observeEvent(input$apply, {
      applied_offset(input$offset)
      showNotification(
        sprintf("Clock set to %s.", sapfluxr::format_utc_offset(input$offset)),
        type = "message", duration = 4)
    })

    # ---- Plot ----------------------------------------------------------------
    output$plot <- renderPlot({
      loc <- site_location()
      req(ready(), loc, input$start_date)
      sig <- signal_all()
      tz <- loc$analysis_tz
      off <- input$offset
      day <- input$start_date

      w0 <- as.POSIXct(format(day), tz = tz)
      w1 <- w0 + 48 * 3600

      sun <- suncalc::getSunlightTimes(
        date = seq(day - 1, day + 2, by = "day"), lat = loc$latitude, lon = loc$longitude,
        keep = c("sunrise", "sunset", "solarNoon"), tz = tz
      )
      n <- nrow(sun)
      night <- data.frame(xmin = sun$sunset[-n], xmax = sun$sunrise[-1])

      p <- ggplot2::ggplot() +
        ggplot2::geom_rect(data = night, ggplot2::aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
                           fill = "grey60", alpha = 0.25) +
        ggplot2::geom_vline(xintercept = as.numeric(sun$solarNoon), linetype = "dashed",
                            colour = "#ff7f0e", linewidth = 0.6) +
        ggplot2::scale_x_datetime(date_breaks = "6 hours", date_labels = "%H:%M\n%d %b",
                                  timezone = tz) +
        ggplot2::coord_cartesian(xlim = c(w0, w1), expand = FALSE) +
        ggplot2::labs(
          title = "Clock alignment",
          subtitle = sprintf("Logger clock read as %s. Shading is night; dashed lines mark solar noon.",
                             sapfluxr::format_utc_offset(off)),
          x = sprintf("Time in %s (%s)", tz,
                      sapfluxr::format_utc_offset(sapfluxr::standard_utc_offset(tz))),
          y = if (is.null(sig)) NULL else sig$label
        ) +
        ggplot2::theme_classic()

      if (!is.null(sig)) {
        x <- lubridate::with_tz(face_of(sig$datetime) - off * 3600, tz)
        d <- data.frame(x = x, y = sig$value, panel = sig$label)
        d <- d[!is.na(d$y) & d$x >= w0 & d$x <= w1, , drop = FALSE]
        colour <- if (identical(sig$signal, "sap_flow")) "#d62728" else "#1f77b4"
        panels <- sig$label
        if (!is.null(sig$display)) {
          dd <- sig$display
          xd <- lubridate::with_tz(face_of(dd$datetime) - off * 3600, tz)
          disp <- data.frame(x = xd, y = dd$value, panel = dd$label)
          disp <- disp[!is.na(disp$y) & disp$x >= w0 & disp$x <= w1, , drop = FALSE]
          d <- rbind(disp, d)
          panels <- c(dd$label, sig$label)
          if (nrow(disp) > 0 && diff(range(disp$y)) == 0) {
            p <- p + ggplot2::labs(
              caption = "The reading does not change in this window (flat line). Try another start date.")
          }
        }
        d$panel <- factor(d$panel, levels = panels)
        if (nrow(d) > 0) {
          p <- p + ggplot2::geom_line(data = d, ggplot2::aes(x = x, y = y), colour = colour,
                                      linewidth = 0.7)
          if (length(panels) > 1L) {
            # One panel per series, sharing the time axis; the strip names the series
            p <- p + ggplot2::facet_wrap(ggplot2::vars(panel), ncol = 1, scales = "free_y",
                                         strip.position = "left") +
              ggplot2::labs(y = NULL) +
              ggplot2::theme(strip.placement = "outside",
                             strip.background = ggplot2::element_blank(),
                             strip.text.y.left = ggplot2::element_text(angle = 90, size = 9))
          }
        } else {
          p <- p + ggplot2::annotate("text", x = w0 + 24 * 3600, y = 0.5,
                                     label = "No data in this window", colour = "grey40")
        }
      }
      p
    })

    # ---- Status --------------------------------------------------------------
    output$status <- renderUI({
      req(ready())
      off <- input$offset
      est <- estimate()
      default_txt <- if (identical(clock_kind(), "UTC")) {
        "UTC (this logger type records UTC)"
      } else {
        sprintf("local standard time, %s", sapfluxr::format_utc_offset(default_offset()))
      }

      lines <- list(
        tags$li(strong("In force: "),
                sapfluxr::format_utc_offset(current_offset()),
                if (is.null(applied_offset())) " (format default, not yet confirmed)" else " (applied)"),
        tags$li(strong("Format default: "), default_txt),
        tags$li(strong("Slider: "), sapfluxr::format_utc_offset(off))
      )

      check <- if (is.null(est)) {
        tags$li(strong("Data check: "), "not available for this source.")
      } else if (is.na(est$utc_offset)) {
        tags$li(strong("Data check: "),
                "not enough clean daily cycles to suggest an offset.")
      } else {
        tags$li(strong("Data check: "),
                sprintf("suggests %s (correlation %.2f%s)%s.",
                        sapfluxr::format_utc_offset(est$utc_offset), est$score,
                        if (isTRUE(est$inconclusive)) ", low confidence" else "",
                        if (!is.null(signal_all()$display)) ", using the logger temperature" else ""))
      }

      warn <- NULL
      if (!is.null(est) && !is.na(est$utc_offset) && !isTRUE(est$inconclusive) &&
          abs(est$utc_offset - current_offset()) >= 1) {
        warn <- div(
          style = "margin-top: 6px; padding: 8px 12px; background: #fcf8e3; border-radius: 4px; color: #8a6d3b;",
          icon("exclamation-triangle"),
          sprintf(" The data suggest %s but %s is in force. Check the plot: the daily peak should",
                  sapfluxr::format_utc_offset(est$utc_offset),
                  sapfluxr::format_utc_offset(current_offset())),
          " follow solar noon (dashed line) by an hour or two."
        )
      }

      tagList(tags$ul(style = "margin: 6px 0 0 0; padding-left: 18px;", lines, check), warn)
    })

    list(
      aligned = aligned,
      offset = current_offset,
      applied = reactive(!is.null(applied_offset())),
      estimate = estimate
    )
  })
}
