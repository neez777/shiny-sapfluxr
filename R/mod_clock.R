# Clock alignment module shared by the import pages.
#
# Shows 48 hours of a data source on the analysis time axis with night shaded
# and solar noon marked. Moving the slider shifts the plotted data live;
# pressing Apply stores the chosen offset and updates the aligned output via
# sapfluxr::apply_clock_offset().

#' Clock alignment UI
#'
#' @param id Module ID.
#' @return A `shiny.tag.list`.
#' @keywords internal
#' @noRd
mod_clock_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::uiOutput(ns("gate")),
    shiny::conditionalPanel(
      condition = "output.ready",
      ns = ns,
      shiny::fluidRow(
        shiny::column(
          width = 4,
          shiny::sliderInput(
            ns("offset"),
            "Logger clock reads (hours from UTC)",
            min = -12,
            max = 14,
            value = 0,
            step = 0.25,
            post = " h"
          ),
          shiny::dateInput(ns("start_date"), "Show two days from"),
          shiny::div(
            style = "display: flex; flex-wrap: wrap; gap: 6px; margin-bottom: 10px;",
            shiny::actionButton(
              ns("use_suggestion"),
              "Use data suggestion",
              icon = shiny::icon("magic"),
              class = "btn-default btn-sm"
            ),
            shiny::actionButton(
              ns("reset_default"),
              "Usual for this format",
              icon = shiny::icon("undo"),
              class = "btn-default btn-sm"
            )
          ),
          shiny::actionButton(
            ns("apply"),
            "Apply this offset",
            icon = shiny::icon("check"),
            class = "btn-success",
            style = "width: 100%;"
          )
        ),
        shiny::column(width = 8, shiny::plotOutput(ns("plot"), height = "400px"))
      ),
      shiny::uiOutput(ns("status"))
    )
  )
}

#' Clock alignment server
#'
#' @param id Module ID.
#' @param source Reactive returning the data before any clock offset, or `NULL`.
#'   One of a `heat_pulse_data` object, a velocity table, a weather tibble, or a
#'   single-series tibble.
#' @param kind Reactive returning one of `"pulses"`, `"velocity"`, `"weather"`,
#'   or `"series"`.
#' @param site Reactive returning `NULL` or
#'   `list(latitude, longitude, timezone, tz)`, where `tz` is the analysis time
#'   zone (local standard time).
#' @param variable Optional fixed string: `NULL`, `"dendrometer"`, or
#'   `"soil_moisture"`.
#' @param default_utc Reactive logical: `TRUE` when the logger format records in
#'   UTC (for example TOMST loggers), else local standard time.
#' @return A list of reactives: `aligned`, `offset`, and `applied`.
#' @keywords internal
#' @noRd
mod_clock_server <- function(id, source, kind, site, variable = NULL,
                             default_utc = shiny::reactive(FALSE)) {
  shiny::moduleServer(id, function(input, output, session) {
    applied_offset <- shiny::reactiveVal(NULL)

    ready <- shiny::reactive(!is.null(source()) && !is.null(site()))
    output$ready <- shiny::reactive(ready())
    shiny::outputOptions(output, "ready", suspendWhenHidden = FALSE)

    is_default_utc <- function() {
      if (is.function(default_utc)) isTRUE(default_utc()) else isTRUE(default_utc)
    }

    output$gate <- shiny::renderUI({
      if (is.null(source())) {
        return(help_text(shiny::icon("info-circle"), " Load data to check its clock."))
      }
      if (is.null(site())) {
        return(shiny::div(
          style = "padding: 8px 12px; background: #fcf8e3; border-radius: 4px; color: #8a6d3b;",
          shiny::icon("exclamation-triangle"),
          " Set the site location on the Site page to check and align this clock.",
          " Until then the data keep the time labels they were read with."
        ))
      }
      NULL
    })

    default_offset <- shiny::reactive({
      shiny::req(site())
      if (is_default_utc()) 0 else zone_offset_hours(site()$tz)
    })

    current_offset <- shiny::reactive({
      shiny::req(ready())
      applied_offset() %||% default_offset()
    })

    # New source or site: clear the applied offset and reset the slider and date.
    shiny::observeEvent(list(source(), site()), {
      applied_offset(NULL)
      if (!ready()) return()
      shiny::updateSliderInput(session, "offset", value = default_offset())
      info <- clock_default_start_date(source(), kind())
      if (!is.null(info)) {
        shiny::updateDateInput(
          session, "start_date",
          value = info$day, min = info$min, max = info$max
        )
      }
    }, ignoreNULL = FALSE)

    aligned <- shiny::reactive({
      src <- source()
      if (is.null(src)) return(NULL)
      loc <- site()
      if (is.null(loc)) return(src)
      res <- capture_conditions(function() {
        sapfluxr::apply_clock_offset(src, utc_offset = current_offset(), tz = loc$tz)
      })
      if (!is.null(res$error)) {
        notify(paste("Clock alignment failed:", res$error), "error")
        return(src)
      }
      res$value
    })

    signal_all <- shiny::reactive({
      src <- source()
      k <- kind()
      shiny::req(src, k, input$start_date)
      clock_extract_signal(src, k, as.Date(input$start_date), variable = variable)
    })

    estimate <- shiny::reactive({
      sig <- signal_all()
      loc <- site()
      if (is.null(sig) || !isTRUE(sig$estimate) || is.null(loc)) return(NULL)
      if (length(sig$datetime) == 0L) return(NULL)
      tryCatch(
        sapfluxr::estimate_clock_offset(
          sig$datetime, sig$value,
          loc$latitude, loc$longitude,
          signal = sig$signal
        ),
        error = function(e) NULL
      )
    })

    shiny::observeEvent(input$use_suggestion, {
      est <- estimate()
      if (is.null(est) || is.na(est$utc_offset)) {
        notify("The data check could not suggest an offset for this window.", "warning")
        return()
      }
      shiny::updateSliderInput(session, "offset", value = est$utc_offset)
    })

    shiny::observeEvent(input$reset_default, {
      shiny::updateSliderInput(session, "offset", value = default_offset())
    })

    shiny::observeEvent(input$apply, {
      applied_offset(input$offset)
      notify(
        sprintf("Clock set to %s.", utc_offset_label(input$offset)),
        "message",
        duration = 4
      )
    })

    output$plot <- shiny::renderPlot({
      loc <- site()
      shiny::req(ready(), loc, input$start_date)
      clock_alignment_plot(
        sig = signal_all(),
        loc = loc,
        off = input$offset %||% default_offset(),
        day = as.Date(input$start_date)
      )
    })

    output$status <- shiny::renderUI({
      shiny::req(ready())
      off <- input$offset %||% default_offset()
      est <- estimate()
      cur <- current_offset()
      default_txt <- if (is_default_utc()) {
        "UTC (this logger type records UTC)"
      } else {
        sprintf("local standard time, %s", utc_offset_label(default_offset()))
      }

      lines <- list(
        shiny::tags$li(
          shiny::strong("In force: "),
          utc_offset_label(cur),
          if (is.null(applied_offset())) " (usual for this format, not yet confirmed)" else " (applied)"
        ),
        shiny::tags$li(shiny::strong("Usual for this format: "), default_txt),
        shiny::tags$li(shiny::strong("Slider: "), utc_offset_label(off))
      )

      check <- if (is.null(est)) {
        shiny::tags$li(shiny::strong("Data check: "), "not available for this source.")
      } else if (is.na(est$utc_offset)) {
        shiny::tags$li(
          shiny::strong("Data check: "),
          "not enough clean daily cycles to suggest an offset."
        )
      } else {
        shiny::tags$li(
          shiny::strong("Data check: "),
          sprintf(
            "suggests %s (correlation %.2f%s).",
            utc_offset_label(est$utc_offset),
            as.numeric(est$score %||% NA_real_),
            if (isTRUE(est$inconclusive)) ", low confidence" else ""
          )
        )
      }

      warn <- NULL
      if (!is.null(est) && !is.na(est$utc_offset) && !isTRUE(est$inconclusive) &&
          abs(est$utc_offset - cur) >= 1) {
        warn <- shiny::div(
          style = "margin-top: 6px; padding: 8px 12px; background: #fcf8e3; border-radius: 4px; color: #8a6d3b;",
          shiny::icon("exclamation-triangle"),
          sprintf(
            " The data suggest %s but %s is in force. Check the plot: the daily peak should",
            utc_offset_label(est$utc_offset),
            utc_offset_label(cur)
          ),
          " follow solar noon (dashed line) by an hour or two."
        )
      }

      shiny::tagList(
        shiny::tags$ul(style = "margin: 6px 0 0 0; padding-left: 18px;", lines, check),
        warn
      )
    })

    list(
      aligned = aligned,
      offset = current_offset,
      applied = shiny::reactive(!is.null(applied_offset()))
    )
  })
}

#' Time zone label of a POSIXct vector, defaulting to UTC
#'
#' @param x A `POSIXct` vector.
#' @return Character scalar time zone name.
#' @keywords internal
#' @noRd
clock_datetime_tz <- function(x) {
  tz <- attr(x, "tzone")
  if (is.null(tz) || length(tz) == 0L || is.na(tz[1]) || !nzchar(tz[1])) {
    "UTC"
  } else {
    tz[1]
  }
}

#' Interpret POSIXct timestamps by their face value in UTC
#'
#' @param dt A `POSIXct` vector.
#' @return A `POSIXct` vector in `"UTC"` with the same wall-clock readings.
#' @keywords internal
#' @noRd
clock_face_utc <- function(dt) {
  if (length(dt) == 0L) {
    return(as.POSIXct(numeric(0), origin = "1970-01-01", tz = "UTC"))
  }
  as.POSIXct(format(dt, "%Y-%m-%d %H:%M:%OS"), tz = "UTC")
}

#' Subset a data frame to the 8-day clock-check window
#'
#' @param df Data frame with a `datetime` column.
#' @param start Start `Date` of the two-day display window.
#' @return Filtered data frame covering `start - 1` through `start + 6` days.
#' @keywords internal
#' @noRd
clock_subset_window <- function(df, start) {
  if (is.null(df) || nrow(df) == 0L || !"datetime" %in% names(df)) return(df)
  dates <- as.Date(df$datetime, tz = clock_datetime_tz(df$datetime))
  keep <- !is.na(dates) & dates >= (start - 1L) & dates <= (start + 6L)
  df[keep, , drop = FALSE]
}

#' Choose the default start date for the two-day clock check
#'
#' @param src Raw source object before clock alignment.
#' @param kind Source kind (`"pulses"`, `"velocity"`, `"weather"`, or `"series"`).
#' @return `NULL`, or `list(day, min, max)` of `Date` values.
#' @keywords internal
#' @noRd
clock_default_start_date <- function(src, kind) {
  av <- tryCatch(
    sapfluxr::summarise_data_availability(list(x = src)),
    error = function(e) NULL
  )
  if (is.null(av) || nrow(av) == 0L) return(NULL)

  good <- sort(unique(av$date[!is.na(av$completeness) & av$completeness >= 90]))

  # For dendrometer and soil moisture series, prefer days with a typical daily
  # change so flat periods or settling steps are skipped.
  if (identical(kind, "series") && "value" %in% names(src) && any(!is.na(src$value))) {
    day_of <- as.Date(src$datetime, tz = clock_datetime_tz(src$datetime))
    rng <- tapply(src$value, day_of, function(v) {
      v <- v[!is.na(v)]
      if (length(v) > 0L) diff(range(v)) else NA_real_
    })
    pos <- rng[!is.na(rng) & rng > 0]
    typical <- if (length(pos) > 0L) stats::median(pos) else NA_real_
    if (is.finite(typical)) {
      moving <- as.Date(names(rng)[!is.na(rng) & rng >= 0.3 * typical & rng <= 3 * typical])
      keep <- good[good %in% moving]
      if (length(keep) > 0L) good <- keep
    }
  }

  pair <- good[(good + 1L) %in% good]
  day <- if (length(pair) > 0L) {
    pair[1]
  } else if (length(good) > 0L) {
    good[1]
  } else {
    min(av$date)
  }

  list(day = day, min = min(av$date), max = max(av$date))
}

#' Extract the diurnal signal used for clock plotting and offset estimation
#'
#' @param src Raw source object before clock alignment.
#' @param kind Source kind (`"pulses"`, `"velocity"`, `"weather"`, or `"series"`).
#' @param start Start `Date` of the display window.
#' @param variable Optional series variable (`"dendrometer"` or `"soil_moisture"`).
#' @return A list with `datetime`, `value`, `signal`, `label`, and `estimate`,
#'   or `NULL`.
#' @keywords internal
#' @noRd
clock_extract_signal <- function(src, kind, start, variable = NULL) {
  if (identical(kind, "pulses")) {
    return(tryCatch({
      label_tz <- clock_datetime_tz(src$measurements$datetime)
      dates <- seq(start - 1L, start + 6L, by = "day")
      sub <- sapfluxr::trim_to_days(src, dates = dates, tz = label_tz)
      if (length(unique(sub$measurements$pulse_id)) < 10L) return(NULL)
      # A nominal k is enough here because only the timing of the daily cycle matters.
      x <- shiny::withProgress(
        message = "Calculating HRM for the clock check",
        value = 0.5,
        suppressWarnings(suppressMessages(
          sapfluxr::calc_velocity(
            sapfluxr::sapflow(pulses = sub, probe = "symmetrical"),
            methods = "HRM",
            k = 0.0025
          )
        ))
      )
      v <- sapfluxr::velocity(x)
      keep <- !is.na(v$sensor_position) & v$sensor_position == "outer" &
        is.finite(v$vh_cm_hr)
      o <- v[keep, , drop = FALSE]
      list(
        datetime = o$datetime,
        value = o$vh_cm_hr,
        signal = "sap_flow",
        label = "HRM velocity, outer (cm/hr)",
        estimate = TRUE
      )
    }, error = function(e) NULL))
  }

  if (identical(kind, "velocity")) {
    methods <- unique(src$method[!is.na(src$method)])
    if (length(methods) == 0L) return(NULL)
    sub <- clock_subset_window(src, start)
    keep <- !is.na(sub$sensor_position) & sub$sensor_position == "outer" &
      !is.na(sub$method) & sub$method == methods[1] &
      is.finite(sub$vh_raw_cm_hr)
    o <- sub[keep, , drop = FALSE]
    return(list(
      datetime = o$datetime,
      value = o$vh_raw_cm_hr,
      signal = "sap_flow",
      label = "Logger velocity, outer (cm/hr)",
      estimate = TRUE
    ))
  }

  if (identical(kind, "weather")) {
    sub <- clock_subset_window(src, start)
    if ("vpd_kpa" %in% names(sub) && any(is.finite(src$vpd_kpa))) {
      return(list(
        datetime = sub$datetime,
        value = sub$vpd_kpa,
        signal = "vpd",
        label = "VPD (kPa)",
        estimate = TRUE
      ))
    }
    if ("air_temp_c" %in% names(sub) && any(is.finite(src$air_temp_c))) {
      return(list(
        datetime = sub$datetime,
        value = sub$air_temp_c,
        signal = "air_temperature",
        label = "Air temperature (\u00b0C)",
        estimate = TRUE
      ))
    }
    return(NULL)
  }

  if (identical(kind, "series")) {
    sub <- clock_subset_window(src, start)
    label <- if (identical(variable, "soil_moisture")) {
      "Soil moisture reading"
    } else {
      "Dendrometer reading"
    }
    return(list(
      datetime = sub$datetime,
      value = sub$value,
      signal = "dendrometer",
      label = label,
      estimate = identical(variable, "dendrometer")
    ))
  }

  NULL
}

#' Build the two-day clock alignment plot
#'
#' @param sig Output of `clock_extract_signal()`, or `NULL`.
#' @param loc Site list with `latitude`, `longitude`, and `tz`.
#' @param off Numeric slider UTC offset in hours.
#' @param day Start `Date` of the 48-hour window.
#' @return A `ggplot2` object.
#' @keywords internal
#' @noRd
clock_alignment_plot <- function(sig, loc, off, day) {
  xmin <- xmax <- y <- NULL
  tz <- loc$tz
  w0 <- as.POSIXct(format(day, "%Y-%m-%d"), tz = tz)
  w1 <- w0 + 48 * 3600

  sun <- suncalc::getSunlightTimes(
    date = seq(day - 1L, day + 2L, by = "day"),
    lat = loc$latitude,
    lon = loc$longitude,
    keep = c("sunrise", "sunset", "solarNoon"),
    tz = tz
  )
  n <- nrow(sun)
  night <- data.frame(xmin = sun$sunset[-n], xmax = sun$sunrise[-1])
  night <- night[!is.na(night$xmin) & !is.na(night$xmax), , drop = FALSE]
  noon <- sun$solarNoon[!is.na(sun$solarNoon)]

  p <- ggplot2::ggplot() +
    ggplot2::geom_rect(
      data = night,
      ggplot2::aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
      fill = "grey60",
      alpha = 0.25
    ) +
    ggplot2::geom_vline(
      xintercept = noon,
      linetype = "dashed",
      colour = "#ff7f0e",
      linewidth = 0.6
    ) +
    ggplot2::scale_x_datetime(
      date_breaks = "6 hours",
      date_labels = "%H:%M\n%d %b",
      timezone = tz
    ) +
    ggplot2::coord_cartesian(xlim = c(w0, w1), expand = FALSE) +
    ggplot2::labs(
      title = "Clock alignment",
      subtitle = sprintf(
        "Logger clock read as %s. Shading is night; dashed lines mark solar noon.",
        utc_offset_label(off)
      ),
      x = sprintf("Time in %s (%s)", tz, utc_offset_label(zone_offset_hours(tz))),
      y = if (is.null(sig)) NULL else sig$label
    ) +
    ggplot2::theme_classic()

  d <- NULL
  if (!is.null(sig) && length(sig$datetime) > 0L) {
    x <- clock_face_utc(sig$datetime) - off * 3600
    attr(x, "tzone") <- tz
    d <- data.frame(x = x, y = sig$value)
    d <- d[is.finite(d$y) & !is.na(d$x) & d$x >= w0 & d$x <= w1, , drop = FALSE]
  }

  if (!is.null(d) && nrow(d) > 0L) {
    colour <- if (identical(sig$signal, "sap_flow")) "#d62728" else "#1f77b4"
    p <- p + ggplot2::geom_line(
      data = d,
      ggplot2::aes(x = x, y = y),
      colour = colour,
      linewidth = 0.7
    )
    if (diff(range(d$y)) == 0) {
      p <- p + ggplot2::labs(
        caption = "The reading does not change in this window (flat line). Try another start date."
      )
    }
  } else {
    p <- p + ggplot2::annotate(
      "text",
      x = w0 + 24 * 3600,
      y = 0.5,
      label = "No data in this window",
      colour = "grey40"
    )
  }

  p
}
