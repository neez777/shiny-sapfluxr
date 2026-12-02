# One import page for every data source: heat pulse data (raw traces or
# logger velocities), weather, dendrometer and soil moisture. Reading, column
# mapping, choosing a unit, clock drift and clock offset all go through
# sapfluxr readers and preparation steps, which record themselves so the
# exported script repeats them.

#' Settings for each kind of data source
#'
#' @param kind `"heat_pulse"`, `"weather"`, `"dendrometer"` or `"soil_moisture"`.
#' @return List of labels, the example file and the default clock.
#' @keywords internal
#' @noRd
import_kind <- function(kind) {
  switch(
    kind,
    heat_pulse = list(title = "Heat pulse data", example = "Sample_HeatPulse_Data.txt",
                      example_velocity = "Sample_SFM1_Summary.csv", reader = NULL),
    weather = list(title = "Weather", example = "Sample_Meteorological_Data.txt",
                   reader = "weather"),
    dendrometer = list(title = "Dendrometer", example = "Sample_Dendrometer_Data.csv",
                       reader = "series"),
    soil_moisture = list(title = "Soil moisture", example = "Sample_SoilMoisture_Data.csv",
                         reader = "series"),
    stop("Unknown data kind '", kind, "'.", call. = FALSE)
  )
}

#' Import presets for a reader, as select choices
#'
#' @param reader `"velocity"`, `"weather"` or `"series"`.
#' @return Named character vector.
#' @keywords internal
#' @noRd
preset_choices <- function(reader) {
  presets <- sapfluxr::list_presets("import")
  readers <- vapply(presets$file, function(f) {
    as.character(yaml::read_yaml(f)$reader %||% "")
  }, character(1))
  keep <- presets[readers == reader, , drop = FALSE]
  choices <- stats::setNames(keep$name, paste0(keep$name, ": ", substr(keep$description, 1, 60)))
  if (reader == "weather") choices else c("Detect automatically" = "auto", choices)
}

#' Columns a reader can map
#'
#' @param reader `"pulses"`, `"velocity"`, `"weather"` or `"series"`.
#' @return Character vector of target names.
#' @keywords internal
#' @noRd
mapping_targets <- function(reader) {
  preset <- switch(reader, pulses = NULL, velocity = "generic_velocity",
                   weather = "generic_weather", series = "generic_series")
  if (is.null(preset)) return(c("datetime", "pulse_id", "do", "di", "uo", "ui"))
  presets <- sapfluxr::list_presets("import")
  file <- presets$file[presets$name == preset]
  names(yaml::read_yaml(file)$columns)
}

#' Column names in the header of a delimited file
#'
#' Handles comma, semicolon and tab delimiters and Campbell TOA5 files (whose
#' names are on the second line).
#'
#' @param path File path.
#' @return Character vector (empty when the file can't be read).
#' @keywords internal
#' @noRd
file_header <- function(path) {
  lines <- tryCatch(readLines(path, n = 2, warn = FALSE), error = function(e) character())
  if (length(lines) == 0) return(character())
  line <- if (grepl("^\"?TOA5", lines[1]) && length(lines) > 1) lines[2] else lines[1]
  line <- sub("^\ufeff", "", line)
  delim <- if (grepl("\t", line)) "\t" else if (grepl(";", line) && !grepl(",", line)) ";" else ","
  trimws(gsub("\"", "", strsplit(line, delim, fixed = TRUE)[[1]]))
}

#' Import page UI
#'
#' @param id Module id.
#' @param kind Data kind, see `import_kind()`.
#' @return UI.
#' @keywords internal
#' @noRd
mod_import_ui <- function(id, kind) {
  ns <- shiny::NS(id)
  info <- import_kind(kind)
  is_hp <- kind == "heat_pulse"

  file_box <- shinydashboard::box(
    width = NULL, title = paste(info$title, "file"), status = "primary", solidHeader = TRUE,
    if (is_hp) {
      shiny::radioButtons(ns("data_type"), "The file holds",
                          c("Raw temperature traces" = "pulses",
                            "Velocities calculated by the logger" = "velocity"))
    },
    shiny::fileInput(ns("file"), NULL, placeholder = "No file selected"),
    shiny::conditionalPanel(
      condition = if (is_hp) "input.data_type == 'velocity'" else "true", ns = ns,
      shiny::selectInput(ns("preset"), "Format",
                         choices = if (is_hp) preset_choices("velocity") else preset_choices(info$reader))
    ),
    shiny::checkboxInput(ns("map_columns"), "Choose the columns myself", FALSE),
    shiny::conditionalPanel("input.map_columns", ns = ns, shiny::uiOutput(ns("mapping"))),
    shiny::textInput(ns("datetime_format"), "Date-time format (blank = detect, e.g. %d/%m/%Y %H:%M)"),
    if (is_hp) {
      shiny::conditionalPanel(
        "input.data_type == 'velocity'", ns = ns,
        shiny::selectInput(ns("ratio_type"), "Temperature ratios in the file are",
                           c("Default for the format" = "", "Linear (dTd/dTu)" = "linear",
                             "Logarithmic, ln(dTd/dTu)" = "log"))
      )
    },
    shiny::actionButton(ns("read"), "Read file", icon = shiny::icon("file-import"),
                        class = "btn-primary"),
    shiny::div(class = "demo-only", style = "margin-top: 10px;",
               shiny::actionButton(ns("load_example"), "Load the example data",
                                   icon = shiny::icon("flask"), class = "btn-info btn-sm"),
               if (is_hp) {
                 shiny::actionButton(ns("load_example_velocity"), "Load example logger velocities",
                                     icon = shiny::icon("flask"), class = "btn-info btn-sm")
               }),
    shiny::uiOutput(ns("unit_picker"))
  )

  clock_box <- shinydashboard::box(
    width = NULL, title = "Clock", status = "success", solidHeader = TRUE,
    help_text("Say what the logger clock reads. Data are moved onto the analysis time",
              "(local standard time at the site). The daily cycle should peak a little",
              "after solar noon (dashed line) for sap flow and air temperature."),
    shiny::uiOutput(ns("clock_gate")),
    shiny::radioButtons(ns("clock"), "The logger clock reads",
                        c("Local standard time" = "local", "UTC" = "utc", "Another offset" = "other"),
                        inline = TRUE),
    shiny::conditionalPanel(
      "input.clock == 'other'", ns = ns,
      shiny::sliderInput(ns("offset"), "Hours ahead of UTC", min = -12, max = 14,
                         value = 0, step = 0.25)
    ),
    shiny::actionButton(ns("estimate"), "Suggest from the data", icon = shiny::icon("magic"),
                        class = "btn-default btn-sm"),
    shiny::actionButton(ns("apply_clock"), "Apply", icon = shiny::icon("check"),
                        class = "btn-success btn-sm"),
    shiny::uiOutput(ns("clock_status")),
    shiny::plotOutput(ns("profile"), height = "280px")
  )

  drift_box <- if (is_hp) {
    shinydashboard::box(
      width = NULL, title = "Clock drift (optional)", status = "warning", solidHeader = TRUE,
      collapsible = TRUE, collapsed = TRUE,
      help_text("If the logger clock had drifted when you checked it, enter what it read",
                "and the true time then. Times are spread linearly over the record."),
      shiny::textInput(ns("drift_device"), "Logger clock read (YYYY-MM-DD HH:MM:SS)"),
      shiny::textInput(ns("drift_actual"), "True time then (YYYY-MM-DD HH:MM:SS)"),
      shiny::actionButton(ns("apply_drift"), "Correct drift", class = "btn-warning btn-sm"),
      shiny::actionButton(ns("clear_drift"), "Remove correction", class = "btn-default btn-sm")
    )
  }

  shiny::fluidRow(
    shiny::column(5, file_box, drift_box),
    shiny::column(7, clock_box,
                  shinydashboard::box(width = NULL, title = "Summary", status = "info",
                                      solidHeader = TRUE, shiny::verbatimTextOutput(ns("summary"))))
  )
}

#' Import page server
#'
#' @param id Module id.
#' @param kind Data kind, see `import_kind()`.
#' @param site Reactive: the site from `mod_site_server()`.
#' @param demo Reactive: demo mode on.
#' @return Reactive: `NULL` until data are read, else a list with `kind`
#'   (`"pulses"`, `"velocity"`, `"weather"` or `"series"`), `data` (the table
#'   after drift and clock corrections, with its recorded call) and
#'   `device_probe` (probe preset named by a logger velocity file, or `NULL`).
#' @keywords internal
#' @noRd
mod_import_server <- function(id, kind, site, demo = shiny::reactive(FALSE)) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    info <- import_kind(kind)

    raw <- shiny::reactiveVal(NULL)       # what the reader returned
    source_kind <- shiny::reactiveVal(NULL)
    unit <- shiny::reactiveVal(NULL)
    drift <- shiny::reactiveVal(NULL)
    applied_offset <- shiny::reactiveVal(NULL)
    suggestion <- shiny::reactiveVal(NULL)

    reader_kind <- shiny::reactive({
      if (kind == "heat_pulse") input$data_type %||% "pulses" else info$reader
    })

    # Column mapping -----------------------------------------------------------
    header <- shiny::reactive({
      shiny::req(input$file)
      file_header(input$file$datapath)
    })
    output$mapping <- shiny::renderUI({
      cols <- tryCatch(header(), error = function(e) character())
      if (length(cols) == 0) return(help_text("Choose a file to see its columns."))
      targets <- mapping_targets(reader_kind())
      shiny::tagList(
        help_text("Leave a column as (none) if the file doesn't have it."),
        lapply(targets, function(t) {
          shiny::selectInput(ns(paste0("map_", t)), t, choices = c("(none)" = "", cols))
        })
      )
    })
    col_map <- function() {
      if (!isTRUE(input$map_columns)) return(NULL)
      targets <- mapping_targets(reader_kind())
      values <- vapply(targets, function(t) input[[paste0("map_", t)]] %||% "", character(1))
      values <- values[nzchar(values)]
      if (length(values) == 0) NULL else values
    }

    # Reading ------------------------------------------------------------------
    read_source <- function(path, file_name, type) {
      fmt <- text_or_null(input$datetime_format)
      map <- col_map()
      preset <- input$preset %||% (if (type == "weather") "generic_weather" else "auto")
      call_reader <- switch(
        type,
        pulses = function() sapfluxr::read_heat_pulse(path, col_map = map, datetime_format = fmt),
        velocity = function() sapfluxr::read_velocity(path, preset = preset, col_map = map,
                                                      ratio_type = text_or_null(input$ratio_type),
                                                      datetime_format = fmt),
        weather = function() sapfluxr::read_weather(path, preset = preset, col_map = map,
                                                    datetime_format = fmt),
        series = function() sapfluxr::read_series(path, variable = kind, preset = preset,
                                                  col_map = map, datetime_format = fmt)
      )
      result <- shiny::withProgress(message = paste("Reading", info$title), value = 0.5,
                                    capture_conditions(call_reader))
      if (!report_conditions(result)) return(invisible(FALSE))
      raw(set_source_name(result$value, file_name))
      source_kind(type)
      unit(NULL)
      drift(NULL)
      applied_offset(NULL)
      suggestion(NULL)
      notify(paste(info$title, "read."), "message", duration = 4)
      invisible(TRUE)
    }

    shiny::observeEvent(input$read, {
      if (is.null(input$file)) {
        notify("Choose a file first.", "warning")
        return()
      }
      read_source(input$file$datapath, input$file$name, reader_kind())
    })
    shiny::observeEvent(input$load_example, {
      if (kind == "heat_pulse") shiny::updateRadioButtons(session, "data_type", selected = "pulses")
      type <- if (kind == "heat_pulse") "pulses" else info$reader
      read_source(example_file_path(info$example), example_file_call(info$example), type)
    })
    shiny::observeEvent(input$load_example_velocity, {
      shiny::updateRadioButtons(session, "data_type", selected = "velocity")
      read_source(example_file_path(info$example_velocity),
                  example_file_call(info$example_velocity), "velocity")
    })

    # Several units in one file: choose one ------------------------------------
    units <- shiny::reactive({
      r <- raw()
      if (is.null(r)) return(character())
      if (identical(source_kind(), "series")) return(sort(unique(r$series)))
      if (is.list(r) && !is.data.frame(r) && !inherits(r, "heat_pulse_data")) names(r) else character()
    })
    output$unit_picker <- shiny::renderUI({
      u <- units()
      if (length(u) < 2) return(NULL)
      label <- if (identical(source_kind(), "series")) "This file holds several series. Use" else
        "This file holds several loggers or probes. Use"
      shiny::div(style = "margin-top: 10px;",
                 shiny::selectInput(ns("unit"), label, choices = u, selected = unit() %||% u[1]))
    })
    shiny::observeEvent(input$unit, unit(input$unit))

    selected <- shiny::reactive({
      r <- raw()
      shiny::req(r)
      u <- units()
      if (length(u) < 2) {
        if (is.list(r) && !is.data.frame(r) && !inherits(r, "heat_pulse_data")) return(r[[1]])
        return(r)
      }
      choice <- unit() %||% u[1]
      if (identical(source_kind(), "series")) {
        keep <- r[r$series == choice, , drop = FALSE]
        call <- attr(r, "sapfluxr_call")
        if (is.call(call)) {
          call$series <- choice
          attr(keep, "sapfluxr_call") <- call
        }
        return(keep)
      }
      r[[choice]]
    })

    # Clock drift ----------------------------------------------------------------
    shiny::observeEvent(input$apply_drift, {
      device <- as.POSIXct(input$drift_device, tz = "UTC", optional = TRUE)
      actual <- as.POSIXct(input$drift_actual, tz = "UTC", optional = TRUE)
      if (is.na(device) || is.na(actual)) {
        notify("Enter both times as YYYY-MM-DD HH:MM:SS.", "warning")
        return()
      }
      drift(list(device = device, actual = actual))
    })
    shiny::observeEvent(input$clear_drift, drift(NULL))

    drifted <- shiny::reactive({
      d <- selected()
      dr <- drift()
      if (is.null(dr)) return(d)
      result <- capture_conditions(function() {
        sapfluxr::fix_clock_drift(d, observed_device_time = dr$device,
                                  observed_actual_time = dr$actual)
      })
      if (!report_conditions(result)) return(d)
      result$value
    })

    # Clock offset ---------------------------------------------------------------
    default_offset <- shiny::reactive({
      s <- site()
      if (is.null(s)) return(0)
      if (identical(input$preset, "tomst_dendro_long")) 0 else zone_offset_hours(s$tz)
    })
    chosen_offset <- function() {
      switch(input$clock %||% "local",
             local = default_offset(), utc = 0, other = input$offset)
    }
    # New data or a new site: apply the default offset.
    shiny::observeEvent(list(raw(), site()), {
      if (is.null(raw()) || is.null(site())) return()
      if (identical(input$preset, "tomst_dendro_long")) {
        shiny::updateRadioButtons(session, "clock", selected = "utc")
      }
      applied_offset(default_offset())
    })
    shiny::observeEvent(input$apply_clock, {
      if (is.null(site())) {
        notify("Set the site location first.", "warning")
        return()
      }
      applied_offset(chosen_offset())
    })

    prepared <- shiny::reactive({
      d <- drifted()
      s <- site()
      off <- applied_offset()
      if (is.null(s) || is.null(off)) return(d)
      result <- capture_conditions(function() sapfluxr::apply_clock_offset(d, utc_offset = off, tz = s$tz))
      if (!report_conditions(result)) return(d)
      result$value
    })

    output$clock_gate <- shiny::renderUI({
      if (is.null(raw())) return(help_text("Read a file to check its clock."))
      if (is.null(site())) {
        return(shiny::div(class = "warning-message",
                          "Set the site location to align this clock. Until then the data keep the times they were read with."))
      }
      NULL
    })
    output$clock_status <- shiny::renderUI({
      off <- applied_offset()
      s <- site()
      sug <- suggestion()
      shiny::tagList(
        if (!is.null(off) && !is.null(s)) {
          shiny::p(style = "margin-top: 8px;", shiny::icon("clock"),
                   sprintf(" Clock read as %s, shown in %s.", utc_offset_label(off), s$tz))
        },
        if (!is.null(sug)) {
          shiny::p(class = if (isTRUE(sug$inconclusive)) "warning-message" else "success-message",
                   sprintf("Suggested from the data: %s (score %.2f%s).",
                           utc_offset_label(sug$utc_offset), sug$score,
                           if (isTRUE(sug$inconclusive)) ", inconclusive" else ""))
        }
      )
    })

    # A signal with a daily cycle for the clock check.
    clock_signal <- function(data, type) {
      if (type == "pulses") {
        times <- data$measurements$datetime
        days <- unique(as.Date(times, tz = attr(times, "tzone") %||% "UTC"))
        sub <- sapfluxr::trim_to_days(data, dates = utils::head(sort(days), 7))
        # Only the timing of the daily cycle matters here, so a nominal
        # thermal diffusivity is enough.
        x <- suppressWarnings(suppressMessages(sapfluxr::calc_velocity(
          sapfluxr::sapflow(pulses = sub, probe = "symmetrical"), methods = "HRM", k = 0.0025)))
        v <- sapfluxr::velocity(x)
        v <- v[v$sensor_position == "outer", , drop = FALSE]
        return(list(datetime = v$datetime, value = v$vh_cm_hr, signal = "sap_flow"))
      }
      if (type == "velocity") {
        v <- data[data$sensor_position == "outer" & data$method == data$method[1], , drop = FALSE]
        return(list(datetime = v$datetime, value = v$vh_raw_cm_hr, signal = "sap_flow"))
      }
      if (type == "weather") {
        if ("air_temp_c" %in% names(data)) {
          return(list(datetime = data$datetime, value = data$air_temp_c, signal = "air_temperature"))
        }
        if ("vpd_kpa" %in% names(data)) {
          return(list(datetime = data$datetime, value = data$vpd_kpa, signal = "vpd"))
        }
        return(NULL)
      }
      if (kind == "dendrometer") {
        return(list(datetime = data$datetime, value = data$value, signal = "dendrometer"))
      }
      NULL
    }

    shiny::observeEvent(input$estimate, {
      s <- site()
      if (is.null(s)) {
        notify("Set the site location first.", "warning")
        return()
      }
      sig <- tryCatch(clock_signal(drifted(), source_kind()), error = function(e) NULL)
      if (is.null(sig)) {
        notify("This kind of data has no daily cycle to check the clock against.", "warning")
        return()
      }
      result <- shiny::withProgress(message = "Checking the clock", value = 0.5, capture_conditions(function() {
        sapfluxr::estimate_clock_offset(sig$datetime, sig$value, s$latitude, s$longitude,
                                        signal = sig$signal)
      }))
      if (!report_conditions(result)) return()
      suggestion(result$value)
      if (!isTRUE(result$value$inconclusive)) {
        shiny::updateRadioButtons(session, "clock", selected = "other")
        shiny::updateSliderInput(session, "offset", value = result$value$utc_offset)
      }
    })

    output$profile <- shiny::renderPlot({
      s <- site()
      shiny::req(!is.null(raw()), !is.null(s), !is.null(applied_offset()))
      sig <- tryCatch(clock_signal(prepared(), source_kind()), error = function(e) NULL)
      shiny::validate(shiny::need(!is.null(sig), "No daily cycle to show for these data."))
      daily_profile_plot(sig$datetime, sig$value, s$tz, s$longitude)
    })

    output$summary <- shiny::renderText({
      shiny::req(raw())
      d <- prepared()
      paste(source_summary(d, source_kind()), collapse = "\n")
    })

    shiny::reactive({
      if (is.null(raw())) return(NULL)
      d <- prepared()
      list(kind = source_kind(), data = d,
           device_probe = if (identical(source_kind(), "velocity")) {
             attr(selected(), "sapfluxr_device")$probe
           })
    })
  })
}

#' Mean daily cycle with solar noon marked
#'
#' @param datetime POSIXct times (analysis time zone).
#' @param value Signal values.
#' @param tz Analysis time zone.
#' @param longitude Site longitude.
#' @return A ggplot.
#' @keywords internal
#' @noRd
daily_profile_plot <- function(datetime, value, tz, longitude) {
  ok <- !is.na(datetime) & !is.na(value)
  hour <- as.numeric(format(datetime[ok], "%H", tz = tz)) +
    as.numeric(format(datetime[ok], "%M", tz = tz)) / 60
  bin <- floor(hour * 2) / 2
  profile <- stats::aggregate(list(value = value[ok]), list(hour = bin), mean)
  noon <- (12 + zone_offset_hours(tz) - longitude / 15) %% 24
  ggplot2::ggplot(profile, ggplot2::aes(x = hour, y = value)) +
    ggplot2::geom_line(colour = "#1B9E77", linewidth = 0.8) +
    ggplot2::geom_vline(xintercept = noon, linetype = "dashed", colour = "grey40") +
    ggplot2::scale_x_continuous(breaks = seq(0, 24, 3), limits = c(0, 24)) +
    ggplot2::labs(x = "Hour of day (analysis time)", y = "Mean value",
                  title = "Mean daily cycle",
                  subtitle = "Dashed line: approximate solar noon at the site") +
    ggplot2::theme_classic()
}

#' Text summary of an imported source
#'
#' @param d The prepared data.
#' @param type Source kind.
#' @return Character vector of lines.
#' @keywords internal
#' @noRd
source_summary <- function(d, type) {
  times <- if (inherits(d, "heat_pulse_data")) d$measurements$datetime else d$datetime
  tz <- attr(times, "tzone") %||% ""
  range_text <- if (length(times) > 0) {
    r <- range(times, na.rm = TRUE)
    sprintf("%s to %s %s (%.1f days)", format(r[1], "%Y-%m-%d %H:%M"),
            format(r[2], "%Y-%m-%d %H:%M"), tz,
            as.numeric(difftime(r[2], r[1], units = "days")))
  } else "no rows"
  lines <- c(paste("Period:", range_text))
  if (type == "pulses") {
    lines <- c(lines,
               paste("Pulses:", length(unique(d$measurements$pulse_id))),
               paste("Readings:", nrow(d$measurements)))
  } else if (type == "velocity") {
    lines <- c(lines, paste("Rows:", nrow(d)),
               paste("Methods:", paste(sort(unique(d$method)), collapse = ", ")),
               paste("Sensors:", paste(unique(d$sensor_position), collapse = ", ")))
  } else if (type == "weather") {
    lines <- c(lines, paste("Rows:", nrow(d)),
               paste("Columns:", paste(setdiff(names(d), "datetime"), collapse = ", ")))
  } else {
    lines <- c(lines, paste("Rows:", nrow(d)),
               paste("Series:", paste(unique(d$series), collapse = ", ")),
               paste("Unit:", paste(unique(d$unit), collapse = ", ")))
  }
  call <- attr(d, "sapfluxr_call")
  if (is.call(call)) {
    lines <- c(lines, "", "Recorded as:", paste(deparse(call, width.cutoff = 70), collapse = "\n"))
  }
  lines
}
