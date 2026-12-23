# One import page for every data source: heat pulse data (raw traces or
# logger velocities), weather, dendrometer and soil moisture. Reading, column
# mapping, choosing a unit or series, clock drift and clock alignment all go
# through sapfluxr readers and preparation steps, which record themselves so
# the exported script repeats them.

#' Settings for each kind of data source
#'
#' @param kind `"heat_pulse"`, `"weather"`, `"dendrometer"` or `"soil_moisture"`.
#' @return List of labels, the example file and the reader kind.
#' @keywords internal
#' @noRd
import_kind <- function(kind) {
  switch(
    kind,
    heat_pulse = list(title = "Heat pulse data", example = "Sample_HeatPulse_Data.txt.gz",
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
  if (is.null(reader) || length(reader) != 1L || is.na(reader) || !nzchar(reader)) {
    return(character())
  }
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
  # JSON logger files (ICT raw traces) have no column header.
  if (grepl("^\\s*[[{]", line)) return(character())
  delim <- if (grepl("\t", line)) "\t" else if (grepl(";", line) && !grepl(",", line)) ";" else ","
  trimws(gsub("\"", "", strsplit(line, delim, fixed = TRUE)[[1]]))
}

#' Short coloured status note
#'
#' @param tone `"success"`, `"info"` or `"warning"`.
#' @param icon_name Font Awesome icon name.
#' @param ... Content inside the note.
#' @return A `div` tag.
#' @keywords internal
#' @noRd
status_note <- function(tone, icon_name, ...) {
  palette <- switch(
    tone,
    success = c(bg = "#dff0d8", fg = "#3c763d"),
    info = c(bg = "#d9edf7", fg = "#31708f"),
    warning = c(bg = "#fcf8e3", fg = "#8a6d3b"),
    c(bg = "#f5f5f5", fg = "#333333")
  )
  style <- sprintf(
    "padding: 8px 12px; border-radius: 4px; margin-top: 8px; margin-bottom: 8px; background: %s; color: %s;",
    palette[["bg"]], palette[["fg"]]
  )
  shiny::div(style = style, shiny::icon(icon_name), ...)
}

#' Readable label for a mapped column name
#'
#' @param var Character vector of target column names.
#' @return Character vector of readable labels.
#' @keywords internal
#' @noRd
mapping_label <- function(var) {
  labels <- c(
    datetime = "Date and time",
    air_temp_c = "Air temperature (\u00b0C)",
    relative_humidity = "Relative humidity (%)",
    pressure_kpa = "Air pressure (kPa)",
    vpd_kpa = "VPD (kPa)",
    wind_speed_m_s = "Wind speed (m/s)",
    solar_w_m2 = "Solar radiation (W/m\u00b2)",
    rain_mm = "Rain (mm)",
    value = "Reading",
    series = "Series (tree)",
    temperature = "Logger temperature"
  )
  out <- unname(labels[var])
  ifelse(is.na(out), var, out)
}

#' Extract a clean named character vector of column mappings
#'
#' @param data Selected table or heat pulse data object.
#' @param fallback Optional outer object (for multi-unit velocity lists).
#' @return Named character vector `target = file_column` (possibly empty).
#' @keywords internal
#' @noRd
extract_column_mapping <- function(data, fallback = NULL) {
  mapping <- attr(data, "column_mapping") %||% attr(fallback, "column_mapping")
  if (is.null(mapping) || length(mapping) == 0) return(character())
  if (is.list(mapping)) mapping <- unlist(mapping, use.names = TRUE)
  mapping <- as.character(mapping)
  nms <- names(attr(data, "column_mapping") %||% attr(fallback, "column_mapping"))
  if (!is.null(nms) && length(nms) == length(mapping)) names(mapping) <- nms
  keep <- !is.na(mapping) & nzchar(mapping)
  mapping[keep]
}

#' Format the range of a numeric column
#'
#' @param x Numeric vector.
#' @return Character scalar.
#' @keywords internal
#' @noRd
format_num_range <- function(x) {
  ok <- !is.na(x)
  if (!any(ok)) return("all missing")
  r <- range(x[ok])
  sprintf("%g to %g", signif(r[1], 4), signif(r[2], 4))
}

#' Weather VPD availability note
#'
#' @param data Weather data frame.
#' @param mapping Named character vector from `extract_column_mapping()`.
#' @return A `div` tag.
#' @keywords internal
#' @noRd
weather_vpd_note <- function(data, mapping) {
  cols <- names(data)
  if ("vpd_kpa" %in% cols) {
    vpd_col <- if ("vpd_kpa" %in% names(mapping)) unname(mapping[["vpd_kpa"]]) else "vpd_kpa"
    return(status_note("success", "check-circle",
                       sprintf(" VPD read from column %s.", vpd_col)))
  }
  if (all(c("air_temp_c", "relative_humidity") %in% cols)) {
    return(status_note(
      "info", "info-circle",
      " The file has no VPD column. VPD will be calculated from air temperature and relative humidity when the analysis is set up."
    ))
  }
  status_note(
    "warning", "exclamation-triangle",
    " The file has no VPD, and no air temperature and relative humidity to calculate it from. Zero-flow detection that uses VPD will not be available."
  )
}

#' Build the column mapping report UI
#'
#' @param data Imported data (selected unit for velocity files).
#' @param type Source kind (`"pulses"`, `"velocity"`, `"weather"`, `"series"`).
#' @param fallback Optional outer object for attribute lookup.
#' @return UI tag or `NULL`.
#' @keywords internal
#' @noRd
mapping_report_ui <- function(data, type, fallback = NULL) {
  mapping <- extract_column_mapping(data, fallback)
  is_weather <- identical(type, "weather")
  if (length(mapping) == 0 && !is_weather) return(NULL)

  if (is_weather) {
    num_cols <- names(data)[vapply(data, is.numeric, logical(1))]
    all_cols <- union(names(mapping), num_cols)
    rows <- lapply(all_cols, function(col) {
      file_col <- if (col %in% names(mapping)) unname(mapping[[col]]) else ""
      is_num <- col %in% names(data) && is.numeric(data[[col]])
      rng <- if (is_num) format_num_range(data[[col]]) else ""
      n_miss <- if (is_num) format(sum(is.na(data[[col]])), big.mark = ",") else ""
      shiny::tags$tr(
        shiny::tags$td(mapping_label(col)),
        shiny::tags$td(file_col),
        shiny::tags$td(rng),
        shiny::tags$td(n_miss)
      )
    })
    tbl <- if (length(rows) > 0) {
      shiny::tags$table(
        class = "table table-condensed",
        style = "margin-bottom: 0; font-size: 0.9em;",
        shiny::tags$thead(
          shiny::tags$tr(
            shiny::tags$th("Variable"),
            shiny::tags$th("Column"),
            shiny::tags$th("Range"),
            shiny::tags$th("Missing")
          )
        ),
        shiny::tags$tbody(rows)
      )
    }
    return(shiny::div(
      style = "margin-top: 10px;",
      if (!is.null(tbl)) shiny::div(class = "well well-sm", shiny::h5("Column mapping"), tbl),
      weather_vpd_note(data, mapping)
    ))
  }

  rows <- lapply(names(mapping), function(col) {
    shiny::tags$tr(
      shiny::tags$td(mapping_label(col)),
      shiny::tags$td(unname(mapping[[col]]))
    )
  })
  shiny::div(
    class = "well well-sm",
    style = "margin-top: 10px;",
    shiny::h5("Column mapping"),
    shiny::tags$table(
      class = "table table-condensed",
      style = "margin-bottom: 0; font-size: 0.9em;",
      shiny::tags$thead(
        shiny::tags$tr(
          shiny::tags$th("Variable"),
          shiny::tags$th("Column")
        )
      ),
      shiny::tags$tbody(rows)
    )
  )
}

#' Summarise the series present in a dendrometer or soil moisture table
#'
#' @param data Table returned by `sapfluxr::read_series()`.
#' @return Data frame with columns `Series`, `Start`, `End`, `Readings` and
#'   `Interval (min)`.
#' @keywords internal
#' @noRd
summarise_series_table <- function(data) {
  series_ids <- sort(unique(as.character(data$series)))
  if (length(series_ids) == 0) {
    return(data.frame(
      Series = character(),
      Start = character(),
      End = character(),
      Readings = integer(),
      `Interval (min)` = numeric(),
      check.names = FALSE,
      stringsAsFactors = FALSE
    ))
  }
  rows <- lapply(series_ids, function(s) {
    sub <- data[!is.na(data$series) & as.character(data$series) == s, , drop = FALSE]
    times <- sub$datetime
    ok_t <- !is.na(times)
    start_str <- if (any(ok_t)) format(min(times[ok_t]), "%Y-%m-%d %H:%M") else ""
    end_str <- if (any(ok_t)) format(max(times[ok_t]), "%Y-%m-%d %H:%M") else ""
    n_read <- sum(!is.na(sub$value))
    interval_min <- NA_real_
    if (sum(ok_t) >= 2L) {
      t_sorted <- sort(times[ok_t])
      dt <- as.numeric(difftime(t_sorted[-1], t_sorted[-length(t_sorted)], units = "mins"))
      dt <- dt[dt > 0]
      if (length(dt) > 0) interval_min <- round(stats::median(dt), 1)
    }
    data.frame(
      Series = s,
      Start = start_str,
      End = end_str,
      Readings = n_read,
      `Interval (min)` = interval_min,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

#' Whether a reader returned several units (a named list of tables)
#'
#' @param x What `sapfluxr::read_velocity()` (or another reader) returned.
#' @return Logical scalar.
#' @keywords internal
#' @noRd
is_unit_list <- function(x) {
  is.list(x) && !is.data.frame(x) && !inherits(x, "heat_pulse_data")
}

#' Capitalise the first letter
#'
#' @param x Character scalar.
#' @return Character scalar.
#' @keywords internal
#' @noRd
capitalise_first <- function(x) {
  paste0(toupper(substr(x, 1, 1)), substring(x, 2))
}

#' What one unit of a logger velocity file is
#'
#' @param units Named list of tibbles from `sapfluxr::read_velocity()`.
#' @return `"probe"` (Implexx) or `"tree"` (a generic file split by its tree
#'   column).
#' @keywords internal
#' @noRd
velocity_unit_noun <- function(units) {
  src <- if (length(units) > 0) attr(units[[1]], "sapfluxr_device")$source else NULL
  src <- as.character(src %||% "")
  if (startsWith(src, "implexx")) return("probe")
  "tree"
}

#' Summarise the units (probes or trees) in a logger velocity file
#'
#' One row per unit, in file order, with its first and last pulse on the
#' logger clock, pulses, interval and the logger details the file records.
#'
#' @param units Named list of tibbles from `sapfluxr::read_velocity()`.
#' @return Data frame whose first column holds the unit names, headed by
#'   `velocity_unit_noun()`.
#' @keywords internal
#' @noRd
summarise_velocity_units <- function(units) {
  noun <- velocity_unit_noun(units)
  heading <- capitalise_first(noun)
  fields <- c(`Serial number` = "serial_number", Instrument = "instrument_name",
              Comment = "comment", Station = "station_name")
  rows <- lapply(names(units), function(u) {
    d <- units[[u]]
    times <- sort(unique(d$datetime[!is.na(d$datetime)]))
    dt <- as.numeric(diff(times), units = "mins")
    dt <- dt[dt > 0]
    dev <- attr(d, "sapfluxr_device") %||% list()
    info <- lapply(fields, function(f) {
      v <- dev[[f]]
      if (length(v) == 0 || is.na(v[1])) NA_character_ else as.character(v[1])
    })
    data.frame(
      Unit = u,
      Start = if (length(times)) format(times[1], "%Y-%m-%d %H:%M") else "",
      End = if (length(times)) format(times[length(times)], "%Y-%m-%d %H:%M") else "",
      Days = if (length(times)) {
        round(as.numeric(difftime(times[length(times)], times[1], units = "days")), 1)
      } else NA_real_,
      Pulses = length(times),
      `Interval (min)` = if (length(dt)) round(stats::median(dt), 1) else NA_real_,
      info,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) {
    out <- data.frame(Unit = character(), Start = character(), End = character(),
                      Days = numeric(), Pulses = integer(), `Interval (min)` = numeric(),
                      check.names = FALSE, stringsAsFactors = FALSE)
  }
  # Logger details only where the file has them.
  empty <- names(fields)[vapply(names(fields), function(f) {
    is.null(out[[f]]) || all(is.na(out[[f]]))
  }, logical(1))]
  out <- out[, setdiff(names(out), empty), drop = FALSE]
  names(out)[1] <- heading
  out
}

#' The deployments table shown on the heat pulse page
#'
#' @param d Result of `sapfluxr::find_deployments()`.
#' @return Data frame with readable headings; the serial column only when the
#'   file records one.
#' @keywords internal
#' @noRd
deployment_table <- function(d) {
  out <- data.frame(
    Deployment = d$deployment_id,
    Serial = d$logger_serial,
    Start = format(d$start, "%Y-%m-%d %H:%M"),
    End = format(d$end, "%Y-%m-%d %H:%M"),
    Days = d$n_days,
    Pulses = d$n_pulses,
    `Interval (min)` = d$interval_min,
    `Complete (%)` = d$completeness_pct,
    `Gap before (h)` = d$gap_before_hours,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  if (all(is.na(out$Serial))) out$Serial <- NULL
  out
}

#' Help text for the clock alignment box, tailored to each data kind
#'
#' @param kind Data kind, see `import_kind()`.
#' @return Character scalar.
#' @keywords internal
#' @noRd
clock_help_text <- function(kind) {
  switch(
    kind,
    weather = paste(
      "Check what the weather station's clock reads. The daily peak of",
      "temperature or VPD should follow solar noon (dashed line) by a few hours."
    ),
    dendrometer = paste(
      "Check what this logger's clock reads. TOMST loggers record UTC. A stem",
      "shrinks during the day, so the reading should fall after sunrise and",
      "recover in the evening and overnight."
    ),
    soil_moisture = paste(
      "Check what this logger's clock reads. TOMST loggers record UTC. Soil",
      "moisture has a weak daily cycle, so no offset is suggested from the data."
    ),
    paste(
      "Check what the logger clock reads. Data are moved onto local standard",
      "time at the site. Sap flow should peak a little after solar noon (dashed line)."
    )
  )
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
  is_series <- kind %in% c("dendrometer", "soil_moisture")

  file_box <- shinydashboard::box(
    width = NULL, title = paste(info$title, "file"), status = "primary", solidHeader = TRUE,
    if (is_hp) {
      shiny::radioButtons(
        ns("data_type"), "The file holds",
        c("Work it out from the file" = "auto",
          "Raw temperature traces" = "pulses",
          "Velocities calculated by the logger" = "velocity"),
        selected = "auto"
      )
    },
    shiny::fileInput(ns("file"), NULL, placeholder = "No file selected", multiple = is_hp),
    if (is_hp) {
      help_text(paste(
        "A record split across several files (name_part1, name_part2, ...) is read",
        "as one: select all its parts together."
      ))
    },
    if (is_hp) shiny::uiOutput(ns("detected")),
    if (is_hp) {
      shiny::conditionalPanel(
        condition = "output.is_velocity", ns = ns,
        shiny::selectInput(ns("preset"), "Format", choices = preset_choices("velocity"))
      )
    } else {
      shiny::selectInput(ns("preset"), "Format", choices = preset_choices(info$reader))
    },
    if (kind == "dendrometer") {
      shiny::numericInput(
        ns("scale"),
        label_help(
          "Micrometres per logged unit",
          "The number each logged reading is multiplied by. It shows what the reader used: TOMST dendrometers log counts of 0.2717 \u00b5m (8 890 \u00b5m over the counter's span), which are converted to micrometres; other files are kept as logged (1). Change it to convert another dendrometer's readings to micrometres, then click Read again. Only a changed value is written into the script."
        ),
        value = 1, min = 0, step = 0.0001
      )
    },
    shiny::checkboxInput(ns("map_columns"), "Choose the columns myself", FALSE),
    shiny::conditionalPanel("input.map_columns", ns = ns, shiny::uiOutput(ns("mapping"))),
    shiny::checkboxInput(
      ns("detect_format"),
      label_help(
        "Detect the date-time format",
        "The reader works out the date-time format from the file (the format's own setting for known loggers). Untick to give it yourself, for example when day and month could be confused."
      ),
      value = TRUE
    ),
    shiny::conditionalPanel(
      "!input.detect_format", ns = ns,
      shiny::textInput(
        ns("datetime_format"),
        label_help(
          "Date-time format",
          "strptime codes: %d day, %m month, %Y four-digit year, %H hour, %M minute, %S second. For example 31/12/2024 23:50 is %d/%m/%Y %H:%M."
        ),
        value = "%d/%m/%Y %H:%M"
      )
    ),
    if (is_hp) {
      shiny::conditionalPanel(
        "output.is_velocity", ns = ns,
        shiny::selectInput(
          ns("ratio_type"),
          label_help(
            "Temperature ratios in the file are",
            "How the logger stored the downstream/upstream temperature ratio. Default for the format uses what the chosen format records (linear for the ICT SFM1, logarithmic for Implexx); change it only if the logger was set up differently."
          ),
          c("Default for the format" = "", "Linear (dTd/dTu)" = "linear",
            "Logarithmic, ln(dTd/dTu)" = "log")
        )
      )
    },
    shiny::actionButton(ns("read"), "Read again", icon = shiny::icon("redo"),
                        class = "btn-primary"),
    shiny::div(
      class = "demo-only", style = "margin-top: 10px;",
      shiny::actionButton(ns("load_example"), "Load the example data",
                          icon = shiny::icon("flask"), class = "btn-info btn-sm"),
      if (is_hp) {
        shiny::actionButton(ns("load_example_velocity"), "Load example logger velocities",
                            icon = shiny::icon("flask"), class = "btn-info btn-sm")
      }
    ),
    shiny::uiOutput(ns("mapping_report"))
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

  # Several series (dendrometer, soil moisture), or several probes or trees
  # (logger velocities) in one file: chosen from the same table.
  series_box <- if (is_series || is_hp) {
    shiny::conditionalPanel(
      condition = "output.has_series", ns = ns,
      shinydashboard::box(
        width = NULL, status = "primary", solidHeader = TRUE,
        title = if (is_hp) shiny::textOutput(ns("series_title"), inline = TRUE) else "Series in the file",
        if (is_hp) {
          shiny::uiOutput(ns("series_help"))
        } else {
          help_text("Choose the series that belongs to the tree you are analysing.")
        },
        DT::DTOutput(ns("series_table")),
        shiny::div(
          style = "margin-top: 10px;",
          shiny::actionButton(ns("use_series"),
                              if (is_hp) "Use selected probe" else "Use selected series",
                              icon = shiny::icon("check"), class = "btn-success")
        ),
        shiny::uiOutput(ns("series_status"))
      )
    )
  }

  # Raw traces or logger velocities holding more than one deployment: the
  # same table for both, from sapfluxr::find_deployments().
  deployment_box <- if (is_hp) {
    shiny::conditionalPanel(
      condition = "output.has_deployments", ns = ns,
      shinydashboard::box(
        width = NULL, status = "primary", solidHeader = TRUE,
        title = "Deployments in the file",
        help_text(
          "The record has a gap longer than the limit below, or a change of logger,",
          "so it holds more than one deployment. Choose the one for the tree you are",
          "analysing. Times are on the logger clock, before alignment."
        ),
        shiny::numericInput(
          ns("gap_hours"),
          label_help("Split at gaps longer than (h)", setting_help(
            "A gap in the record longer than this starts a new deployment. A change of logger serial always does. Only a changed value is written into the script."
          )),
          value = analysis_setting(NULL, "deployments.gap_hours"), min = 1, step = 1,
          width = "220px"
        ),
        DT::DTOutput(ns("deployment_table")),
        shiny::div(
          style = "margin-top: 10px;",
          shiny::actionButton(ns("use_deployment"), "Use selected deployment",
                              icon = shiny::icon("check"), class = "btn-success")
        ),
        shiny::uiOutput(ns("deployment_status"))
      )
    )
  }

  summary_box <- shinydashboard::box(
    width = NULL, title = "Summary", status = "info", solidHeader = TRUE,
    shiny::verbatimTextOutput(ns("summary")),
    if (kind == "heat_pulse") {
      shiny::conditionalPanel(
        condition = "output.has_temperatures == 'yes'",
        ns = ns,
        shiny::plotOutput(ns("temperature_plot"), height = "300px"),
        plot_download(ns("download_temperatures"), ns("recreate_temperatures")),
        help_text(
          "Each thermistor's mean temperature, pulse by pulse. The four normally",
          "track each other within a degree or two. One far from the others, flat",
          "or drifting away has likely failed or lost contact with the wood."
        )
      )
    }
  )

  cleaning_box <- if (kind == "dendrometer") {
    shinydashboard::box(
      width = NULL, title = "Sensor checks", status = "primary", solidHeader = TRUE,
      collapsible = TRUE,
      help_text(paste(
        "A dendrometer that has stopped following the stem reads a flat line, which the",
        "zero-flow test would take for a steady stem every night. Once a series is",
        "chosen, the record is checked for days when the sensor was not following the",
        "stem and for sudden jumps. Applying the checks leaves flagged days to the other",
        "sources on the zero-flow page, removes the jumps and works out tree water",
        "deficit. The raw readings are kept."
      )),
      shiny::tagList(
        shiny::uiOutput(ns("cleaning_summary")),
        shiny::tags$h5(label_help(
          "Sensor not following the stem",
          "Not responding: the sensor was stuck or the band loose, so the record stayed flat for a week or more. Settling in: after installation or a gap the band beds in and the record ramps rather than cycling each day."
        )),
        shiny::fluidRow(
          shiny::column(6, shiny::numericInput(
            ns("flat_steps"),
            label_help("Flat day: swing at most (steps)", setting_help(
              "A day whose swing (largest minus smallest reading) is at most this many sensor steps is flat. A week of flat days in a row means the sensor is not responding; shorter quiet spells, as in cool wet weather, are kept."
            )),
            value = analysis_setting(NULL, "dendro.flat_steps"), min = 0, step = 1
          )),
          shiny::column(6, shiny::numericInput(
            ns("settle_days"),
            label_help("Settled after (days)", setting_help(
              "After installation, a gap or a week of flat days, days are flagged as settling in until this many days in a row each move and, together, show no steady trend one way (a band bedding in ramps the same way day after day)."
            )),
            value = analysis_setting(NULL, "dendro.settle_days"), min = 1, step = 1
          ))
        ),
        shiny::tags$h5(label_help(
          "Jumps",
          "A sudden step that stays, as when the band slips or is re-seated. For the zero-flow test a jump matters only when it falls in the predawn window: removed, that night can still be judged; kept, the night fails. It also shifts the tree water deficit line."
        )),
        shiny::fluidRow(
          shiny::column(6, shiny::numericInput(
            ns("jump_k"),
            label_help("Jump: times the usual change", setting_help(
              "A change between two readings counts as a jump when it is this many times the 95th percentile of the changes in the 3 days either side. Larger finds fewer jumps."
            )),
            value = analysis_setting(NULL, "dendro.jump_k"), min = 1, step = 0.5
          )),
          shiny::column(6, shiny::numericInput(
            ns("min_jump_steps"),
            label_help("Jump: at least (sensor steps)", setting_help(
              "A jump must also be at least this many sensor steps (the smallest change the record shows)."
            )),
            value = analysis_setting(NULL, "dendro.min_jump_steps"), min = 1, step = 1
          ))
        ),
        shiny::tags$h5(label_help(
          "Jumps found",
          "Each jump moved the record and stayed moved for a day either side. Highlighted rows are removed from every later reading; click a row to keep that jump instead, for example when the band slipped back to the stem's true size."
        )),
        DT::DTOutput(ns("jumps_table"))
      )
    )
  }

  shiny::tagList(
    shiny::fluidRow(
      shiny::column(5, file_box, drift_box),
      shiny::column(7, series_box, deployment_box, summary_box, cleaning_box)
    ),
    shiny::fluidRow(
      shinydashboard::box(
        width = 12, title = "Clock alignment", status = "success", solidHeader = TRUE,
        collapsible = TRUE,
        help_text(clock_help_text(kind)),
        mod_clock_ui(ns("clock"))
      )
    )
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
#'   `device_probe` (probe preset named by a logger velocity file, or `NULL`)
#'   and `device_pulse_duration` (heat pulse duration in s recorded by the
#'   logger file, or `NULL`).
#' @keywords internal
#' @noRd
mod_import_server <- function(id, kind, site, demo = shiny::reactive(FALSE)) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    info <- import_kind(kind)
    is_hp <- kind == "heat_pulse"
    is_series <- kind %in% c("dendrometer", "soil_moisture")

    raw <- shiny::reactiveVal(NULL)       # what the reader returned
    source_kind <- shiny::reactiveVal(NULL)
    unit <- shiny::reactiveVal(NULL)
    drift <- shiny::reactiveVal(NULL)
    detected <- shiny::reactiveVal(NULL)
    last_source <- shiny::reactiveVal(NULL)

    reader_kind <- shiny::reactive({
      if (!is_hp) return(info$reader)
      choice <- input$data_type %||% "auto"
      if (identical(choice, "auto")) {
        det <- detected()
        if (is.null(det) || is.na(det$kind)) NA_character_ else det$kind
      } else {
        choice
      }
    })

    output$is_velocity <- shiny::reactive({
      is_hp && identical(reader_kind(), "velocity")
    })
    shiny::outputOptions(output, "is_velocity", suspendWhenHidden = FALSE)

    output$detected <- shiny::renderUI({
      if (!is_hp) return(NULL)
      det <- detected()
      if (is.null(det)) return(NULL)
      reason_text <- if (!is.null(det$reason) && !is.na(det$reason) && nzchar(det$reason)) {
        paste0(" ", det$reason)
      } else {
        ""
      }
      choice <- input$data_type %||% "auto"

      if (is.na(det$kind)) {
        return(status_note(
          "warning", "exclamation-triangle",
          " Could not detect the file type.", reason_text,
          " Choose whether the file holds raw temperature traces or logger velocities above."
        ))
      }

      type_label <- function(k) {
        if (identical(k, "pulses")) "raw temperature traces" else "velocities calculated by the logger"
      }
      det_note <- status_note(
        "success", "check-circle",
        " Detected: ", type_label(det$kind), ".", reason_text
      )
      if (!identical(choice, "auto") && !identical(choice, det$kind)) {
        return(shiny::tagList(
          det_note,
          status_note(
            "warning", "exclamation-triangle",
            sprintf(" You have chosen %s, which disagrees with what was detected from the file.",
                    type_label(choice))
          )
        ))
      }
      det_note
    })

    # Column mapping -----------------------------------------------------------
    header <- shiny::reactive({
      src <- last_source()
      shiny::req(src)
      file_header(src$path[1])
    })
    output$mapping <- shiny::renderUI({
      cols <- tryCatch(header(), error = function(e) character())
      if (length(cols) == 0) return(help_text("Choose a file to see its columns."))
      targets <- mapping_targets(reader_kind())
      if (length(targets) == 0) return(help_text("Choose the file type to map its columns."))
      shiny::tagList(
        help_text("Leave a column as (none) if the file doesn't have it."),
        lapply(targets, function(t) {
          shiny::selectInput(ns(paste0("map_", t)), mapping_label(t),
                             choices = c("(none)" = "", cols))
        })
      )
    })
    col_map <- function(type = reader_kind()) {
      if (!isTRUE(input$map_columns)) return(NULL)
      targets <- mapping_targets(type)
      if (length(targets) == 0) return(NULL)
      values <- vapply(targets, function(t) input[[paste0("map_", t)]] %||% "", character(1))
      values <- values[nzchar(values)]
      if (length(values) == 0) NULL else values
    }

    # Reading ------------------------------------------------------------------
    # The scale the reader chooses by itself for the last file read (TOMST
    # counts or 1); a box value equal to it is not passed.
    scale_default <- shiny::reactiveVal(1)
    read_source <- function(path, file_name, type) {
      if (is.null(type) || length(type) != 1L || is.na(type) || !nzchar(type)) {
        notify("Could not determine the file type. Choose the type above and click Read again.",
               "warning")
        return(invisible(FALSE))
      }
      if (length(path) > 1L && !identical(type, "pulses")) {
        notify(paste(
          "Only raw temperature files can be read together. Choose one file of",
          "logger velocities at a time."
        ), "warning")
        return(invisible(FALSE))
      }
      fmt <- if (isFALSE(input$detect_format)) text_or_null(input$datetime_format) else NULL
      map <- col_map(type)
      preset <- input$preset %||% (if (type == "weather") "generic_weather" else "auto")
      scale_arg <- setting_arg(input$scale, scale_default())
      call_reader <- switch(
        type,
        pulses = function() sapfluxr::read_heat_pulse(path, col_map = map, datetime_format = fmt),
        velocity = function() sapfluxr::read_velocity(path, preset = preset, col_map = map,
                                                      ratio_type = text_or_null(input$ratio_type),
                                                      datetime_format = fmt),
        weather = function() sapfluxr::read_weather(path, preset = preset, col_map = map,
                                                    datetime_format = fmt),
        series = function() sapfluxr::read_series(path, variable = kind, preset = preset,
                                                  col_map = map, datetime_format = fmt,
                                                  scale = scale_arg)
      )
      result <- shiny::withProgress(message = paste("Reading", info$title), value = 0.5,
                                    capture_conditions(call_reader))
      if (!report_conditions(result)) return(invisible(FALSE))
      raw(set_source_name(result$value, file_name))
      source_kind(type)
      if (kind == "dendrometer" && is.null(scale_arg)) {
        # Show the scale the reader chose, so the box is never left empty.
        chosen <- if (identical(attr(result$value, "default_clock"), "UTC")) tomst_scale() else 1
        scale_default(chosen)
        shiny::updateNumericInput(session, "scale", value = round(chosen, 6))
      }
      # One series or unit is used at once; several wait to be chosen.
      ids <- if (identical(type, "series")) {
        sort(unique(as.character(result$value$series)))
      } else if (is_unit_list(result$value)) {
        names(result$value)
      } else {
        character()
      }
      unit(if (length(ids) == 1L) ids[1] else NULL)
      drift(NULL)
      notify(if (length(path) > 1L) {
        sprintf("%s read from %d files.", info$title, length(path))
      } else {
        paste(info$title, "read.")
      }, "message", duration = 4)
      invisible(TRUE)
    }

    shiny::observeEvent(input$file, {
      shiny::req(input$file)
      file_name <- input$file$name
      path <- tryCatch(stage_uploads(input$file), error = function(e) {
        notify(conditionMessage(e), "error")
        NULL
      })
      if (is.null(path)) return()
      last_source(list(path = path, file_name = file_name))
      type <- info$reader
      if (is_hp) {
        det <- tryCatch(
          detect_heat_pulse_kind(path[1]),
          error = function(e) list(kind = NA_character_, reason = conditionMessage(e), interval_s = NA_real_)
        )
        detected(det)
        choice <- input$data_type %||% "auto"
        type <- if (identical(choice, "auto")) {
          if (is.null(det) || is.na(det$kind)) NA_character_ else det$kind
        } else {
          choice
        }
        if (length(path) == 1L && is_file_part(file_name)) {
          notify(paste0(
            "'", file_name, "' looks like one part of a split file. To read the ",
            "whole record, choose the file again and select all its parts together."
          ), "message", duration = 15)
        }
      }
      read_source(path, file_name, type)
    })

    shiny::observeEvent(input$read, {
      src <- last_source()
      if (is.null(src)) {
        notify("Choose a file first.", "warning")
        return()
      }
      read_source(src$path, src$file_name, reader_kind())
    })

    shiny::observeEvent(input$load_example, {
      if (is_hp) {
        detected(NULL)
        shiny::updateRadioButtons(session, "data_type", selected = "pulses")
      }
      type <- if (is_hp) "pulses" else info$reader
      path <- tryCatch(example_file_path(info$example), error = function(e) {
        notify(conditionMessage(e), "error")
        NULL
      })
      if (is.null(path)) return()
      call_name <- example_file_call(info$example)
      last_source(list(path = path, file_name = call_name))
      read_source(path, call_name, type)
    })

    shiny::observeEvent(input$load_example_velocity, {
      detected(NULL)
      shiny::updateRadioButtons(session, "data_type", selected = "velocity")
      path <- tryCatch(example_file_path(info$example_velocity), error = function(e) {
        notify(conditionMessage(e), "error")
        NULL
      })
      if (is.null(path)) return()
      call_name <- example_file_call(info$example_velocity)
      last_source(list(path = path, file_name = call_name))
      read_source(path, call_name, "velocity")
    })

    # Several units or series in one file --------------------------------------
    units <- shiny::reactive({
      r <- raw()
      if (is.null(r)) return(character())
      if (identical(source_kind(), "series")) return(sort(unique(as.character(r$series))))
      if (is_unit_list(r)) names(r) else character()
    })

    # Velocity files: what one unit is, for labels.
    unit_noun <- shiny::reactive({
      r <- raw()
      if (identical(source_kind(), "velocity") && is_unit_list(r)) {
        velocity_unit_noun(r)
      } else {
        "series"
      }
    })

    output$has_series <- shiny::reactive({
      if (is.null(raw())) return(FALSE)
      is_series || (identical(source_kind(), "velocity") && length(units()) >= 2L)
    })
    shiny::outputOptions(output, "has_series", suspendWhenHidden = FALSE)

    output$series_title <- shiny::renderText({
      paste0(capitalise_first(unit_noun()), "s in the file")
    })
    output$series_help <- shiny::renderUI({
      noun <- unit_noun()
      help_text(switch(
        noun,
        probe = paste(
          "The file holds several probes. Choose the one for the tree you are",
          "analysing. Times are on the logger clock, before alignment."
        ),
        paste(
          "The file holds several trees. Choose the one you are analysing.",
          "Times are on the logger clock, before alignment."
        )
      ))
    })
    shiny::observeEvent(unit_noun(), {
      if (is_hp) {
        shiny::updateActionButton(session, "use_series",
                                  label = paste("Use selected", unit_noun()))
      }
    })

    series_table_data <- shiny::reactive({
      r <- raw()
      shiny::req(r)
      if (is_series) return(summarise_series_table(r))
      shiny::req(identical(source_kind(), "velocity"), is_unit_list(r))
      summarise_velocity_units(r)
    })

    output$series_table <- DT::renderDT({
      tbl <- series_table_data()
      cur <- unit()
      sel_idx <- if (!is.null(cur)) match(cur, tbl[[1]]) else 1L
      if (is.na(sel_idx) || nrow(tbl) == 0) sel_idx <- if (nrow(tbl) > 0) 1L else NULL
      DT::datatable(
        tbl,
        rownames = FALSE,
        class = "display nowrap",
        selection = list(mode = "single", selected = sel_idx),
        options = list(dom = "t", pageLength = 50, scrollX = TRUE)
      )
    })

    shiny::observeEvent(input$use_series, {
      tbl <- series_table_data()
      row <- input$series_table_rows_selected
      if (length(row) != 1L || row < 1L || row > nrow(tbl)) {
        notify(paste0("Select one ", unit_noun(), " first."), "warning")
        return()
      }
      unit(tbl[[1]][row])
    })

    output$series_status <- shiny::renderUI({
      shiny::req(raw())
      noun <- unit_noun()
      cur <- unit()
      if (is.null(cur)) {
        return(status_note(
          "warning", "info-circle",
          sprintf(" Select a %s in the table and click Use selected %s.", noun, noun)
        ))
      }
      status_note("success", "check-circle", paste0(" Using ", noun, " "),
                  shiny::strong(cur, .noWS = "after"), ".")
    })

    selected <- shiny::reactive({
      r <- raw()
      if (is.null(r)) return(NULL)
      u <- units()
      if (identical(source_kind(), "series")) {
        if (length(u) < 2) return(r)
        choice <- unit()
        if (is.null(choice)) return(NULL)
        keep <- r[!is.na(r$series) & as.character(r$series) == choice, , drop = FALSE]
        call <- attr(r, "sapfluxr_call")
        if (is.call(call)) {
          call$series <- choice
          attr(keep, "sapfluxr_call") <- call
        }
        attr(keep, "column_mapping") <- attr(r, "column_mapping")
        attr(keep, "default_clock") <- attr(r, "default_clock")
        return(keep)
      }
      if (length(u) < 2) {
        if (is_unit_list(r)) return(r[[1]])
        return(r)
      }
      choice <- unit()
      if (is.null(choice) || !choice %in% u) return(NULL)
      r[[choice]]
    })

    # Deployments ---------------------------------------------------------------
    # One record can hold several deployments (a long gap, a change of logger).
    # They are found after reading, the same way for raw traces and velocities.
    gap_arg <- shiny::reactive({
      setting_arg(input$gap_hours, analysis_setting(NULL, "deployments.gap_hours"))
    })
    deployments <- shiny::reactive({
      d <- selected()
      if (!is_hp || is.null(d) || !source_kind() %in% c("pulses", "velocity")) return(NULL)
      tryCatch(sapfluxr::find_deployments(d, gap_hours = gap_arg()),
               error = function(e) NULL)
    })
    several_deployments <- shiny::reactive({
      tab <- deployments()
      !is.null(tab) && nrow(tab) >= 2L
    })
    output$has_deployments <- shiny::reactive(several_deployments())
    shiny::outputOptions(output, "has_deployments", suspendWhenHidden = FALSE)

    deployment <- shiny::reactiveVal(NULL)
    shiny::observeEvent(selected(), deployment(NULL), ignoreNULL = FALSE)
    shiny::observeEvent(deployments(), {
      tab <- deployments()
      if (!is.null(deployment()) && (is.null(tab) || !deployment() %in% tab$deployment_id)) {
        deployment(NULL)
      }
    }, ignoreNULL = FALSE)

    output$deployment_table <- DT::renderDT({
      tab <- deployments()
      shiny::req(tab)
      sel <- match(deployment(), tab$deployment_id)
      DT::datatable(
        deployment_table(tab),
        rownames = FALSE,
        class = "display nowrap",
        selection = list(mode = "single", selected = if (length(sel) && !is.na(sel)) sel),
        options = list(dom = "t", pageLength = 50, scrollX = TRUE)
      )
    })
    shiny::observeEvent(input$use_deployment, {
      tab <- deployments()
      row <- input$deployment_table_rows_selected
      if (is.null(tab) || length(row) != 1L || row < 1L || row > nrow(tab)) {
        notify("Select one deployment first.", "warning")
        return()
      }
      deployment(tab$deployment_id[row])
    })
    output$deployment_status <- shiny::renderUI({
      shiny::req(several_deployments())
      cur <- deployment()
      if (is.null(cur)) {
        return(status_note(
          "warning", "info-circle",
          " Select a deployment in the table and click Use selected deployment."
        ))
      }
      status_note("success", "check-circle", " Using deployment ",
                  shiny::strong(cur, .noWS = "after"), ".")
    })

    deployed <- shiny::reactive({
      d <- selected()
      if (is.null(d) || !several_deployments()) return(d)
      id <- deployment()
      if (is.null(id)) return(NULL)
      result <- capture_conditions(function() {
        sapfluxr::select_deployment(d, id, gap_hours = gap_arg())
      })
      if (!report_conditions(result)) return(NULL)
      result$value
    })

    output$mapping_report <- shiny::renderUI({
      r <- raw()
      shiny::req(r)
      type <- source_kind()
      d <- if (identical(type, "velocity")) selected() else r
      shiny::req(d)
      mapping_report_ui(d, type, fallback = r)
    })

    # Clock drift --------------------------------------------------------------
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
      d <- deployed()
      if (is.null(d)) return(NULL)
      dr <- drift()
      if (is.null(dr)) return(d)
      result <- capture_conditions(function() {
        sapfluxr::fix_clock_drift(d, observed_device_time = dr$device,
                                  observed_actual_time = dr$actual)
      })
      if (!report_conditions(result)) return(d)
      result$value
    })

    # Clock alignment ----------------------------------------------------------
    clock <- mod_clock_server(
      "clock",
      source = drifted,
      kind = source_kind,
      site = site,
      variable = if (kind %in% c("dendrometer", "soil_moisture")) kind,
      default_utc = shiny::reactive(
        identical(input$preset, "tomst_dendro_long") ||
          identical(attr(raw(), "default_clock"), "UTC")
      )
    )

    # Dendrometer cleaning -----------------------------------------------------
    kept_jumps <- shiny::reactiveVal(NULL)
    shiny::observeEvent(clock$aligned(), kept_jumps(NULL), ignoreInit = TRUE)
    # The checks run as soon as there is a record; they are used only once the
    # user applies them.
    checks_applied <- shiny::reactiveVal(FALSE)
    shiny::observeEvent(list(raw(), unit()), checks_applied(FALSE), ignoreInit = TRUE)
    shiny::observeEvent(input$apply_checks, checks_applied(TRUE))
    shiny::observeEvent(input$undo_checks, checks_applied(FALSE))
    checked <- shiny::reactive({
      d <- clock$aligned()
      if (kind != "dendrometer" || is.null(d)) return(NULL)
      # Boxes start at the package settings; only changed values are passed.
      args <- list(
        jump_k = setting_arg(input$jump_k, analysis_setting(NULL, "dendro.jump_k")),
        min_jump_steps = setting_arg(input$min_jump_steps,
                                     analysis_setting(NULL, "dendro.min_jump_steps")),
        flat_steps = setting_arg(input$flat_steps, analysis_setting(NULL, "dendro.flat_steps")),
        settle_days = setting_arg(input$settle_days, analysis_setting(NULL, "dendro.settle_days")),
        keep_jumps = kept_jumps()
      )
      result <- capture_conditions(function() {
        do.call(sapfluxr::clean_dendro, c(list(d), args), quote = TRUE)
      })
      if (!report_conditions(result)) return(NULL)
      result$value
    })
    cleaned <- shiny::reactive({
      d <- clock$aligned()
      if (kind != "dendrometer" || is.null(d) || !checks_applied()) return(d)
      checked() %||% d
    })

    jumps <- shiny::reactive({
      d <- checked()
      if (is.null(d) || !"jump" %in% names(d)) return(NULL)
      sapfluxr::dendro_jumps(d)
    })

    output$cleaning_summary <- shiny::renderUI({
      if (kind != "dendrometer") return(NULL)
      if (is.null(clock$aligned())) return(help_text("Load data and choose a series to check it."))
      d <- checked()
      shiny::req(d, "quality_flag" %in% names(d))
      found <- sensor_check_findings(d, jumps())
      button <- function(id, label, primary) {
        shiny::actionButton(session$ns(id), label, icon = shiny::icon(if (primary) "check" else "undo"),
                            class = if (primary) "btn-primary" else "btn-default")
      }
      if (checks_applied()) {
        return(shiny::tagList(
          shiny::div(class = "alert alert-success", style = "padding: 8px; margin-bottom: 8px;",
                     shiny::icon("check-circle"), " Sensor checks applied. ", found$text),
          button("undo_checks", "Use the raw record", FALSE)
        ))
      }
      shiny::tagList(
        shiny::div(
          class = if (found$problems) "alert alert-warning" else "alert alert-info",
          style = "padding: 8px; margin-bottom: 8px;",
          shiny::icon(if (found$problems) "exclamation-triangle" else "info-circle"), " ",
          found$text, " ",
          if (found$problems) {
            "Applying the checks is recommended: until then the zero-flow test reads these days as they are."
          } else {
            "No problems found. Applying the checks still works out tree water deficit for the zero-flow page and figures."
          }
        ),
        button("apply_checks", "Apply sensor checks", TRUE)
      )
    })

    output$jumps_table <- DT::renderDT({
      j <- jumps()
      shiny::validate(shiny::need(!is.null(j) && nrow(j) > 0L, "No jumps found."))
      unit <- unique(stats::na.omit(checked()$unit))[1] %||% "units"
      shown <- data.frame(
        When = format(j$datetime, "%Y-%m-%d %H:%M"),
        Size = signif(j$size, 3),
        check.names = FALSE
      )
      names(shown)[2] <- paste0("Size (", unit, ")")
      DT::datatable(shown, rownames = FALSE,
                    selection = list(mode = "multiple", selected = which(j$removed)),
                    options = list(dom = "tip", pageLength = 8))
    })

    shiny::observeEvent(input$jumps_table_rows_selected, {
      j <- jumps()
      if (is.null(j) || nrow(j) == 0L) return()
      keep <- j$datetime[!seq_len(nrow(j)) %in% input$jumps_table_rows_selected]
      now <- if (length(keep)) keep else NULL
      if (!identical(format(now), format(kept_jumps()))) kept_jumps(now)
    }, ignoreNULL = FALSE, ignoreInit = TRUE)

    # Raw temperatures at a glance (heat pulse data) -------------------------
    temperatures <- shiny::reactive({
      shiny::req(is_hp, identical(source_kind(), "pulses"))
      d <- clock$aligned()
      shiny::req(d)
      sapfluxr::pulse_temperatures(d)
    })
    output$has_temperatures <- shiny::renderText({
      ok <- is_hp && identical(source_kind(), "pulses") && !is.null(clock$aligned())
      if (ok) "yes" else "no"
    })
    shiny::outputOptions(output, "has_temperatures", suspendWhenHidden = FALSE)
    output$temperature_plot <- shiny::renderPlot({
      d <- clock$aligned()
      shiny::req(is_hp, identical(source_kind(), "pulses"), d)
      sapfluxr::plot_pulse_temperatures(d)
    }, res = 96)
    output$download_temperatures <- shiny::downloadHandler(
      filename = function() "thermistor_temperatures.csv",
      content = function(file) {
        d <- temperatures()
        d$datetime <- format(d$datetime, "%Y-%m-%d %H:%M:%S")
        utils::write.csv(d, file, row.names = FALSE)
      }
    )
    shiny::observeEvent(input$recreate_temperatures, {
      d <- recreate_data(session, temperatures)
      if (is.null(d)) return()
      add_plot_command(session, "Thermistor temperatures (Heat pulse data page)",
                       plot_command("plot_pulse_temperatures"))
    })

    output$summary <- shiny::renderText({
      shiny::req(raw())
      d <- clock$aligned()
      if (is.null(d)) {
        if (is.null(unit()) && length(units()) >= 2L) {
          return(paste0("Select a ", unit_noun(), " above to see its summary."))
        }
        if (several_deployments() && is.null(deployment())) {
          return("Select a deployment above to see its summary.")
        }
        shiny::req(d)
      }
      paste(source_summary(d, source_kind()), collapse = "\n")
    })

    shiny::reactive({
      if (is.null(raw())) return(NULL)
      d <- cleaned()
      if (is.null(d)) return(NULL)
      list(
        kind = source_kind(),
        data = d,
        device_probe = if (identical(source_kind(), "velocity")) {
          attr(deployed(), "sapfluxr_device")$probe
        },
        device_pulse_duration = logger_pulse_duration(
          if (identical(source_kind(), "velocity")) deployed() else raw()
        )
      )
    })
  })
}

#' Heat pulse duration recorded by a logger file
#'
#' @param d Heat pulse data from `read_heat_pulse()`, or imported velocities.
#' @return The duration in seconds, or `NULL` when the file does not record
#'   one.
#' @keywords internal
#' @noRd
logger_pulse_duration <- function(d) {
  if (is.null(d)) return(NULL)
  dev <- if (is.data.frame(d)) attr(d, "sapfluxr_device") else d$metadata$device
  v <- dev$heat_pulse_duration
  if (is.numeric(v) && length(v) == 1L && is.finite(v) && v > 0) v else NULL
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
               paste("Readings:", nrow(d$measurements)),
               pulse_completeness_lines(d))
  } else if (type == "velocity") {
    lines <- c(lines, paste("Rows:", nrow(d)),
               paste("Methods:", paste(sort(unique(d$method)), collapse = ", ")),
               paste("Sensors:", paste(unique(d$sensor_position), collapse = ", ")),
               completeness_lines(d$datetime, "Pulses"))
  } else if (type == "weather") {
    lines <- c(lines, paste("Rows:", nrow(d)),
               paste("Columns:", paste(setdiff(names(d), "datetime"), collapse = ", ")),
               completeness_lines(d$datetime, "Readings"))
  } else {
    lines <- c(lines, paste("Rows:", nrow(d)),
               paste("Series:", paste(unique(d$series), collapse = ", ")),
               paste("Unit:", paste(unique(d$unit), collapse = ", ")),
               completeness_lines(d$datetime, "Readings"))
  }
  call <- attr(d, "sapfluxr_call")
  if (is.call(call)) {
    lines <- c(lines, "", "Recorded as:", paste(deparse(call, width.cutoff = 70), collapse = "\n"))
  }
  lines
}

#' Readable length of time
#'
#' @param sec Seconds.
#' @return Character, for example `"30 min"` or `"1.5 h"`.
#' @keywords internal
#' @noRd
format_duration <- function(sec) {
  if (!is.finite(sec)) return("unknown")
  if (sec < 60) return(paste(signif(sec, 3), "s"))
  if (sec < 3600) return(paste(signif(sec / 60, 3), "min"))
  if (sec < 86400) return(paste(signif(sec / 3600, 3), "h"))
  paste(signif(sec / 86400, 3), "days")
}

#' Completeness lines from the times of a regular record
#'
#' The interval is the most common step between times; readings expected at
#' that interval from the first time to the last are compared with those
#' present. A gap is a step longer than 1.5 intervals.
#'
#' @param times Date-times of the record (repeats are counted once).
#' @param what What one time is, for example `"Pulses"` or `"Readings"`.
#' @return Character vector of summary lines (empty for fewer than 3 times).
#' @keywords internal
#' @noRd
completeness_lines <- function(times, what = "Readings") {
  t <- sort(unique(as.numeric(times[!is.na(times)])))
  if (length(t) < 3L) return(character())
  steps <- diff(t)
  interval <- as.numeric(names(which.max(table(steps))))
  if (!is.finite(interval) || interval <= 0) return(character())
  expected <- round((t[length(t)] - t[1]) / interval) + 1
  present <- length(t)
  missing <- max(0, expected - present)
  gap_steps <- steps[steps > 1.5 * interval]
  c(
    paste("Interval:", format_duration(interval)),
    sprintf("%s expected: %s; recorded: %s; missing: %s (%.1f%% complete)",
            what, format(expected, big.mark = ","), format(present, big.mark = ","),
            format(missing, big.mark = ","), 100 * min(present, expected) / expected),
    if (length(gap_steps) == 0L) {
      "Gaps: none"
    } else {
      sprintf("Gaps: %d, the longest %s without %s", length(gap_steps),
              format_duration(max(gap_steps) - interval), tolower(what))
    }
  )
}

#' Completeness lines for raw heat pulse data
#'
#' Uses the missing-pulse check sapfluxr makes on import, falling back to the
#' pulse times when it is not there.
#'
#' @param d A `heat_pulse_data` object.
#' @return Character vector of summary lines.
#' @keywords internal
#' @noRd
pulse_completeness_lines <- function(d) {
  gs <- d$gap_detection$summary
  if (!is.list(gs) || is.null(gs$n_expected)) {
    starts <- d$diagnostics$datetime
    if (is.null(starts)) starts <- d$measurements$datetime
    return(completeness_lines(starts, "Pulses"))
  }
  interval <- as.numeric(gs$expected_interval_hours) * 3600
  report <- d$gap_detection$gap_report
  n_gaps <- if (is.data.frame(report)) nrow(report) else 0L
  c(
    paste("Pulse interval:", format_duration(interval)),
    sprintf("Pulses expected: %s; recorded: %s; missing: %s (%.1f%% complete)",
            format(gs$n_expected, big.mark = ","), format(gs$n_actual, big.mark = ","),
            format(gs$n_missing, big.mark = ","), as.numeric(gs$completeness_pct)),
    if (n_gaps == 0L) {
      "Gaps: none"
    } else {
      sprintf("Gaps: %d, the longest %s without pulses (%d missing)", n_gaps,
              format_duration(max(report$n_missing) * interval), as.integer(max(report$n_missing)))
    }
  )
}

#' Micrometres per count of a TOMST dendrometer
#'
#' @return The scale `sapfluxr::read_series()` uses for TOMST counts.
#' @keywords internal
#' @noRd
tomst_scale <- function() {
  utils::getFromNamespace("tomst_um_per_count", "sapfluxr")()
}

#' What the dendrometer sensor checks found
#'
#' @param d A record from `sapfluxr::clean_dendro()`.
#' @param j Its jumps from `sapfluxr::dendro_jumps()`, or `NULL`.
#' @return List: `text` (one sentence of findings) and `problems` (`TRUE`
#'   when any day was flagged or any jump is to be removed).
#' @keywords internal
#' @noRd
sensor_check_findings <- function(d, j) {
  tz <- attr(d$datetime, "tzone") %||% "UTC"
  bad <- d[d$quality_flag %in% "SUSPECT", , drop = FALSE]
  count_days <- function(why) {
    length(unique(as.Date(bad$datetime[bad$flag_reason %in% why], tz = tz)))
  }
  n_jumps <- if (is.null(j)) 0L else nrow(j)
  n_removed <- if (is.null(j)) 0L else sum(j$removed)
  unit <- unique(stats::na.omit(d$unit))[1] %||% "units"
  if (identical(unit, "um")) unit <- "\u00b5m"
  step <- unique(stats::na.omit(d$resolution))[1]
  days <- c(count_days("not responding"), count_days("settling in"))
  list(
    text = sprintf(
      "Sensor step %s %s. Days flagged: %d not responding, %d settling in. %d jump%s found, %d to remove.",
      format(signif(step, 3)), unit, days[1], days[2],
      n_jumps, if (n_jumps == 1L) "" else "s", n_removed
    ),
    problems = sum(days) > 0L || n_removed > 0L
  )
}
