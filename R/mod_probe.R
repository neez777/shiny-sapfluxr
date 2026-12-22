# Probe settings page and shared settings-form helpers.
#
# Probe settings come from a preset, a YAML file, the logger file or hand
# entry, and can be edited directly on the page alongside the probe diagram.
# The generic settings_form_values() and apply_settings_form() helpers are
# shared with the Wood page.

#' Editable probe settings fields
#'
#' @return Data frame with columns `id`, `section`, `key`, `label` and `type`
#'   (`"num"` or `"text"`).
#' @keywords internal
#' @noRd
probe_fields <- function() {
  data.frame(
    id = c(
      "config_name", "description", "manufacturer", "model",
      "heater_position", "upstream_distance", "downstream_distance",
      "spacer_thickness", "diameter", "length", "needle_diameter",
      "inner_sensor", "outer_sensor", "heat_pulse_duration"
    ),
    section = c(
      "metadata", "metadata", rep("probe", 12)
    ),
    key = c(
      "config_name", "description", "manufacturer", "model",
      "heater_position", "upstream_distance", "downstream_distance",
      "spacer_thickness", "diameter", "length", "needle_diameter",
      "inner_sensor", "outer_sensor", "heat_pulse_duration"
    ),
    label = c(
      "Name",
      "Description",
      "Manufacturer",
      "Model",
      "Heater position (mm)",
      "Upstream needle distance from the heater (mm)",
      "Downstream needle distance from the heater (mm)",
      "Spacer thickness (mm)",
      "Probe diameter (mm)",
      "Needle length (mm)",
      "Needle diameter (mm)",
      "Inner sensor, distance from the tip (mm)",
      "Outer sensor, distance from the tip (mm)",
      "Heat pulse duration (s)"
    ),
    type = c(rep("text", 4), rep("num", 10)),
    stringsAsFactors = FALSE
  )
}

#' Split a field section and key into a list lookup path
#'
#' @param section Section name, optionally nested with `"/"`, or empty/`NA`.
#' @param key Key name within the section.
#' @return Character vector of list element names.
#' @keywords internal
#' @noRd
cfg_path <- function(section, key) {
  if (is.null(section) || is.na(section) || !nzchar(section)) {
    return(key)
  }
  c(strsplit(section, "/", fixed = TRUE)[[1]], key)
}

#' Read a nested value from a settings list
#'
#' @param cfg Settings list read from YAML, or `NULL`.
#' @param section Section name (may be nested with `"/"`).
#' @param key Key name within the section.
#' @return The stored value, or `NULL` when absent.
#' @keywords internal
#' @noRd
cfg_get <- function(cfg, section, key) {
  cur <- cfg
  for (part in cfg_path(section, key)) {
    if (!is.list(cur)) return(NULL)
    cur <- cur[[part]]
  }
  cur
}

#' Write or remove a nested value in a settings list
#'
#' @param cfg Settings list read from YAML, or `NULL`.
#' @param section Section name (may be nested with `"/"`).
#' @param key Key name within the section.
#' @param value Value to store, or `NULL` to remove the key.
#' @return Updated settings list.
#' @keywords internal
#' @noRd
cfg_set <- function(cfg, section, key, value) {
  set_in <- function(x, path, val) {
    if (!is.list(x)) x <- list()
    k <- path[1]
    if (length(path) == 1L) {
      x[[k]] <- val
      return(x)
    }
    if (is.null(val) && (is.null(x[[k]]) || !is.list(x[[k]]))) {
      return(x)
    }
    x[[k]] <- set_in(x[[k]], path[-1], val)
    x
  }
  set_in(cfg, cfg_path(section, key), value)
}

#' Read form field values from a settings list
#'
#' @param cfg Settings list read from YAML, or `NULL`.
#' @param fields Data frame with columns `id`, `section`, `key` and `type`
#'   (`"num"` or `"text"`). Sections may be nested one level with `"/"`.
#' @return Named list keyed by `fields$id`, with `NA_real_` or `""` where a
#'   numeric or text field is absent.
#' @keywords internal
#' @noRd
settings_form_values <- function(cfg, fields) {
  out <- lapply(seq_len(nrow(fields)), function(i) {
    f <- fields[i, ]
    v <- cfg_get(cfg, f$section, f$key)
    if (f$type == "num") {
      if (is.null(v) || length(v) == 0) NA_real_ else suppressWarnings(as.numeric(v[1]))
    } else {
      if (is.null(v) || length(v) == 0 || is.na(v[1])) "" else as.character(v[1])
    }
  })
  stats::setNames(out, fields$id)
}

#' Apply form values to a settings list and detect edits
#'
#' Compares each form value against `cfg` using numeric `all.equal()` (`NA`
#' equals absent) and trimmed character identity. A `NULL` value (an input that
#' has not been rendered) is ignored; an emptied field removes the key.
#'
#' @param cfg Base settings list read from YAML, or `NULL`.
#' @param values Named list or Shiny `input` containing values keyed by
#'   `fields$id`.
#' @param fields Data frame with columns `id`, `section`, `key` and `type`.
#' @return List with `cfg` (updated settings list) and `edited` (`TRUE` when any
#'   field differed from `cfg`).
#' @keywords internal
#' @noRd
apply_settings_form <- function(cfg, values, fields) {
  out <- cfg %||% list()
  base_vals <- settings_form_values(cfg, fields)
  edited <- FALSE

  for (i in seq_len(nrow(fields))) {
    f <- fields[i, ]
    value <- values[[f$id]]
    # A field the browser never rendered has not been edited.
    if (is.null(value)) next
    base <- base_vals[[f$id]]
    if (f$type == "num") {
      val <- if (length(value) == 0) NA_real_ else suppressWarnings(as.numeric(value[1]))
      same <- (is.na(val) && is.na(base)) || isTRUE(all.equal(val, base))
      if (!same) {
        out <- cfg_set(out, f$section, f$key, if (is.na(val)) NULL else val)
        edited <- TRUE
      }
    } else {
      val <- if (length(value) == 0 || is.na(value[1])) "" else trimws(as.character(value[1]))
      if (!identical(val, trimws(base))) {
        out <- cfg_set(out, f$section, f$key, if (nzchar(val)) val else NULL)
        edited <- TRUE
      }
    }
  }

  list(cfg = out, edited = edited)
}

#' Lay out one group of probe inputs in two columns
#'
#' @param ns Namespace function.
#' @param heading Group heading text.
#' @param fields Output of `probe_fields()`.
#' @param ids Character vector of field `id` values to include, in order.
#' @param help Optional UI tag shown below the inputs.
#' @return A `tagList`.
#' @keywords internal
#' @noRd
probe_form_group <- function(ns, heading, fields, ids, help = NULL) {
  sub <- fields[match(ids, fields$id), , drop = FALSE]
  inputs <- lapply(seq_len(nrow(sub)), function(i) {
    f <- sub[i, ]
    if (f$type == "num") {
      shiny::numericInput(ns(f$id), f$label, value = NA)
    } else {
      shiny::textInput(ns(f$id), f$label)
    }
  })
  half <- ceiling(length(inputs) / 2)
  shiny::tagList(
    shiny::h5(heading),
    shiny::fluidRow(
      shiny::column(6, inputs[seq_len(half)]),
      shiny::column(6, inputs[-seq_len(half)])
    ),
    help
  )
}

#' Wound coefficient note for probe settings
#'
#' @param probe The `probe` part of a probe configuration.
#' @return UI, or `NULL` when the probe is covered, or its needle spacing is
#'   missing or not the same on both sides (the coefficients are for
#'   symmetrical probes).
#' @keywords internal
#' @noRd
probe_wound_note <- function(probe) {
  up <- num_or_null(probe$upstream_distance)
  down <- num_or_null(probe$downstream_distance)
  if (is.null(up) || is.null(down) || abs(up - down) > 1e-6) return(NULL)
  needle <- num_or_null(probe$needle_diameter)
  wound_coverage_note(tryCatch(sapfluxr::wound_coverage(up, needle), error = function(e) NULL))
}

#' Probe page UI
#'
#' @param id Module id.
#' @return A `fluidRow` containing the probe settings box and probe diagram.
#' @keywords internal
#' @noRd
mod_probe_ui <- function(id) {
  ns <- shiny::NS(id)
  fields <- probe_fields()
  presets <- sapfluxr::list_presets("probe")
  preset_choices <- stats::setNames(
    presets$name,
    paste0(presets$name, ": ", presets$description)
  )
  default_preset <- if ("symmetrical" %in% presets$name) "symmetrical" else presets$name[1]

  shiny::fluidRow(
    shiny::column(
      5,
      shinydashboard::box(
        width = NULL,
        title = "Probe settings",
        status = "primary",
        solidHeader = TRUE,
        shiny::radioButtons(
          ns("source"),
          "Probe settings from",
          choices = c(
            "A preset" = "preset",
            "A YAML file" = "upload",
            "The logger file" = "device",
            "Enter by hand" = "manual"
          ),
          inline = TRUE
        ),
        shiny::conditionalPanel(
          "input.source == 'preset'",
          ns = ns,
          shiny::selectInput(
            ns("preset"),
            NULL,
            choices = preset_choices,
            selected = default_preset
          )
        ),
        shiny::conditionalPanel(
          "input.source == 'upload'",
          ns = ns,
          shiny::fileInput(ns("file"), NULL, accept = c(".yml", ".yaml"))
        ),
        shiny::uiOutput(ns("note")),
        probe_form_group(
          ns, "Description", fields,
          c("config_name", "description", "manufacturer", "model")
        ),
        probe_form_group(
          ns, "Needle spacing", fields,
          c("heater_position", "upstream_distance", "downstream_distance", "spacer_thickness"),
          help = help_text(
            "Upstream (below) and downstream (above) are distances from the heater needle along the stem."
          )
        ),
        probe_form_group(
          ns, "Needles and sensors", fields,
          c("diameter", "length", "needle_diameter", "inner_sensor", "outer_sensor", "heat_pulse_duration")
        ),
        shiny::uiOutput(ns("wound_note")),
        shiny::uiOutput(ns("edited_note")),
        shiny::hr(),
        shiny::h5("Export"),
        shiny::textInput(ns("filename"), "File name", value = "probe_settings.yaml"),
        shiny::downloadButton(ns("download"), "Download YAML")
      )
    ),
    shiny::column(
      7,
      mod_probe_diagram_ui(ns("diagram"))
    )
  )
}

#' Probe page server
#'
#' @param id Module id.
#' @param device_probe Reactive returning a preset name identified from a logger
#'   velocity file, or `NULL`.
#' @param device_pulse_duration Reactive returning the heat pulse duration (s)
#'   recorded by the logger file, or `NULL`. It replaces the preset's value, as
#'   `sapflow()` does; a YAML file's own value is kept.
#' @param wood_cfg Reactive returning the current wood configuration list (or
#'   `NULL`), passed to the probe diagram.
#' @return Reactive returning `list(cfg, name, preset, file, edited)` or `NULL`
#'   when no base settings are available.
#' @keywords internal
#' @noRd
mod_probe_server <- function(id,
                             device_probe = shiny::reactive(NULL),
                             device_pulse_duration = shiny::reactive(NULL),
                             wood_cfg = shiny::reactive(NULL)) {
  shiny::moduleServer(id, function(input, output, session) {
    fields <- probe_fields()

    # Where the settings come from, kept on the server so a switch made here
    # (the logger names its probe) takes effect without waiting for the browser.
    settings_source <- shiny::reactiveVal("preset")
    shiny::observeEvent(input$source, settings_source(input$source))

    # Switch to the logger's probe when a velocity file names one.
    shiny::observeEvent(device_probe(), {
      if (!is.null(device_probe())) {
        settings_source("device")
        shiny::updateRadioButtons(session, "source", selected = "device")
      }
    })

    base <- shiny::reactive({
      presets <- sapfluxr::list_presets("probe")
      switch(
        settings_source(),
        preset = {
          p <- input$preset %||% "symmetrical"
          if (is.null(p) || !p %in% presets$name) return(NULL)
          list(name = p, preset = p, file = presets$file[presets$name == p][1])
        },
        device = {
          dev <- device_probe()
          if (is.null(dev) || !dev %in% presets$name) return(NULL)
          list(name = dev, preset = dev, file = presets$file[presets$name == dev][1])
        },
        upload = {
          f <- input$file
          if (is.null(f)) return(NULL)
          list(name = f$name, preset = NULL, file = f$datapath)
        },
        manual = list(name = "Entered by hand", preset = NULL, file = NULL)
      )
    })

    read_yaml_safe <- function(path, label) {
      if (is.null(path) || !nzchar(path)) return(NULL)
      tryCatch(
        yaml::read_yaml(path),
        error = function(e) {
          notify(paste("Could not read", label, ":", conditionMessage(e)), "error")
          NULL
        }
      )
    }

    # The logger's heat pulse duration replaces a preset's, so the form starts
    # at the value sapflow() will use and an edit keeps it.
    with_logger_duration <- function(cfg) {
      d <- device_pulse_duration()
      if (is.null(cfg) || is.null(d)) return(cfg)
      if (!is.list(cfg$probe)) cfg$probe <- list()
      cfg$probe$heat_pulse_duration <- d
      cfg
    }

    base_cfg <- shiny::reactive({
      b <- base()
      if (is.null(b)) return(NULL)
      if (identical(settings_source(), "manual")) {
        presets <- sapfluxr::list_presets("probe")
        sym_idx <- which(presets$name == "symmetrical")
        sym_file <- if (length(sym_idx) > 0) presets$file[sym_idx[1]] else presets$file[1]
        cfg <- read_yaml_safe(sym_file, "symmetrical preset")
        if (is.null(cfg)) return(NULL)
        if (!is.list(cfg$metadata)) cfg$metadata <- list()
        cfg$metadata$config_name <- "Probe entered by hand"
        return(with_logger_duration(cfg))
      }
      cfg <- read_yaml_safe(b$file, b$name)
      if (identical(settings_source(), "upload")) cfg else with_logger_duration(cfg)
    })

    fill_form <- function(cfg) {
      vals <- settings_form_values(cfg, fields)
      for (i in seq_len(nrow(fields))) {
        f <- fields[i, ]
        if (f$type == "num") {
          shiny::updateNumericInput(session, f$id, value = vals[[f$id]])
        } else {
          shiny::updateTextInput(session, f$id, value = vals[[f$id]])
        }
      }
    }

    shiny::observeEvent(base_cfg(), fill_form(base_cfg()), ignoreNULL = FALSE)

    output$note <- shiny::renderUI({
      d <- device_pulse_duration()
      duration_note <- if (!is.null(d)) {
        help_text(if (identical(settings_source(), "upload")) {
          paste0("The logger file records a ", format(d), " s heat pulse; the YAML file's ",
                 "value is used.")
        } else {
          paste0("Heat pulse duration ", format(d), " s, from the logger file.")
        })
      }
      shiny::tagList(probe_source_note(), duration_note)
    })

    probe_source_note <- function() {
      if (identical(settings_source(), "device")) {
        b <- base()
        if (is.null(b)) {
          return(shiny::p(
            class = "warning-message",
            "The logger file doesn't name a probe. Choose a preset or a YAML file."
          ))
        }
        return(help_text(paste0("Using probe preset from the logger file: ", b$name, ".")))
      }
      NULL
    }

    current <- shiny::reactive({
      b <- base()
      cfg <- base_cfg()
      if (is.null(b) || is.null(cfg)) return(NULL)
      values <- lapply(stats::setNames(fields$id, fields$id), function(k) input[[k]])
      res <- apply_settings_form(cfg, values, fields)
      edited <- identical(settings_source(), "manual") || isTRUE(res$edited)
      list(
        cfg = res$cfg,
        name = b$name,
        preset = b$preset,
        file = b$file,
        edited = edited
      )
    })

    # Say straight away when the wound correction has no coefficients for the
    # probe, so they can be made before the analysis reaches that step.
    output$wound_note <- shiny::renderUI({
      cur <- current()
      if (is.null(cur)) NULL else probe_wound_note(cur$cfg$probe)
    })

    output$edited_note <- shiny::renderUI({
      cur <- current()
      if (is.null(cur) || !isTRUE(cur$edited)) return(NULL)
      shiny::div(
        style = paste(
          "padding: 8px 12px; border-radius: 4px; margin-top: 10px;",
          "background: #d9edf7; color: #31708f;"
        ),
        shiny::icon("info-circle"),
        " Edited in the app: the analysis uses these settings, saved with the script download."
      )
    })

    output$download <- shiny::downloadHandler(
      filename = function() {
        name <- text_or_null(input$filename) %||% "probe_settings.yaml"
        if (!grepl("\\.ya?ml$", name, ignore.case = TRUE)) {
          name <- paste0(name, ".yaml")
        }
        name
      },
      content = function(file) {
        cur <- current()
        if (is.null(cur)) {
          notify("Choose probe settings before downloading.", "warning")
          return(invisible(NULL))
        }
        cfg <- cur$cfg
        if (!is.list(cfg$metadata)) cfg$metadata <- list()
        cfg$metadata$created_date <- format(Sys.Date(), "%Y-%m-%d")
        yaml::write_yaml(cfg, file)
      }
    )

    mod_probe_diagram_server(
      "diagram",
      probe_cfg = shiny::reactive({
        cur <- current()
        if (is.null(cur)) NULL else cur$cfg
      }),
      wood_cfg = wood_cfg
    )

    current
  })
}
