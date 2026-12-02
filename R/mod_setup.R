# Setup: the probe and wood settings, then the analysis object itself.
#
# Probe and wood settings come from a preset, a YAML file (including the tree
# YAML from the Site page) or the logger file, and can be edited here. Edited
# settings are written to YAML files in the session folder, so sapflow()
# records a file name that the exported script can read (the files are in the
# script download).

#' Editable probe and wood fields
#'
#' @param what `"probe"` or `"wood"`.
#' @return Data frame with `id`, `section`, `key`, `label` and `type`
#'   (`"num"` or `"text"`).
#' @keywords internal
#' @noRd
setup_fields <- function(what) {
  if (what == "probe") {
    return(data.frame(
      id = c("upstream_distance", "downstream_distance", "length", "outer_sensor",
             "inner_sensor", "spacer_thickness", "heat_pulse_duration"),
      section = "probe",
      key = c("upstream_distance", "downstream_distance", "length", "outer_sensor",
              "inner_sensor", "spacer_thickness", "heat_pulse_duration"),
      label = c("Upstream needle distance (mm)", "Downstream needle distance (mm)",
                "Needle length (mm)", "Outer sensor, distance from the tip (mm)",
                "Inner sensor, distance from the tip (mm)", "Spacer thickness (mm)",
                "Heat pulse duration (s)"),
      type = "num", stringsAsFactors = FALSE
    ))
  }
  data.frame(
    id = c("species", "thermal_diffusivity", "density_dry", "fresh_weight", "dry_weight",
           "fresh_volume", "dbh", "bark_thickness_dbh", "bark_thickness_probe",
           "sapwood_thickness", "sapwood_area", "drill_bit", "wound_addition",
           "initial_date", "final_date", "final_diameter"),
    section = c("wood_property", "wood_constants", rep("wood_measurements", 4),
                rep("tree_measurements", 5), rep("wound_correction", 5)),
    key = c("species", "thermal_diffusivity_default_cm2_s", "density_dry_kg_m3",
            "fresh_weight_g", "dry_weight_g", "fresh_volume_cm3", "dbh",
            "bark_thickness_dbh", "bark_thickness_probe", "sapwood_thickness",
            "sapwood_area", "drill_bit_diameter_mm", "wound_addition_mm",
            "initial_date", "final_date", "final_diameter_mm"),
    label = c("Species", "Default thermal diffusivity k (cm2/s)", "Dry wood density (kg/m3)",
              "Core fresh weight (g)", "Core dry weight (g)", "Core fresh volume (cm3)",
              "DBH (cm)", "Bark thickness at DBH (cm)", "Bark left at the probe (cm)",
              "Sapwood thickness (cm)", "Sapwood area (cm2, optional)",
              "Drill bit diameter (mm)", "Wound addition (mm)",
              "Installed (YYYY-MM-DD)", "Removed or last checked (YYYY-MM-DD)",
              "Final wound diameter (mm)"),
    type = c("text", rep("num", 12), "text", "text", "num"),
    stringsAsFactors = FALSE
  )
}

#' Read a field value from a settings list
#'
#' @param cfg Settings list (read from YAML).
#' @param row One row of `setup_fields()`.
#' @return Numeric or character scalar, `NA` when absent.
#' @keywords internal
#' @noRd
field_value <- function(cfg, row) {
  v <- cfg[[row$section]][[row$key]]
  if (row$type == "num") {
    if (is.null(v) || length(v) == 0) NA_real_ else suppressWarnings(as.numeric(v[1]))
  } else {
    if (is.null(v) || length(v) == 0) "" else as.character(v[1])
  }
}

#' Form inputs for the editable fields
#'
#' @param ns Namespace function.
#' @param what `"probe"` or `"wood"`.
#' @return Tag list.
#' @keywords internal
#' @noRd
setup_form <- function(ns, what) {
  fields <- setup_fields(what)
  inputs <- lapply(seq_len(nrow(fields)), function(i) {
    f <- fields[i, ]
    id <- ns(paste0(what, "_", f$id))
    if (f$type == "num") shiny::numericInput(id, f$label, value = NA) else
      shiny::textInput(id, f$label)
  })
  half <- ceiling(length(inputs) / 2)
  shiny::fluidRow(shiny::column(6, inputs[seq_len(half)]),
                  shiny::column(6, inputs[-seq_len(half)]))
}

#' Setup page UI
#'
#' @param id Module id.
#' @return UI.
#' @keywords internal
#' @noRd
mod_setup_ui <- function(id) {
  ns <- shiny::NS(id)
  probe_presets <- sapfluxr::list_presets("probe")
  wood_presets <- sapfluxr::list_presets("wood")

  shiny::fluidRow(
    shiny::column(
      6,
      shinydashboard::box(
        width = NULL, title = "Probe", status = "primary", solidHeader = TRUE,
        shiny::radioButtons(ns("probe_source"), "Probe settings from",
                            c("A preset" = "preset", "A YAML file" = "upload",
                              "The logger file" = "device"), inline = TRUE),
        shiny::conditionalPanel(
          "input.probe_source == 'preset'", ns = ns,
          shiny::selectInput(ns("probe_preset"), NULL,
                             choices = stats::setNames(probe_presets$name,
                                                       paste0(probe_presets$name, ": ", probe_presets$description)),
                             selected = "symmetrical")
        ),
        shiny::conditionalPanel(
          "input.probe_source == 'upload'", ns = ns,
          shiny::fileInput(ns("probe_file"), NULL, accept = c(".yml", ".yaml"))
        ),
        shiny::uiOutput(ns("probe_note")),
        shiny::tags$details(
          shiny::tags$summary("Check or edit the probe settings"),
          setup_form(ns, "probe")
        )
      ),
      shinydashboard::box(
        width = NULL, title = "Wood and tree", status = "primary", solidHeader = TRUE,
        shiny::radioButtons(ns("wood_source"), "Wood and tree settings from",
                            c("The tree YAML (Site page)" = "tree", "A preset" = "preset",
                              "A YAML file" = "upload", "None" = "none"), selected = "preset",
                            inline = TRUE),
        shiny::conditionalPanel(
          "input.wood_source == 'preset'", ns = ns,
          shiny::selectInput(ns("wood_preset"), NULL,
                             choices = stats::setNames(wood_presets$name,
                                                       paste0(wood_presets$name, ": ", wood_presets$description)))
        ),
        shiny::conditionalPanel(
          "input.wood_source == 'upload'", ns = ns,
          shiny::fileInput(ns("wood_file"), NULL, accept = c(".yml", ".yaml"))
        ),
        shiny::uiOutput(ns("wood_note")),
        shiny::tags$details(
          open = NA,
          shiny::tags$summary("Check or edit the wood and tree settings"),
          help_text("Sap flux density needs the wood density or core measurements;",
                    "whole-tree flow needs the DBH, bark and sapwood thickness."),
          setup_form(ns, "wood")
        )
      )
    ),
    shiny::column(
      6,
      shinydashboard::box(
        width = NULL, title = "Create the analysis", status = "success", solidHeader = TRUE,
        shiny::textInput(ns("tree_id"), "Tree name", value = "tree"),
        shiny::verbatimTextOutput(ns("inputs_summary")),
        shiny::uiOutput(ns("stale")),
        shiny::actionButton(ns("create"), "Create analysis", icon = shiny::icon("play"),
                            class = "btn-success", style = "width: 100%;")
      ),
      shinydashboard::box(
        width = NULL, title = "Analysis", status = "info", solidHeader = TRUE,
        shiny::verbatimTextOutput(ns("analysis"))
      )
    )
  )
}

#' Setup page server
#'
#' @param id Module id.
#' @param inputs Reactive list from the data input pages: `kind`
#'   (`"pulses"` or `"velocity"`), `data`, `device_probe`, `weather`, `series`.
#' @param site Reactive: the site from `mod_site_server()`.
#' @param tree_yaml Reactive: the tree YAML from `mod_site_server()`.
#' @param project The analysis `reactiveVal`.
#' @param demo Reactive: demo mode on.
#' @return `NULL`.
#' @keywords internal
#' @noRd
mod_setup_server <- function(id, inputs, site, tree_yaml, project, demo = shiny::reactive(FALSE)) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    input_version <- shiny::reactiveVal(0)
    created_version <- shiny::reactiveVal(NULL)

    shiny::observeEvent(inputs(), input_version(input_version() + 1))

    # A tree YAML on the Site page becomes the default wood source.
    shiny::observeEvent(tree_yaml(), {
      if (!is.null(tree_yaml())) shiny::updateRadioButtons(session, "wood_source", selected = "tree")
    })
    # Logger velocities that name their probe: use it by default.
    shiny::observeEvent(inputs()$device_probe, {
      if (!is.null(inputs()$device_probe)) {
        shiny::updateRadioButtons(session, "probe_source", selected = "device")
      }
    })

    # Where each set of settings starts from ----------------------------------
    probe_base <- shiny::reactive({
      presets <- sapfluxr::list_presets("probe")
      switch(
        input$probe_source %||% "preset",
        preset = {
          shiny::req(input$probe_preset)
          list(name = input$probe_preset, preset = input$probe_preset,
               file = presets$file[presets$name == input$probe_preset])
        },
        device = {
          dev <- inputs()$device_probe
          if (is.null(dev) || !dev %in% presets$name) return(NULL)
          list(name = dev, preset = dev, file = presets$file[presets$name == dev])
        },
        upload = {
          shiny::req(input$probe_file)
          list(name = input$probe_file$name, preset = NULL, file = input$probe_file$datapath)
        }
      )
    })
    wood_base <- shiny::reactive({
      presets <- sapfluxr::list_presets("wood")
      switch(
        input$wood_source %||% "preset",
        none = NULL,
        tree = {
          ty <- tree_yaml()
          if (is.null(ty)) return(NULL)
          list(name = ty$name, preset = NULL, file = ty$path)
        },
        preset = {
          shiny::req(input$wood_preset)
          list(name = input$wood_preset, preset = input$wood_preset,
               file = presets$file[presets$name == input$wood_preset])
        },
        upload = {
          shiny::req(input$wood_file)
          list(name = input$wood_file$name, preset = NULL, file = input$wood_file$datapath)
        }
      )
    })
    read_cfg <- function(base) {
      if (is.null(base)) return(NULL)
      tryCatch(yaml::read_yaml(base$file), error = function(e) {
        notify(paste("Could not read", base$name, ":", conditionMessage(e)), "error")
        NULL
      })
    }
    probe_cfg <- shiny::reactive(read_cfg(probe_base()))
    wood_cfg <- shiny::reactive(read_cfg(wood_base()))

    fill_form <- function(what, cfg) {
      fields <- setup_fields(what)
      for (i in seq_len(nrow(fields))) {
        f <- fields[i, ]
        id <- paste0(what, "_", f$id)
        value <- if (is.null(cfg)) (if (f$type == "num") NA else "") else field_value(cfg, f)
        if (f$type == "num") shiny::updateNumericInput(session, id, value = value) else
          shiny::updateTextInput(session, id, value = value)
      }
    }
    shiny::observeEvent(probe_cfg(), fill_form("probe", probe_cfg()), ignoreNULL = FALSE)
    shiny::observeEvent(wood_cfg(), fill_form("wood", wood_cfg()), ignoreNULL = FALSE)

    output$probe_note <- shiny::renderUI({
      if (identical(input$probe_source, "device") && is.null(probe_base())) {
        return(shiny::p(class = "warning-message",
                        "The logger file doesn't name a probe. Choose a preset or a YAML file."))
      }
      NULL
    })
    output$wood_note <- shiny::renderUI({
      if (identical(input$wood_source, "tree") && is.null(tree_yaml())) {
        return(shiny::p(class = "warning-message", "No tree YAML was loaded on the Site page."))
      }
      if (identical(input$wood_source, "none")) {
        return(help_text("Without wood properties the analysis stops at velocity: sap flux density needs them."))
      }
      NULL
    })

    # Settings as sapflow() arguments -----------------------------------------
    form_edits <- function(what, cfg) {
      fields <- setup_fields(what)
      changed <- FALSE
      for (i in seq_len(nrow(fields))) {
        f <- fields[i, ]
        value <- input[[paste0(what, "_", f$id)]]
        # A field the browser never filled in has not been edited.
        if (is.null(value)) next
        base <- field_value(cfg, f)
        if (f$type == "num") {
          value <- if (is.null(value) || length(value) == 0) NA_real_ else as.numeric(value)
          same <- (is.na(value) && is.na(base)) || isTRUE(all.equal(value, base))
          if (!same) {
            cfg[[f$section]][[f$key]] <- if (is.na(value)) NULL else value
            changed <- TRUE
          }
        } else {
          value <- trimws(value %||% "")
          if (!identical(value, base)) {
            cfg[[f$section]][[f$key]] <- if (nzchar(value)) value else NULL
            changed <- TRUE
          }
        }
      }
      list(cfg = cfg, changed = changed)
    }

    settings_arg <- function(what, base, cfg, tree_id) {
      if (is.null(base) || is.null(cfg)) return(NULL)
      edits <- form_edits(what, cfg)
      dir <- session_dir(session)
      if (!edits$changed) {
        if (!is.null(base$preset)) return(base$preset)
        path <- file.path(dir, base$name)
        file.copy(base$file, path, overwrite = TRUE)
        return(path)
      }
      out <- edits$cfg
      if (what == "wood") out$derived_properties <- NULL
      out$metadata$config_name <- paste0(out$metadata$config_name %||% what, " (edited in the app)")
      path <- file.path(dir, paste0(make_file_stem(tree_id), "_", what, ".yml"))
      yaml::write_yaml(out, path)
      path
    }

    create <- function() {
      inp <- inputs()
      if (is.null(inp$data)) {
        notify("Load heat pulse data on the Heat pulse data page first.", "warning")
        return()
      }
      tree_id <- text_or_null(input$tree_id) %||% "tree"
      probe <- settings_arg("probe", probe_base(), probe_cfg(), tree_id)
      wood <- settings_arg("wood", wood_base(), wood_cfg(), tree_id)
      s <- site()
      args <- list(
        probe = probe, wood = wood,
        site = if (!is.null(s)) list(latitude = s$latitude, longitude = s$longitude, tz = s$tz),
        tree_id = tree_id,
        weather = inp$weather, series = inp$series
      )
      args[[if (identical(inp$kind, "pulses")) "pulses" else "velocity"]] <- inp$data
      args <- args[!vapply(args, is.null, logical(1))]
      result <- shiny::withProgress(message = "Creating the analysis", value = 0.5,
                                    capture_conditions(function() do.call(sapfluxr::sapflow, args)))
      if (!report_conditions(result, success = "Analysis created.")) return()
      project(result$value)
      created_version(input_version())
    }

    shiny::observeEvent(input$create, {
      x <- project()
      if (!is.null(x) && length(x$history) > 1) {
        shiny::showModal(shiny::modalDialog(
          title = "Replace the analysis?",
          sprintf("The current analysis has %d processing steps. Creating it again starts from scratch.",
                  length(x$history) - 1),
          footer = shiny::tagList(
            shiny::modalButton("Cancel"),
            shiny::actionButton(ns("create_confirm"), "Create again", class = "btn-danger")
          )
        ))
      } else {
        create()
      }
    })
    shiny::observeEvent(input$create_confirm, {
      shiny::removeModal()
      create()
    })

    output$inputs_summary <- shiny::renderText({
      inp <- inputs()
      s <- site()
      kind <- if (is.null(inp$data)) "not loaded" else if (identical(inp$kind, "pulses"))
        "raw temperature traces" else "logger velocities"
      days <- inp$days
      paste(c(
        paste("Heat pulse data:", kind),
        paste("Weather:", if (is.null(inp$weather)) "none" else paste(nrow(inp$weather), "rows")),
        paste("Other series:", if (is.null(inp$series)) "none" else
          paste(unique(inp$series$variable), collapse = ", ")),
        paste("Site:", if (is.null(s)) "not set (times kept as read)" else s$tz),
        paste("Days:", if (is.null(days)) "all" else sprintf("%d trimmed days", length(days)))
      ), collapse = "\n")
    })

    output$stale <- shiny::renderUI({
      if (is.null(project()) || is.null(created_version())) return(NULL)
      if (identical(created_version(), input_version())) return(NULL)
      shiny::div(
        style = "padding: 8px 12px; background: #fcf8e3; border-radius: 4px; color: #8a6d3b; margin-bottom: 10px;",
        shiny::icon("exclamation-triangle"),
        " The data have changed since the analysis was created. Create it again to use them."
      )
    })

    output$analysis <- shiny::renderText({
      x <- project()
      if (is.null(x)) return("No analysis yet.")
      paste(utils::capture.output(print(x)), collapse = "\n")
    })

    invisible(NULL)
  })
}
