# The analysis: one sapflow object built from the imported data, the site,
# the tree name and the probe and wood settings.
#
# There is no page for creating it. Until the first processing step runs, the
# analysis is rebuilt whenever the data or settings change, so the processing
# pages always show the current inputs. Once a step has run, a change marks it
# out of date: a banner offers to start again, and running a step asks first,
# because starting again removes the steps run so far.
#
# Settings edited in the app are loaded as the original preset or file with the
# changes listed, so the exported script shows what was changed. The original
# file is copied to the session folder and goes in the script download.

#' The probe or wood argument for sapflow()
#'
#' A preset used unchanged is passed by name. A YAML file used unchanged is
#' copied into the session folder under its own name. Settings edited in the app
#' are loaded from the same preset or file with the changes given to the loader,
#' so the script names the original and lists what was changed. Settings entered
#' by hand have no original: they are written to `<tree>_<what>.yaml` there, and
#' so are edits the loader can't reproduce exactly.
#'
#' @param setting `NULL` or the list returned by `mod_probe_server()` or
#'   `mod_wood_server()`: `cfg`, `name`, `preset`, `file`, `edited`.
#' @param what `"probe"` or `"wood"`.
#' @param tree_id Tree name, used in the file name of settings entered by hand.
#' @param dir The session folder.
#' @return A preset name, a file path, a probe or wood object, or `NULL`.
#' @keywords internal
#' @noRd
settings_arg <- function(setting, what, tree_id, dir = session_dir()) {
  if (is.null(setting) || is.null(setting$cfg)) return(NULL)
  source <- setting$preset
  if (is.null(source) && !is.null(setting$file)) {
    source <- file.path(dir, basename(setting$name))
    file.copy(setting$file, source, overwrite = TRUE)
  }
  if (!isTRUE(setting$edited) && !is.null(source)) return(source)

  cfg <- setting$cfg
  if (what == "wood") cfg$derived_properties <- NULL
  if (!is.null(source)) {
    edited <- load_edited_settings(source, setting$file, cfg, what)
    if (!is.null(edited)) return(edited)
  }

  name <- cfg$metadata$config_name %||% what
  if (!grepl("(edited in the app)", name, fixed = TRUE) && !grepl("by hand", name, fixed = TRUE)) {
    cfg$metadata$config_name <- paste0(name, " (edited in the app)")
  }
  path <- file.path(dir, paste0(make_file_stem(tree_id), "_", what, ".yaml"))
  yaml::write_yaml(cfg, path)
  path
}

#' Load a preset or file with the changes made in the app
#'
#' The result is compared with the edited settings loaded in full, which is what
#' the page shows, and used only when the two agree.
#'
#' @param source Preset name or file path given to the loader.
#' @param file The preset's or file's YAML file.
#' @param cfg The edited settings.
#' @param what `"probe"` or `"wood"`.
#' @return A probe or wood object, or `NULL` when the changes can't be given to
#'   the loader.
#' @keywords internal
#' @noRd
load_edited_settings <- function(source, file, cfg, what) {
  loader <- if (what == "wood") sapfluxr::load_wood_properties else sapfluxr::load_probe_config
  original <- tryCatch(yaml::read_yaml(file), error = function(e) NULL)
  if (is.null(original)) return(NULL)
  changes <- settings_changed(original, cfg)
  if (is.null(changes)) return(NULL)

  args <- if (what == "wood") {
    tree <- names(changes$values)[changes$section == "tree_measurements"]
    list(overrides = changes$values[setdiff(names(changes$values), tree)],
         tree_overrides = changes$values[tree])
  } else {
    list(custom_params = changes$values)
  }
  args <- args[lengths(args) > 0]

  full <- tempfile(fileext = ".yaml")
  on.exit(unlink(full), add = TRUE)
  yaml::write_yaml(cfg, full)
  # sapflow() reports any problem with the settings; this only compares.
  tryCatch(suppressMessages(suppressWarnings({
    object <- do.call(loader, c(list(source), args))
    if (same_settings(object, loader(full), what)) object else NULL
  })), error = function(e) NULL)
}

#' Settings that differ between two settings lists
#'
#' @param original,edited Settings lists: sections, each holding settings.
#' @return List with `values` (named list of new values by setting name, `NULL`
#'   for one removed) and `section` (the section of each); `NULL` when a
#'   difference can't be put that way, because the same name changed in two
#'   sections.
#' @keywords internal
#' @noRd
settings_changed <- function(original, edited) {
  values <- list()
  sections <- character()
  # Calculated values, not settings.
  for (section in setdiff(union(names(original), names(edited)), "derived_properties")) {
    was <- as.list(original[[section]])
    now <- as.list(edited[[section]])
    for (key in setdiff(union(names(was), names(now)), "sapwood_area")) {
      if (same_value(was[[key]], now[[key]])) next
      if (key %in% names(values)) return(NULL)
      values[key] <- list(now[[key]])
      sections <- c(sections, section)
    }
  }
  list(values = values, section = sections)
}

#' Whether two settings have the same value
#'
#' @param a,b Values read from YAML or entered in the app. A whole number is
#'   the same as an integer.
#' @return `TRUE` or `FALSE`.
#' @keywords internal
#' @noRd
same_value <- function(a, b) {
  if (is.numeric(a) && is.numeric(b)) {
    return(length(a) == length(b) && isTRUE(all.equal(as.numeric(a), as.numeric(b))))
  }
  identical(a, b)
}

#' Whether two probe or wood objects hold the same settings
#'
#' @param a,b Objects of the same class.
#' @param what `"probe"` or `"wood"`.
#' @return `TRUE` or `FALSE`. The name is not compared; the presets' stored
#'   derived properties are rounded, so those are compared to 0.1%.
#' @keywords internal
#' @noRd
same_settings <- function(a, b, what) {
  tidy <- function(v) {
    if (!is.list(v)) return(if (is.integer(v)) as.numeric(v) else v)
    v <- lapply(v[!vapply(v, is.null, logical(1))], tidy)
    v[order(names(v) %||% seq_along(v))]
  }
  fields <- if (what == "wood") {
    c("site_location", "wood_measurements", "wood_constants", "wood_property",
      "tree_measurements", "wound_correction", "quality_thresholds")
  } else {
    c("config_type", "heater_position", "sensor_positions", "probe_diameter",
      "heat_pulse_duration", "compatible_methods", "method_priorities",
      "required_parameters")
  }
  same <- vapply(fields, function(f) isTRUE(all.equal(tidy(a[[f]]), tidy(b[[f]]))), logical(1))
  if (what == "probe") {
    return(all(same) && isTRUE(all.equal(tidy(a$yaml_data$probe), tidy(b$yaml_data$probe))))
  }
  # What later steps read; the full object also keeps intermediate values.
  used <- c("sap_flux_conversion_factor", "thermal_diffusivity_actual_cm2_s",
            "thermal_diffusivity_correction_factor", "mc_kg_kg", "rho_dw_kg_m3",
            "rho_fw_kg_m3", "sapwood_area_cm2")
  all(same) && isTRUE(all.equal(tidy(a$derived_properties[used]),
                                tidy(b$derived_properties[used]), tolerance = 1e-3))
}

#' Number of processing steps run on an analysis
#'
#' @param x A `sapflow` object or `NULL`.
#' @return Integer: history entries after the `sapflow()` call.
#' @keywords internal
#' @noRd
analysis_steps_run <- function(x) {
  if (is.null(x)) return(0L)
  max(0L, length(x$history) - 1L)
}

#' Keep the analysis in step with the data and settings
#'
#' Called once from `app_server()`. It registers itself in
#' `session$userData$analysis`, which `run_step()` uses before every step.
#'
#' @param input The app's `input`.
#' @param output The app's `output`; fills `analysis_banner`.
#' @param session The app's session.
#' @param inputs Reactive list from the data input pages: `kind`
#'   (`"pulses"` or `"velocity"`), `data`, `weather`, `series`, `days`.
#' @param site Reactive: the site from `mod_site_server()`.
#' @param tree_id Reactive: the tree name.
#' @param probe,wood Reactives from `mod_probe_server()` and `mod_wood_server()`.
#' @param project The analysis `reactiveVal`.
#' @return List with `stale` (reactive) and `build` (function), invisibly.
#' @keywords internal
#' @noRd
analysis_manager <- function(input, output, session, inputs, site, tree_id,
                             probe, wood, project) {
  version <- shiny::reactiveVal(0L)       # bumped on every input change
  built_version <- shiny::reactiveVal(NULL)
  kept_version <- shiny::reactiveVal(NULL) # "keep the current analysis" chosen
  build_error <- shiny::reactiveVal(NULL)
  pending <- new.env(parent = emptyenv())  # the step waiting on the dialog
  last_warnings <- character()

  # Build the sapflow object from the current inputs. `quiet` builds (the
  # automatic ones) only report errors and new warnings.
  build <- function(quiet = FALSE) {
    inp <- shiny::isolate(inputs())
    p <- shiny::isolate(probe())
    if (is.null(inp$data) || is.null(p)) {
      project(NULL)
      built_version(NULL)
      build_error(NULL)
      return(FALSE)
    }
    tree <- text_or_null(shiny::isolate(tree_id())) %||% "tree"
    dir <- session_dir(session)
    s <- shiny::isolate(site())
    args <- list(
      probe = settings_arg(p, "probe", tree, dir),
      wood = settings_arg(shiny::isolate(wood()), "wood", tree, dir),
      site = if (!is.null(s)) list(latitude = s$latitude, longitude = s$longitude, tz = s$tz),
      tree_id = tree,
      weather = inp$weather, series = inp$series
    )
    args[[if (identical(inp$kind, "pulses")) "pulses" else "velocity"]] <- inp$data
    args <- args[!vapply(args, is.null, logical(1))]
    result <- capture_conditions(function() do.call(sapfluxr::sapflow, args))

    if (!is.null(result$error)) {
      project(NULL)
      built_version(NULL)
      build_error(result$error)
      notify(paste("The analysis could not be set up:", result$error), "error")
      return(FALSE)
    }
    if (quiet) {
      for (w in setdiff(unique(result$warnings), last_warnings)) notify(w, "warning")
    } else {
      report_conditions(result)
    }
    last_warnings <<- unique(result$warnings)
    project(result$value)
    built_version(shiny::isolate(version()))
    kept_version(NULL)
    build_error(NULL)
    TRUE
  }

  # Follow the inputs while no processing step has run.
  shiny::observeEvent(list(inputs(), probe(), wood(), site(), tree_id()), {
    version(shiny::isolate(version()) + 1L)
    if (analysis_steps_run(shiny::isolate(project())) == 0L) build(quiet = TRUE)
  }, ignoreNULL = FALSE)

  stale <- shiny::reactive({
    x <- project()
    analysis_steps_run(x) > 0L && !identical(built_version(), version())
  })

  restart_dialog <- function(with_step) {
    n <- analysis_steps_run(shiny::isolate(project()))
    shiny::showModal(shiny::modalDialog(
      title = "Start the analysis again?",
      sprintf(paste(
        "The data or settings have changed since the analysis was started.",
        "Starting again uses the new ones and removes the processing done so far (%d %s)."
      ), n, if (n == 1) "step" else "steps"),
      if (with_step) shiny::p(style = "margin-top: 10px;",
        "Or keep the current analysis and carry on with the earlier data and settings."),
      footer = shiny::tagList(
        if (with_step) shiny::actionButton("analysis_keep", "Keep the current analysis")
        else shiny::modalButton("Cancel"),
        shiny::actionButton("analysis_restart", "Start again", class = "btn-danger")
      )
    ))
  }

  # Called by run_step() with the step to run.
  ensure <- function(go, fn) {
    if (is.null(shiny::isolate(project()))) {
      inp <- shiny::isolate(inputs())
      if (is.null(inp$data)) {
        notify("Load the heat pulse data first.", "warning")
      } else if (is.null(shiny::isolate(probe()))) {
        notify("Choose the probe on the Probe page first.", "warning")
      } else if (!build(quiet = FALSE)) {
        return(invisible(NULL))
      } else {
        go()
      }
      return(invisible(NULL))
    }
    if (shiny::isolate(stale()) &&
        !identical(shiny::isolate(kept_version()), shiny::isolate(version()))) {
      pending$go <- go
      pending$fn <- fn
      restart_dialog(with_step = TRUE)
      return(invisible(NULL))
    }
    go()
    invisible(NULL)
  }

  take_pending <- function() {
    p <- list(go = pending$go, fn = pending$fn)
    pending$go <- NULL
    pending$fn <- NULL
    p
  }

  shiny::observeEvent(input$analysis_restart_banner, restart_dialog(with_step = FALSE))

  shiny::observeEvent(input$analysis_restart, {
    shiny::removeModal()
    p <- take_pending()
    if (!build(quiet = FALSE)) return()
    if (is.null(p$go)) {
      notify("Started the analysis again with the new data and settings.", "message", duration = 5)
      return()
    }
    st <- analysis_status(shiny::isolate(project()))
    if (!is.null(st) && any(st$step == p$fn & st$ready)) {
      p$go()
    } else {
      notify(paste("Started the analysis again with the new data and settings.",
                   "Run the steps again from the Velocity page."), "message")
    }
  })

  shiny::observeEvent(input$analysis_keep, {
    shiny::removeModal()
    kept_version(shiny::isolate(version()))
    p <- take_pending()
    if (!is.null(p$go)) p$go()
  })

  output$analysis_banner <- shiny::renderUI({
    box_style <- "padding: 8px 12px; border-radius: 4px; margin-bottom: 12px;"
    if (!is.null(build_error()) && is.null(project())) {
      return(shiny::div(
        style = paste(box_style, "background: #f2dede; color: #a94442;"),
        shiny::icon("ban"), " The analysis could not be set up: ", build_error()
      ))
    }
    if (!stale()) return(NULL)
    shiny::div(
      style = paste(box_style, "background: #fcf8e3; color: #8a6d3b;"),
      shiny::icon("exclamation-triangle"),
      paste(" The data or settings have changed since the analysis was started,",
            "so the processing steps run so far used the earlier ones. "),
      shiny::actionLink("analysis_restart_banner", "Start again with the new data and settings")
    )
  })

  session$userData$analysis <- list(ensure = ensure)
  invisible(list(stale = stale, build = build))
}
