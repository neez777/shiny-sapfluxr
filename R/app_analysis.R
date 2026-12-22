# The analysis: one sapflow object built from the imported data, the site,
# the tree name and the probe and wood settings.
#
# There is no page for creating it. Until the first processing step runs, the
# analysis is rebuilt whenever the data or settings change, so the processing
# pages always show the current inputs. Once a step has run, a change marks it
# out of date: a banner offers to start again, and running a step asks first,
# because starting again removes the steps run so far.
#
# Settings edited in the app are written to YAML files in the session folder,
# so sapflow() records a file name that the exported script can read (the
# files are in the script download).

#' The probe or wood argument for sapflow()
#'
#' A preset used unchanged is passed by name. A YAML file used unchanged is
#' copied into the session folder under its own name. Edited settings, or
#' settings entered by hand, are written to `<tree>_<what>.yaml` there.
#'
#' @param setting `NULL` or the list returned by `mod_probe_server()` or
#'   `mod_wood_server()`: `cfg`, `name`, `preset`, `file`, `edited`.
#' @param what `"probe"` or `"wood"`.
#' @param tree_id Tree name, used in the file name of edited settings.
#' @param dir The session folder.
#' @return A preset name, a file path, or `NULL`.
#' @keywords internal
#' @noRd
settings_file_arg <- function(setting, what, tree_id, dir = session_dir()) {
  if (is.null(setting) || is.null(setting$cfg)) return(NULL)
  if (!isTRUE(setting$edited)) {
    if (!is.null(setting$preset)) return(setting$preset)
    if (!is.null(setting$file)) {
      path <- file.path(dir, basename(setting$name))
      file.copy(setting$file, path, overwrite = TRUE)
      return(path)
    }
  }
  cfg <- setting$cfg
  if (what == "wood") cfg$derived_properties <- NULL
  name <- cfg$metadata$config_name %||% what
  if (!grepl("(edited in the app)", name, fixed = TRUE) && !grepl("by hand", name, fixed = TRUE)) {
    cfg$metadata$config_name <- paste0(name, " (edited in the app)")
  }
  path <- file.path(dir, paste0(make_file_stem(tree_id), "_", what, ".yaml"))
  yaml::write_yaml(cfg, path)
  path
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
      probe = settings_file_arg(p, "probe", tree, dir),
      wood = settings_file_arg(shiny::isolate(wood()), "wood", tree, dir),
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
