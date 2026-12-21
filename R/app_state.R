# Running sapfluxr steps from the app.
#
# The app holds one sapflow object in a reactiveVal (`project`). Every page
# changes it through run_step(), which calls the exported sapfluxr step,
# reports its messages and warnings, and leaves the object unchanged when the
# step fails. The analysis history inside the object drives the exported
# script, so the app never writes code itself.

#' Run an expression and collect its messages, warnings and error
#'
#' @param fun A function of no arguments.
#' @return List with `value` (the result, or `NULL` on error), `messages`,
#'   `warnings` (character vectors) and `error` (message or `NULL`).
#' @keywords internal
#' @noRd
capture_conditions <- function(fun) {
  messages <- character()
  warnings <- character()
  value <- withCallingHandlers(
    tryCatch(fun(), error = function(e) e),
    message = function(m) {
      messages <<- c(messages, trimws(conditionMessage(m)))
      invokeRestart("muffleMessage")
    },
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  if (inherits(value, "error")) {
    return(list(value = NULL, messages = messages, warnings = warnings,
                error = conditionMessage(value)))
  }
  list(value = value, messages = messages, warnings = warnings, error = NULL)
}

#' Show the messages, warnings and error from capture_conditions()
#'
#' @param result Output of `capture_conditions()`.
#' @param success Optional text to show when there was no error.
#' @return `TRUE` when there was no error, invisibly.
#' @keywords internal
#' @noRd
report_conditions <- function(result, success = NULL) {
  if (!is.null(result$error)) {
    notify(result$error, "error")
    return(invisible(FALSE))
  }
  for (w in unique(result$warnings)) notify(w, "warning")
  for (m in unique(result$messages)) notify(m, "message")
  if (!is.null(success)) notify(success, "message", duration = 4)
  invisible(TRUE)
}

#' Show a notification
#'
#' Line breaks in the text are kept. Errors stay until closed; other
#' notifications close after `duration` seconds.
#'
#' @param text Message text.
#' @param type `"message"`, `"warning"` or `"error"`.
#' @param duration Seconds before closing; ignored for errors.
#' @return `NULL`, invisibly.
#' @keywords internal
#' @noRd
notify <- function(text, type = c("message", "warning", "error"), duration = 10) {
  type <- match.arg(type)
  if (is.null(shiny::getDefaultReactiveDomain())) return(invisible(NULL))
  shiny::showNotification(
    shiny::div(style = "white-space: pre-line;", paste(text, collapse = "\n")),
    type = type,
    duration = if (type == "error") NULL else duration
  )
  invisible(NULL)
}

#' Apply a sapfluxr step to the analysis
#'
#' In the app, the analysis manager (`analysis_manager()`) is asked first: it
#' builds the analysis if needed, and asks before running a step on an
#' analysis whose data or settings have since changed.
#'
#' @param project A `reactiveVal` holding the `sapflow` object.
#' @param fn Name of an exported sapfluxr step, for example `"correct_spacing"`.
#' @param args Named list of arguments after the object. `NULL` entries are
#'   dropped so the step uses its defaults.
#' @param label Progress label shown while the step runs.
#' @param then Optional function with no arguments, called once the step has
#'   run and replaced the object (also after a dialog), for a step that
#'   follows it, such as the totals after the whole-tree flow.
#' @return Without the manager (outside the app), `TRUE` when the step ran and
#'   the object was replaced, `FALSE` otherwise, invisibly. With it, `NULL`:
#'   the step may wait on a dialog.
#' @keywords internal
#' @noRd
run_step <- function(project, fn, args = list(), label = NULL, then = NULL) {
  step_fn <- getExportedValue("sapfluxr", fn)
  args <- args[!vapply(args, is.null, logical(1))]

  go <- function() {
    x <- shiny::isolate(project())
    if (is.null(x)) {
      notify("Load the heat pulse data and choose the probe first.", "warning")
      return(invisible(FALSE))
    }
    run <- function() do.call(step_fn, c(list(x), args), quote = TRUE)
    message <- label %||% paste0("Running ", fn, "()")
    result <- if (is.null(shiny::getDefaultReactiveDomain())) {
      capture_conditions(run)
    } else if (fn %in% steps_with_progress()) {
      # The step reports its progress (through progressr) as it goes.
      # progressr is off by default when R is not interactive, as under a
      # Shiny server, so it is switched on for the step.
      old <- options(progressr.enable = TRUE)
      on.exit(options(old), add = TRUE)
      progressr::withProgressShiny(capture_conditions(run), message = message,
                                   value = 0)
    } else {
      shiny::withProgress(message = message, value = 0.5, capture_conditions(run))
    }
    ok <- report_conditions(result)
    if (ok) project(result$value)
    if (ok && is.function(then)) then()
    invisible(ok)
  }

  domain <- shiny::getDefaultReactiveDomain()
  manager <- if (!is.null(domain)) domain$userData$analysis
  if (is.null(manager)) return(go())
  manager$ensure(go, fn)
}

#' Pipeline status of the analysis, or NULL before it exists
#'
#' @param x A `sapflow` object or `NULL`.
#' @return The tibble from `sapfluxr::pipeline_status()`, or `NULL`.
#' @keywords internal
#' @noRd
analysis_status <- function(x) {
  if (is.null(x)) return(NULL)
  sapfluxr::pipeline_status(x)
}

#' Status of one step
#'
#' @param status Output of `analysis_status()` or `NULL`.
#' @param step Step name.
#' @return List with `state` (`"no_analysis"`, `"done"`, `"ready"` or
#'   `"blocked"`) and `reason`.
#' @keywords internal
#' @noRd
step_state <- function(status, step) {
  if (is.null(status)) return(list(state = "no_analysis", reason = ""))
  row <- status[status$step == step, , drop = FALSE]
  if (nrow(row) == 0) return(list(state = "blocked", reason = "unknown step"))
  if (row$done) return(list(state = "done", reason = ""))
  if (row$ready) return(list(state = "ready", reason = ""))
  list(state = "blocked", reason = row$reason)
}

#' Velocity methods and sensors present in the analysis
#'
#' @param x A `sapflow` object or `NULL`.
#' @return List with `methods` and `sensors` (character vectors).
#' @keywords internal
#' @noRd
analysis_methods <- function(x) {
  v <- if (is.null(x)) NULL else x$velocity
  if (is.null(v)) return(list(methods = character(), sensors = character()))
  list(methods = sort(unique(v$method)), sensors = unique(v$sensor_position))
}

#' Whether the velocities carry a pre-pulse temperature
#'
#' Sap flux density can evaluate Z for each pulse only from
#' `prepulse_temp_c`, which some imported velocity files lack.
#'
#' @param x A `sapflow` object or `NULL`.
#' @return `NA` when there are no velocities yet, else `TRUE` when any
#'   velocity has a pre-pulse temperature.
#' @keywords internal
#' @noRd
has_prepulse_temperature <- function(x) {
  if (is.null(x) || is.null(x$velocity)) return(NA)
  v <- x$velocity
  "prepulse_temp_c" %in% names(v) && any(is.finite(v$prepulse_temp_c))
}

#' Methods offered for water use and on the Explore page
#'
#' The velocity methods, with sDMA first when [sapfluxr::apply_sdma()] has
#' been applied: sap flux density then carries it as a method of its own.
#'
#' @param x A `sapflow` object or `NULL`.
#' @return Named character vector (labels are names, methods are values).
#' @keywords internal
#' @noRd
flux_method_choices <- function(x) {
  methods <- analysis_methods(x)$methods
  out <- stats::setNames(methods, methods)
  v <- if (is.null(x)) NULL else x$velocity
  if (!is.null(v) && "vh_sdma_cm_hr" %in% names(v) && any(!is.na(v$vh_sdma_cm_hr))) {
    secondary <- x$tree$sdma$secondary
    label <- if (is.null(secondary)) "sDMA" else sprintf("sDMA (HRM + %s)", secondary)
    out <- c(stats::setNames("sDMA", label), out)
  }
  out
}

#' Arguments a step was last run with
#'
#' @param x A `sapflow` object or `NULL`.
#' @param step Step name.
#' @return Named list, or `NULL` when the step has not run.
#' @keywords internal
#' @noRd
step_args <- function(x, step) {
  if (is.null(x)) return(NULL)
  hits <- Filter(function(e) identical(e$step, step), x$history)
  if (length(hits) == 0) return(NULL)
  hits[[length(hits)]]$args
}

#' Steps that report their progress
#'
#' These sapfluxr steps signal progress through progressr, so the app shows
#' a bar that fills as they run; other steps show a bar at half way.
#'
#' @return Character vector of step function names.
#' @keywords internal
#' @noRd
steps_with_progress <- function() {
  "calc_velocity"
}
