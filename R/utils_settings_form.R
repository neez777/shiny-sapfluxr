# Tree and probe settings pages: what both have in common.
#
# A page's settings are always what sapfluxr::load_tree() or load_probe() makes
# of the file, preset or list they came from, with the values changed on the
# page given as overrides. So the page, the analysis and the exported script
# use the same settings, and sapfluxr checks them.

#' Keep a settings file under its own name in the session folder
#'
#' The exported script names the file, and its download carries it.
#'
#' @param path Path of the uploaded or example file.
#' @param name Its original name.
#' @param dir The session folder.
#' @return Path of the copy.
#' @keywords internal
#' @noRd
keep_settings_file <- function(path, name, dir = session_dir()) {
  dest <- file.path(dir, basename(name))
  file.copy(path, dest, overwrite = TRUE)
  dest
}

#' Values for a settings form
#'
#' @param settings Tree or probe settings from sapfluxr, or `NULL`.
#' @param fields Data frame with columns `id` (the setting's name), `section`
#'   (`NA` for probe settings, which have none) and `type` (`"num"` or
#'   `"text"`).
#' @return Named list by `id`, with `NA` or `""` for a setting that isn't set.
#' @keywords internal
#' @noRd
settings_form_values <- function(settings, fields) {
  out <- lapply(seq_len(nrow(fields)), function(i) {
    section <- fields$section[i]
    values <- if (is.na(section)) settings else settings[[section]]
    value <- values[[fields$id[i]]]
    if (fields$type[i] == "num") {
      if (length(value) == 0) NA_real_ else as.numeric(value[1])
    } else {
      if (length(value) == 0) "" else format(value[1])
    }
  })
  stats::setNames(out, fields$id)
}

#' Settings changed in a form
#'
#' @param settings The settings the form started at.
#' @param values Named list or Shiny `input` with the form's values.
#' @param fields See `settings_form_values()`.
#' @return Named list for the loader's `overrides`: the new value of each
#'   changed setting, `NULL` for one that was emptied. An input the browser
#'   hasn't drawn yet (`NULL`) hasn't been changed.
#' @keywords internal
#' @noRd
settings_form_changes <- function(settings, values, fields) {
  was <- settings_form_values(settings, fields)
  changes <- list()
  for (i in seq_len(nrow(fields))) {
    id <- fields$id[i]
    value <- values[[id]]
    if (is.null(value)) next
    if (fields$type[i] == "num") {
      value <- num_or_null(value)
      old <- num_or_null(was[[id]])
      same <- if (is.null(value) || is.null(old)) {
        is.null(value) && is.null(old)
      } else {
        isTRUE(all.equal(value, old))
      }
    } else {
      value <- text_or_null(value)
      same <- identical(value, text_or_null(was[[id]]))
    }
    if (!same) changes[id] <- list(value)
  }
  changes
}

#' A page's settings: the ones it started from, with the changes made there
#'
#' @param base List with `name` (to show), `source` (preset name, path or list
#'   for the loader), `preset` (its name, or `NULL`) and optionally `start`
#'   (overrides that are not the user's changes, such as the heat pulse
#'   duration the logger recorded).
#' @param changes From `settings_form_changes()`.
#' @param loader `sapfluxr::load_tree` or `sapfluxr::load_probe`.
#' @return List with `settings` (`NULL` when they can't be used), `name`,
#'   `preset`, `edited`, `problem` (why they can't be used, or `NULL`) and
#'   `notes` (sapfluxr's warnings and messages about them).
#' @keywords internal
#' @noRd
page_settings <- function(base, changes, loader) {
  start <- base$start[setdiff(names(base$start), names(changes))]
  result <- capture_conditions(function() {
    loader(base$source, overrides = c(start, changes))
  })
  problem <- result$error
  if (length(changes) > 0 && !is.null(problem)) {
    # The page shows which value it is, so "in `overrides`" says nothing more.
    problem <- sub("^Problems? in `overrides`:\\s*", "", problem)
  }
  list(settings = result$value, name = base$name, preset = base$preset,
       edited = length(changes) > 0 || is.list(base$source),
       problem = problem, notes = unique(c(result$warnings, result$messages)))
}

#' Note under a settings page: problems, sapfluxr's notes and whether edited
#'
#' @param current `NULL` or a list from `page_settings()`.
#' @return UI or `NULL`.
#' @keywords internal
#' @noRd
settings_note <- function(current) {
  if (is.null(current)) return(NULL)
  shiny::tagList(
    if (!is.null(current$problem)) {
      shiny::p(class = "warning-message", style = "white-space: pre-line;",
               "These settings can't be used. ", current$problem)
    },
    lapply(current$notes, function(note) shiny::p(class = "warning-message", note)),
    if (current$edited && is.null(current$problem)) {
      help_text("Edited in the app: the analysis and the exported script use these settings.")
    }
  )
}

#' The probe or tree argument for sapflow()
#'
#' A preset used unchanged is given by name, so `sapflow()` takes the heat pulse
#' duration from the logger file when it has one. Anything else is given as
#' loaded: the script names the file and lists the changes, or writes settings
#' entered by hand in full.
#'
#' @param current `NULL` or a list from `page_settings()`.
#' @return A preset name, tree or probe settings, or `NULL`.
#' @keywords internal
#' @noRd
settings_arg <- function(current) {
  if (is.null(current)) return(NULL)
  if (!is.null(current$preset) && !current$edited) return(current$preset)
  current$settings
}

#' Settings as a plain list laid out like the file
#'
#' @param settings Tree or probe settings from sapfluxr.
#' @return Named list of sections, without the calculated values.
#' @keywords internal
#' @noRd
settings_as_list <- function(settings) {
  is_probe <- inherits(settings, "probe_settings")
  attributes(settings) <- list(names = names(settings))
  if (is_probe) return(list(probe = settings))
  settings$derived <- NULL
  settings[lengths(settings) > 0]
}

#' Save settings as a YAML file sapfluxr can load
#'
#' @param settings Named list of sections (see `settings_as_list()`).
#' @param file Path to write.
#' @param what `"Tree"` or `"Probe"`, for the first line.
#' @return `file`, invisibly.
#' @keywords internal
#' @noRd
write_settings_file <- function(settings, file, what) {
  text <- c(paste0("# ", what, " settings for sapfluxr, saved from the app on ",
                   format(Sys.Date(), "%Y-%m-%d")),
            yaml::as.yaml(settings, precision = 15L))
  writeLines(enc2utf8(text), file, useBytes = TRUE)
  invisible(file)
}

#' Name for a downloaded settings file
#'
#' @param name The name typed.
#' @param default Used when it is empty.
#' @return The name, ending in `.yaml` unless it already ends in `.yml`.
#' @keywords internal
#' @noRd
settings_file_name <- function(name, default) {
  name <- text_or_null(name) %||% default
  if (grepl("\\.ya?ml$", name, ignore.case = TRUE)) name else paste0(name, ".yaml")
}

#' Fill a settings form
#'
#' @param session Module session.
#' @param settings Settings to show, or `NULL` to empty the form.
#' @param fields See `settings_form_values()`.
#' @return `NULL`, invisibly.
#' @keywords internal
#' @noRd
fill_settings_form <- function(session, settings, fields) {
  values <- settings_form_values(settings, fields)
  for (i in seq_len(nrow(fields))) {
    id <- fields$id[i]
    if (fields$type[i] == "num") {
      shiny::updateNumericInput(session, id, value = values[[id]])
    } else {
      shiny::updateTextInput(session, id, value = values[[id]])
    }
  }
  invisible(NULL)
}
