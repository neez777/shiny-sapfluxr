# Settings inputs: each box starts at the value the analysis would use, with a
# hover help icon, so no input means "blank = default". The value comes from
# the analysis settings (x$config: the package defaults, overridden by the
# user's settings file). A value left unchanged is not passed to the step, so
# the script reads it from the settings rather than repeating it; a changed
# value is passed and written into the script.

#' Package default analysis settings
#'
#' @return Nested list read from sapfluxr's `analysis_defaults.yaml`.
#' @keywords internal
#' @noRd
package_settings <- function() {
  path <- system.file("configurations", "analysis_defaults.yaml", package = "sapfluxr")
  if (!nzchar(path)) return(list())
  yaml::read_yaml(path)
}

#' One analysis setting
#'
#' @param x A `sapflow` object or `NULL` (then the package default is used).
#' @param path Dotted settings path, for example `"smoothing.sg_order"`. A
#'   trailing `[i]` takes one element of a vector setting, for example
#'   `"predawn.window[1]"`.
#' @return The setting's value, or `NULL` when it is not defined.
#' @keywords internal
#' @noRd
analysis_setting <- function(x, path) {
  index <- NULL
  if (grepl("\\[[0-9]+\\]$", path)) {
    index <- as.integer(sub("^.*\\[([0-9]+)\\]$", "\\1", path))
    path <- sub("\\[[0-9]+\\]$", "", path)
  }
  value <- if (!is.null(x) && is.list(x$config)) x$config else package_settings()
  for (part in strsplit(path, ".", fixed = TRUE)[[1]]) {
    if (!is.list(value) || !part %in% names(value)) return(NULL)
    value <- value[[part]]
  }
  if (!is.null(index)) {
    value <- unlist(value, use.names = FALSE)
    if (length(value) < index) return(NULL)
    value <- value[[index]]
  }
  value
}

#' Input label with a hover help icon
#'
#' @param label Label text.
#' @param help Help shown when the pointer rests on the icon.
#' @return A tag.
#' @keywords internal
#' @noRd
label_help <- function(label, help) {
  shiny::tags$span(
    label, " ",
    shiny::tags$span(
      class = "setting-help", title = help, tabindex = "0",
      `data-toggle` = "tooltip", `data-placement` = "right",
      shiny::icon("circle-question")
    )
  )
}

#' Help text for an input filled from the analysis settings
#'
#' @param ... What the setting means.
#' @return Character string.
#' @keywords internal
#' @noRd
setting_help <- function(...) {
  paste(
    paste(...),
    "It starts at the default, or at the value in your settings file. A value",
    "you change is used for this run and written into the script."
  )
}

#' What the Peclet number means
#'
#' @return Character string.
#' @keywords internal
#' @noRd
peclet_help <- function() {
  paste(
    "The Peclet number compares the heat carried by the sap with the heat",
    "spreading through the wood. Below 1, spreading dominates and HRM is",
    "reliable. Above 1, flow is fast and HRM starts to read low."
  )
}

#' Numeric input filled from the analysis settings
#'
#' @param id Input id (namespaced).
#' @param label Label text.
#' @param help What the setting means (see `setting_help()`).
#' @param ... Passed to `shiny::numericInput()` (min, max, step).
#' @return A numeric input; its value is set by `follow_settings()`.
#' @keywords internal
#' @noRd
setting_numeric <- function(id, label, help, ...) {
  shiny::numericInput(id, label_help(label, setting_help(help)), value = NA, ...)
}

#' Select input filled from the analysis settings
#'
#' @param id Input id (namespaced).
#' @param label Label text.
#' @param help What the setting means.
#' @param choices Named choices.
#' @return A select input; its value is set by `follow_settings()`.
#' @keywords internal
#' @noRd
setting_select <- function(id, label, help, choices) {
  shiny::selectInput(id, label_help(label, setting_help(help)), choices = choices,
                     selected = unname(choices)[1])
}

#' Keep inputs at the analysis settings until the settings change
#'
#' Each input is set to its setting when the analysis (or its settings file)
#' changes; values the user typed in between are kept until then.
#'
#' @param session Module session.
#' @param project Reactive returning the `sapflow` object or `NULL`.
#' @param numeric Named character vector: input id = settings path.
#' @param select Named character vector: input id = settings path.
#' @param radio Named character vector: input id = settings path.
#' @return A reactive returning the settings as a named list by input id.
#' @keywords internal
#' @noRd
follow_settings <- function(session, project, numeric = character(), select = character(),
                            radio = character()) {
  paths <- c(numeric, select, radio)
  defaults <- shiny::reactive({
    x <- project()
    lapply(stats::setNames(as.list(paths), names(paths)), function(p) analysis_setting(x, p))
  })
  shown <- shiny::reactiveVal(list())
  shiny::observe({
    d <- defaults()
    old <- shiny::isolate(shown())
    for (id in names(d)) {
      if (identical(d[[id]], old[[id]]) || is.null(d[[id]])) next
      if (id %in% names(numeric)) {
        shiny::updateNumericInput(session, id, value = d[[id]])
      } else if (id %in% names(radio)) {
        shiny::updateRadioButtons(session, id, selected = as.character(d[[id]]))
      } else {
        shiny::updateSelectInput(session, id, selected = as.character(d[[id]]))
      }
    }
    shown(d)
  })
  defaults
}

#' The argument to pass for a settings input
#'
#' @param value The input's value.
#' @param default The setting it started at.
#' @return `NULL` when the value is empty or equals the setting (so the step
#'   reads the setting), otherwise the value.
#' @keywords internal
#' @noRd
setting_arg <- function(value, default) {
  if (is.null(value) || length(value) == 0L) return(NULL)
  if (length(value) == 1L && (is.na(value) || identical(value, ""))) return(NULL)
  if (is.null(default)) return(value)
  same <- if (is.numeric(value) && is.numeric(default)) {
    length(value) == length(default) && all(signif(value, 5) == signif(default, 5))
  } else {
    identical(as.character(value), as.character(default))
  }
  if (same) NULL else value
}
