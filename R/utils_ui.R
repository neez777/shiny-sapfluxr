# Small UI helpers shared by the pages.

#' Banner showing whether a step has run, can run, or why it can't
#'
#' @param state Output of `step_state()`.
#' @param step_label Readable name of the step, for example "Spacing correction".
#' @return A tag.
#' @keywords internal
#' @noRd
step_banner <- function(state, step_label) {
  box_style <- function(bg, fg) {
    sprintf("padding: 8px 12px; border-radius: 4px; margin-bottom: 12px; background: %s; color: %s;", bg, fg)
  }
  switch(
    state$state,
    no_analysis = shiny::div(
      style = box_style("#fcf8e3", "#8a6d3b"), shiny::icon("info-circle"),
      " Load the heat pulse data and choose the probe first: the analysis starts from them."
    ),
    done = shiny::div(
      style = box_style("#dff0d8", "#3c763d"), shiny::icon("check-circle"),
      sprintf(" %s has been applied. Running it again replaces the result and removes the later steps.", step_label)
    ),
    ready = shiny::div(
      style = box_style("#d9edf7", "#31708f"), shiny::icon("play-circle"),
      sprintf(" %s is ready to run.", step_label)
    ),
    blocked = shiny::div(
      style = box_style("#f2dede", "#a94442"), shiny::icon("ban"),
      sprintf(" %s can't run: %s", step_label, state$reason)
    )
  )
}

#' Pages that do not apply to the analysis
#'
#' Calibration and sDMA need a second velocity method, so they do not apply
#' when the analysis holds one method, for example HRM velocities from a
#' logger or raw traces calculated with HRM only.
#'
#' @param x A `sapflow` object or `NULL`.
#' @return Character vector of tab names.
#' @keywords internal
#' @noRd
skipped_tabs <- function(x) {
  methods <- if (is.null(x)) character() else x$capabilities$methods
  if (length(methods) == 1) c("calibration", "sdma") else character()
}

#' Banner for a page that does not apply to the analysis
#'
#' @param x A `sapflow` object.
#' @param step_label Step name for the sentence.
#' @return A `div`.
#' @keywords internal
#' @noRd
not_needed_banner <- function(x, step_label) {
  shiny::div(
    style = paste("padding: 8px 12px; border-radius: 4px; margin-bottom: 12px;",
                  "background: #eceff1; color: #455a64;"),
    shiny::icon("minus-circle"),
    sprintf(paste(" The analysis has one velocity method (%s), so %s does not apply:",
                  "it needs a second method, such as MHR calculated from raw temperature",
                  "traces. Carry on to the Water use page."),
            x$capabilities$methods, step_label)
  )
}

#' Help paragraph
#'
#' @param ... Text.
#' @return A `p` tag.
#' @keywords internal
#' @noRd
help_text <- function(...) {
  shiny::p(class = "help-text", ...)
}

#' A numeric input value, or NULL when empty
#'
#' @param value Input value.
#' @return Numeric scalar or `NULL`.
#' @keywords internal
#' @noRd
num_or_null <- function(value) {
  if (is.null(value) || length(value) == 0 || is.na(value)) NULL else as.numeric(value)
}

#' A text input value, or NULL when empty
#'
#' @param value Input value.
#' @return Character scalar or `NULL`.
#' @keywords internal
#' @noRd
text_or_null <- function(value) {
  if (is.null(value) || length(value) == 0 || is.na(value) || !nzchar(trimws(value))) {
    NULL
  } else {
    trimws(value)
  }
}

#' Format a UTC offset in hours as text
#'
#' @param hours Numeric offset.
#' @return For example `"UTC+08:00"`.
#' @keywords internal
#' @noRd
utc_offset_label <- function(hours) {
  sign <- if (hours < 0) "-" else "+"
  minutes <- round(abs(hours) * 60)
  sprintf("UTC%s%02d:%02d", sign, minutes %/% 60, minutes %% 60)
}

#' Standard (non-daylight-saving) UTC offset of a time zone, in hours
#'
#' @param tz IANA time zone.
#' @return Numeric scalar.
#' @keywords internal
#' @noRd
zone_offset_hours <- function(tz) {
  # Use the smaller of the January and July offsets: the standard one.
  year <- format(Sys.Date(), "%Y")
  at <- as.POSIXct(paste0(year, c("-01-15", "-07-15"), " 12:00"), tz = "UTC")
  offsets <- vapply(at, function(t) {
    local <- as.POSIXct(format(t, tz = tz), tz = "UTC")
    as.numeric(difftime(local, t, units = "hours"))
  }, numeric(1))
  min(offsets)
}

#' A table rendered with DT using the app's defaults
#'
#' @param data Data frame.
#' @param page_length Rows per page.
#' @param digits Digits for numeric columns.
#' @return A DT widget.
#' @keywords internal
#' @noRd
app_table <- function(data, page_length = 10, digits = 3) {
  data <- as.data.frame(data)
  for (col in names(data)) {
    if (inherits(data[[col]], "POSIXct")) {
      data[[col]] <- format(data[[col]], "%Y-%m-%d %H:%M")
    } else if (inherits(data[[col]], "Date")) {
      data[[col]] <- format(data[[col]], "%Y-%m-%d")
    } else if (is.double(data[[col]])) {
      data[[col]] <- signif(data[[col]], digits + 2)
      data[[col]] <- round(data[[col]], digits)
    }
  }
  DT::datatable(data, rownames = FALSE,
                options = list(pageLength = page_length, scrollX = TRUE, dom = "tip"))
}
