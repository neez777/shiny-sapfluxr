# One time window shared by every time-series plot in the app.
#
# Zooming or panning any time-series plot sets the window; every other
# time-series plot shows that window when it is next seen, and keeps it when it
# is redrawn (for example after choosing other methods or sensors). A
# double-click on any of them goes back to the whole record.
#
# A plot that is redrawn takes the window from its layout. Plots on other
# pages are redrawn only when the window has changed since they were last
# drawn, and Shiny holds that redraw until the page is shown.

#' The shared time window
#'
#' @param session Shiny session (or module session).
#' @return A `reactiveVal` holding `NULL` (the whole record) or two wall-clock
#'   strings, the start and end of the window.
#' @keywords internal
#' @noRd
shared_time_zoom <- function(session) {
  if (is.null(session$userData$time_zoom)) {
    session$userData$time_zoom <- shiny::reactiveVal(NULL)
  }
  session$userData$time_zoom
}

#' The time window a plotly relayout event sets
#'
#' @param ev Parsed `plotly_relayout` event data.
#' @return Two wall-clock strings for a zoom or pan of the time axis,
#'   `character(0)` when the axis was reset to the whole record, or `NULL` when
#'   the event did not change the time axis (a y zoom, a resize).
#' @keywords internal
#' @noRd
relayout_time_range <- function(ev) {
  if (!is.list(ev) || length(ev) == 0L) return(NULL)
  if (isTRUE(ev[["xaxis.autorange"]])) return(character(0))
  r <- ev[["xaxis.range"]]
  if (is.null(r)) r <- c(ev[["xaxis.range[0]"]], ev[["xaxis.range[1]"]])
  r <- as.character(unlist(r))
  if (length(r) == 2L && all(!is.na(r) & nzchar(r))) sub("\\.\\d+$", "", r) else NULL
}

#' Make a time-series plot follow the shared time window
#'
#' Call once in a module server for each time-series plot. The plot must be
#' built with `source` and passed through `apply_time_zoom()` with the value
#' of `range()`, read inside its render function.
#'
#' @param session Module session.
#' @param source The plot's plotly event source.
#' @return A list with `range()`: call it inside the render function. It
#'   returns the window to draw (`NULL` for the whole record) and makes the
#'   plot redraw when another plot changes the window.
#' @keywords internal
#' @noRd
follow_time_zoom <- function(session, source) {
  zoom <- shared_time_zoom(session)
  shown <- shiny::reactiveVal(NULL)
  redraw <- shiny::reactiveVal(0L)

  # A zoom, pan or reset on this plot sets the shared window. It is already
  # shown here, so this plot is not redrawn.
  shiny::observeEvent(
    suppressWarnings(plotly::event_data("plotly_relayout", source = source)),
    {
      ev <- suppressWarnings(plotly::event_data("plotly_relayout", source = source))
      r <- relayout_time_range(ev)
      if (is.null(r)) return()
      if (length(r) == 0L) r <- NULL
      shown(r)
      zoom(r)
    },
    ignoreInit = TRUE
  )

  # Another plot changed the window: redraw this one (when its page is shown).
  shiny::observeEvent(zoom(), {
    if (!identical(zoom(), shiny::isolate(shown()))) redraw(shiny::isolate(redraw()) + 1L)
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  list(range = function() {
    redraw()
    z <- shiny::isolate(zoom())
    shown(z)
    z
  })
}

#' Draw a plot at the shared time window
#'
#' @param p A plotly object with a date x axis.
#' @param range `NULL` for the whole record, else two wall-clock strings.
#' @return `p`, with the x-axis range set and `plotly_relayout` registered.
#' @keywords internal
#' @noRd
apply_time_zoom <- function(p, range) {
  xaxis <- if (length(range) == 2L) {
    list(range = as.list(range), autorange = FALSE)
  } else {
    list(autorange = TRUE)
  }
  p <- plotly::layout(p, xaxis = xaxis)
  plotly::event_register(p, "plotly_relayout")
}
