# "Recreate in R": the sapfluxr command that draws a plot like the one shown.
#
# Each plot with a data download also has a "Recreate in R" button. It writes
# the sapfluxr plot call for the plot as it is set up (methods, sensors,
# stages, the time window and the parts hidden with Elements) and adds it to
# the Plots section of the script on the Script & export page. The commands
# are drawn from the final analysis object `x`, which the script builds first.

#' The plot commands added in this session
#'
#' @param session Shiny session (or module session).
#' @return A `reactiveVal` holding a list of commands, each a list with `id`
#'   (integer), `label` and `code` (character vector of lines).
#' @keywords internal
#' @noRd
plot_script_store <- function(session) {
  if (is.null(session$userData$plot_script)) {
    session$userData$plot_script <- shiny::reactiveVal(list())
  }
  session$userData$plot_script
}

#' "Recreate in R" button under a plot
#'
#' @param id Input id (namespaced).
#' @return A small action button.
#' @keywords internal
#' @noRd
plot_recreate_button <- function(id) {
  shiny::actionButton(
    id, "Recreate in R", icon = shiny::icon("code"), class = "btn-sm",
    title = paste("Add the sapfluxr command that draws this plot to the script",
                  "on the Script & export page")
  )
}

#' An R literal for a plot argument
#'
#' @param v A value: character, numeric, logical or `Date`.
#' @return A single string of R code.
#' @keywords internal
#' @noRd
r_literal <- function(v) {
  if (inherits(v, "Date")) {
    inner <- r_literal(format(v, "%Y-%m-%d"))
    return(paste0("as.Date(", inner, ")"))
  }
  v <- unname(v)
  paste(deparse(v, width.cutoff = 500L), collapse = "")
}

#' A function call as code, wrapped when long
#'
#' @param fun Function name, for example `"plot_velocity"`.
#' @param args Named list of arguments; `NULL` entries are left out. The first
#'   argument is written as the symbol `x`.
#' @param width Line width before the arguments are put on lines of their own.
#' @return Character vector of lines.
#' @keywords internal
#' @noRd
format_plot_call <- function(fun, args, width = 78L) {
  args <- args[!vapply(args, is.null, logical(1))]
  parts <- "x"
  if (length(args) > 0L) {
    parts <- c(parts, paste0(names(args), " = ", vapply(args, r_literal, character(1))))
  }
  one <- paste0(fun, "(", paste(parts, collapse = ", "), ")")
  if (nchar(one) <= width) return(one)
  c(paste0(fun, "("),
    paste0("  ", parts, c(rep(",", length(parts) - 1L), "")),
    ")")
}

#' Time window limits as R code
#'
#' @param range Two wall-clock strings (the shared time window), or `NULL`.
#' @param axis `"datetime"` or `"date"`: the kind of time the plot's x axis
#'   holds.
#' @param tz Time zone of the plotted times.
#' @return A string such as `as.POSIXct(c(...), tz = "...")`, with
#'   attributes `inner` (the arguments of `as.POSIXct()`, for wrapping) and
#'   `label` (the window in words); `NULL` when there is no window.
#' @keywords internal
#' @noRd
time_window_code <- function(range, axis = c("datetime", "date"), tz = "UTC") {
  axis <- match.arg(axis)
  range <- as.character(unlist(range))
  if (length(range) != 2L || anyNA(range) || !all(nzchar(range))) return(NULL)
  if (identical(axis, "date")) {
    d <- as.Date(substr(range, 1L, 10L))
    if (anyNA(d)) return(NULL)
    return(structure(r_literal(d), label = paste(format(d), collapse = " to ")))
  }
  # Each end on its own: plotly gives "2024-10-01" for a midnight end.
  secs <- vapply(range, function(r) {
    as.numeric(as.POSIXct(r, tz = tz, optional = TRUE,
                          tryFormats = c("%Y-%m-%d %H:%M:%OS", "%Y-%m-%d %H:%M", "%Y-%m-%d")))
  }, numeric(1))
  if (anyNA(secs)) return(NULL)
  t <- .POSIXct(unname(secs), tz = tz)
  # Seconds only when the window does not start and end on the minute.
  fmt <- if (all(secs %% 60 == 0)) "%Y-%m-%d %H:%M" else "%Y-%m-%d %H:%M:%S"
  inner <- paste0(r_literal(format(t, fmt)), ", tz = ", r_literal(tz))
  structure(paste0("as.POSIXct(", inner, ")"), inner = inner,
            label = paste(format(t, "%Y-%m-%d %H:%M"), collapse = " to "))
}

#' The time zone of plotted times
#'
#' @param t `POSIXct` values.
#' @return The `tzone` attribute, or `"UTC"` when there is none.
#' @keywords internal
#' @noRd
plot_time_zone <- function(t) {
  tz <- attr(t, "tzone")
  if (is.null(tz) || length(tz) == 0L || !nzchar(tz[1L])) "UTC" else tz[1L]
}

#' The command that recreates a plot
#'
#' @param fun sapfluxr plot function, for example `"plot_velocity"`.
#' @param args Named list of its arguments after `x`.
#' @param elements The plot's Elements choice: any of `"title"`, `"subtitle"`
#'   and `"legend"`. Parts not in it are removed from the ggplot. `NA` keeps
#'   them all (a plot without an Elements control).
#' @param window Code for the x-axis limits from `time_window_code()`, or
#'   `NULL` for the whole record.
#' @return Character vector of lines, with attribute `window` (the window in
#'   words) when there is one.
#' @keywords internal
#' @noRd
plot_command <- function(fun, args = list(), elements = NA, window = NULL) {
  lines <- format_plot_call(paste0("sapfluxr::", fun), args)
  # Each addition to the plot: a character vector of lines.
  extra <- list()
  if (!is.null(window)) {
    one <- paste0("ggplot2::coord_cartesian(xlim = ", window, ")")
    extra[[length(extra) + 1L]] <- if (nchar(one) > 76L && !is.null(attr(window, "inner"))) {
      c("ggplot2::coord_cartesian(xlim = as.POSIXct(",
        paste0("  ", attr(window, "inner")),
        "))")
    } else {
      one
    }
  }
  if (!identical(elements, NA)) {
    elements <- as.character(elements %||% character(0))
    hide <- c(title = "title = NULL", subtitle = "subtitle = NULL")
    hide <- hide[!names(hide) %in% elements]
    if (length(hide) > 0L) {
      extra[[length(extra) + 1L]] <- paste0("ggplot2::labs(", paste(hide, collapse = ", "), ")")
    }
    if (!"legend" %in% elements) {
      extra[[length(extra) + 1L]] <- "ggplot2::theme(legend.position = \"none\")"
    }
  }
  if (length(extra) > 0L) {
    n <- length(lines)
    lines[n] <- paste0(lines[n], " +")
    for (i in seq_along(extra)) {
      e <- extra[[i]]
      if (i < length(extra)) e[length(e)] <- paste0(e[length(e)], " +")
      lines <- c(lines, paste0("  ", e))
    }
  }
  attr(lines, "window") <- attr(window, "label")
  lines
}

#' Sensors argument for a Sensors layout choice
#'
#' The sapfluxr plots draw one panel per sensor, so "Together" and "Separate
#' panels" both give all sensors.
#'
#' @param layout `"together"`, `"separate"`, `"outer"` or `"inner"`.
#' @return `"outer"`, `"inner"` or `NULL`.
#' @keywords internal
#' @noRd
layout_sensors <- function(layout) {
  if (length(layout) == 1L && layout %in% c("outer", "inner")) layout else NULL
}

#' The data behind a plot, for its "Recreate in R" button
#'
#' @param session Shiny session (or module session).
#' @param data Reactive returning the plotted data; it may stop with a
#'   validation message when there is nothing to plot.
#' @return The data, or `NULL` after a warning notification when the plot
#'   cannot be drawn yet.
#' @keywords internal
#' @noRd
recreate_data <- function(session, data) {
  d <- tryCatch(data(), error = function(e) NULL)
  if (is.null(d)) {
    shiny::showNotification("There is no plot to recreate yet.", type = "warning",
                            duration = 4, session = session)
  }
  d
}

#' The shared time window as R code for a plot's x axis
#'
#' @param session Shiny session (or module session).
#' @param t The plotted x values (`POSIXct` or `Date`).
#' @return Code from `time_window_code()`, or `NULL` for the whole record.
#' @keywords internal
#' @noRd
plot_window_code <- function(session, t) {
  range <- shiny::isolate(shared_time_zoom(session)())
  if (inherits(t, "Date")) return(time_window_code(range, "date"))
  time_window_code(range, "datetime", plot_time_zone(t))
}

#' Add a plot command to the script
#'
#' Shows a notification with the command. A command already in the script is
#' not added twice.
#'
#' @param session Shiny session (or module session).
#' @param label Short description, for example `"Velocity (Velocity page)"`.
#' @param code Character vector of lines from `plot_command()`.
#' @return `TRUE` when the command was added, invisibly.
#' @keywords internal
#' @noRd
add_plot_command <- function(session, label, code) {
  store <- plot_script_store(session)
  current <- shiny::isolate(store())
  known <- vapply(current, function(e) paste(e$code, collapse = "\n"), character(1))
  if (paste(code, collapse = "\n") %in% known) {
    shiny::showNotification("This plot's command is already in the script.",
                            type = "message", duration = 4, session = session)
    return(invisible(FALSE))
  }
  # A zoomed plot says which window, so two of the same plot can be told apart.
  window <- attr(code, "window")
  if (length(window) == 1L) {
    label <- sub("( \\([^()]*\\))?$", paste0(", ", window, "\\1"), label)
  }
  code <- as.character(code)
  ids <- vapply(current, function(e) e$id, integer(1))
  id <- if (length(ids) == 0L) 1L else max(ids) + 1L
  store(c(current, list(list(id = id, label = label, code = code))))
  shiny::showNotification(
    shiny::tagList(
      "Added to the script on the Script & export page:",
      shiny::tags$pre(style = "margin: 6px 0 0; font-size: 11px; white-space: pre-wrap;",
                      paste(code, collapse = "\n"))
    ),
    type = "message", duration = 6, session = session
  )
  invisible(TRUE)
}

#' The Plots section of the script
#'
#' @param commands List of commands from `plot_script_store()`.
#' @return Character vector of lines; empty when there are no commands.
#' @keywords internal
#' @noRd
plot_script_lines <- function(commands) {
  if (length(commands) == 0L) return(character(0))
  blocks <- lapply(commands, function(e) c("", paste0("# ", e$label), e$code))
  c("",
    "# Plots ---------------------------------------------------------------",
    "# Drawn from the finished analysis, as set up in the app. They are ggplot2",
    "# plots: add layers or theme() settings with +, and save them with",
    "# ggplot2::ggsave().",
    unlist(blocks))
}
