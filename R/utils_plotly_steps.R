# Interactive plots for the correction, calibration, sDMA and water-use pages.
# Drafted by the Antigravity CLI from a spec and reviewed. They share the
# ggplot2::theme_classic() look of zero_flow_plotly(): white background, black
# axis lines, outside ticks, no grid, and a centred title with a subtitle.

#' Build a classic-styled plotly axis specification
#'
#' @param title Axis title (character or plotly title list).
#' @param ... Further plotly axis properties, added or overriding.
#' @return A list for `xaxis` or `yaxis` in [plotly::layout()].
#' @keywords internal
#' @noRd
classic_axis <- function(title = "", ...) {
  base <- list(
    title = title,
    showgrid = FALSE,
    zeroline = FALSE,
    showline = TRUE,
    linecolor = "black",
    ticks = "outside"
  )
  extra <- list(...)
  if (length(extra) > 0L) base <- utils::modifyList(base, extra)
  base
}

#' Plot title with an optional subtitle
#'
#' @param title Title text.
#' @param subtitle Optional subtitle, drawn smaller beneath the title.
#' @param elements Which of `"title"` and `"subtitle"` to show.
#' @return A plotly title list, centred.
#' @keywords internal
#' @noRd
classic_title <- function(title, subtitle = NULL,
                          elements = c("title", "subtitle")) {
  has_sub <- length(subtitle) > 0L && !is.na(subtitle[1L]) && nzchar(subtitle[1L])
  show_title <- "title" %in% elements && length(title) > 0L && nzchar(title[1L])
  show_sub <- "subtitle" %in% elements && has_sub
  text <- if (show_title && show_sub) {
    paste0(title[1L], "<br><sup>", subtitle[1L], "</sup>")
  } else if (show_title) {
    title[1L]
  } else if (show_sub) {
    paste0("<span style=\"font-size: 12px;\">", subtitle[1L], "</span>")
  } else {
    ""
  }
  list(text = text, x = 0.5, xanchor = "center")
}

#' Centred legend below the plot
#'
#' @param y Position below the plot (paper units).
#' @return A plotly legend list.
#' @keywords internal
#' @noRd
classic_legend <- function(y = -0.12) {
  list(orientation = "h", x = 0.5, xanchor = "center", y = y, yanchor = "top")
}

#' Remember a plot's title and subtitle so the Elements control can change them
#'
#' @param p A plotly object.
#' @param title,subtitle Title and subtitle.
#' @param margin The plot's margins (pixels).
#' @return `p`, with attribute `"plot_titles"`.
#' @keywords internal
#' @noRd
set_plot_titles <- function(p, title, subtitle = NULL, margin = list(t = 70)) {
  attr(p, "plot_titles") <- list(title = title, subtitle = subtitle, margin = margin)
  p
}

#' Elements control: which parts of a plot to show
#'
#' @param id Input id (namespaced).
#' @return A checkbox group with the title, subtitle and legend ticked.
#' @keywords internal
#' @noRd
plot_elements_input <- function(id) {
  shiny::checkboxGroupInput(
    id,
    "Elements",
    choices = c("Title" = "title", "Subtitle" = "subtitle", "Legend" = "legend"),
    selected = c("title", "subtitle", "legend"),
    inline = TRUE
  )
}

#' Controls above a plot, in the same order on every page
#'
#' The plot's own choices (methods, stages, level) on the left, Sensors in the
#' middle and Elements on the right. A part a plot does not have leaves its
#' place empty, so Elements always sits at the right.
#'
#' @param elements The Elements input (`plot_elements_input()`).
#' @param sensors Optional Sensors input (`plot_sensors_input()`).
#' @param left Optional input(s) for the left.
#' @return A row.
#' @keywords internal
#' @noRd
plot_controls <- function(elements, sensors = NULL, left = NULL) {
  shiny::fluidRow(
    shiny::column(5, left),
    shiny::column(4, sensors),
    shiny::column(3, elements)
  )
}

#' Data download and "Recreate in R" buttons under a plot, at the right
#'
#' @param id Output id of the data download (namespaced).
#' @param recreate Optional input id (namespaced) of a "Recreate in R" button,
#'   which adds the plot's sapfluxr command to the script.
#' @return A right-aligned row of buttons.
#' @keywords internal
#' @noRd
plot_download <- function(id, recreate = NULL) {
  shiny::div(
    style = "text-align: right; margin-top: 4px;",
    if (!is.null(recreate)) plot_recreate_button(recreate),
    shiny::downloadButton(id, "Data (CSV)", class = "btn-sm")
  )
}

#' Show or hide a plot's title, subtitle and legend
#'
#' @param p A plotly object built by one of the app's plot functions.
#' @param elements Character vector: any of `"title"`, `"subtitle"` and
#'   `"legend"`; `NULL` hides them all (an unticked checkbox group).
#' @return The plotly object. The top margin shrinks with the title.
#' @keywords internal
#' @noRd
apply_plot_elements <- function(p, elements) {
  elements <- as.character(elements %||% character(0))
  titles <- attr(p, "plot_titles")
  args <- list(p = p, showlegend = "legend" %in% elements)
  if (!is.null(titles)) {
    args$title <- classic_title(titles$title, titles$subtitle, elements)
    has_sub <- length(titles$subtitle) > 0L && !is.na(titles$subtitle[1L]) &&
      nzchar(titles$subtitle[1L])
    lines <- ("title" %in% elements) + ("subtitle" %in% elements && has_sub)
    margin <- titles$margin %||% list()
    top <- margin$t %||% 70
    margin$t <- c(30, 50, top)[lines + 1L]
    args$margin <- margin
  }
  out <- do.call(plotly::layout, args)
  attr(out, "plot_titles") <- titles
  out
}

#' Layout shared by the step plots
#'
#' @param p A plotly object.
#' @param title,subtitle Title and subtitle.
#' @param uirevision Zoom is kept across redraws while this stays the same.
#' @param legend_y Legend position below the plot (paper units); lower it when
#'   the x axis has a title.
#' @param margin Plot margins (pixels).
#' @param ... Further layout arguments.
#' @return The plotly object with the layout applied.
#' @keywords internal
#' @noRd
classic_layout <- function(p, title, subtitle = NULL, uirevision, legend_y = -0.12,
                           margin = list(t = 70), ...) {
  p <- plotly::layout(
    p,
    title = classic_title(title, subtitle),
    paper_bgcolor = "white",
    plot_bgcolor = "white",
    legend = classic_legend(legend_y),
    hovermode = "closest",
    dragmode = "zoom",
    margin = margin,
    uirevision = uirevision,
    ...
  )
  set_plot_titles(p, title, subtitle, margin)
}

#' An empty plot that says what is missing
#'
#' @param message Text shown as the title.
#' @param filename PNG export filename.
#' @return A plotly object.
#' @keywords internal
#' @noRd
empty_plotly <- function(message, filename) {
  p <- plotly::layout(plotly::plotly_empty(type = "scatter", mode = "markers"),
                      title = list(text = message))
  plotly_config(p, filename)
}

#' Sensor positions in display order: outer, inner, then any others
#'
#' @param sensors Sensor position values.
#' @return Character vector of the distinct positions present.
#' @keywords internal
#' @noRd
plot_sensor_order <- function(sensors) {
  present <- unique(as.character(sensors))
  present <- present[!is.na(present)]
  known <- c("outer", "inner")
  c(intersect(known, present), setdiff(present, known))
}

#' Panel label for a sensor position
#'
#' @param s A sensor position.
#' @return For example `"Outer sensor"`.
#' @keywords internal
#' @noRd
plot_sensor_label <- function(s) {
  paste0(toupper(substr(s, 1L, 1L)), substr(s, 2L, nchar(s)), " sensor")
}

#' Give a time panel with nothing to draw an empty trace
#'
#' A panel with no traces gets a default one from plotly with no x values.
#' Stacked on a shared time axis, whose other traces have time strings as x,
#' plotly then warns that it "can't display both discrete & non-discrete data
#' on same axis". This happens when a sensor has no values for what is shown,
#' such as a method calibrated for one sensor only.
#'
#' @param p A plotly object.
#' @return `p`, with a hidden one-point line on the time axis when it has
#'   no traces.
#' @keywords internal
#' @noRd
fill_empty_panel <- function(p) {
  typed <- vapply(p$x$attrs, function(a) !is.null(a$type), logical(1))
  if (any(typed)) return(p)
  # One hidden point with a blank time: plotly drops an empty or missing x
  # (with its row), which would warn the same.
  plotly::add_trace(p, x = "", y = 0, type = "scatter", mode = "lines",
                    visible = FALSE, showlegend = FALSE, hoverinfo = "skip")
}

#' Stack one panel per sensor with a shared time axis
#'
#' @param panels List of plotly objects, one per sensor.
#' @param sensors Sensor positions, in the order of `panels`.
#' @return List with `p` (the stacked plot) and `annotations` (panel labels).
#' @keywords internal
#' @noRd
stack_sensor_panels <- function(panels, sensors) {
  p <- if (length(panels) == 1L) {
    panels[[1L]]
  } else {
    plotly::subplot(panels, nrows = length(panels), shareX = TRUE,
                    titleY = TRUE, margin = 0.04)
  }
  annotations <- lapply(seq_along(sensors), function(i) {
    list(
      text = plot_sensor_label(sensors[[i]]),
      xref = "paper",
      yref = if (i == 1L) "y domain" else paste0("y", i, " domain"),
      x = 0, y = 1, xanchor = "left", yanchor = "bottom",
      showarrow = FALSE, font = list(size = 12)
    )
  })
  list(p = p, annotations = annotations)
}

#' Wall-clock x values for plotly
#'
#' Plotly reads date strings as wall-clock times, so readings are drawn at the
#' site's local time rather than shifted to the viewer's or to UTC.
#'
#' @param t `POSIXct` or `Date` values.
#' @return Character vector.
#' @keywords internal
#' @noRd
plotly_time <- function(t) {
  if (inherits(t, "Date")) format(t, "%Y-%m-%d") else format(t, "%Y-%m-%d %H:%M:%S")
}

#' Assign fixed colours to correction stages
#'
#' @param stages Stage names, as in `sapfluxr::plot_data(x, "corrections")`.
#' @return Named character vector of hex colours, in the order of `stages`;
#'   unknown stages are black.
#' @keywords internal
#' @noRd
stage_colours <- function(stages) {
  stages <- as.character(stages)
  palette <- c(
    "Raw" = "#7F7F7F",
    "Gap-filled" = "#E69F00",
    "Spacing corrected" = "#0072B2",
    "Wound corrected" = "#D55E00",
    "Calibrated" = "#009E73",
    "sDMA" = "#CC79A7"
  )
  cols <- unname(palette[stages])
  cols[is.na(cols)] <- "#000000"
  stats::setNames(cols, stages)
}

#' Sensors for a layout choice
#'
#' @param present Sensor positions in the data.
#' @param layout `"together"`, `"separate"`, `"outer"` or `"inner"`.
#' @return List with `panels` (a list of sensor vectors, one per panel) and
#'   `together` (whether sensors share a panel).
#' @keywords internal
#' @noRd
sensor_layout <- function(present, layout = c("separate", "together", "outer", "inner")) {
  layout <- match.arg(layout)
  sensors <- plot_sensor_order(present)
  if (layout %in% c("outer", "inner")) sensors <- intersect(layout, sensors)
  if (identical(layout, "together")) {
    list(panels = list(sensors), together = TRUE)
  } else {
    list(panels = as.list(sensors), together = FALSE)
  }
}

#' Sensors radio buttons shared by the plots
#'
#' @param id Input id (namespaced).
#' @param selected Initial choice.
#' @return A radio button input.
#' @keywords internal
#' @noRd
plot_sensors_input <- function(id, selected = "separate") {
  shiny::radioButtons(id, "Sensors",
                      choices = c("Together" = "together", "Separate panels" = "separate",
                                  "Outer" = "outer", "Inner" = "inner"),
                      selected = selected, inline = TRUE)
}

#' Stack panels built for a sensor layout
#'
#' @param lay Result of `sensor_layout()`.
#' @param build_panel Function of a sensor vector and `together`, returning a
#'   plotly object.
#' @return List with `p` and `annotations` (panel labels when separate).
#' @keywords internal
#' @noRd
build_sensor_panels <- function(lay, build_panel) {
  panels <- lapply(lay$panels, function(sensors) {
    fill_empty_panel(build_panel(sensors, together = lay$together))
  })
  if (lay$together) return(list(p = panels[[1L]], annotations = list()))
  stack_sensor_panels(panels, vapply(lay$panels, `[`, character(1), 1L))
}

#' Build an interactive plot of velocity after each correction step
#'
#' One line per correction stage, with one panel per sensor or the sensors
#' together (inner sensor dotted). A legend entry toggles its stage in every
#' panel.
#'
#' @param d Data frame from `sapfluxr::plot_data(x, "corrections")`: `datetime`,
#'   `sensor_position`, `stage` (factor in pipeline order), `value` (cm/hr).
#' @param focus Optional stage name. When `stages` is `NULL`, that stage and
#'   the one before it are shown and the others start hidden.
#' @param stages Optional stage names to draw; the others are left out.
#' @param layout `"separate"`, `"together"`, `"outer"` or `"inner"`.
#' @param marks Optional `POSIXct` times drawn as vertical dotted lines.
#' @param title,subtitle Title and subtitle.
#' @param source Plotly event source.
#' @param filename PNG export filename.
#' @param uirevision Zoom is kept across redraws while this stays the same.
#' @return A plotly object.
#' @keywords internal
#' @noRd
corrections_plotly <- function(
  d,
  focus = NULL,
  stages = NULL,
  layout = "separate",
  marks = NULL,
  title = "Corrections",
  subtitle = "HRM heat velocity after each correction step",
  source = "corrections",
  filename = "corrections",
  uirevision = "corrections"
) {
  if (!is.data.frame(d) || nrow(d) == 0L) {
    return(empty_plotly("No corrections to show", filename))
  }
  d <- d[order(d$datetime), , drop = FALSE]
  d$x_time <- plotly_time(d$datetime)

  present <- unique(as.character(d$stage))
  all_stages <- if (is.factor(d$stage)) intersect(levels(d$stage), present) else present
  colours <- stage_colours(all_stages)

  visible_stages <- all_stages
  if (!is.null(stages)) {
    all_stages <- intersect(all_stages, stages)
  } else {
    idx <- if (length(focus) == 1L) match(focus, all_stages) else NA_integer_
    if (!is.na(idx)) visible_stages <- all_stages[max(1L, idx - 1L):idx]
  }
  if (length(all_stages) == 0L) return(empty_plotly("Tick a stage to show", filename))

  lay <- sensor_layout(d$sensor_position, layout)
  if (length(unlist(lay$panels)) == 0L) {
    return(empty_plotly("No velocity for this sensor", filename))
  }
  hover_tpl <- "<b>%{fullData.name}</b><br>%{x}<br>%{y:.2f} cm/hr<extra></extra>"
  shown <- character(0)

  build_panel <- function(sensors, together) {
    p_i <- plotly::plot_ly(source = source)
    for (st in all_stages) {
      for (s in sensors) {
        sub <- d[d$sensor_position == s & as.character(d$stage) == st, , drop = FALSE]
        if (nrow(sub) == 0L) next
        name <- if (together) paste(st, s) else st
        show_leg <- !(name %in% shown)
        if (show_leg) shown <<- c(shown, name)
        p_i <- plotly::add_trace(
          p_i,
          x = sub$x_time, y = sub$value,
          type = "scattergl", mode = "lines",
          name = name, legendgroup = name, showlegend = show_leg,
          visible = if (st %in% visible_stages) TRUE else "legendonly",
          line = list(color = unname(colours[[st]]),
                      width = if (identical(st, "Raw")) 1 else 1.2,
                      dash = if (together && identical(s, "inner")) "dot" else "solid"),
          hovertemplate = hover_tpl
        )
      }
    }
    plotly::layout(
      p_i,
      xaxis = classic_axis(type = "date"),
      yaxis = classic_axis("Heat velocity (cm/hr)")
    )
  }

  stacked <- build_sensor_panels(lay, build_panel)
  n_panels <- length(lay$panels)

  # A dashed zero line in each panel, so offsets are easy to judge.
  shapes <- lapply(seq_len(n_panels), function(i) {
    list(type = "line", xref = "paper", x0 = 0, x1 = 1,
         yref = if (i == 1L) "y" else paste0("y", i), y0 = 0, y1 = 0,
         line = list(color = "#4D4D4D", width = 1, dash = "dash"))
  })
  marks <- marks[!is.na(marks)]
  # format(NULL, ...) gives "NULL", so no marks means no lines.
  for (m in if (length(marks) > 0L) plotly_time(marks) else character(0)) {
    shapes[[length(shapes) + 1L]] <- list(
      type = "line", xref = "x", yref = "paper", x0 = m, x1 = m, y0 = 0, y1 = 1,
      line = list(color = "#4D4D4D", width = 1, dash = "dot")
    )
  }

  p <- classic_layout(
    stacked$p, title, subtitle, uirevision,
    xaxis = classic_axis(type = "date"),
    annotations = stacked$annotations
  )
  # plotly drops shapes added by layout() to a subplot, so set them directly.
  p$x$layout$shapes <- shapes
  plotly_config(p, filename)
}

#' Build an interactive plot of the zero-flow offset a spacing model removes
#'
#' The HRM velocity before spacing correction (grey), the offset the model
#' takes off (purple): a constant at each segment's lowest velocity, marked by
#' a point, or a line through the zero-flow anchors (diamonds).
#'
#' @param d Data frame from `spacing_offset_preview()`: `datetime`,
#'   `sensor_position`, `before` and `offset` (cm/hr).
#' @param model `"segment"` or `"gradient"`.
#' @param minima For the segment model: `datetime`, `sensor_position` and
#'   `value` of each segment's lowest velocity.
#' @param anchors For the gradient model: `timestamp` and `vh_value`.
#' @param breaks Segment break dates (`Date`), drawn dashed.
#' @param layout `"separate"`, `"together"`, `"outer"` or `"inner"`.
#' @param source Plotly event source.
#' @param filename PNG export filename.
#' @return A plotly object.
#' @keywords internal
#' @noRd
offset_plotly <- function(d, model = c("segment", "gradient"), minima = NULL,
                          anchors = NULL, breaks = NULL, layout = "separate",
                          source = "offset", filename = "offset") {
  model <- match.arg(model)
  if (!is.data.frame(d) || nrow(d) == 0L) {
    return(empty_plotly("No offsets to show", filename))
  }
  d <- d[order(d$datetime), , drop = FALSE]
  lay <- sensor_layout(d$sensor_position, layout)
  if (length(unlist(lay$panels)) == 0L) {
    return(empty_plotly("No velocity for this sensor", filename))
  }
  offset_colour <- "#7B3294"
  shown <- character(0)
  first <- function(name) {
    show <- !(name %in% shown)
    if (show) shown <<- c(shown, name)
    show
  }

  build_panel <- function(sensors, together) {
    p_i <- plotly::plot_ly(source = source)
    for (s in sensors) {
      sub <- d[d$sensor_position == s, , drop = FALSE]
      if (nrow(sub) == 0L) next
      dash <- if (together && identical(s, "inner")) "dot" else "solid"
      suffix <- if (together) paste0(" (", s, ")") else ""
      name <- paste0("HRM before correction", suffix)
      p_i <- plotly::add_trace(
        p_i, x = plotly_time(sub$datetime), y = sub$before,
        type = "scattergl", mode = "lines", name = name, legendgroup = name,
        showlegend = first(name),
        line = list(color = "#9E9E9E", width = 1, dash = dash),
        hovertemplate = "%{x}<br>%{y:.2f} cm/hr<extra>HRM</extra>"
      )
      name <- paste0("Offset removed", suffix)
      p_i <- plotly::add_trace(
        p_i, x = plotly_time(sub$datetime), y = sub$offset,
        type = "scattergl", mode = "lines", name = name, legendgroup = name,
        showlegend = first(name),
        line = list(color = offset_colour, width = 2, dash = dash),
        hovertemplate = "%{x}<br>Offset %{y:.2f} cm/hr<extra></extra>"
      )
      if (identical(model, "segment") && is.data.frame(minima) && nrow(minima) > 0L) {
        m <- minima[minima$sensor_position == s, , drop = FALSE]
        if (nrow(m) > 0L) {
          p_i <- plotly::add_trace(
            p_i, x = plotly_time(m$datetime), y = m$value,
            type = "scatter", mode = "markers", name = "Segment minimum",
            legendgroup = "minimum", showlegend = first("Segment minimum"),
            marker = list(color = offset_colour, size = 8, symbol = "circle"),
            hovertemplate = "<b>Segment minimum</b><br>%{x}<br>%{y:.2f} cm/hr<extra></extra>"
          )
        }
      }
    }
    if (identical(model, "gradient") && is.data.frame(anchors) && nrow(anchors) > 0L) {
      a <- anchors[!is.na(anchors$timestamp) & !is.na(anchors$vh_value), , drop = FALSE]
      if (nrow(a) > 0L) {
        p_i <- plotly::add_trace(
          p_i, x = plotly_time(a$timestamp), y = a$vh_value,
          type = "scatter", mode = "markers", name = "Zero-flow anchor",
          legendgroup = "anchor", showlegend = first("Zero-flow anchor"),
          marker = list(color = offset_colour, size = 9, symbol = "diamond"),
          hovertemplate = "<b>Zero-flow anchor</b><br>%{x}<br>%{y:.2f} cm/hr<extra></extra>"
        )
      }
    }
    plotly::layout(p_i, xaxis = classic_axis(type = "date"),
                   yaxis = classic_axis("Heat velocity (cm/hr)"))
  }

  stacked <- build_sensor_panels(lay, build_panel)
  n_panels <- length(lay$panels)
  shapes <- lapply(seq_len(n_panels), function(i) {
    list(type = "line", xref = "paper", x0 = 0, x1 = 1,
         yref = if (i == 1L) "y" else paste0("y", i), y0 = 0, y1 = 0,
         line = list(color = "#4D4D4D", width = 1, dash = "dash"))
  })
  if (identical(model, "segment")) {
    for (b in paste(format(breaks[!is.na(breaks)]), "00:00:00")) {
      shapes[[length(shapes) + 1L]] <- list(
        type = "line", xref = "x", yref = "paper", x0 = b, x1 = b, y0 = 0, y1 = 1,
        line = list(color = "#4D4D4D", width = 1, dash = "dash")
      )
    }
  }
  subtitle <- if (identical(model, "segment")) {
    "HRM before spacing correction; each segment's offset is its lowest velocity"
  } else {
    "HRM before spacing correction; the offset is joined between zero-flow anchors"
  }
  p <- classic_layout(
    stacked$p, "Zero-flow offset", subtitle, paste0("offset_", model),
    xaxis = classic_axis(type = "date"),
    annotations = stacked$annotations
  )
  p$x$layout$shapes <- shapes
  plotly_config(p, filename)
}

#' Build an interactive grid of calibration fits
#'
#' One panel per calibrated secondary method (columns) and sensor (rows): the
#' paired readings in the calibration window, the 1:1 line and the fitted curve,
#' with the fit's equation in the corner. With the sensors together, each
#' method's panel holds both sensors, their readings coloured by sensor and the
#' inner sensor's fit dotted.
#'
#' @param d Data frame from `sapfluxr::plot_data(x, "calibration")`:
#'   `sensor_position`, `method`, `primary` (corrected HRM, cm/hr) and
#'   `secondary` (cm/hr).
#' @param fits Calibration fits: `sensor_position`, `method`, `intercept`,
#'   `slope`, `quadratic`, `r_squared`, `n_points`, `calibrated`.
#' @param layout `"separate"`, `"together"`, `"outer"` or `"inner"`.
#' @param filename PNG export filename.
#' @param uirevision Zoom is kept across redraws while this stays the same.
#' @return A plotly object.
#' @keywords internal
#' @noRd
calibration_plotly <- function(d, fits, layout = "separate", filename = "calibration",
                               uirevision = "calibration") {
  none <- function() empty_plotly("No calibrated methods to show", filename)
  if (!is.data.frame(d) || !is.data.frame(fits) || nrow(fits) == 0L) return(none())
  d <- d[is.finite(d$primary) & is.finite(d$secondary), , drop = FALSE]
  kept <- fits[fits$calibrated %in% TRUE, , drop = FALSE]
  has_pts <- paste(kept$sensor_position, kept$method) %in%
    paste(d$sensor_position, d$method)
  kept <- kept[has_pts, , drop = FALSE]
  lay <- sensor_layout(unique(as.character(kept$sensor_position)), layout)
  kept <- kept[kept$sensor_position %in% unlist(lay$panels), , drop = FALSE]
  if (nrow(kept) == 0L) return(none())

  rows <- lay$panels
  methods <- sort(unique(as.character(kept$method)))
  colours <- method_colours(methods)
  point_colours <- c(outer = "rgba(0,114,178,0.45)", inner = "rgba(213,94,0,0.45)")
  n_cols <- length(methods)
  panels <- vector("list", length(rows) * n_cols)
  annotations <- list()
  shown <- character(0)
  first_legend <- function(group) {
    show <- !(group %in% shown)
    if (show) shown <<- c(shown, group)
    show
  }

  for (r in seq_along(rows)) {
    for (j in seq_len(n_cols)) {
      m <- methods[[j]]
      idx <- (r - 1L) * n_cols + j
      fit_r <- kept[kept$sensor_position %in% rows[[r]] & kept$method == m, , drop = FALSE]
      sensors <- plot_sensor_order(fit_r$sensor_position)
      if (length(sensors) == 0L) {
        panels[[idx]] <- plotly::plotly_empty(type = "scatter", mode = "markers")
        next
      }
      together <- lay$together && length(rows[[r]]) > 1L
      sub_all <- d[d$sensor_position %in% sensors & d$method == m, , drop = FALSE]
      both <- range(c(sub_all$secondary, sub_all$primary))

      p_i <- plotly::plot_ly()
      equations <- character(0)
      for (s in sensors) {
        fit <- fit_r[fit_r$sensor_position == s, , drop = FALSE][1L, , drop = FALSE]
        sub <- sub_all[sub_all$sensor_position == s, , drop = FALSE]
        x_fit <- seq(min(sub$secondary), max(sub$secondary), length.out = 100L)
        quad <- if ("quadratic" %in% names(fit)) as.numeric(fit$quadratic) else NA_real_
        has_quad <- is.finite(quad)
        y_fit <- fit$intercept + fit$slope * x_fit + if (has_quad) quad * x_fit^2 else 0
        points_group <- if (together) paste0("points_", s) else "points"
        fit_group <- if (together) paste0("fit_", s) else "fit"
        sensor_name <- plot_sensor_label(s)

        p_i <- plotly::add_trace(
          p_i, x = sub$secondary, y = sub$primary,
          type = "scatter", mode = "markers",
          name = if (together) paste("Paired readings,", tolower(sensor_name)) else "Paired readings",
          legendgroup = points_group, showlegend = first_legend(points_group),
          marker = list(
            color = if (together) unname(point_colours[[s]] %||% "rgba(102,102,102,0.45)")
                    else "rgba(102,102,102,0.45)",
            size = 5
          ),
          hovertemplate = paste0("<b>", sensor_name, "</b><br><b>", m, "</b> %{x:.2f} cm/hr<br>",
                                 "<b>HRM</b> %{y:.2f} cm/hr<extra></extra>")
        )
        p_i <- plotly::add_trace(
          p_i, x = x_fit, y = y_fit, type = "scatter", mode = "lines",
          name = if (together) paste("Fit,", tolower(sensor_name)) else "Fit",
          legendgroup = fit_group, showlegend = first_legend(fit_group),
          line = list(color = unname(colours[[m]]), width = 2,
                      dash = if (together && identical(s, "inner")) "dot" else "solid"),
          hoverinfo = "skip"
        )
        equations <- c(equations, paste0(
          if (together) paste0(sensor_name, ": ") else "",
          "y = ",
          if (has_quad) sprintf("%.4f x\u00b2 + ", quad) else "",
          sprintf("%.2f x %s %.2f", fit$slope, if (fit$intercept < 0) "-" else "+",
                  abs(fit$intercept)),
          sprintf(if (together) ", R\u00b2 = %.3f, n = %d" else "<br>R\u00b2 = %.3f, n = %d",
                  fit$r_squared, as.integer(fit$n_points))
        ))
      }
      p_i <- plotly::add_trace(
        p_i, x = both, y = both, type = "scatter", mode = "lines",
        name = "1:1 line", legendgroup = "oneone",
        showlegend = first_legend("oneone"),
        line = list(color = "#7F7F7F", width = 1, dash = "dash"),
        hoverinfo = "skip"
      )
      panels[[idx]] <- plotly::layout(
        p_i,
        xaxis = classic_axis(paste0(m, " (cm/hr)")),
        yaxis = classic_axis("Corrected HRM (cm/hr)")
      )

      x_dom <- if (idx == 1L) "x domain" else paste0("x", idx, " domain")
      y_dom <- if (idx == 1L) "y domain" else paste0("y", idx, " domain")
      label <- if (together) m else paste0(plot_sensor_label(sensors[[1L]]), ", ", m)
      annotations <- c(annotations, list(
        list(text = label,
             xref = x_dom, yref = y_dom, x = 0, y = 1,
             xanchor = "left", yanchor = "bottom",
             showarrow = FALSE, font = list(size = 12)),
        list(text = paste(equations, collapse = "<br>"), xref = x_dom, yref = y_dom,
             x = 1, y = 0, xanchor = "right", yanchor = "bottom", align = "right",
             showarrow = FALSE, font = list(size = 11))
      ))
    }
  }

  p <- if (length(panels) == 1L) {
    panels[[1L]]
  } else {
    plotly::subplot(panels, nrows = length(rows), titleX = TRUE, titleY = TRUE,
                    margin = c(0.06, 0.02, 0.08, 0.06))
  }
  p <- classic_layout(
    p, "Method calibration",
    paste0("Corrected HRM against each secondary method in the calibration window, ",
           "with the fitted calibration and the 1:1 line"),
    uirevision,
    legend_y = -0.16,
    margin = list(t = 70, b = 90),
    annotations = annotations
  )
  plotly_config(p, filename)
}

#' Velocity series for the sDMA plot
#'
#' @param x A `sapflow` object after [sapfluxr::apply_sdma()].
#' @return Data frame, one row per HRM reading: `datetime`, `sensor_position`,
#'   `hrm` (HRM velocity before sDMA), `secondary` (the calibrated secondary
#'   method), `sdma` and `source` (the method sDMA used), all velocities in
#'   cm/hr; attribute `"secondary"` names the secondary method. `NULL` before
#'   sDMA.
#' @keywords internal
#' @noRd
sdma_plot_series <- function(x) {
  vel <- if (!is.null(x)) x$velocity else NULL
  if (!is.data.frame(vel) || !all(c("vh_sdma_cm_hr", "sdma_source") %in% names(vel))) {
    return(NULL)
  }
  primary <- "HRM"
  secondary <- x$tree$sdma$secondary
  hrm <- vel[vel$method %in% primary, , drop = FALSE]
  if (all(is.na(hrm$vh_sdma_cm_hr))) return(NULL)

  # HRM as it stood before sDMA: the last correction applied to it.
  chain <- c("vh_wound_cm_hr", "vh_spacing_cm_hr", "vh_filled_cm_hr", "vh_raw_cm_hr")
  before <- rep(NA_real_, nrow(hrm))
  for (col in rev(intersect(chain, names(hrm)))) {
    v <- hrm[[col]]
    before[!is.na(v)] <- v[!is.na(v)]
  }

  sec_vh <- rep(NA_real_, nrow(hrm))
  if (length(secondary) == 1L && "vh_cal_cm_hr" %in% names(vel)) {
    sec <- vel[vel$method %in% secondary, , drop = FALSE]
    m <- match(paste(hrm$pulse_id, hrm$sensor_position),
               paste(sec$pulse_id, sec$sensor_position))
    sec_vh <- sec$vh_cal_cm_hr[m]
  }

  out <- data.frame(
    datetime = hrm$datetime,
    sensor_position = hrm$sensor_position,
    hrm = before,
    secondary = sec_vh,
    sdma = hrm$vh_sdma_cm_hr,
    source = hrm$sdma_source,
    stringsAsFactors = FALSE
  )
  attr(out, "secondary") <- if (length(secondary) == 1L) secondary else NA_character_
  out
}

#' The choices for "Methods to show" on the sDMA plot
#'
#' @param secondary The calibrated secondary method, or `NULL`/`NA`.
#' @return Named character vector of `"sdma"`, `"hrm"` and, with a secondary
#'   method, `"secondary"`.
#' @keywords internal
#' @noRd
sdma_show_choices <- function(secondary = NULL) {
  out <- c("sDMA" = "sdma", "HRM, corrected" = "hrm")
  if (length(secondary) == 1L && !is.na(secondary)) {
    out <- c(out, stats::setNames("secondary", paste0(secondary, ", calibrated")))
  }
  out
}

#' Build an interactive plot of the sDMA velocity
#'
#' The combined sDMA velocity as one line per sensor, coloured by the method
#' each reading was taken from (HRM in its colour, the secondary method in
#' its), so the switching shows along the diurnal cycle. Corrected HRM and
#' the calibrated secondary method can be drawn with it to compare (`show`).
#'
#' @param d Data frame from `sdma_plot_series()`.
#' @param layout `"separate"`, `"together"`, `"outer"` or `"inner"`.
#' @param source Plotly event source.
#' @param filename PNG export filename.
#' @param uirevision Zoom is kept across redraws while this stays the same.
#' @param show What to draw: `"sdma"` (the combined velocity, coloured by the
#'   method each reading is taken from), `"hrm"` (HRM as it was before sDMA)
#'   and `"secondary"` (the calibrated secondary method).
#' @return A plotly object.
#' @keywords internal
#' @noRd
sdma_plotly <- function(d, layout = "separate", source = "sdma", filename = "sdma",
                        uirevision = "sdma", show = c("sdma", "hrm", "secondary")) {
  if (!is.data.frame(d) || nrow(d) == 0L) {
    return(empty_plotly("No sDMA velocities to show", filename))
  }
  secondary <- attr(d, "secondary")
  if (is.null(secondary) || is.na(secondary)) secondary <- "Secondary"
  d <- d[order(d$datetime), , drop = FALSE]
  d$x_time <- plotly_time(d$datetime)
  colours <- method_colours(c("HRM", secondary))
  shown <- character(0)

  add_series <- function(p_i, x, y, name, line = NULL, opacity = 1) {
    show <- !(name %in% shown)
    if (show) shown <<- c(shown, name)
    plotly::add_trace(
      p_i, x = x, y = y,
      type = "scattergl", mode = "lines", connectgaps = FALSE,
      name = name, legendgroup = name, showlegend = show, opacity = opacity,
      line = line,
      hovertemplate = paste0("<b>", name, "</b><br>%{x}<br>%{y:.2f} cm/hr<extra></extra>")
    )
  }

  build_panel <- function(sensors, together) {
    p_i <- plotly::plot_ly(source = source)
    for (s in sensors) {
      sub <- d[d$sensor_position == s, , drop = FALSE]
      dash <- if (together && identical(s, "inner")) "dot" else "solid"
      suffix <- if (together) paste0(" (", s, ")") else ""
      # The velocities compared with sDMA are drawn under it, HRM in grey
      # and the secondary method faded, so they stand apart from the sDMA
      # line taken from them.
      if ("hrm" %in% show) {
        p_i <- add_series(p_i, sub$x_time, sub$hrm, paste0("HRM, corrected", suffix),
                          line = list(color = "#9E9E9E", width = 1, dash = dash))
      }
      if ("secondary" %in% show && any(!is.na(sub$secondary))) {
        p_i <- add_series(p_i, sub$x_time, sub$secondary,
                          paste0(secondary, ", calibrated", suffix),
                          line = list(color = unname(colours[[secondary]]), width = 1,
                                      dash = dash),
                          opacity = 0.5)
      }
      if (!"sdma" %in% show) next
      # One trace per source; the readings either side of a switch are kept in
      # both so the combined line has no gaps.
      src <- ifelse(sub$source %in% secondary, secondary, "HRM")
      for (m in unique(src[!is.na(sub$sdma)])) {
        is_m <- src == m
        keep <- is_m | c(is_m[-1L], FALSE) | c(FALSE, is_m[-length(is_m)])
        y <- ifelse(keep, sub$sdma, NA_real_)
        p_i <- add_series(p_i, sub$x_time, y, paste0("sDMA from ", m, suffix),
                          line = list(color = unname(colours[[m]]), width = 1.6,
                                      dash = dash))
      }
    }
    plotly::layout(
      p_i,
      xaxis = classic_axis(type = "date"),
      yaxis = classic_axis("Heat velocity (cm/hr)")
    )
  }

  lay <- sensor_layout(d$sensor_position, layout)
  if (length(unlist(lay$panels)) == 0L) {
    return(empty_plotly("No readings for that sensor", filename))
  }
  built <- build_sensor_panels(lay, build_panel)
  p <- classic_layout(
    built$p, "sDMA",
    paste0("Combined heat velocity coloured by the method each reading is taken from",
           if (lay$together) "; inner sensor dotted" else ""),
    uirevision,
    xaxis = classic_axis(type = "date"),
    annotations = built$annotations
  )
  plotly_config(p, filename)
}

#' Build an interactive sap flow or sap flux density plot
#'
#' Daily totals are grouped bars; hourly totals, cumulative totals and tree
#' sap flow are lines;
#' sap flux density follows the sensor layout (one panel per sensor, the
#' sensors together with the inner dotted, or one sensor). Colours follow the
#' method.
#'
#' @param d Data frame from `sapfluxr::plot_data(x, "flux", level = level)`.
#' @param level One of `"daily"`, `"hourly"`, `"tree"`, `"density"` or
#'   `"cumulative"` (running total of the daily totals).
#' @param layout For sap flux density: `"separate"`, `"together"`, `"outer"`
#'   or `"inner"`.
#' @param source Plotly event source.
#' @param filename PNG export filename.
#' @return A plotly object.
#' @keywords internal
#' @noRd
flux_plotly <- function(d, level = c("daily", "hourly", "tree", "density", "cumulative"),
                        layout = "separate", source = "water_use",
                        filename = "water_use") {
  level <- match.arg(level)
  if (!is.data.frame(d) || nrow(d) == 0L) {
    return(empty_plotly("No water use to show", filename))
  }
  spec <- switch(
    level,
    cumulative = list(x = "date", y = "q_cumulative_l", title = "Cumulative sap flow",
                      subtitle = "Running total of daily tree sap flow per method",
                      y_title = "Sap flow (L)", hover = "%{y:,.0f} L"),
    daily = list(x = "date", y = "q_total_l", title = "Sap flow",
                 subtitle = "Daily tree sap flow per method",
                 y_title = "Sap flow (L/day)", hover = "%{y:.1f} L"),
    hourly = list(x = "hour", y = "q_total_l", title = "Sap flow",
                  subtitle = "Hourly tree sap flow per method",
                  y_title = "Sap flow (L/hr)", hover = "%{y:.2f} L"),
    tree = list(x = "datetime", y = "q_total_l_hr", title = "Sap flow",
                subtitle = "Tree sap flow at each reading per method",
                y_title = "Sap flow (L/hr)", hover = "%{y:.3f} L/hr"),
    density = list(x = "datetime", y = "jv_cm3_cm2_hr", title = "Sap flux density",
                   subtitle = "Sap flux density by sensor position per method",
                   y_title = "Sap flux density<br>(cm\u00b3 cm\u207b\u00b2 hr\u207b\u00b9)",
                   hover = "%{y:.2f} cm\u00b3 cm\u207b\u00b2 hr\u207b\u00b9")
  )
  d <- d[order(d[[spec$x]]), , drop = FALSE]
  d$x_val <- plotly_time(d[[spec$x]])
  methods <- unique(as.character(d$method))
  methods <- methods[!is.na(methods)]
  colours <- method_colours(methods)
  hover_tpl <- paste0("<b>%{fullData.name}</b><br>%{x}<br>", spec$hover, "<extra></extra>")
  shown <- character(0)

  add_methods <- function(p_i, rows, suffix = "", dash = "solid") {
    for (m in methods) {
      sub <- rows[rows$method %in% m, , drop = FALSE]
      if (nrow(sub) == 0L) next
      name <- paste0(m, suffix)
      show <- !(name %in% shown)
      if (show) shown <<- c(shown, name)
      col_m <- unname(colours[[m]])
      p_i <- if (identical(level, "daily")) {
        plotly::add_trace(p_i, x = sub$x_val, y = sub[[spec$y]], type = "bar",
                          name = name, legendgroup = name, showlegend = show,
                          marker = list(color = col_m), hovertemplate = hover_tpl)
      } else if (identical(level, "cumulative") && "days_missing" %in% names(sub)) {
        plotly::add_trace(p_i, x = sub$x_val, y = sub[[spec$y]], customdata = sub$days_missing,
                          type = "scatter", mode = "lines",
                          name = name, legendgroup = name, showlegend = show,
                          line = list(color = col_m, width = 1.5),
                          hovertemplate = paste0("<b>%{fullData.name}</b><br>%{x}<br>",
                                                 spec$hover, "<br>Days with no total: %{customdata}",
                                                 "<extra></extra>"))
      } else {
        plotly::add_trace(p_i, x = sub$x_val, y = sub[[spec$y]],
                          type = "scattergl", mode = "lines",
                          name = name, legendgroup = name, showlegend = show,
                          line = list(color = col_m, width = 1.2, dash = dash),
                          hovertemplate = hover_tpl)
      }
    }
    plotly::layout(p_i, xaxis = classic_axis(type = "date"),
                   yaxis = classic_axis(spec$y_title))
  }

  layout_extra <- list(xaxis = classic_axis(type = "date"))
  if (identical(level, "density")) {
    lay <- sensor_layout(d$sensor_position, layout)
    if (length(unlist(lay$panels)) == 0L) {
      return(empty_plotly("No sap flux density for that sensor", filename))
    }
    built <- build_sensor_panels(lay, function(sensors, together) {
      p_i <- plotly::plot_ly(source = source)
      for (s in sensors) {
        p_i <- add_methods(
          p_i, d[d$sensor_position %in% s, , drop = FALSE],
          suffix = if (together) paste0(" (", s, ")") else "",
          dash = if (together && identical(s, "inner")) "dot" else "solid"
        )
      }
      p_i
    })
    p <- built$p
    layout_extra$annotations <- built$annotations
    if (lay$together) {
      layout_extra$yaxis <- classic_axis(spec$y_title)
      spec$subtitle <- "Sap flux density per method; inner sensor dotted"
    }
  } else {
    p <- add_methods(plotly::plot_ly(source = source), d)
    layout_extra$yaxis <- classic_axis(spec$y_title)
    if (identical(level, "daily")) layout_extra$barmode <- "group"
  }

  p <- do.call(classic_layout, c(
    list(p = p, title = spec$title, subtitle = spec$subtitle,
         uirevision = paste0("water_use_", level)),
    layout_extra
  ))
  plotly_config(p, filename)
}
