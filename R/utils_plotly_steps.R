# Interactive plots for the correction, calibration, sDMA and water-use pages.
# Drafted by the Antigravity CLI from a spec and reviewed. They share the
# ggplot2::theme_classic() look of zero_flow_plotly(): white background, black
# axis lines, outside ticks, no grid, and a left-aligned title with a subtitle.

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
#' @return A plotly title list, left-aligned.
#' @keywords internal
#' @noRd
classic_title <- function(title, subtitle = NULL) {
  text <- title
  if (length(subtitle) > 0L && !is.na(subtitle[1L]) && nzchar(subtitle[1L])) {
    text <- paste0(text, "<br><sup>", subtitle[1L], "</sup>")
  }
  list(text = text, x = 0, xanchor = "left")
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
  plotly::layout(
    p,
    title = classic_title(title, subtitle),
    paper_bgcolor = "white",
    plot_bgcolor = "white",
    legend = list(orientation = "h", x = 0, y = legend_y, yanchor = "top"),
    hovermode = "closest",
    dragmode = "zoom",
    margin = margin,
    uirevision = uirevision,
    ...
  )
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

#' Build an interactive plot of velocity after each correction step
#'
#' One panel per sensor, one line per correction stage. A legend entry toggles
#' its stage in every panel.
#'
#' @param d Data frame from `sapfluxr::plot_data(x, "corrections")`: `datetime`,
#'   `sensor_position`, `stage` (factor in pipeline order), `value` (cm/hr).
#' @param focus Optional stage name. That stage and the one before it are shown;
#'   the others start hidden (`"legendonly"`) and can be ticked on.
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
  stages <- if (is.factor(d$stage)) intersect(levels(d$stage), present) else present
  colours <- stage_colours(stages)

  visible_stages <- stages
  idx <- if (length(focus) == 1L) match(focus, stages) else NA_integer_
  if (!is.na(idx)) visible_stages <- stages[max(1L, idx - 1L):idx]

  sensors <- plot_sensor_order(d$sensor_position)
  hover_tpl <- "<b>%{fullData.name}</b><br>%{x}<br>%{y:.2f} cm/hr<extra></extra>"
  shown <- character(0)

  build_panel <- function(s) {
    p_i <- plotly::plot_ly(source = source)
    d_s <- d[d$sensor_position == s, , drop = FALSE]
    for (st in stages) {
      sub <- d_s[as.character(d_s$stage) == st, , drop = FALSE]
      if (nrow(sub) == 0L) next
      show_leg <- !(st %in% shown)
      if (show_leg) shown <<- c(shown, st)
      p_i <- plotly::add_trace(
        p_i,
        x = sub$x_time, y = sub$value,
        type = "scattergl", mode = "lines",
        name = st, legendgroup = st, showlegend = show_leg,
        visible = if (st %in% visible_stages) TRUE else "legendonly",
        line = list(color = unname(colours[[st]]),
                    width = if (identical(st, "Raw")) 1 else 1.2),
        hovertemplate = hover_tpl
      )
    }
    plotly::layout(
      p_i,
      xaxis = classic_axis(type = "date"),
      yaxis = classic_axis("Heat velocity (cm/hr)")
    )
  }

  stacked <- stack_sensor_panels(lapply(sensors, build_panel), sensors)

  # A dashed zero line in each panel, so offsets are easy to judge.
  shapes <- lapply(seq_along(sensors), function(i) {
    list(type = "line", xref = "paper", x0 = 0, x1 = 1,
         yref = if (i == 1L) "y" else paste0("y", i), y0 = 0, y1 = 0,
         line = list(color = "#4D4D4D", width = 1, dash = "dash"))
  })
  marks <- marks[!is.na(marks)]
  for (m in plotly_time(marks)) {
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

#' Build an interactive grid of calibration fits
#'
#' One panel per sensor (rows) and calibrated secondary method (columns): the
#' paired readings in the handover window, the 1:1 line and the fitted curve,
#' with the fit's equation in the corner.
#'
#' @param d Data frame from `sapfluxr::plot_data(x, "calibration")`:
#'   `sensor_position`, `method`, `primary` (corrected HRM, cm/hr) and
#'   `secondary` (cm/hr).
#' @param fits Calibration fits: `sensor_position`, `method`, `intercept`,
#'   `slope`, `quadratic`, `r_squared`, `n_points`, `calibrated`.
#' @param filename PNG export filename.
#' @param uirevision Zoom is kept across redraws while this stays the same.
#' @return A plotly object.
#' @keywords internal
#' @noRd
calibration_plotly <- function(d, fits, filename = "calibration",
                               uirevision = "calibration") {
  none <- function() empty_plotly("No calibrated methods to show", filename)
  if (!is.data.frame(d) || !is.data.frame(fits) || nrow(fits) == 0L) return(none())
  d <- d[is.finite(d$primary) & is.finite(d$secondary), , drop = FALSE]
  kept <- fits[fits$calibrated %in% TRUE, , drop = FALSE]
  has_pts <- paste(kept$sensor_position, kept$method) %in%
    paste(d$sensor_position, d$method)
  kept <- kept[has_pts, , drop = FALSE]
  if (nrow(kept) == 0L) return(none())

  sensors <- plot_sensor_order(kept$sensor_position)
  methods <- sort(unique(as.character(kept$method)))
  colours <- method_colours(methods)
  n_cols <- length(methods)
  panels <- vector("list", length(sensors) * n_cols)
  annotations <- list()
  shown <- character(0)
  first_legend <- function(group) {
    show <- !(group %in% shown)
    if (show) shown <<- c(shown, group)
    show
  }

  for (r in seq_along(sensors)) {
    for (j in seq_len(n_cols)) {
      s <- sensors[[r]]
      m <- methods[[j]]
      idx <- (r - 1L) * n_cols + j
      fit <- kept[kept$sensor_position == s & kept$method == m, , drop = FALSE]
      if (nrow(fit) == 0L) {
        panels[[idx]] <- plotly::plotly_empty(type = "scatter", mode = "markers")
        next
      }
      fit <- fit[1L, , drop = FALSE]
      sub <- d[d$sensor_position == s & d$method == m, , drop = FALSE]

      both <- range(c(sub$secondary, sub$primary))
      x_fit <- seq(min(sub$secondary), max(sub$secondary), length.out = 100L)
      quad <- if ("quadratic" %in% names(fit)) as.numeric(fit$quadratic) else NA_real_
      has_quad <- is.finite(quad)
      y_fit <- fit$intercept + fit$slope * x_fit + if (has_quad) quad * x_fit^2 else 0

      p_i <- plotly::plot_ly()
      p_i <- plotly::add_trace(
        p_i, x = sub$secondary, y = sub$primary,
        type = "scatter", mode = "markers",
        name = "Paired readings", legendgroup = "points",
        showlegend = first_legend("points"),
        marker = list(color = "rgba(102,102,102,0.45)", size = 5),
        hovertemplate = paste0("<b>", m, "</b> %{x:.2f} cm/hr<br>",
                               "<b>HRM</b> %{y:.2f} cm/hr<extra></extra>")
      )
      p_i <- plotly::add_trace(
        p_i, x = both, y = both, type = "scatter", mode = "lines",
        name = "1:1 line", legendgroup = "oneone",
        showlegend = first_legend("oneone"),
        line = list(color = "#7F7F7F", width = 1, dash = "dash"),
        hoverinfo = "skip"
      )
      p_i <- plotly::add_trace(
        p_i, x = x_fit, y = y_fit, type = "scatter", mode = "lines",
        name = "Fit", legendgroup = "fit", showlegend = first_legend("fit"),
        line = list(color = unname(colours[[m]]), width = 2),
        hoverinfo = "skip"
      )
      panels[[idx]] <- plotly::layout(
        p_i,
        xaxis = classic_axis(paste0(m, " (cm/hr)")),
        yaxis = classic_axis("Corrected HRM (cm/hr)")
      )

      x_dom <- if (idx == 1L) "x domain" else paste0("x", idx, " domain")
      y_dom <- if (idx == 1L) "y domain" else paste0("y", idx, " domain")
      equation <- paste0(
        "y = ",
        if (has_quad) sprintf("%.4f x\u00b2 + ", quad) else "",
        sprintf("%.2f x %s %.2f", fit$slope, if (fit$intercept < 0) "-" else "+",
                abs(fit$intercept)),
        sprintf("<br>R\u00b2 = %.3f, n = %d", fit$r_squared, as.integer(fit$n_points))
      )
      annotations <- c(annotations, list(
        list(text = paste0(plot_sensor_label(s), ", ", m),
             xref = x_dom, yref = y_dom, x = 0, y = 1,
             xanchor = "left", yanchor = "bottom",
             showarrow = FALSE, font = list(size = 12)),
        list(text = equation, xref = x_dom, yref = y_dom, x = 1, y = 0,
             xanchor = "right", yanchor = "bottom", align = "right",
             showarrow = FALSE, font = list(size = 11))
      ))
    }
  }

  p <- if (length(panels) == 1L) {
    panels[[1L]]
  } else {
    plotly::subplot(panels, nrows = length(sensors), titleX = TRUE, titleY = TRUE,
                    margin = c(0.06, 0.02, 0.08, 0.06))
  }
  p <- classic_layout(
    p, "Method calibration",
    paste0("Corrected HRM against each secondary method in the handover window, ",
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

#' Build an interactive plot of the sDMA velocity
#'
#' One panel per sensor: the combined sDMA velocity, with the readings taken
#' from the secondary method marked in its colour. Corrected HRM and the
#' calibrated secondary method start hidden and can be ticked on to compare.
#'
#' @param d Data frame from `sdma_plot_series()`.
#' @param source Plotly event source.
#' @param filename PNG export filename.
#' @param uirevision Zoom is kept across redraws while this stays the same.
#' @return A plotly object.
#' @keywords internal
#' @noRd
sdma_plotly <- function(d, source = "sdma", filename = "sdma", uirevision = "sdma") {
  if (!is.data.frame(d) || nrow(d) == 0L) {
    return(empty_plotly("No sDMA velocities to show", filename))
  }
  secondary <- attr(d, "secondary")
  if (is.null(secondary) || is.na(secondary)) secondary <- "Secondary"
  d <- d[order(d$datetime), , drop = FALSE]
  d$x_time <- plotly_time(d$datetime)
  colours <- method_colours(c("HRM", secondary))
  sensors <- plot_sensor_order(d$sensor_position)
  shown <- character(0)

  add_series <- function(p_i, sub, y, name, line = NULL, marker = NULL,
                         mode = "lines", visible = TRUE) {
    show <- !(name %in% shown)
    if (show) shown <<- c(shown, name)
    plotly::add_trace(
      p_i, x = sub$x_time, y = y,
      type = "scattergl", mode = mode,
      name = name, legendgroup = name, showlegend = show, visible = visible,
      line = line, marker = marker,
      hovertemplate = paste0("<b>", name, "</b><br>%{x}<br>%{y:.2f} cm/hr<extra></extra>")
    )
  }

  build_panel <- function(s) {
    sub <- d[d$sensor_position == s, , drop = FALSE]
    p_i <- plotly::plot_ly(source = source)
    p_i <- add_series(p_i, sub, sub$hrm, "HRM, corrected",
                      line = list(color = unname(colours[["HRM"]]), width = 1),
                      visible = "legendonly")
    if (any(!is.na(sub$secondary))) {
      p_i <- add_series(p_i, sub, sub$secondary, paste0(secondary, ", calibrated"),
                        line = list(color = unname(colours[[secondary]]), width = 1),
                        visible = "legendonly")
    }
    p_i <- add_series(p_i, sub, sub$sdma, "sDMA",
                      line = list(color = "#333333", width = 1.2))
    used <- sub[sub$source %in% secondary & !is.na(sub$sdma), , drop = FALSE]
    if (nrow(used) > 0L) {
      p_i <- add_series(p_i, used, used$sdma, paste0(secondary, " used"), mode = "markers",
                        marker = list(color = unname(colours[[secondary]]), size = 4))
    }
    plotly::layout(
      p_i,
      xaxis = classic_axis(type = "date"),
      yaxis = classic_axis("Heat velocity (cm/hr)")
    )
  }

  stacked <- stack_sensor_panels(lapply(sensors, build_panel), sensors)
  p <- classic_layout(
    stacked$p, "sDMA",
    if (any(d$source %in% secondary & !is.na(d$sdma))) {
      paste0("Combined heat velocity; readings taken from ", secondary, " are marked")
    } else {
      "Combined heat velocity; HRM is used throughout"
    },
    uirevision,
    xaxis = classic_axis(type = "date"),
    annotations = stacked$annotations
  )
  plotly_config(p, filename)
}

#' Build an interactive sap flow or sap flux density plot
#'
#' Daily totals are grouped bars; hourly totals and tree sap flow are lines;
#' sap flux density has one panel per sensor. Colours follow the method.
#'
#' @param d Data frame from `sapfluxr::plot_data(x, "flux", level = level)`.
#' @param level One of `"daily"`, `"hourly"`, `"tree"` or `"density"`.
#' @param source Plotly event source.
#' @param filename PNG export filename.
#' @return A plotly object.
#' @keywords internal
#' @noRd
flux_plotly <- function(d, level = c("daily", "hourly", "tree", "density"),
                        source = "water_use", filename = "water_use") {
  level <- match.arg(level)
  if (!is.data.frame(d) || nrow(d) == 0L) {
    return(empty_plotly("No water use to show", filename))
  }
  spec <- switch(
    level,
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

  add_methods <- function(p_i, rows) {
    for (m in methods) {
      sub <- rows[rows$method %in% m, , drop = FALSE]
      if (nrow(sub) == 0L) next
      show <- !(m %in% shown)
      if (show) shown <<- c(shown, m)
      col_m <- unname(colours[[m]])
      p_i <- if (identical(level, "daily")) {
        plotly::add_trace(p_i, x = sub$x_val, y = sub[[spec$y]], type = "bar",
                          name = m, legendgroup = m, showlegend = show,
                          marker = list(color = col_m), hovertemplate = hover_tpl)
      } else {
        plotly::add_trace(p_i, x = sub$x_val, y = sub[[spec$y]],
                          type = "scattergl", mode = "lines",
                          name = m, legendgroup = m, showlegend = show,
                          line = list(color = col_m, width = 1.2),
                          hovertemplate = hover_tpl)
      }
    }
    plotly::layout(p_i, xaxis = classic_axis(type = "date"),
                   yaxis = classic_axis(spec$y_title))
  }

  layout_extra <- list(xaxis = classic_axis(type = "date"))
  if (identical(level, "density")) {
    sensors <- plot_sensor_order(d$sensor_position)
    panels <- lapply(sensors, function(s) {
      add_methods(plotly::plot_ly(source = source), d[d$sensor_position %in% s, , drop = FALSE])
    })
    stacked <- stack_sensor_panels(panels, sensors)
    p <- stacked$p
    layout_extra$annotations <- stacked$annotations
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
