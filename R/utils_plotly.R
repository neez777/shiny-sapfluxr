# Shared plotly helpers for the interactive velocity and pulse-trace plots.
# Drafted by the Antigravity CLI from a spec and reviewed.

#' Assign stable hex colours to heat-pulse velocity methods
#'
#' Maps known heat-pulse calculation methods to fixed hex colours across plots.
#' Savitzky-Golay variants (ending in `"_SG"`) inherit their base method colour,
#' and any unrecognised methods are assigned colours from a fixed fallback
#' palette in order of appearance.
#'
#' @param methods Character vector of method names.
#' @return A named character vector of hex colour strings matching `methods`.
#' @keywords internal
#' @noRd
method_colours <- function(methods) {
  methods <- as.character(methods)
  if (length(methods) == 0L) {
    return(stats::setNames(character(0), character(0)))
  }

  known <- c(
    HRM = "#1B9E77",
    MHR = "#D95F02",
    Tmax_Coh = "#7570B3",
    Tmax_Klu = "#E7298A",
    sDMA = "#000000"
  )
  fallback <- c("#66A61E", "#E6AB02", "#A6761D", "#666666")

  base <- sub("_SG$", "", methods)
  unknown <- unique(base[!is.na(base) & !(base %in% names(known))])
  if (length(unknown) > 0L) {
    extra <- stats::setNames(
      fallback[(seq_along(unknown) - 1L) %% length(fallback) + 1L],
      unknown
    )
    known <- c(known, extra)
  }

  stats::setNames(unname(known[base]), methods)
}

#' Apply standard modebar configuration to a plotly widget
#'
#' @param p A plotly object.
#' @param filename Character string used as the default PNG export filename.
#' @return The configured plotly object.
#' @keywords internal
#' @noRd
plotly_config <- function(p, filename) {
  plotly::config(
    p,
    displaylogo = FALSE,
    modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d"),
    toImageButtonOptions = list(
      format = "png",
      filename = filename,
      scale = 2
    )
  )
}

#' Build an interactive heat-velocity time-series plot
#'
#' Draws heat-pulse velocity traces by calculation method and radial sensor
#' position, either combined into one panel or stacked into separate sensor
#' panels, with click events registered for pulse inspection.
#'
#' @param d Data frame with columns `datetime` (`POSIXct`), `pulse_id`,
#'   `method`, `sensor_position` (`"outer"`/`"inner"`), `value` (numeric), and
#'   `quality_flag`.
#' @param layout Character string: `"together"` for a single panel,
#'   `"separate"` for one stacked panel per sensor present, or `"outer"` /
#'   `"inner"` for that sensor alone.
#' @param source Character string identifying the plotly event source.
#' @param selected_time Optional `POSIXct` timestamp to mark with a vertical
#'   dashed line across every panel.
#' @param y_title Character string for the y-axis title.
#' @param title,subtitle Plot title and subtitle; by default the subtitle says
#'   what is shown for the chosen layout.
#' @param filename Character string for the PNG export filename.
#' @param flags Whether to mark readings flagged WARNING, SUSPECT or ERROR
#'   with points in the flag's colour (one legend entry per flag). Readings
#'   filled by gap filling are marked "Filled" instead.
#' @return A plotly object with click events registered.
#' @keywords internal
#' @noRd
velocity_plotly <- function(
  d,
  layout = c("together", "separate", "outer", "inner"),
  source,
  selected_time = NULL,
  y_title = "Heat velocity (cm/hr)",
  title = "Heat velocity",
  subtitle = NULL,
  filename = "velocity",
  flags = FALSE
) {
  layout <- match.arg(layout)
  # One sensor alone is a separate-panel plot with a single panel.
  if (layout %in% c("outer", "inner")) {
    if (is.data.frame(d)) d <- d[d$sensor_position == layout, , drop = FALSE]
    layout <- "separate"
  }
  if (is.null(d) || !is.data.frame(d) || nrow(d) == 0L) {
    p <- plotly::layout(
      plotly::plotly_empty(type = "scatter", mode = "markers", source = source),
      title = list(text = "No velocity data for this sensor")
    )
    return(plotly::event_register(plotly_config(p, filename), "plotly_click"))
  }

  d <- d[order(d$datetime), , drop = FALSE]
  d$x_time <- format(d$datetime, "%Y-%m-%d %H:%M:%S")

  methods <- unique(as.character(d$method))
  colours <- method_colours(methods)
  present_sensors <- unique(as.character(d$sensor_position))
  sensor_order <- c("outer", "inner")
  sensors <- c(
    sensor_order[sensor_order %in% present_sensors],
    setdiff(present_sensors, sensor_order)
  )

  sensor_label <- function(s) {
    if (identical(s, "outer")) {
      "Outer sensor"
    } else if (identical(s, "inner")) {
      "Inner sensor"
    } else {
      paste0(toupper(substr(s, 1L, 1L)), substr(s, 2L, nchar(s)), " sensor")
    }
  }

  flag_colours <- c(WARNING = "#E69F00", SUSPECT = "#7570B3", ERROR = "#D95F02",
                    Filled = "#1B9E77")
  if (flags && "quality_flag" %in% names(d)) {
    # Readings filled by fill_gaps() are marked as filled, not as warnings.
    d$flag_group <- d$quality_flag
    if ("flag_reason" %in% names(d)) {
      d$flag_group[grepl("interpolated", d$flag_reason, fixed = TRUE)] <- "Filled"
    }
  }
  hover_tpl <- paste0(
    "<b>%{fullData.name}</b><br>%{x}<br>%{y:.2f} cm/hr",
    "<br>Pulse %{customdata}<extra></extra>"
  )
  shown_methods <- character(0)

  build_panel <- function(panel_sensors, separate_mode) {
    p_i <- plotly::plot_ly(source = source)
    for (m in methods) {
      col_m <- unname(colours[[m]])
      for (s in panel_sensors) {
        sub <- d[d$method == m & d$sensor_position == s, , drop = FALSE]
        if (nrow(sub) == 0L) next
        if (separate_mode) {
          tr_name <- m
          show_leg <- !(m %in% shown_methods)
          if (show_leg) shown_methods <<- c(shown_methods, m)
          line_spec <- list(color = col_m)
          leg_grp <- m
        } else {
          tr_name <- paste(m, s)
          show_leg <- TRUE
          line_spec <- list(
            color = col_m,
            dash = if (identical(s, "inner")) "dot" else "solid"
          )
          leg_grp <- NULL
        }
        p_i <- plotly::add_trace(
          p_i,
          x = sub$x_time,
          y = sub$value,
          type = "scattergl",
          mode = "lines",
          name = tr_name,
          legendgroup = leg_grp,
          showlegend = show_leg,
          line = line_spec,
          customdata = I(sub$pulse_id),
          hovertemplate = hover_tpl
        )
      }
    }
    if (flags && "quality_flag" %in% names(d)) {
      for (flag in names(flag_colours)) {
        sub <- d[d$sensor_position %in% panel_sensors & d$flag_group %in% flag &
                   !is.na(d$value), , drop = FALSE]
        if (nrow(sub) == 0L) next
        show_leg <- !(flag %in% shown_methods)
        if (show_leg) shown_methods <<- c(shown_methods, flag)
        reason <- if ("flag_reason" %in% names(sub)) as.character(sub$flag_reason) else ""
        reason[is.na(reason)] <- ""
        p_i <- plotly::add_trace(
          p_i, x = sub$x_time, y = sub$value,
          type = "scattergl", mode = "markers",
          name = flag, legendgroup = flag, showlegend = show_leg,
          marker = list(color = unname(flag_colours[[flag]]), size = 6),
          customdata = I(sub$pulse_id), text = reason,
          hovertemplate = paste0("<b>", flag, "</b> %{text}<br>%{x}<br>%{y:.2f} cm/hr",
                                 "<br>Pulse %{customdata}<extra></extra>")
        )
      }
    }
    # The zero line is part of the axis, not a shape, so the selected-pulse
    # line sent later by a proxy does not remove it.
    plotly::layout(
      p_i,
      xaxis = classic_axis(type = "date"),
      yaxis = classic_axis(y_title, zeroline = TRUE, zerolinecolor = "#BFBFBF",
                           zerolinewidth = 1)
    )
  }

  annotations <- list()
  if (identical(layout, "separate")) {
    panels <- lapply(sensors, function(s) fill_empty_panel(build_panel(s, separate_mode = TRUE)))
    p <- if (length(panels) == 1L) {
      panels[[1L]]
    } else {
      plotly::subplot(
        panels,
        nrows = length(panels),
        shareX = TRUE,
        titleY = TRUE,
        margin = 0.04
      )
    }
    for (i in seq_along(sensors)) {
      y_dom <- if (i == 1L) "y domain" else paste0("y", i, " domain")
      annotations[[i]] <- list(
        text = sensor_label(sensors[[i]]),
        xref = "paper",
        yref = y_dom,
        x = 0,
        y = 1,
        xanchor = "left",
        yanchor = "bottom",
        showarrow = FALSE,
        font = list(size = 12)
      )
    }
  } else {
    p <- fill_empty_panel(build_panel(sensors, separate_mode = FALSE))
  }

  shapes <- list()
  if (!is.null(selected_time) && length(selected_time) >= 1L &&
      !is.na(selected_time[[1L]])) {
    sel_x <- if (inherits(selected_time, "POSIXt")) {
      format(selected_time[[1L]], "%Y-%m-%d %H:%M:%S")
    } else {
      as.character(selected_time[[1L]])
    }
    shapes[[1L]] <- list(
      type = "line",
      xref = "x",
      yref = "paper",
      x0 = sel_x,
      x1 = sel_x,
      y0 = 0,
      y1 = 1,
      line = list(color = "#666666", width = 1.5, dash = "dash")
    )
  }

  if (is.null(subtitle)) {
    subtitle <- if (identical(layout, "separate")) {
      "Uncorrected heat velocity by method, one panel per sensor"
    } else {
      "Uncorrected heat velocity by method; inner sensor dotted"
    }
    if (flags) subtitle <- paste0(subtitle, "; flagged readings marked by flag")
  }
  layout_args <- list(
    p = p,
    title = title,
    subtitle = subtitle,
    # Keep the y zoom when the plot is redrawn.
    uirevision = "velocity",
    xaxis = classic_axis(type = "date")
  )
  if (length(shapes) > 0L) layout_args$shapes <- shapes
  if (length(annotations) > 0L) layout_args$annotations <- annotations

  p <- do.call(classic_layout, layout_args)
  # plotly drops shapes added by layout() to a subplot, so set them directly.
  if (length(shapes) > 0L && !is.null(p$x$layout)) p$x$layout$shapes <- shapes
  p <- plotly_config(p, filename)
  plotly::event_register(p, "plotly_click")
}

#' Build an interactive single heat-pulse temperature-rise plot
#'
#' Visualises downstream and upstream thermistor temperature rises for a single
#' heat pulse, with optional shading for the pre-pulse baseline, the heat
#' pulse itself and the HRM averaging window, and a marker on each thermistor's peak rise (the
#' downstream peak used by MHR and Tmax, and the upstream peak used by MHR).
#'
#' @param df Data frame returned by `sapfluxr::plot_data(x, "pulse", ...)`,
#'   with attributes `"windows"`, `"markers"`, `"pulse_id"`, and `"datetime"`.
#' @param layout Character string: `"separate"` for one stacked panel per
#'   sensor present, `"together"` for a single combined panel, or `"outer"` /
#'   `"inner"` for that sensor alone.
#' @param show Character vector of overlays to display; any subset of
#'   `c("baseline", "pulse", "hrm", "peaks", "peaks_sg")` ("peaks_sg": the
#'   smoothed-trace peaks of the `_SG` methods).
#' @param filename Character string for the PNG export filename.
#' @return A plotly object.
#' @keywords internal
#' @noRd
pulse_plotly <- function(
  df,
  layout = c("separate", "together", "outer", "inner"),
  show = c("baseline", "pulse", "hrm", "peaks"),
  filename = "pulse"
) {
  layout <- match.arg(layout)
  only <- NULL
  if (layout %in% c("outer", "inner")) {
    only <- layout
    layout <- "separate"
    if (is.data.frame(df) && !only %in% df$sensor_position) df <- df[0, , drop = FALSE]
  }
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0L) {
    p <- plotly::layout(
      plotly::plotly_empty(type = "scatter", mode = "markers"),
      title = list(text = "No trace for this pulse and sensor")
    )
    return(plotly_config(p, filename))
  }

  df <- df[order(df$time_s), , drop = FALSE]
  windows <- attr(df, "windows")
  markers <- attr(df, "markers")

  dir_colours <- c(downstream = "#D95F02", upstream = "#1B9E77")
  dir_order <- c("downstream", "upstream")
  present_sensors <- unique(as.character(df$sensor_position))
  sensor_order <- c("outer", "inner")
  sensors <- c(
    sensor_order[sensor_order %in% present_sensors],
    setdiff(present_sensors, sensor_order)
  )
  if (!is.null(only)) sensors <- only

  sensor_label <- function(s) {
    if (identical(s, "outer")) {
      "Outer sensor"
    } else if (identical(s, "inner")) {
      "Inner sensor"
    } else {
      paste0(toupper(substr(s, 1L, 1L)), substr(s, 2L, nchar(s)), " sensor")
    }
  }

  trace_hover <- paste0(
    "<b>%{fullData.name}</b><br>%{x:.0f} s<br>%{y:.3f} \u00b0C<extra></extra>"
  )
  shown_dirs <- character(0)
  shown_markers <- character(0)

  win_specs <- list(
    baseline = list(win = "Pre-pulse baseline", label = "Baseline",
                    fill = "rgba(128,128,128,0.15)"),
    pulse = list(win = "Heat pulse", label = "Pulse", fill = "rgba(227,26,28,0.15)"),
    hrm = list(win = "HRM", label = "HRM", fill = "rgba(31,120,180,0.15)")
  )

  # Shapes and annotations for one panel, referenced to the panel's own area
  # ("paper"): subplot() rescales them into the panel. (subplot() drops shapes
  # that refer to "y domain".)
  panel_decorations <- function(s, separate_mode) {
    shapes <- list(list(
      type = "line", xref = "x", yref = "paper", x0 = 0, x1 = 0, y0 = 0, y1 = 1,
      line = list(color = "#666666", width = 1.5, dash = "dash")
    ))
    annotations <- list()
    if (separate_mode) {
      annotations[[1L]] <- list(
        text = sensor_label(s), xref = "paper", yref = "paper", x = 0, y = 1,
        xanchor = "left", yanchor = "bottom", showarrow = FALSE, font = list(size = 12)
      )
    }
    if (is.data.frame(windows) && nrow(windows) > 0L) {
      w_s <- windows[windows$sensor_position == s, , drop = FALSE]
      for (key in names(win_specs)) {
        if (!(key %in% show)) next
        spec <- win_specs[[key]]
        w_k <- w_s[w_s$window == spec$win, , drop = FALSE]
        for (j in seq_len(nrow(w_k))) {
          x0 <- w_k$start_s[[j]]
          x1 <- w_k$end_s[[j]]
          if (is.na(x0) || is.na(x1)) next
          shapes[[length(shapes) + 1L]] <- list(
            type = "rect", xref = "x", yref = "paper", x0 = x0, x1 = x1, y0 = 0, y1 = 1,
            fillcolor = spec$fill, line = list(width = 0), layer = "below"
          )
          annotations[[length(annotations) + 1L]] <- list(
            text = spec$label, xref = "x", yref = "paper", x = (x0 + x1) / 2, y = 1,
            xanchor = "center", yanchor = "top", showarrow = FALSE,
            font = list(size = 10, color = "#555555")
          )
        }
      }
    }
    list(shapes = shapes, annotations = annotations)
  }

  build_panel <- function(panel_sensors, separate_mode) {
    p_i <- plotly::plot_ly()
    sub_p <- df[df$sensor_position %in% panel_sensors, , drop = FALSE]

    for (s in panel_sensors) {
      s_cap <- paste0(toupper(substr(s, 1L, 1L)), substr(s, 2L, nchar(s)))
      present_dirs <- unique(as.character(sub_p$direction[sub_p$sensor_position == s]))
      dirs <- c(
        dir_order[dir_order %in% present_dirs],
        setdiff(present_dirs, dir_order)
      )
      for (dir in dirs) {
        sub_d <- sub_p[
          sub_p$sensor_position == s & sub_p$direction == dir,
          ,
          drop = FALSE
        ]
        if (nrow(sub_d) == 0L) next
        col_d <- if (dir %in% names(dir_colours)) {
          unname(dir_colours[[dir]])
        } else {
          "#666666"
        }
        if (separate_mode) {
          tr_name <- paste0(toupper(substr(dir, 1L, 1L)), substr(dir, 2L, nchar(dir)))
          show_leg <- !(dir %in% shown_dirs)
          if (show_leg) shown_dirs <<- c(shown_dirs, dir)
          line_spec <- list(color = col_d)
          leg_grp <- dir
        } else {
          tr_name <- paste(s_cap, dir)
          show_leg <- TRUE
          line_spec <- list(
            color = col_d,
            dash = if (identical(s, "inner")) "dot" else "solid"
          )
          leg_grp <- NULL
        }
        p_i <- plotly::add_trace(
          p_i,
          x = sub_d$time_s,
          y = sub_d$rise_c,
          type = "scatter",
          mode = "lines",
          name = tr_name,
          legendgroup = leg_grp,
          showlegend = show_leg,
          line = line_spec,
          hovertemplate = trace_hover
        )
      }
    }

    if (any(c("peaks", "peaks_sg") %in% show) && is.data.frame(markers) &&
        nrow(markers) > 0L) {
      # Raw-trace peaks under "peaks", smoothed-trace (SG) peaks under
      # "peaks_sg".
      m_sg <- if ("smoothing" %in% names(markers)) {
        markers$smoothing %in% "sg"
      } else {
        rep(FALSE, nrow(markers))
      }
      wanted <- (!m_sg & "peaks" %in% show) | (m_sg & "peaks_sg" %in% show)
      m_sub <- markers[wanted & markers$sensor_position %in% panel_sensors, ,
                       drop = FALSE]
      m_sg <- m_sg[wanted & markers$sensor_position %in% panel_sensors]
      finite_y <- sub_p$rise_c[is.finite(sub_p$rise_c)]
      if (nrow(m_sub) > 0L && length(finite_y) > 0L) {
        y_rng <- range(finite_y)
        for (j in seq_len(nrow(m_sub))) {
          t_s <- m_sub$time_s[[j]]
          if (is.na(t_s) || !is.finite(t_s)) next
          lbl <- as.character(m_sub$label[[j]])
          msens <- as.character(m_sub$sensor_position[[j]])
          m_name <- if (separate_mode) lbl else paste0(lbl, " (", msens, ")")
          m_dir <- as.character(m_sub$direction[[j]])
          m_col <- if (m_dir %in% names(dir_colours)) dir_colours[[m_dir]] else "#666666"
          peak_y <- m_sub$rise_c[[j]]
          if (is.na(peak_y) || !is.finite(peak_y)) peak_y <- y_rng[2L]
          show_leg <- !(m_name %in% shown_markers)
          if (show_leg) shown_markers <<- c(shown_markers, m_name)
          t_fmt <- if (m_sg[[j]]) ".1f" else ".0f"
          # As in the earlier app: a dotted line from zero up to the peak,
          # with a point on the peak itself (an open circle, on a dashed
          # line, for the smoothed trace's peak).
          p_i <- plotly::add_trace(
            p_i,
            x = c(t_s, t_s),
            y = c(0, peak_y),
            type = "scatter",
            mode = "lines+markers",
            name = m_name,
            legendgroup = m_name,
            showlegend = show_leg,
            line = list(color = m_col, width = 1.5,
                        dash = if (m_sg[[j]]) "dash" else "dot"),
            marker = list(color = m_col, size = c(0, if (m_sg[[j]]) 9 else 8),
                          symbol = if (m_sg[[j]]) "circle-open" else "circle",
                          line = list(color = m_col, width = 2)),
            # The foot of the line shows only the time; the point shows the
            # peak rise and the methods that use it. SG peaks fall between
            # samples, so their time is shown to 0.1 s.
            hovertemplate = c(
              paste0("<b>", m_name, "</b><br>%{x:", t_fmt, "} s<extra></extra>"),
              paste0("<b>", m_name, "</b><br>%{x:", t_fmt, "} s<br>%{y:.3f} \u00b0C<br>Used by ",
                     as.character(m_sub$methods[[j]]), "<extra></extra>")
            )
          )
        }
      }
    }

    deco <- panel_decorations(panel_sensors[[1L]], separate_mode)
    plotly::layout(
      p_i,
      xaxis = classic_axis("Time since heat pulse (s)"),
      # Stacked panels are too short for the full title, which would run into
      # the other panel's; the subtitle says what rises.
      yaxis = classic_axis(if (separate_mode) "Rise (\u00b0C)" else "Temperature rise (\u00b0C)"),
      shapes = deco$shapes,
      annotations = deco$annotations
    )
  }

  if (identical(layout, "separate")) {
    panels <- lapply(sensors, function(s) build_panel(s, separate_mode = TRUE))
    p <- if (length(panels) == 1L) {
      panels[[1L]]
    } else {
      plotly::subplot(
        panels,
        nrows = length(panels),
        shareX = TRUE,
        titleY = TRUE,
        margin = 0.04
      )
    }
  } else {
    p <- build_panel(sensors, separate_mode = FALSE)
  }

  pid <- attr(df, "pulse_id")
  when <- attr(df, "datetime")
  subtitle <- "Temperature rise at each thermistor after the heat pulse"
  if (length(pid) == 1L && !is.na(pid)) {
    subtitle <- paste0("Temperature rise at each thermistor after pulse ", pid)
    if (inherits(when, "POSIXt") && length(when) == 1L && !is.na(when)) {
      subtitle <- paste0(subtitle, " (", format(when, "%Y-%m-%d %H:%M"), ")")
    }
  }
  p <- classic_layout(
    p, "Heat pulse", subtitle, uirevision = paste0("pulse_", layout),
    legend_y = -0.22, margin = list(t = 70, b = 90),
    xaxis = classic_axis("Time since heat pulse (s)")
  )
  plotly_config(p, filename)
}

#' Compute zero-aligned y-axis ranges across multiple series
#'
#' Calculates `[lo, hi]` axis limits for each numeric vector in `values_list`
#' so that zero sits at the same fractional height on every axis, with optional
#' padding applied to each span.
#'
#' @param values_list A list of numeric vectors, with the primary velocity
#'   series first followed by each overlay series.
#' @param pad Non-negative numeric padding fraction applied to each axis span
#'   (default `0.05`).
#'
#' @return A list of length `length(values_list)`, where each element is a
#'   length-2 numeric vector `c(lo, hi)`.
#' @keywords internal
#' @noRd
zero_aligned_ranges <- function(values_list, pad = 0.05) {
  n <- length(values_list)
  if (n == 0L) {
    return(list())
  }

  mins <- numeric(n)
  maxs <- numeric(n)
  fracs <- numeric(n)

  for (j in seq_len(n)) {
    vals <- values_list[[j]]
    vals <- vals[is.finite(vals)]
    if (length(vals) == 0L) {
      m_j <- 0
      M_j <- 0
    } else {
      m_j <- min(0, min(vals))
      M_j <- max(0, max(vals))
    }
    mins[j] <- m_j
    maxs[j] <- M_j
    fracs[j] <- if (M_j == m_j) 0 else -m_j / (M_j - m_j)
  }

  f <- min(max(fracs), 0.9)

  lapply(seq_len(n), function(j) {
    upper_span <- maxs[j] / (1 - f)
    lower_span <- if (f > 0) -mins[j] / f else 0
    span <- max(upper_span, lower_span)
    if (!is.finite(span) || span == 0) {
      span <- 1
    }
    c(-f, 1 - f) * span * (1 + pad)
  })
}

#' Interactive zero-flow periods plotly chart
#'
#' Draws an interactive heat velocity time series overlaid with candidate and
#' chosen zero-flow days, a horizontal zero reference line, optional vertical
#' segment breaks, and optional secondary-axis overlays whose zero lines align
#' with the velocity axis.
#'
#' @param series A data frame with columns `datetime` (`POSIXct`, with a
#'   `tzone` attribute) and `value` (numeric heat velocity in cm/hr).
#' @param points `NULL` or a data frame with columns `date` (`Date`),
#'   `timestamp` (`POSIXct` in the same time zone as `series`), `vh_value`
#'   (numeric, may contain `NA`), and `chosen` (logical).
#' @param breaks `NULL` or a `Date` vector of segment break dates.
#' @param overlays `NULL` or a list of overlay specifications. Each element is
#'   a list with `name` (character string used for the legend and axis label,
#'   e.g. `"VPD (kPa)"`), `colour` (hex colour string), and `data` (data frame
#'   with columns `datetime` (`POSIXct`) and `value` (numeric)). Overlays with
#'   `NULL`, empty, or non-finite data are dropped.
#' @param subtitle `NULL` or a single character string shown below the main
#'   title.
#' @param source Character string giving the plotly event source name.
#' @param filename Character string giving the base filename for image export
#'   passed to [plotly_config()].
#'
#' @return A `plotly` htmlwidget object with `"plotly_click"` events
#'   registered.
#' @keywords internal
#' @noRd
zero_flow_plotly <- function(series, points = NULL, breaks = NULL,
                             overlays = NULL, subtitle = NULL,
                             source = "zero_flow", filename = "zero_flow") {
  if (is.null(series) || !is.data.frame(series) || nrow(series) == 0L) {
    p <- plotly::plotly_empty(source = source)
    p <- plotly::layout(p, title = list(text = "No velocities to show"))
    return(plotly::event_register(plotly_config(p, filename), "plotly_click"))
  }

  # Order by timestamp and format wall-clock strings in the POSIXct time zone
  series <- series[order(series$datetime), , drop = FALSE]
  series_x <- format(series$datetime, "%Y-%m-%d %H:%M:%S")

  # Keep only overlays with at least one finite observation, ordered by time
  valid_overlays <- list()
  if (!is.null(overlays) && is.list(overlays) && length(overlays) > 0L) {
    for (ov in overlays) {
      if (!is.list(ov) || is.null(ov$data) || !is.data.frame(ov$data) ||
          nrow(ov$data) == 0L) {
        next
      }
      if (!any(is.finite(ov$data$value))) {
        next
      }
      ov$data <- ov$data[order(ov$data$datetime), , drop = FALSE]
      valid_overlays[[length(valid_overlays) + 1L]] <- ov
    }
  }
  k <- length(valid_overlays)

  p <- plotly::plot_ly(source = source)
  p <- plotly::add_trace(
    p,
    x = series_x,
    y = series$value,
    type = "scattergl",
    mode = "lines",
    name = "Velocity",
    line = list(color = "#7F7F7F", width = 1),
    hovertemplate = "%{x}<br>%{y:.2f} cm/hr<extra></extra>"
  )

  # Add secondary-axis overlay traces using wall-clock timestamps
  if (k > 0L) {
    for (i in seq_len(k)) {
      ov <- valid_overlays[[i]]
      p <- plotly::add_trace(
        p,
        x = format(ov$data$datetime, "%Y-%m-%d %H:%M:%S"),
        y = ov$data$value,
        type = "scattergl",
        mode = "lines",
        name = ov$name,
        yaxis = paste0("y", i + 1L),
        line = list(color = ov$colour, width = 1),
        hovertemplate = paste0("%{x}<br>%{y:.3g} ", ov$name, "<extra></extra>")
      )
    }
  }

  # Chosen and unused candidate zero-flow days, added last and drawn with
  # WebGL like the lines: plotly draws WebGL traces above ordinary ones, so
  # over a long record the lines would otherwise hide the points.
  pts_y <- numeric(0)
  if (!is.null(points) && is.data.frame(points) && nrow(points) > 0L) {
    keep <- !is.na(points$vh_value) & !is.na(points$timestamp)
    pts <- points[keep, , drop = FALSE]

    if (nrow(pts) > 0L) {
      pts_y <- pts$vh_value
      is_chosen <- !is.na(pts$chosen) & as.logical(pts$chosen)
      chosen_pts <- pts[is_chosen, , drop = FALSE]
      other_pts <- pts[!is_chosen, , drop = FALSE]

      if (nrow(chosen_pts) > 0L) {
        p <- plotly::add_trace(
          p,
          x = format(chosen_pts$timestamp, "%Y-%m-%d %H:%M:%S"),
          y = chosen_pts$vh_value,
          type = "scattergl",
          mode = "markers",
          name = "Zero-flow day",
          marker = list(
            color = "#D62728",
            size = 9,
            symbol = "circle"
          ),
          customdata = I(format(chosen_pts$date, "%Y-%m-%d")),
          hovertemplate = paste0(
            "<b>Zero-flow day</b><br>",
            "%{x}<br>",
            "%{y:.2f} cm/hr<br>",
            "Click to leave it out<extra></extra>"
          )
        )
      }

      if (nrow(other_pts) > 0L) {
        p <- plotly::add_trace(
          p,
          x = format(other_pts$timestamp, "%Y-%m-%d %H:%M:%S"),
          y = other_pts$vh_value,
          type = "scattergl",
          mode = "markers",
          name = "Candidate, not used",
          marker = list(
            color = "#D62728",
            size = 9,
            symbol = "circle-open",
            line = list(color = "#D62728", width = 2)
          ),
          customdata = I(format(other_pts$date, "%Y-%m-%d")),
          hovertemplate = paste0(
            "<b>Candidate, not used</b><br>",
            "%{x}<br>",
            "%{y:.2f} cm/hr<br>",
            "Click to use it<extra></extra>"
          )
        )
      }
    }
  }

  # Each extra right-hand axis takes a narrow strip of the plot; the
  # outermost sits at the plot's right edge, so the margin only needs room
  # for one axis's ticks and title.
  axis_step <- 0.07
  d <- if (k > 1L) 1 - axis_step * (k - 1L) else 1

  # Reference line at y = 0 and optional vertical segment breaks at midnight
  shapes <- list(
    list(
      type = "line",
      xref = "paper",
      x0 = 0,
      x1 = d,
      yref = "y",
      y0 = 0,
      y1 = 0,
      line = list(color = "#4D4D4D", width = 1)
    )
  )

  if (!is.null(breaks) && length(breaks) > 0L) {
    valid_breaks <- breaks[!is.na(breaks)]
    if (length(valid_breaks) > 0L) {
      break_x <- paste(format(valid_breaks, "%Y-%m-%d"), "00:00:00")
      break_shapes <- lapply(break_x, function(x_val) {
        list(
          type = "line",
          xref = "x",
          x0 = x_val,
          x1 = x_val,
          yref = "paper",
          y0 = 0,
          y1 = 1,
          line = list(color = "#4D4D4D", width = 1, dash = "dash")
        )
      })
      shapes <- c(shapes, break_shapes)
    }
  }

  title_text <- "Zero-flow periods"

  xaxis_spec <- list(
    type = "date",
    title = "",
    showgrid = FALSE,
    zeroline = FALSE,
    showline = TRUE,
    linecolor = "black",
    ticks = "outside"
  )
  if (k > 1L) {
    xaxis_spec$domain <- c(0, d)
  }

  yaxis_spec <- list(
    title = "Heat velocity (cm/hr)",
    showgrid = FALSE,
    zeroline = FALSE,
    showline = TRUE,
    linecolor = "black",
    ticks = "outside"
  )

  ranges <- NULL
  if (k > 0L) {
    values_list <- c(
      list(c(series$value, pts_y)),
      lapply(valid_overlays, function(ov) ov$data$value)
    )
    ranges <- zero_aligned_ranges(values_list)
    yaxis_spec$range <- ranges[[1L]]
    yaxis_spec$fixedrange <- TRUE
  }

  margin_spec <- if (k > 0L) list(t = 70, r = 70) else list(t = 70)

  # Style layout to match ggplot2::theme_classic()
  layout_args <- list(
    p = p,
    title = classic_title(title_text, subtitle),
    paper_bgcolor = "white",
    plot_bgcolor = "white",
    xaxis = xaxis_spec,
    yaxis = yaxis_spec,
    legend = classic_legend(-0.12),
    hovermode = "closest",
    dragmode = "zoom",
    margin = margin_spec,
    # Keep the zoom when the plot is redrawn after a day is chosen.
    uirevision = "zero_flow"
  )

  # Configure each right-hand overlay axis with aligned zero and fixed y-range
  if (k > 0L) {
    for (i in seq_len(k)) {
      ov <- valid_overlays[[i]]
      ov_axis <- list(
        overlaying = "y",
        side = "right",
        title = list(text = ov$name, font = list(color = ov$colour)),
        tickfont = list(color = ov$colour),
        range = ranges[[i + 1L]],
        fixedrange = TRUE,
        showgrid = FALSE,
        zeroline = FALSE,
        showline = TRUE,
        linecolor = ov$colour,
        ticks = "outside"
      )
      if (i == 1L) {
        ov_axis$anchor <- "x"
      } else {
        ov_axis$anchor <- "free"
        ov_axis$position <- d + axis_step * (i - 1L)
      }
      layout_args[[paste0("yaxis", i + 1L)]] <- ov_axis
    }
  }

  p <- do.call(plotly::layout, layout_args)
  p <- set_plot_titles(p, title_text, subtitle, margin_spec)

  # Assign shapes directly because plotly::layout() can drop them
  if (length(shapes) > 0L) {
    p$x$layout$shapes <- shapes
  }

  plotly::event_register(plotly_config(p, filename), "plotly_click")
}

#' Read a plotly event
#'
#' What `plotly::event_data()` returns for one event and plot, without its
#' warning that the event is not registered. That warning comes for a plot not
#' drawn yet, such as one on a page not yet opened, so it filled the console
#' at start-up; plotly raises it after the page updates, where
#' `suppressWarnings()` cannot catch it. Plots register their events when
#' drawn, so the value is `NULL` until then.
#'
#' @param event Event name, such as `"plotly_click"`.
#' @param source The plot's plotly event source.
#' @param session Shiny session.
#' @return The event data, or `NULL`.
#' @keywords internal
#' @noRd
plotly_event <- function(event, source, session = shiny::getDefaultReactiveDomain()) {
  value <- session$rootScope()$input[[paste(event, source, sep = "-")]]
  if (is.null(value)) return(NULL)
  jsonlite::parse_json(value, simplifyVector = TRUE)
}

#' Know when a plotly output is drawn and on screen
#'
#' Proxy updates (`plotly::plotlyProxyInvoke()`) sent before the browser has
#' drawn the plot, or while its page is hidden, raise plotly errors in the
#' browser. The browser reports each finished drawing (`plotly_afterplot`), so
#' updates can wait for it.
#'
#' @param session Module session.
#' @param output_id The plot's output id, without the module namespace.
#' @param source The plot's plotly event source; the plot must register
#'   `"plotly_afterplot"`.
#' @return A list with `redrawing()`, to call at the start of the render
#'   function, and `ready()`, a reactive check that is `TRUE` once the plot is
#'   drawn and its page is shown. Read `ready()` in the observer that sends the
#'   update, so it runs again when the plot becomes ready.
#' @keywords internal
#' @noRd
plotly_ready <- function(session, output_id, source) {
  drawn <- shiny::reactiveVal(FALSE)
  hidden_key <- paste0("output_", session$ns(output_id), "_hidden")
  shiny::observeEvent(
    plotly_event("plotly_afterplot", source = source),
    drawn(TRUE),
    ignoreInit = TRUE
  )
  list(
    redrawing = function() drawn(FALSE),
    ready = function() drawn() && isFALSE(session$clientData[[hidden_key]])
  )
}

#' One copy of each trace's constant hover settings
#'
#' plotly's R package copies a hover template onto every point when it builds
#' a plot, so a year of readings carries the same text 16,000 times per
#' trace, and a plot of stacked panels also keeps the data it was built from.
#' On a year of data the Corrections plot sent 10 MB, 3 MB of it needed.
#' Settings that are the same on every point are put back as one value, and
#' the build data are dropped.
#'
#' @param p A plotly object.
#' @return `p`, built, with constant `hovertemplate` and `hoverinfo` stored
#'   once per trace and no `attrs`. Anything else is returned unchanged.
#' @keywords internal
#' @noRd
compact_plotly <- function(p) {
  if (!inherits(p, "plotly")) return(p)
  p <- plotly::plotly_build(p)
  p$x$data <- lapply(p$x$data, function(tr) {
    for (key in c("hovertemplate", "hoverinfo")) {
      v <- tr[[key]]
      # NA marks a point with no value, which shows no hover.
      u <- unique(v[!is.na(v)])
      if (length(v) > 1L && is.atomic(v) && length(u) == 1L) tr[[key]] <- u
    }
    tr
  })
  # The attributes the traces were built from: a second copy of the data,
  # which the browser does not use (subplots keep it in the built plot).
  p$x$attrs <- NULL
  p
}

#' renderPlotly() that sends constant hover settings once
#'
#' A drop-in for `plotly::renderPlotly()`, through `compact_plotly()`.
#'
#' @param expr Expression returning a plotly object.
#' @param env,quoted As for `plotly::renderPlotly()`.
#' @return A render function.
#' @keywords internal
#' @noRd
render_plotly <- function(expr, env = parent.frame(), quoted = FALSE) {
  if (!quoted) expr <- substitute(expr)
  plotly::renderPlotly(bquote(compact_plotly(.(expr))), env = env, quoted = TRUE)
}
