# Probe-in-tree geometry, diagrams and Shiny module shared by the Probe and
# Wood and tree pages.

#' Coerce a YAML value to a finite numeric scalar
#'
#' @param x Value from a parsed YAML list.
#' @param default Fallback when `x` is missing, `NULL`, empty or non-numeric.
#' @return Numeric scalar.
#' @keywords internal
#' @noRd
as_num <- function(x, default = NA_real_) {
  if (is.null(x) || length(x) == 0) return(default)
  val <- suppressWarnings(as.numeric(x[[1]]))
  if (length(val) == 0 || is.na(val) || !is.finite(val)) default else val
}

#' Probe and tree geometry for diagrams and sensor placement checks
#'
#' Computes probe needle and sensor depths from a probe configuration list and,
#' when tree measurements are available, maps each sensor to bark, sapwood or
#' heartwood.
#'
#' @param probe_cfg List read from a probe YAML configuration, or `NULL`.
#' @param wood_cfg List read from a wood and tree YAML configuration, or `NULL`.
#' @return Named list of geometry and tissue placement values (with `complete`
#'   and `missing`), or `NULL` when `probe_cfg` is `NULL`.
#' @keywords internal
#' @noRd
probe_tree_geometry <- function(probe_cfg, wood_cfg = NULL) {
  if (is.null(probe_cfg)) return(NULL)

  p <- if (is.list(probe_cfg)) probe_cfg$probe %||% list() else list()
  meta <- if (is.list(probe_cfg)) probe_cfg$metadata %||% list() else list()
  probe_name <- if (is.character(meta$config_name) && length(meta$config_name) > 0 &&
                    nzchar(trimws(meta$config_name[[1]]))) {
    trimws(meta$config_name[[1]])
  } else {
    NULL
  }

  heater_pos_mm <- as_num(p$heater_position, 0)
  upstream_mm <- abs(as_num(p$upstream_distance, 5))
  downstream_mm <- abs(as_num(p$downstream_distance, 5))
  probe_length_mm <- as_num(p$length, 35)
  probe_diameter_mm <- as_num(p$diameter, as_num(p$needle_diameter, 1.27))
  inner_sensor_mm <- as_num(p$inner_sensor, 7.5)
  outer_sensor_mm <- as_num(p$outer_sensor, 22.5)
  spacer_thickness_mm <- max(0, as_num(p$spacer_thickness, 0))
  heat_pulse_duration <- as_num(p$heat_pulse_duration, NA_real_)

  heater_position_cm <- heater_pos_mm / 10
  upstream_dist <- upstream_mm / 10
  downstream_dist <- downstream_mm / 10
  probe_length_cm <- probe_length_mm / 10
  probe_diameter_cm <- probe_diameter_mm / 10
  spacer_thickness_cm <- spacer_thickness_mm / 10
  max_spacing <- max(upstream_dist, downstream_dist)

  # Sensor depths in cm from the shaved bark surface at the probe site
  outer_sensor_depth <- (probe_length_mm - outer_sensor_mm - spacer_thickness_mm) / 10
  inner_sensor_depth <- (probe_length_mm - inner_sensor_mm - spacer_thickness_mm) / 10

  tm <- if (is.list(wood_cfg)) wood_cfg$tree_measurements %||% list() else list()
  dbh <- as_num(tm$dbh, NA_real_)
  bark_thickness_dbh <- as_num(tm$bark_thickness_dbh, NA_real_)
  bark_thickness_probe <- as_num(tm$bark_thickness_probe, NA_real_)
  sapwood_thickness <- as_num(tm$sapwood_thickness, NA_real_)

  missing <- character()
  if (is.na(dbh) || dbh <= 0) missing <- c(missing, "DBH")
  if (is.na(bark_thickness_probe) || bark_thickness_probe < 0) {
    missing <- c(missing, "bark left at the probe")
  }
  if (is.na(sapwood_thickness) || sapwood_thickness <= 0) {
    missing <- c(missing, "sapwood thickness")
  }

  if (length(missing) > 0) {
    return(list(
      complete = FALSE,
      missing = missing,
      probe_name = probe_name,
      dbh = dbh,
      radius = NA_real_,
      bark_thickness_dbh_cm = bark_thickness_dbh,
      bark_thickness_probe_cm = bark_thickness_probe,
      bark_depth = NA_real_,
      sapwood_thickness = sapwood_thickness,
      cambium_depth = NA_real_,
      cambium_radius = NA_real_,
      sapwood_boundary = NA_real_,
      heater_position_cm = heater_position_cm,
      probe_length_cm = probe_length_cm,
      probe_diameter_cm = probe_diameter_cm,
      spacer_thickness_cm = spacer_thickness_cm,
      upstream_dist = upstream_dist,
      downstream_dist = downstream_dist,
      max_spacing = max_spacing,
      heat_pulse_duration = heat_pulse_duration,
      outer_sensor_depth = outer_sensor_depth,
      inner_sensor_depth = inner_sensor_depth,
      outer_in_sapwood = NA,
      inner_in_sapwood = NA,
      outer_tissue = NA_character_,
      inner_tissue = NA_character_
    ))
  }

  if (is.na(bark_thickness_dbh) || bark_thickness_dbh < bark_thickness_probe) {
    bark_thickness_dbh <- bark_thickness_probe
  }

  radius <- dbh / 2
  cambium_depth <- bark_thickness_probe
  sapwood_boundary <- cambium_depth + sapwood_thickness
  cambium_radius <- max(0, radius - bark_thickness_dbh)

  classify_tissue <- function(depth) {
    if (depth <= cambium_depth) {
      "bark"
    } else if (depth <= sapwood_boundary) {
      "sapwood"
    } else {
      "heartwood"
    }
  }

  outer_tissue <- classify_tissue(outer_sensor_depth)
  inner_tissue <- classify_tissue(inner_sensor_depth)

  list(
    complete = TRUE,
    missing = character(),
    probe_name = probe_name,
    dbh = dbh,
    radius = radius,
    bark_thickness_dbh_cm = bark_thickness_dbh,
    bark_thickness_probe_cm = bark_thickness_probe,
    bark_depth = bark_thickness_probe,
    sapwood_thickness = sapwood_thickness,
    cambium_depth = cambium_depth,
    cambium_radius = cambium_radius,
    sapwood_boundary = sapwood_boundary,
    heater_position_cm = heater_position_cm,
    probe_length_cm = probe_length_cm,
    probe_diameter_cm = probe_diameter_cm,
    spacer_thickness_cm = spacer_thickness_cm,
    upstream_dist = upstream_dist,
    downstream_dist = downstream_dist,
    max_spacing = max_spacing,
    heat_pulse_duration = heat_pulse_duration,
    outer_sensor_depth = outer_sensor_depth,
    inner_sensor_depth = inner_sensor_depth,
    outer_in_sapwood = identical(outer_tissue, "sapwood"),
    inner_in_sapwood = identical(inner_tissue, "sapwood"),
    outer_tissue = outer_tissue,
    inner_tissue = inner_tissue
  )
}

#' Side view of the probe inserted into the stem
#'
#' Draws a longitudinal section showing bark (including any shaved notch),
#' sapwood, heartwood, needles and sensor positions. When tree measurements are
#' incomplete, draws the probe alone with a caption naming what is missing.
#'
#' @param geom Geometry list returned by `probe_tree_geometry()`.
#' @return A `ggplot2` plot object.
#' @keywords internal
#' @noRd
plot_probe_side <- function(geom) {
  if (is.null(geom)) {
    return(
      ggplot2::ggplot() +
        ggplot2::annotate(
          "text", x = 0, y = 0,
          label = "Choose a probe on the Probe page to see it in the tree.",
          size = 4, colour = "grey40"
        ) +
        ggplot2::xlim(-1, 1) +
        ggplot2::ylim(-1, 1) +
        ggplot2::labs(
          title = "Side view",
          subtitle = "Longitudinal section of probe needles and stem tissues"
        ) +
        ggplot2::theme_classic() +
        ggplot2::theme(
          axis.line = ggplot2::element_blank(),
          axis.text = ggplot2::element_blank(),
          axis.ticks = ggplot2::element_blank(),
          axis.title = ggplot2::element_blank()
        )
    )
  }

  spacer_cm <- geom$spacer_thickness_cm
  handle_width <- 0.8
  handle_height <- 0.4
  y_heater <- geom$heater_position_cm
  y_down <- y_heater + geom$downstream_dist
  y_up <- y_heater - geom$upstream_dist
  y_lo <- y_up - geom$max_spacing
  y_hi <- y_down + geom$max_spacing

  if (!isTRUE(geom$complete)) {
    hub_x <- -spacer_cm
    needle_tip_x <- geom$probe_length_cm - spacer_cm
    handle_cx <- hub_x - handle_width / 2
    x_min <- handle_cx - handle_width / 2 - 0.3
    x_max <- needle_tip_x + 1.0

    probe_data <- data.frame(
      probe = c("Downstream", "Heater", "Upstream"),
      y_pos = c(y_down, y_heater, y_up),
      x_start = hub_x,
      x_end = needle_tip_x,
      stringsAsFactors = FALSE
    )

    sensors <- data.frame(
      probe = c("Downstream", "Downstream", "Upstream", "Upstream"),
      sensor = rep(c("Outer", "Inner"), 2),
      x = rep(c(geom$outer_sensor_depth, geom$inner_sensor_depth), 2),
      y = c(y_down, y_down, y_up, y_up),
      stringsAsFactors = FALSE
    )

    p <- ggplot2::ggplot() +
      ggplot2::geom_vline(
        xintercept = 0, linetype = "dashed", colour = "grey50", linewidth = 0.6
      ) +
      ggplot2::annotate(
        "text", x = 0, y = y_hi, label = "Bark surface",
        hjust = -0.1, vjust = 1.2, size = 3, colour = "grey40"
      )

    if (spacer_cm > 0) {
      for (y_probe in c(y_down, y_heater, y_up)) {
        p <- p + ggplot2::annotate(
          "rect",
          xmin = hub_x, xmax = 0,
          ymin = y_probe - handle_height / 2,
          ymax = y_probe + handle_height / 2,
          fill = "grey70", colour = "black", linewidth = 0.3
        )
      }
    }

    for (i in seq_len(nrow(probe_data))) {
      hcol <- if (probe_data$probe[i] == "Heater") "red" else "blue"
      tcol <- if (probe_data$probe[i] == "Heater") "black" else "white"
      yc <- probe_data$y_pos[i]
      p <- p +
        ggplot2::annotate(
          "rect",
          xmin = handle_cx - handle_width / 2,
          xmax = handle_cx + handle_width / 2,
          ymin = yc - handle_height / 2,
          ymax = yc + handle_height / 2,
          fill = hcol, colour = "black", linewidth = 0.5
        ) +
        ggplot2::annotate(
          "text",
          x = handle_cx, y = yc,
          label = probe_data$probe[i],
          colour = tcol, size = 3.2, fontface = "bold"
        )
    }

    caption_text <- paste0(
      "Missing tree measurements: ", paste(geom$missing, collapse = ", "), "."
    )

    p <- p +
      ggplot2::geom_segment(
        data = probe_data,
        ggplot2::aes(x = x_start, xend = x_end, y = y_pos, yend = y_pos),
        linewidth = 1.5, colour = "gray30"
      ) +
      ggplot2::geom_point(
        data = sensors,
        ggplot2::aes(x = x, y = y),
        size = 4, shape = 21, colour = "black", fill = "grey80"
      ) +
      ggplot2::geom_text(
        data = sensors[sensors$probe == "Downstream", , drop = FALSE],
        ggplot2::aes(x = x, y = y + handle_height * 1.5, label = sensor),
        size = 3.5, fontface = "bold", vjust = 0
      ) +
      ggplot2::labs(
        title = "Side view",
        subtitle = "Probe geometry only (add tree measurements to show tissue layers)",
        caption = caption_text,
        x = "Depth from bark surface (cm)",
        y = "Axial position (cm)"
      ) +
      ggplot2::coord_fixed(ratio = 1, xlim = c(x_min, x_max), ylim = c(y_lo, y_hi)) +
      ggplot2::theme_classic()

    return(p)
  }

  # Outer-bark surface reference frame: x = 0 at the unshaved outer bark surface
  bark_dbh <- geom$bark_thickness_dbh_cm
  bark_probe <- geom$bark_thickness_probe_cm
  shaved_depth <- max(0, bark_dbh - bark_probe)

  cambium_x <- bark_dbh
  sapwood_end_x <- bark_dbh + geom$sapwood_thickness

  outer_x <- shaved_depth + geom$outer_sensor_depth
  inner_x <- shaved_depth + geom$inner_sensor_depth

  hub_x <- shaved_depth - spacer_cm
  needle_tip_x <- shaved_depth + geom$probe_length_cm - spacer_cm
  handle_cx <- hub_x - handle_width / 2

  notch_y_lo <- y_up - handle_height
  notch_y_hi <- y_down + handle_height

  x_min <- handle_cx - handle_width / 2 - 0.3
  x_max <- max(needle_tip_x, sapwood_end_x) + 1.5

  bark_rects <- data.frame(
    layer = factor(rep("Bark", 3), levels = c("Bark", "Sapwood", "Heartwood")),
    xmin = c(0, shaved_depth, 0),
    xmax = c(bark_dbh, bark_dbh, bark_dbh),
    ymin = c(notch_y_hi, notch_y_lo, y_lo),
    ymax = c(y_hi, notch_y_hi, notch_y_lo),
    stringsAsFactors = FALSE
  )
  bark_rects <- bark_rects[bark_rects$xmax > bark_rects$xmin, , drop = FALSE]

  sapwood_hw <- data.frame(
    layer = factor(c("Sapwood", "Heartwood"), levels = c("Bark", "Sapwood", "Heartwood")),
    xmin = c(cambium_x, sapwood_end_x),
    xmax = c(sapwood_end_x, x_max),
    ymin = c(y_lo, y_lo),
    ymax = c(y_hi, y_hi),
    stringsAsFactors = FALSE
  )

  all_tissues <- rbind(bark_rects, sapwood_hw)

  probe_data <- data.frame(
    probe = c("Downstream", "Heater", "Upstream"),
    y_pos = c(y_down, y_heater, y_up),
    x_start = hub_x,
    x_end = needle_tip_x,
    stringsAsFactors = FALSE
  )

  sensors <- data.frame(
    probe = c("Downstream", "Downstream", "Upstream", "Upstream"),
    sensor = rep(c("Outer", "Inner"), 2),
    x = rep(c(outer_x, inner_x), 2),
    y = c(y_down, y_down, y_up, y_up),
    tissue = rep(c(geom$outer_tissue, geom$inner_tissue), 2),
    stringsAsFactors = FALSE
  )
  sensors$fill_colour <- ifelse(sensors$tissue == "sapwood", "green3", "red")

  p <- ggplot2::ggplot() +
    ggplot2::geom_rect(
      data = all_tissues,
      ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = layer),
      alpha = 0.6
    ) +
    ggplot2::scale_fill_manual(
      values = c("Bark" = "#8B4513", "Sapwood" = "#DEB887", "Heartwood" = "#A0522D"),
      name = "Tissue layer",
      limits = c("Bark", "Sapwood", "Heartwood"),
      drop = FALSE
    )

  if (spacer_cm > 0) {
    for (y_probe in c(y_down, y_heater, y_up)) {
      p <- p + ggplot2::annotate(
        "rect",
        xmin = hub_x, xmax = shaved_depth,
        ymin = y_probe - handle_height / 2,
        ymax = y_probe + handle_height / 2,
        fill = "grey70", colour = "black", linewidth = 0.3
      )
    }
  }

  for (i in seq_len(nrow(probe_data))) {
    hcol <- if (probe_data$probe[i] == "Heater") "red" else "blue"
    tcol <- if (probe_data$probe[i] == "Heater") "black" else "white"
    yc <- probe_data$y_pos[i]
    p <- p +
      ggplot2::annotate(
        "rect",
        xmin = handle_cx - handle_width / 2,
        xmax = handle_cx + handle_width / 2,
        ymin = yc - handle_height / 2,
        ymax = yc + handle_height / 2,
        fill = hcol, colour = "black", linewidth = 0.5
      ) +
      ggplot2::annotate(
        "text",
        x = handle_cx, y = yc,
        label = probe_data$probe[i],
        colour = tcol, size = 3.2, fontface = "bold"
      )
  }

  p +
    ggplot2::geom_segment(
      data = probe_data,
      ggplot2::aes(x = x_start, xend = x_end, y = y_pos, yend = y_pos),
      linewidth = 1.5, colour = "gray30"
    ) +
    ggplot2::geom_point(
      data = sensors,
      ggplot2::aes(x = x, y = y),
      size = 4, shape = 21, colour = "black",
      fill = sensors$fill_colour
    ) +
    ggplot2::geom_text(
      data = sensors[sensors$probe == "Downstream", , drop = FALSE],
      ggplot2::aes(x = x, y = y + handle_height * 1.5, label = sensor),
      size = 3.5, fontface = "bold", vjust = 0
    ) +
    ggplot2::geom_vline(
      xintercept = sapwood_end_x, linetype = "dashed", colour = "red", linewidth = 0.8
    ) +
    ggplot2::annotate(
      "text",
      x = sapwood_end_x,
      y = notch_y_hi - 0.2,
      label = "Sapwood/heartwood\nboundary",
      hjust = -0.1, vjust = 0.5, size = 3, colour = "red"
    ) +
    ggplot2::labs(
      title = "Side view",
      subtitle = "Longitudinal section showing probe needles, sensors and stem tissues",
      x = "Depth from outer bark surface (cm)",
      y = "Axial position (cm)"
    ) +
    ggplot2::coord_fixed(ratio = 1, xlim = c(x_min, x_max)) +
    ggplot2::theme_classic() +
    ggplot2::theme(legend.position = "bottom")
}

#' Radial cross-section view of the probe in the stem
#'
#' Draws a 60-degree stem wedge showing bark, sapwood, heartwood and sensor
#' depths. When tree measurements are incomplete, returns a blank plot with
#' centred text naming the missing measurements.
#'
#' @param geom Geometry list returned by `probe_tree_geometry()`.
#' @return A `ggplot2` plot object.
#' @keywords internal
#' @noRd
plot_probe_cross_section <- function(geom) {
  if (is.null(geom) || !isTRUE(geom$complete)) {
    msg <- if (is.null(geom)) {
      "Choose a probe on the Probe page to see it in the tree."
    } else {
      paste0(
        "Missing tree measurements:\n",
        paste(geom$missing, collapse = ", ")
      )
    }
    return(
      ggplot2::ggplot() +
        ggplot2::annotate(
          "text", x = 0, y = 0, label = msg, size = 4, colour = "grey40"
        ) +
        ggplot2::xlim(-1, 1) +
        ggplot2::ylim(-1, 1) +
        ggplot2::labs(
          title = "Cross-section",
          subtitle = "Radial wedge showing tissue layers and probe insertion depth"
        ) +
        ggplot2::theme_classic() +
        ggplot2::theme(
          axis.line = ggplot2::element_blank(),
          axis.text = ggplot2::element_blank(),
          axis.ticks = ggplot2::element_blank(),
          axis.title = ggplot2::element_blank()
        )
    )
  }

  # 60-degree wedge centred on 180 degrees (probe inserted from the left)
  segment_degrees <- 60
  segment_radians <- segment_degrees * pi / 180
  start_angle <- pi - segment_radians / 2
  end_angle <- pi + segment_radians / 2
  theta <- seq(start_angle, end_angle, length.out = 100)

  outer_r <- geom$radius
  cambium_r <- geom$cambium_radius
  probe_bk_r <- min(outer_r, cambium_r + geom$bark_thickness_probe_cm)
  heartwd_r <- max(0, cambium_r - geom$sapwood_thickness)
  shaved <- outer_r > probe_bk_r && probe_bk_r > 0

  bark_outer_arc <- data.frame(x = outer_r * cos(theta), y = outer_r * sin(theta))
  heartwd_arc <- data.frame(x = heartwd_r * cos(theta), y = heartwd_r * sin(theta))
  shaved_arc <- data.frame(x = probe_bk_r * cos(theta), y = probe_bk_r * sin(theta))

  tissue_parts <- list()

  if (heartwd_r > 0) {
    tissue_parts[[length(tissue_parts) + 1]] <- data.frame(
      x = c(0, heartwd_r * cos(theta), 0),
      y = c(0, heartwd_r * sin(theta), 0),
      layer = "Heartwood",
      grp = "heartwood",
      stringsAsFactors = FALSE
    )
  }

  if (cambium_r > heartwd_r) {
    tissue_parts[[length(tissue_parts) + 1]] <- data.frame(
      x = c(heartwd_r * cos(theta), rev(cambium_r * cos(theta))),
      y = c(heartwd_r * sin(theta), rev(cambium_r * sin(theta))),
      layer = "Sapwood",
      grp = "sapwood",
      stringsAsFactors = FALSE
    )
  }

  if (probe_bk_r > cambium_r) {
    tissue_parts[[length(tissue_parts) + 1]] <- data.frame(
      x = c(cambium_r * cos(theta), rev(probe_bk_r * cos(theta))),
      y = c(cambium_r * sin(theta), rev(probe_bk_r * sin(theta))),
      layer = "Bark",
      grp = "bark_inner",
      stringsAsFactors = FALSE
    )
  }

  if (shaved) {
    max_notch <- min(outer_r, probe_bk_r) * sin(segment_radians / 2) * 0.6
    h_notch <- min(1.2, max_notch)
    theta_out_top <- pi - asin(h_notch / outer_r)
    theta_in_top <- pi - asin(h_notch / probe_bk_r)
    theta_out_bot <- pi + asin(h_notch / outer_r)
    theta_in_bot <- pi + asin(h_notch / probe_bk_r)

    t_out_top_seq <- seq(start_angle, theta_out_top, length.out = 40)
    t_in_top_seq <- seq(theta_in_top, start_angle, length.out = 40)
    tissue_parts[[length(tissue_parts) + 1]] <- data.frame(
      x = c(outer_r * cos(t_out_top_seq), probe_bk_r * cos(t_in_top_seq)),
      y = c(outer_r * sin(t_out_top_seq), probe_bk_r * sin(t_in_top_seq)),
      layer = "Bark",
      grp = "bark_outer_left",
      stringsAsFactors = FALSE
    )

    t_out_bot_seq <- seq(theta_out_bot, end_angle, length.out = 40)
    t_in_bot_seq <- seq(end_angle, theta_in_bot, length.out = 40)
    tissue_parts[[length(tissue_parts) + 1]] <- data.frame(
      x = c(outer_r * cos(t_out_bot_seq), probe_bk_r * cos(t_in_bot_seq)),
      y = c(outer_r * sin(t_out_bot_seq), probe_bk_r * sin(t_in_bot_seq)),
      layer = "Bark",
      grp = "bark_outer_right",
      stringsAsFactors = FALSE
    )
  } else if (outer_r > probe_bk_r) {
    tissue_parts[[length(tissue_parts) + 1]] <- data.frame(
      x = c(probe_bk_r * cos(theta), rev(outer_r * cos(theta))),
      y = c(probe_bk_r * sin(theta), rev(outer_r * sin(theta))),
      layer = "Bark",
      grp = "bark_outer",
      stringsAsFactors = FALSE
    )
  }

  all_tissues <- do.call(rbind, tissue_parts)
  all_tissues$layer <- factor(all_tissues$layer, levels = c("Bark", "Sapwood", "Heartwood"))

  hub_x <- -(probe_bk_r + geom$spacer_thickness_cm)
  needle_end_x <- -probe_bk_r + (geom$probe_length_cm - geom$spacer_thickness_cm)

  sensor_positions <- data.frame(
    sensor = c("Outer", "Inner"),
    x = c(
      -probe_bk_r + geom$outer_sensor_depth,
      -probe_bk_r + geom$inner_sensor_depth
    ),
    y = c(0, 0),
    tissue = c(geom$outer_tissue, geom$inner_tissue),
    stringsAsFactors = FALSE
  )
  sensor_positions$fill_colour <- ifelse(sensor_positions$tissue == "sapwood", "green3", "red")

  handle_width <- 0.8
  handle_height <- 0.3
  handle_end_x <- hub_x - handle_width

  p <- ggplot2::ggplot() +
    ggplot2::geom_polygon(
      data = all_tissues,
      ggplot2::aes(x = x, y = y, fill = layer, group = grp),
      alpha = 0.6
    ) +
    ggplot2::scale_fill_manual(
      values = c("Bark" = "#8B4513", "Sapwood" = "#DEB887", "Heartwood" = "#A0522D"),
      name = "Tissue layer",
      limits = c("Bark", "Sapwood", "Heartwood"),
      drop = FALSE
    ) +
    ggplot2::geom_path(
      data = bark_outer_arc, ggplot2::aes(x = x, y = y),
      linetype = "solid", colour = "black", linewidth = 0.8
    )

  if (shaved) {
    p <- p + ggplot2::geom_path(
      data = shaved_arc, ggplot2::aes(x = x, y = y),
      linetype = "dashed", colour = "#8B4513", linewidth = 0.4
    )
  }

  if (heartwd_r > 0) {
    p <- p + ggplot2::geom_path(
      data = heartwd_arc, ggplot2::aes(x = x, y = y),
      linetype = "dashed", colour = "red", linewidth = 0.8
    )
  }

  p <- p +
    ggplot2::annotate(
      "segment",
      x = 0, xend = outer_r * cos(start_angle),
      y = 0, yend = outer_r * sin(start_angle),
      linewidth = 0.8, colour = "black"
    ) +
    ggplot2::annotate(
      "segment",
      x = 0, xend = outer_r * cos(end_angle),
      y = 0, yend = outer_r * sin(end_angle),
      linewidth = 0.8, colour = "black"
    ) +
    ggplot2::annotate(
      "rect",
      xmin = handle_end_x, xmax = hub_x,
      ymin = -handle_height, ymax = handle_height,
      fill = "blue", colour = "black", linewidth = 0.5
    )

  if (geom$spacer_thickness_cm > 0) {
    p <- p + ggplot2::annotate(
      "rect",
      xmin = hub_x, xmax = -probe_bk_r,
      ymin = -handle_height, ymax = handle_height,
      fill = "grey70", colour = "black", linewidth = 0.3
    )
  }

  p +
    ggplot2::annotate(
      "segment",
      x = hub_x, xend = needle_end_x, y = 0, yend = 0,
      linewidth = 1.5, colour = "gray30"
    ) +
    ggplot2::geom_point(
      data = sensor_positions,
      ggplot2::aes(x = x, y = y),
      size = 5, shape = 21, colour = "black",
      fill = sensor_positions$fill_colour
    ) +
    ggplot2::scale_x_continuous(labels = abs) +
    ggplot2::labs(
      title = "Cross-section",
      subtitle = "60-degree stem wedge showing bark, sapwood, heartwood and sensor depths",
      x = "Radial distance from stem centre (cm)",
      y = NULL
    ) +
    ggplot2::coord_fixed(ratio = 1) +
    ggplot2::theme_classic() +
    ggplot2::theme(
      legend.position = "bottom",
      axis.line.y = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank(),
      axis.title.y = ggplot2::element_blank()
    )
}

#' Sensor placement assessment UI
#'
#' Shows whether the outer and inner sensors sit in sapwood, bark or heartwood,
#' followed by tree radius, tissue boundaries and sensor depths in cm from the
#' bark surface at the probe.
#'
#' @param geom Geometry list returned by `probe_tree_geometry()`, or `NULL`.
#' @param sapwood_area Sapwood area (cm^2) calculated by sapfluxr, or `NULL`
#'   to leave it out.
#' @return A Shiny tag or `NULL`.
#' @keywords internal
#' @noRd
probe_assessment_ui <- function(geom, sapwood_area = NULL) {
  if (is.null(geom)) return(NULL)

  if (!isTRUE(geom$complete)) {
    return(shiny::div(
      style = "margin-top: 10px;",
      help_text(sprintf(
        "Enter %s on the Wood and tree page to check sensor placement.",
        paste(geom$missing, collapse = ", ")
      )),
      shiny::p(
        style = "margin-bottom: 0; color: #555;",
        sprintf(
          "Outer sensor depth: %.2f cm | Inner sensor depth: %.2f cm (from the bark surface at the probe).",
          geom$outer_sensor_depth, geom$inner_sensor_depth
        )
      )
    ))
  }

  sensor_row <- function(label, tissue, ok) {
    colour <- if (ok) "#2ca02c" else "#d62728"
    icon_name <- if (ok) "check-circle" else "times-circle"
    shiny::p(
      style = "margin-bottom: 4px;",
      shiny::span(
        style = sprintf("color: %s; margin-right: 6px;", colour),
        shiny::icon(icon_name)
      ),
      shiny::strong(paste0(label, ": ")),
      sprintf("in %s", tissue)
    )
  }

  shiny::div(
    style = "margin-top: 10px; padding-top: 8px; border-top: 1px solid #e5e5e5;",
    sensor_row("Outer sensor", geom$outer_tissue, geom$outer_in_sapwood),
    sensor_row("Inner sensor", geom$inner_tissue, geom$inner_in_sapwood),
    shiny::p(
      style = "margin-top: 8px; margin-bottom: 0; color: #555;",
      paste(c(
        sprintf("Tree radius: %.2f cm", geom$radius),
        sprintf("Bark depth: %.2f cm", geom$bark_depth),
        sprintf("Sapwood depth: %.2f cm", geom$sapwood_thickness),
        if (is.numeric(sapwood_area) && length(sapwood_area) == 1 && is.finite(sapwood_area)) {
          sprintf("Sapwood area: %.1f cm\u00b2", sapwood_area)
        },
        sprintf("Sapwood/heartwood boundary: %.2f cm", geom$sapwood_boundary),
        sprintf("Outer sensor depth: %.2f cm", geom$outer_sensor_depth),
        sprintf("Inner sensor depth: %.2f cm (depths in cm from the bark surface).",
                geom$inner_sensor_depth)
      ), collapse = " | ")
    )
  )
}

#' Probe-in-tree diagram module UI
#'
#' @param id Module namespace ID.
#' @return A `shinydashboard::box` tag.
#' @keywords internal
#' @noRd
mod_probe_diagram_ui <- function(id) {
  ns <- shiny::NS(id)
  shinydashboard::box(
    width = 12,
    title = "Probe in the tree",
    status = "info",
    solidHeader = TRUE,
    collapsible = TRUE,
    help_text(
      "Check how the probe needles sit in the bark, sapwood and heartwood."
    ),
    shiny::uiOutput(ns("assessment")),
    shiny::plotOutput(ns("side_plot"), height = "340px"),
    shiny::plotOutput(ns("cross_section_plot"), height = "420px")
  )
}

#' Probe-in-tree diagram module server
#'
#' @param id Module namespace ID.
#' @param probe_cfg Reactive returning a probe YAML configuration list or `NULL`.
#' @param wood_cfg Reactive returning a wood and tree YAML configuration list
#'   or `NULL`.
#' @return Reactive returning the geometry list from `probe_tree_geometry()`, or
#'   `NULL`.
#' @keywords internal
#' @noRd
mod_probe_diagram_server <- function(id, probe_cfg, wood_cfg) {
  shiny::moduleServer(id, function(input, output, session) {
    geom <- shiny::reactive({
      probe_tree_geometry(probe_cfg(), wood_cfg())
    })

    output$side_plot <- shiny::renderPlot({
      g <- geom()
      shiny::validate(
        shiny::need(!is.null(g), "Choose a probe on the Probe page to see it in the tree.")
      )
      plot_probe_side(g)
    })

    output$cross_section_plot <- shiny::renderPlot({
      g <- geom()
      shiny::validate(
        shiny::need(!is.null(g), "Choose a probe on the Probe page to see it in the tree.")
      )
      plot_probe_cross_section(g)
    })

    # The sapwood area comes from sapfluxr (the same calculation the water use
    # step makes), not from the drawing geometry.
    sapwood_area <- shiny::reactive({
      cfg <- wood_cfg()
      if (is.null(cfg$tree_measurements)) return(NULL)
      res <- derive_wood_properties(cfg)
      if (is.null(res) || !is.null(res$error)) return(NULL)
      res$value$sapwood_area_cm2
    })

    output$assessment <- shiny::renderUI({
      probe_assessment_ui(geom(), sapwood_area())
    })

    geom
  })
}
