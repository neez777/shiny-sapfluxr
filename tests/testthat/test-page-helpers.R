trace_names <- function(b) vapply(b$x$data, function(tr) tr$name %||% "", "")

test_that("plot elements switch the title, subtitle and legend", {
  p <- classic_layout(plotly::plot_ly(x = 1:3, y = 1:3, type = "scatter", mode = "lines"),
                      "A title", "A subtitle", "rev")
  b <- plotly::plotly_build(apply_plot_elements(p, c("title", "subtitle", "legend")))
  expect_match(b$x$layout$title$text, "A title")
  expect_match(b$x$layout$title$text, "A subtitle")
  expect_identical(b$x$layout$title$x, 0.5)
  expect_true(b$x$layout$showlegend)

  b <- plotly::plotly_build(apply_plot_elements(p, "subtitle"))
  expect_false(grepl("A title", b$x$layout$title$text))
  expect_match(b$x$layout$title$text, "A subtitle")
  expect_false(b$x$layout$showlegend)
  expect_equal(b$x$layout$margin$t, 50)

  b <- plotly::plotly_build(apply_plot_elements(p, NULL))
  expect_false(grepl("A title|A subtitle", b$x$layout$title$text %||% ""))
  expect_equal(b$x$layout$margin$t, 30)
})

test_that("each zero-flow source's passes are counted on its own", {
  daily <- data.frame(velocity_pass = c(TRUE, TRUE, FALSE, TRUE),
                      vpd_pass = c(TRUE, FALSE, TRUE, TRUE),
                      vpd_judged = c(TRUE, TRUE, TRUE, FALSE),
                      pass_all = c(TRUE, FALSE, FALSE, TRUE))
  expect_identical(zero_flow_source_counts(daily),
                   " (on its own, sap flow passed 3 of 4 nights; VPD 2)")
  expect_identical(zero_flow_source_counts(daily["velocity_pass"]), "")
  expect_identical(zero_flow_source_counts(NULL), "")
})

test_that("nights with too few readings are shown and explained", {
  times <- as.POSIXct("2024-07-15 00:00", tz = "UTC") + (0:119) * 3600
  hour <- as.numeric(format(times, "%H", tz = "UTC"))
  vh <- data.frame(datetime = times, pulse_id = seq_along(times), method = "HRM",
                   sensor_position = "outer",
                   vh_raw_cm_hr = 0.5 + 8 * pmax(0, sin(pi * (hour - 7) / 11)))
  x <- sapfluxr::sapflow(velocity = vh, site = list(tz = "UTC"))
  args <- list(approach = "stable", sources = "velocity", predawn_mode = "static",
               predawn_window = c(2, 4))
  cd <- suppressWarnings(find_zero_flow_candidates(x, args))
  expect_identical(nrow(cd$table), 0L)
  expect_true(all(zero_flow_too_few(cd$daily)))
  note <- as.character(zero_flow_too_few_note(cd$daily, cd$min_n_points))
  expect_match(note, "5 of 5 night\\(s\\) had fewer than 4 readings")
  expect_match(note, "at most 2")
  dt <- zero_flow_nights_datatable(cd$daily, cd$columns)
  expect_true(all(dt$x$data$Passed == "Too few readings"))

  # With a lower minimum the same nights are judged, and there is no note.
  cd <- suppressWarnings(find_zero_flow_candidates(x, c(args, min_n_points = 2)))
  expect_false(any(zero_flow_too_few(cd$daily)))
  expect_null(zero_flow_too_few_note(cd$daily, cd$min_n_points))
  expect_gt(nrow(cd$table), 0L)
})

test_that("the spacing offset preview matches the correction", {
  skip_on_cran()
  x <- sapfluxr::sapflow(pulses = sapfluxr::example_heat_pulse, probe = "symmetrical",
                         tree = "generic", site = list(tz = "UTC"))
  x <- sapfluxr::calc_velocity(x, methods = "HRM")
  days <- sort(unique(as.Date(x$velocity$datetime, tz = "UTC")))
  x <- sapfluxr::find_zero_flow(x, approach = "manual", dates = days[c(2, 5)])

  pv <- spacing_offset_preview(x, "segment")
  expect_named(pv, c("data", "minima", "anchors", "breaks", "segments"))
  hrm <- x$velocity[x$velocity$method == "HRM", ]
  ord <- order(pv$data$sensor_position, pv$data$datetime)
  ref <- hrm[order(hrm$sensor_position, hrm$datetime), ]
  expect_equal(pv$data$before[ord], ref$vh_cm_hr)
  # Each segment's offset is its lowest reading, rounded to 0.1 cm/hr.
  expect_true(all(pv$minima$value <= max(pv$data$before, na.rm = TRUE)))
  for (s in unique(pv$minima$sensor_position)) {
    m <- pv$minima[pv$minima$sensor_position == s, ]
    off <- pv$data$offset[pv$data$sensor_position == s & pv$data$datetime %in% m$datetime]
    expect_equal(off, round(m$value, 1))
  }

  pg <- spacing_offset_preview(x, "gradient")
  expect_null(pg$minima)
  expect_gt(nrow(pg$anchors), 0)
  b <- plotly::plotly_build(offset_plotly(pg$data, "gradient", NULL, pg$anchors, pg$breaks))
  expect_match(b$x$layout$title$text, "Zero-flow offset")
})

test_that("the segment inputs match the package's segments and give short arguments", {
  skip_on_cran()
  x <- sapfluxr::sapflow(pulses = sapfluxr::example_heat_pulse, probe = "symmetrical",
                         tree = "generic", site = list(tz = "UTC"))
  x <- sapfluxr::calc_velocity(x, methods = "HRM")
  days <- sort(unique(as.Date(x$velocity$datetime, tz = "UTC")))
  # A break before the record makes no segment.
  x <- sapfluxr::find_zero_flow(x, approach = "manual",
                                dates = c(days[1] - 5, days[c(3, 6)]))

  layout <- spacing_segment_layout(x)
  y <- suppressWarnings(sapfluxr::correct_spacing(x, model = "segment", math = "linear"))
  seg <- y$tree$spacing$segments
  expect_identical(nrow(layout$segments), max(seg$segment))
  outer <- seg[seg$sensor_position == "outer", ]
  expect_equal(as.numeric(layout$segments$first), as.numeric(outer$first_reading))
  expect_equal(as.numeric(layout$segments$last), as.numeric(outer$last_reading))

  # Defaults give no arguments; one shared percentile gives one value.
  n <- nrow(layout$segments)
  none <- list(outer = rep(NA_real_, n), inner = rep(NA_real_, n))
  expect_identical(segment_args(list(percentile = rep(0, n), manual = none, default = 0)), list())
  expect_identical(segment_args(list(percentile = rep(5, n), manual = none, default = 0)),
                   list(segment_percentile = 5))
  typed <- none
  typed$inner[2] <- -0.4
  a <- segment_args(list(percentile = c(0, 5, 0), manual = typed, default = 0))
  expect_identical(a$segment_percentile, c(0, 5, 0))
  expect_identical(names(a$segment_offsets), "inner")

  # The preview follows them, and the next visit starts from the last run.
  pv <- spacing_offset_preview(x, "segment", segment_percentile = a$segment_percentile,
                               segment_offsets = a$segment_offsets)
  inner2 <- pv$segments[pv$segments$sensor_position == "inner" & pv$segments$segment == 2, ]
  expect_equal(inner2$offset, -0.4)
  z <- suppressWarnings(sapfluxr::correct_spacing(x, model = "segment", math = "linear",
                                                  segment_percentile = a$segment_percentile,
                                                  segment_offsets = a$segment_offsets))
  start <- spacing_segment_start(z, layout)
  expect_identical(start$percentile, c(0, 5, 0))
  expect_identical(start$manual$inner[2], -0.4)
  expect_true(all(is.na(start$manual$outer)))
  expect_identical(segment_offset_label("outer", -0.26), "Outer (calc. -0.3)")
  ui <- as.character(segment_inputs(shiny::NS("s"), layout, start, pv$segments))
  expect_match(ui, "s-seg_off_inner_2")
  expect_identical(nrow(segment_table(z$tree$spacing$segments, "UTC")), 2L * n)
  expect_identical(nrow(spacing_offsets_table(z)), 2L * n)
})

test_that("the gradient offsets table has one row per anchor and sensor", {
  skip_on_cran()
  tree <- system.file("extdata", "Sample_Tree.yaml", package = "sapfluxr")
  x <- sapfluxr::sapflow(pulses = sapfluxr::example_heat_pulse, probe = "symmetrical",
                         tree = tree, site = list(tz = "UTC"))
  x <- sapfluxr::calc_velocity(x, methods = "HRM")
  x <- sapfluxr::find_zero_flow(x, approach = "stable", sources = "velocity")
  y <- sapfluxr::correct_spacing(x, model = "gradient")
  anchors <- y$zero_flow$anchors

  tbl <- spacing_offsets_table(y)
  expect_identical(nrow(tbl), 2L * nrow(anchors))
  expect_identical(unique(tbl$Sensor), c("outer", "inner"))
  expect_equal(tbl$`Offset (cm/hr)`[tbl$Sensor == "outer"],
               round(anchors$vh_value[order(anchors$timestamp)], 3))

  # The corrections are those of the reading nearest each anchor.
  v <- y$velocity
  h <- v[v$method == "HRM" & v$sensor_position == "outer", ]
  near <- which.min(abs(as.numeric(h$datetime) - as.numeric(min(anchors$timestamp))))
  expect_equal(tbl$a[1], round(h$spacing_a[near], 4))
  expect_equal(tbl$`b (cm/hr)`[1], round(h$spacing_b[near], 4))
})

test_that("the tree's reinstallations become the table the wound page edits", {
  expect_identical(nrow(tree_reinstalls(NULL)), 0L)
  with_tree <- function(...) {
    list(tree = list(site = list(tz = "UTC"),
                     settings = sapfluxr::load_tree(list(installation = list(...)))))
  }
  tbl <- tree_reinstalls(with_tree(reinstalled = c("2024-10-04 09:00", "2024-10-02"),
                                   wound_when_removed_mm = 3.1))
  expect_identical(tbl$datetime, c("2024-10-02 00:00", "2024-10-04 09:00"))
  # The second wasn't measured.
  expect_equal(tbl$diameter_mm, c(NA, 3.1))
  tbl <- tree_reinstalls(with_tree(reinstalled = as.POSIXct("2024-10-04 09:30", tz = "UTC")))
  expect_identical(tbl$datetime, "2024-10-04 09:30")
})

test_that("calibration diagnostics fit either side of a chosen breakpoint", {
  set.seed(1)
  primary <- runif(200, 0, 20)
  secondary <- ifelse(primary <= 8, primary, 8 + 0.5 * (primary - 8)) + rnorm(200, sd = 0.05)
  comp <- list(merged_data = data.frame(pulse_id = 1:200, Vh_cm_hr_primary = primary,
                                        Vh_cm_hr_secondary = secondary))
  d <- calibration_diagnostic_data(comp, 8, manual = TRUE)
  expect_named(d, c("primary", "secondary", "fitted", "residual"))
  expect_lt(max(abs(d$residual)), 0.3)
  expect_gt(attr(d, "r_squared"), 0.99)
  expect_s3_class(calibration_segmented_ggplot(d, "MHR", "outer"), "ggplot")
  expect_s3_class(calibration_residuals_ggplot(d, "MHR"), "ggplot")

  # A breakpoint in the wrong place fits worse.
  worse <- calibration_diagnostic_data(comp, 16, manual = TRUE)
  expect_lt(attr(worse, "r_squared"), attr(d, "r_squared"))
  # No breakpoint: one straight line.
  one <- calibration_diagnostic_data(comp, NA_real_)
  expect_true(all(is.finite(one$fitted)))
})

test_that("calibration windows start at the settings and pass only changes", {
  expect_identical(default_window(NULL, "MHR"), list(lower = 0.3, upper = NA_real_))
  expect_identical(default_window(NULL, "Tmax_Klu_SG"), list(lower = 0.7, upper = 1))
  expect_identical(default_window(NULL, "Unknown"), list(lower = 0, upper = NA_real_))

  same <- list(MHR = list(lower = 0.3, upper = NA_real_),
               Tmax_Coh = list(lower = 0.7, upper = 1))
  expect_null(window_args(same, NULL))
  changed <- list(MHR = list(lower = 0.2, upper = NA_real_),
                  Tmax_Coh = list(lower = 0.7, upper = 0.9))
  expect_identical(window_args(changed, NULL),
                   list(MHR = c("0.2", "breakpoint"), Tmax_Coh = c(0.7, 0.9)))
  # An emptied box keeps the setting.
  expect_null(window_args(list(MHR = list(lower = NULL, upper = NA_real_)), NULL))

  ui <- htmltools::renderTags(window_controls(shiny::NS("cal"), "MHR",
                                              default_window(NULL, "MHR")))$html
  expect_match(ui, "cal-win_lower_MHR", fixed = TRUE)
  expect_match(ui, "cal-win_upper_mode_MHR", fixed = TRUE)
})

test_that("the corrections plot draws only the stages asked for", {
  d <- data.frame(
    datetime = rep(as.POSIXct("2024-11-01", tz = "UTC") + 0:3 * 3600, 6),
    sensor_position = rep(rep(c("outer", "inner"), each = 4), 3),
    stage = factor(rep(c("Raw", "Spacing corrected", "Wound corrected"), each = 8),
                   levels = c("Raw", "Spacing corrected", "Wound corrected")),
    value = 1:24
  )
  b <- plotly::plotly_build(corrections_plotly(d, stages = c("Raw", "Wound corrected")))
  expect_setequal(unique(trace_names(b)), c("Raw", "Wound corrected"))
  b <- plotly::plotly_build(corrections_plotly(d, stages = "Raw", layout = "outer"))
  expect_length(b$x$data, 1L)
  # No marks: only the zero lines, no line at a missing time.
  shape_x <- vapply(b$x$layout$shapes, function(s) as.character(s$x0), "")
  expect_false("NULL" %in% shape_x)
})

test_that("the velocity plot marks flagged readings by flag", {
  d <- data.frame(
    datetime = as.POSIXct("2024-11-01", tz = "UTC") + 0:5 * 1800,
    pulse_id = 1:6, method = "HRM", sensor_position = "outer", value = c(1, 2, 50, 3, 4, 5),
    quality_flag = c("OK", "OK", "ERROR", "OK", "WARNING", "OK"),
    flag_reason = c(NA, NA, "outlier", NA, "rapid_change", NA)
  )
  b <- plotly::plotly_build(velocity_plotly(d, "separate", source = "q", flags = TRUE,
                                            title = "Quality flags"))
  error <- b$x$data[[which(trace_names(b) == "ERROR")]]
  expect_equal(as.vector(unlist(error$y)), 50)
  expect_identical(as.vector(unlist(error$text)), "outlier")
  expect_true("WARNING" %in% trace_names(b))
  expect_false("SUSPECT" %in% trace_names(b))
  expect_match(b$x$layout$title$text, "flagged readings marked")

  b <- plotly::plotly_build(velocity_plotly(d, "separate", source = "q"))
  expect_false("ERROR" %in% trace_names(b))
})

test_that("sap flux density follows the sensor layout", {
  d <- data.frame(
    datetime = rep(as.POSIXct("2024-11-01", tz = "UTC") + 0:2 * 3600, 4),
    method = rep(c("HRM", "MHR"), each = 6),
    sensor_position = rep(rep(c("outer", "inner"), each = 3), 2),
    jv_cm3_cm2_hr = 1:12
  )
  b <- plotly::plotly_build(flux_plotly(d, "density", layout = "together"))
  expect_setequal(trace_names(b), c("HRM (outer)", "HRM (inner)", "MHR (outer)", "MHR (inner)"))
  expect_identical(b$x$data[[which(trace_names(b) == "MHR (inner)")]]$line$dash, "dot")
  b <- plotly::plotly_build(flux_plotly(d, "density", layout = "inner"))
  expect_setequal(trace_names(b), c("HRM", "MHR"))
  expect_equal(sort(as.vector(unlist(lapply(b$x$data, `[[`, "y")))), c(4:6, 10:12))
})
