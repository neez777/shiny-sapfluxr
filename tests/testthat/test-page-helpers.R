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

test_that("the spacing offset preview matches the correction", {
  skip_on_cran()
  x <- sapfluxr::sapflow(pulses = sapfluxr::example_heat_pulse, probe = "symmetrical",
                         wood = "eucalyptus", site = list(tz = "UTC"))
  x <- sapfluxr::calc_velocity(x, methods = "HRM")
  days <- sort(unique(as.Date(x$velocity$datetime, tz = "UTC")))
  x <- sapfluxr::find_zero_flow(x, approach = "manual", dates = days[c(2, 5)])

  pv <- spacing_offset_preview(x, "segment")
  expect_named(pv, c("data", "minima", "anchors", "breaks"))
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

test_that("wood reinstallations become the table the wound page edits", {
  expect_identical(nrow(wood_reinstalls(NULL)), 0L)
  x <- list(tree = list(site = list(tz = "UTC"),
                        wood = list(wound_correction = list(
                          reinstall_dates = c("2024-10-04 09:00", "2024-10-02 12:00"),
                          reinstall_measured_diameters = c(3.1, NA)))))
  tbl <- wood_reinstalls(x)
  expect_identical(tbl$datetime, c("2024-10-02 12:00", "2024-10-04 09:00"))
  expect_equal(tbl$diameter_mm, c(NA, 3.1))
})

test_that("calibration diagnostics fit either side of a chosen threshold", {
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

  # A threshold in the wrong place fits worse.
  worse <- calibration_diagnostic_data(comp, 16, manual = TRUE)
  expect_lt(attr(worse, "r_squared"), attr(d, "r_squared"))
  # No threshold: one straight line.
  one <- calibration_diagnostic_data(comp, NA_real_)
  expect_true(all(is.finite(one$fitted)))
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
