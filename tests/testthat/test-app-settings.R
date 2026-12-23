# Settings inputs start at the values the analysis would use.

test_that("one element of a vector setting can be read", {
  expect_identical(analysis_setting(NULL, "predawn.mode"), "static")
  expect_equal(analysis_setting(NULL, "predawn.window[1]"), 2)
  expect_equal(analysis_setting(NULL, "predawn.window[2]"), 6)
  expect_null(analysis_setting(NULL, "predawn.window[3]"))
  expect_null(analysis_setting(NULL, "no.such.setting"))
})

test_that("the wound and size boxes start at the tree settings", {
  expect_null(starting_wound_mm(NULL))
  tree <- sapfluxr::load_tree("generic", list(dbh_cm = 40, sapwood_thickness_cm = 2.5))
  expect_equal(starting_wound_mm(tree), 2.6)
  # The usual wound addition when there is none, and a measured width as it is.
  tree$installation$wound_addition_mm <- NULL
  expect_equal(starting_wound_mm(tree), 2.6)
  tree$installation$wound_diameter_mm <- 3
  expect_equal(starting_wound_mm(tree), 3)

  dims <- tree_dimensions(list(tree = list(settings = tree)))
  expect_identical(dims, list(dbh_cm = 40, bark_at_dbh_cm = NULL, bark_at_probe_cm = NULL,
                              sapwood_thickness_cm = 2.5))
  expect_true(all(vapply(tree_dimensions(NULL), is.null, logical(1))))
})

test_that("the zero-flow sources ticked are the ones with data", {
  t <- as.POSIXct("2024-01-01", tz = "UTC") + 0:2 * 3600
  expect_identical(zero_flow_available_sources(list()), "velocity")

  x <- list(weather = data.frame(datetime = t, vpd_kpa = c(0.1, NA, 0.3),
                                 air_temp_c = NA_real_))
  expect_identical(zero_flow_available_sources(x), c("velocity", "vpd"))

  x$weather$wind_speed_m_s <- 1
  x$weather$air_temp_c <- 20
  x$series <- data.frame(datetime = t, variable = c("dendrometer", "soil_moisture", "soil_moisture"),
                         value = c(NA, 0.2, 0.3))
  expect_identical(zero_flow_available_sources(x),
                   c("velocity", "vpd", "soil", "wind", "temperature"))
})

test_that("zero-flow candidates are found, chosen and recorded", {
  skip_on_cran()
  x <- sapfluxr::sapflow(pulses = sapfluxr::example_heat_pulse, probe = "symmetrical",
                         tree = "generic", site = list(tz = "UTC"))
  x <- sapfluxr::calc_velocity(x, methods = "HRM")
  project <- shiny::reactiveVal(x)
  shiny::testServer(mod_zero_flow_server, args = list(
    project = project, status = shiny::reactive(sapfluxr::pipeline_status(project()))
  ), {
    expect_equal(settings()$crit_velocity_mean_max, 2)
    expect_equal(soil_default(), 90)

    # VPD: low (mean at most 0.2 kPa) and steady (SD at most 0.1 kPa).
    expect_equal(settings()$crit_vpd_mean_max, 0.2)
    expect_equal(settings()$crit_vpd_sd_max, 0.1)
    session$setInputs(crit_vpd_mean_max = 0.2, crit_vpd_sd_max = 0.05)
    expect_identical(criteria_arg("vpd"), list(vpd = list(sd_max = 0.05)))
    session$setInputs(crit_vpd_sd_max = 0.1)
    expect_null(criteria_arg("vpd"))

    # Dendrometer: a steady stem, the fastest hourly change in sensor steps.
    expect_equal(settings()$crit_dendro_rate_steps_max, 1)
    session$setInputs(crit_dendro_rate_steps_max = 1)
    expect_null(criteria_arg("dendro"))
    session$setInputs(crit_dendro_rate_steps_max = 2)
    expect_equal(criteria_arg("dendro"), list(dendro = list(rate_steps_max = 2)))
    session$setInputs(crit_dendro_rate_steps_max = 1)

    # Air temperature: steady over the window (range at most 2 degrees C).
    expect_equal(settings()$crit_temperature_range_max, 2)
    session$setInputs(crit_temperature_range_max = 1)
    expect_equal(criteria_arg("temperature"), list(temperature = list(range_max = 1)))
    session$setInputs(crit_temperature_range_max = 2)
    expect_null(criteria_arg("temperature"))

    # Finding candidates records nothing; using them as found records the
    # approach's own call, with settings left alone kept out of it.
    session$setInputs(approach = "stable", sources = "velocity", predawn_mode = "static",
                      static_window = zero_flow_slider_time(c(2, 6)),
                      min_segment_days = 7,
                      crit_velocity_mean_max = 2, crit_velocity_sd_max = 0.5, find = 1)
    expect_null(project()$zero_flow)
    cd <- candidates()
    expect_identical(cd$approach, "stable")
    expect_gt(nrow(cd$table), 0)
    expect_identical(chosen(), cd$table$chosen)
    session$setInputs(add = FALSE, use = 1)
    args <- step_args(project(), "find_zero_flow")
    expect_identical(args$approach, "stable")
    expect_null(args$predawn_window)
    expect_null(args$min_segment_days)
    expect_null(args$criteria)
    expect_equal(sort(project()$zero_flow$anchors$date), sort(cd$table$date[cd$table$chosen]))

    # Changed settings are passed, criteria merged per source.
    session$setInputs(static_window = zero_flow_slider_time(c(1, 6)), min_segment_days = 3,
                      crit_velocity_sd_max = 0.8, find = 2)
    expect_identical(candidates()$args$predawn_window, c(1, 6))
    expect_identical(candidates()$args$criteria, list(velocity = list(sd_max = 0.8)))
    expect_equal(candidates()$args$min_segment_days, 3)

    # The table shows the predawn statistics each criterion tests, and says
    # when it was found and when the settings have moved on since.
    rows <- zero_flow_candidate_rows(candidates())
    expect_identical(names(rows), c("Date", "Sap flow mean (cm/hr)", "Sap flow SD (cm/hr)"))
    expect_equal(nrow(rows), nrow(candidates()$table))
    expect_true(all(rows[["Sap flow SD (cm/hr)"]] <= 0.8))
    expect_match(output$candidate_note$html, "Found at")
    expect_false(grepl("changed since", output$candidate_note$html))
    expect_no_error(output$nights_table)
    session$setInputs(crit_velocity_sd_max = 0.9)
    expect_match(output$candidate_note$html, "changed since")
    session$setInputs(crit_velocity_sd_max = 0.8)

    # Choosing other days records them as dates, with the same window.
    cd <- candidates()
    pick <- rep(FALSE, nrow(cd$table))
    pick[1] <- TRUE
    chosen(pick)
    session$setInputs(use = 2)
    args <- step_args(project(), "find_zero_flow")
    expect_identical(args$approach, "manual")
    expect_equal(args$dates, cd$table$date[1])
    expect_identical(args$predawn_window, c(1, 6))
    expect_equal(project()$zero_flow$anchors$date, cd$table$date[1])

    # The plot draws the chosen and unused candidates.
    expect_no_error(output$zero_flow_plot)

    # Changepoints are segment breaks, used as found.
    session$setInputs(approach = "changepoint", find = 3)
    expect_identical(candidates()$approach, "changepoint")
    expect_true(all(is.na(candidates()$table$vh_value)))
    expect_identical(names(zero_flow_candidate_rows(candidates())), "Date")

    # Manual dates show their predawn velocity statistics too.
    session$setInputs(approach = "manual", dates = "2024-11-02\n2024-11-05", find = 4)
    rows <- zero_flow_candidate_rows(candidates())
    expect_identical(rows$Date, c("2024-11-02", "2024-11-05"))
    expect_true(all(is.finite(rows[["Sap flow mean (cm/hr)"]])))

    # Hours before dawn need the site's location.
    session$setInputs(approach = "stable", predawn_mode = "dynamic", dawn_window = c(-4, -1))
    expect_equal(chosen_window(), c(4, 1))
    expect_match(output$window_status$html, "no latitude and longitude")
  })
})

test_that("the predawn slider maps to clock hours across midnight", {
  expect_equal(zero_flow_slider_hours(zero_flow_slider_time(c(22, 4))), c(22, 4))
  expect_equal(zero_flow_slider_hours(zero_flow_slider_time(c(2, 6))), c(2, 6))
  expect_equal(zero_flow_percentile("p90"), 90)

  # A click on a candidate's point, or on the line near it, picks it.
  tab <- data.frame(date = as.Date(c("2024-11-01", "2024-11-02")),
                    timestamp = as.POSIXct(c("2024-11-01 04:00", "2024-11-02 03:00"),
                                           tz = "Australia/Perth"))
  on_point <- data.frame(x = "2024-11-02 03:00:00", customdata = "2024-11-02")
  on_line <- data.frame(x = "2024-11-01 05:30:00")
  far <- data.frame(x = "2024-11-01 12:00:00")
  expect_identical(zero_flow_clicked_candidate(on_point, tab, "Australia/Perth"), 2L)
  expect_identical(zero_flow_clicked_candidate(on_line, tab, "Australia/Perth"), 1L)
  expect_true(is.na(zero_flow_clicked_candidate(far, tab, "Australia/Perth")))
  p <- zero_flow_plotly(
    data.frame(datetime = as.POSIXct("2024-11-01", tz = "Australia/Perth") + 0:47 * 1800,
               value = sin(0:47 / 8)),
    points = data.frame(date = as.Date(c("2024-11-01", "2024-11-02")),
                        timestamp = as.POSIXct(c("2024-11-01 04:00", "2024-11-02 04:00"),
                                               tz = "Australia/Perth"),
                        vh_value = c(0.1, 0.2), chosen = c(TRUE, FALSE)),
    breaks = as.Date("2024-11-01")
  )
  b <- plotly::plotly_build(p)
  names <- vapply(b$x$data, function(tr) tr$name %||% "", "")
  expect_true(all(c("Velocity", "Zero-flow day", "Candidate, not used") %in% names))
  # Wall-clock times, not shifted to UTC.
  pts <- b$x$data[[which(names == "Zero-flow day")]]
  expect_identical(as.character(unlist(pts$x)), "2024-11-01 04:00:00")
  expect_length(b$x$layout$shapes, 2)
  # The days are WebGL traces added last, so plotly draws them above the
  # velocity line (it draws WebGL traces above ordinary ones).
  expect_identical(pts$type, "scattergl")
  expect_identical(tail(names, 2), c("Zero-flow day", "Candidate, not used"))
})

test_that("the dendrometer's fastest hourly change is shown as a percentage", {
  daily <- data.frame(date = as.Date(c("2024-11-01", "2024-11-02")),
                      dendro_rate_rel = c(0.031, 0.124), dendro_rate = c(1.2, 4.8))
  tab <- zero_flow_stat_table(daily, list(dendro = c("rate_rel", "rate")))
  expect_identical(names(tab), c("Date", "Dendrometer fastest hourly change (% of daily swing)",
                                 "Dendrometer fastest hourly change"))
  expect_equal(tab[[2]], c(3.1, 12.4))

  daily$dendro_rate_steps <- c(0.5, 3)
  tab <- zero_flow_stat_table(daily, list(dendro = "rate_steps"))
  expect_identical(names(tab), c("Date", "Dendrometer fastest hourly change (sensor steps)"))
  expect_equal(tab[[2]], c(0.5, 3))
})

test_that("other sources are drawn on right-hand axes with their zeros aligned", {
  ranges <- zero_aligned_ranges(list(c(-1, 4), c(0.1, 2), c(-30, 10)))
  zero_at <- vapply(ranges, function(r) -r[1] / (r[2] - r[1]), 1)
  expect_equal(zero_at, rep(zero_at[1], 3))
  expect_true(all(mapply(function(r, v) r[1] <= min(v) && r[2] >= max(v), ranges,
                         list(c(-1, 4), c(0.1, 2), c(-30, 10)))))

  x <- sapfluxr::sapflow(pulses = sapfluxr::example_heat_pulse,
                         weather = sapfluxr::example_weather, probe = "symmetrical",
                         tree = "generic", site = list(tz = "UTC"))
  dendro <- data.frame(datetime = x$weather$datetime, series = "d1", variable = "dendrometer",
                       value = 2000 + sin(seq_along(x$weather$datetime) / 20), unit = "um")
  x$series <- dendro
  overlays <- zero_flow_overlays(x, c("velocity", "vpd", "dendro", "wind"))
  expect_identical(vapply(overlays, `[[`, "", "name"),
                   c("VPD (kPa)", "Dendrometer, change from median (\u00b5m)"))
  expect_lt(abs(stats::median(overlays[[2]]$data$value)), 1e-8)

  # A cleaned record is drawn as its tree water deficit, marked as cleaned.
  cleaned <- sapfluxr::clean_dendro(dendro)
  x_clean <- x
  x_clean$series <- cleaned
  clean_overlay <- zero_flow_overlays(x_clean, "dendro")[[1]]
  expect_identical(clean_overlay$name, "Dendrometer TWD, checked (\u00b5m)")
  expect_equal(clean_overlay$data$value, cleaned$twd)

  series <- data.frame(datetime = x$weather$datetime, value = sin(seq_along(x$weather$datetime) / 30))
  b <- plotly::plotly_build(zero_flow_plotly(series, overlays = overlays))
  axes <- vapply(b$x$data, function(tr) tr$yaxis %||% "y", "")
  expect_setequal(unique(axes), c("y", "y2", "y3"))
  expect_identical(b$x$layout$yaxis2$side, "right")
  expect_identical(b$x$layout$yaxis3$anchor, "free")
  expect_true(isTRUE(b$x$layout$yaxis$fixedrange))
  zero_at <- vapply(c("yaxis", "yaxis2", "yaxis3"), function(a) {
    r <- b$x$layout[[a]]$range
    -r[[1]] / (r[[2]] - r[[1]])
  }, 1)
  expect_equal(unname(zero_at), rep(zero_at[[1]], 3))

  # With no other sources the velocity axis stays free to zoom.
  b0 <- plotly::plotly_build(zero_flow_plotly(series))
  expect_null(b0$x$layout$yaxis$fixedrange)
})

test_that("the probe page starts at the logger file's heat pulse duration", {
  duration <- shiny::reactiveVal(3.35)
  shiny::testServer(mod_probe_server, args = list(device_pulse_duration = duration), {
    session$setInputs(source = "preset", preset = "symmetrical")
    expect_equal(base_settings()$heat_pulse_duration_s, 3.35)
    # The form shows it, and leaving it there is not an edit, so the preset
    # is passed by name and sapflow() takes the duration from the file.
    do.call(session$setInputs, settings_form_values(base_settings(), probe_fields()))
    expect_false(current()$edited)
    expect_identical(settings_arg(current()), "symmetrical")
    # An edit keeps it too.
    session$setInputs(needle_diameter_mm = 1.5)
    expect_equal(settings_arg(current())$heat_pulse_duration_s, 3.35)
    expect_equal(settings_arg(current())$needle_diameter_mm, 1.5)
    expect_match(paste(as.character(output$note$html), collapse = " "), "3.35 s, from the logger file")

    # Without a duration from the file, the preset's own value stays.
    duration(NULL)
    session$flushReact()
    expect_equal(base_settings()$heat_pulse_duration_s, 2)
  })
})

test_that("gap filling offers the reasons found, with their counts", {
  vh <- data.frame(
    datetime = as.POSIXct("2024-10-03 00:00", tz = "UTC") + 0:29 * 3600,
    pulse_id = 1:30, method = "HRM", sensor_position = "outer",
    vh_raw_cm_hr = c(rep(2, 15), 40, rep(2, 12), NA, 2)
  )
  x <- sapfluxr::flag_quality(sapfluxr::sapflow(velocity = vh), check_position = FALSE)
  choices <- gap_fill_choices(x)
  expect_true(all(c("missing_value", "outlier") %in% choices))
  expect_identical(names(choices)[choices == "missing_value"], "Empty readings (1)")
  expect_false("negative_velocity" %in% choices)
  expect_identical(gap_fill_choices(sapfluxr::sapflow(velocity = vh[1:5, ])), character(0))
})

test_that("the gap-filling summary says what was filled and what was left", {
  report <- data.frame(n_rows = c(1, 1, 5, 1, 2), n_readings = c(1, 1, 5, 1, 2),
                       filled = c(TRUE, TRUE, FALSE, FALSE, FALSE),
                       outcome = c("filled", "filled", "too_long", "flagged_neighbour",
                                   "series_end"))
  expect_identical(
    fill_summary_text(report, done = TRUE),
    paste("Filled 2 readings in 2 gaps. Left empty: 1 gap (5 readings) too long to fill;",
          "1 gap (1 reading) next to a reading that is not OK;",
          "1 gap (2 readings) at the start or end of a record, with no reading on one side.")
  )
  expect_identical(fill_summary_text(report[1, ], done = FALSE),
                   "Would fill 1 reading in 1 gap.")
  expect_identical(fill_summary_text(report[0, ], done = TRUE),
                   "There were no gaps to fill.")
})

test_that("the gap-filling rule follows the setting", {
  expect_match(fill_rule_text(1), "^A reading is filled only when it is the only one")
  expect_match(fill_rule_text(NULL), "Gaps of two or more readings stay empty")
  expect_match(fill_rule_text(3), "no more than 3 are missing in a row")
})
