# The whole app on the example data: every page driven through the server,
# compared with the same analysis run directly in sapfluxr, and the exported
# script run in a fresh R session.

direct_analysis <- function(site) {
  ex <- function(name) system.file("extdata", name, package = "sapfluxr")
  pulses <- sapfluxr::apply_clock_offset(sapfluxr::read_heat_pulse(ex("Sample_HeatPulse_Data.txt")),
                                         utc_offset = 8, tz = site$tz)
  weather <- sapfluxr::apply_clock_offset(sapfluxr::read_weather(ex("Sample_Meteorological_Data.txt")),
                                          utc_offset = 8, tz = site$tz)
  x <- sapfluxr::sapflow(pulses = pulses, weather = weather, probe = "symmetrical",
                         wood = ex("Sample_Wood_Config.yml"), site = site, tree_id = "jarrah_1")
  x <- sapfluxr::calc_velocity(x, methods = c("HRM", "MHR"))
  x <- suppressWarnings(sapfluxr::flag_quality(x))
  x <- sapfluxr::fill_gaps(x)
  x <- sapfluxr::find_zero_flow(x, approach = "stable", sources = c("velocity", "vpd"))
  x <- sapfluxr::correct_spacing(x)
  x <- sapfluxr::correct_wound(x)
  x <- suppressMessages(sapfluxr::calibrate_methods(x, secondary = "MHR"))
  x <- sapfluxr::apply_sdma(x)
  x <- sapfluxr::calc_flux_density(x)
  x <- sapfluxr::integrate_flux(x)
  sapfluxr::aggregate_flux(x)
}

test_that("the example analysis runs through every page", {
  skip_on_cran()
  final <- NULL
  site_used <- NULL
  settings_dir <- NULL
  shiny::testServer(app_server, {
    session$setInputs(demo_mode = TRUE)
    session$setInputs(`site-load_example` = 1)
    site_used <<- site$site()
    expect_identical(site_used$tz, sapfluxr::site_standard_tz("Australia/Perth"))
    settings_dir <<- session_dir(session)

    session$setInputs(`heat_pulse-data_type` = "pulses", `heat_pulse-load_example` = 1)
    session$setInputs(`weather-load_example` = 1)
    expect_identical(heat_pulse()$kind, "pulses")
    expect_false(is.null(weather()$data))
    expect_identical(attr(weather()$data$datetime, "tzone"), site_used$tz)

    session$setInputs(`setup-probe_source` = "preset", `setup-probe_preset` = "symmetrical",
                      `setup-wood_source` = "tree", `setup-tree_id` = "jarrah_1")
    session$setInputs(`setup-create` = 1)
    expect_s3_class(project(), "sapflow")
    expect_identical(status()$done, rep(FALSE, nrow(status())))

    session$setInputs(`velocity-methods` = c("HRM", "MHR"), `velocity-smoothing` = "none",
                      `velocity-fill_missing` = TRUE, `velocity-run` = 1)
    session$setInputs(`quality-flag_negative` = TRUE, `quality-check_position` = TRUE,
                      `quality-cross_sensor` = FALSE, `quality-run_flags` = 1)
    session$setInputs(`quality-reasons` = c("missing_pulse", "outlier", "rapid_change",
                                            "illogical_value"),
                      `quality-run_fill` = 1)
    session$setInputs(`zero_flow-approach` = "stable", `zero_flow-sources` = c("velocity", "vpd"),
                      `zero_flow-add` = FALSE, `zero_flow-run` = 1)
    session$setInputs(`spacing-model` = "segment", `spacing-math` = "burgess", `spacing-run` = 1)
    session$setInputs(`wound-math` = "linear", `wound-run` = 1)
    session$setInputs(`calibration-secondary` = "MHR", `calibration-threshold_mode` = "auto",
                      `calibration-check_flow` = TRUE, `calibration-run` = 1)
    session$setInputs(`sdma-run` = 1)
    session$setInputs(`water_use-temperature` = "constant", `water_use-run_density` = 1)
    session$setInputs(`water_use-method` = "linear_decay", `water_use-sensors` = c("outer", "inner"),
                      `water_use-run_integrate` = 1)
    session$setInputs(`water_use-periods` = c("daily", "hourly"), `water_use-run_aggregate` = 1)

    expect_true(all(status()$done[status()$step != "check_sensor_position"]))
    final <<- project()

    # Every page's outputs render without errors (validation messages are fine).
    session$setInputs(`velocity-plot_methods` = c("HRM", "MHR"), `velocity-pulse_id` = 5,
                      `explore-column` = "vh_cm_hr", `explore-methods` = c("HRM", "MHR"),
                      `explore-sensors` = c("outer", "inner"), `explore-show_flags` = TRUE,
                      `explore-show_vpd` = TRUE, `water_use-plot_level` = "daily",
                      `export-table` = "daily")
    outputs <- c(
      "site-yaml_summary", "site-status",
      "heat_pulse-summary", "heat_pulse-profile", "heat_pulse-clock_status",
      "weather-summary", "weather-profile", "trim-plot", "trim-status",
      "setup-inputs_summary", "setup-analysis", "setup-stale",
      "velocity-banner", "velocity-velocity_plot", "velocity-summary_table", "velocity-pulse_plot",
      "quality-flags_plot", "quality-flags_table", "quality-position_table",
      "zero_flow-zero_flow_plot", "zero_flow-anchors_table", "zero_flow-nights_table",
      "spacing-plot", "spacing-offsets", "wound-plot", "wound-summary", "wound-wound_settings",
      "calibration-fits", "calibration-plot", "sdma-plot", "sdma-method_counts",
      "sdma-peclet_quantiles", "water_use-plot", "water_use-daily_table",
      "water_use-total_area", "water_use-rings_table", "explore-plot", "explore-pulse_info",
      "export-summary", "export-steps_table", "export-script_text", "export-table_info"
    )
    problems <- character()
    for (name in outputs) {
      result <- tryCatch({
        output[[name]]
        "ok"
      }, error = function(e) {
        if (inherits(e, c("shiny.silent.error", "validation"))) "ok" else conditionMessage(e)
      })
      if (!identical(result, "ok")) problems <- c(problems, paste0(name, ": ", result))
    }
    expect_identical(problems, character())
  })

  expected_steps <- c("sapflow", "calc_velocity", "flag_quality", "fill_gaps", "find_zero_flow",
                      "correct_spacing", "correct_wound", "calibrate_methods", "apply_sdma",
                      "calc_flux_density", "integrate_flux", "aggregate_flux")
  expect_identical(sapfluxr::steps(final)$step, expected_steps)

  direct <- direct_analysis(list(latitude = site_used$latitude, longitude = site_used$longitude,
                                 tz = site_used$tz))
  expect_equal(sapfluxr::flux(final, "daily"), sapfluxr::flux(direct, "daily"))
  expect_equal(sapfluxr::velocity(final)$vh_cm_hr, sapfluxr::velocity(direct)$vh_cm_hr)

  # The exported script repeats the analysis in a fresh R session.
  skip_if_not_installed("callr")
  dir <- tempfile("script_")
  dir.create(dir)
  zipfile <- file.path(dir, "analysis.zip")
  write_script_zip(final, zipfile, dir = settings_dir)
  zip::unzip(zipfile, exdir = dir)
  script <- file.path(dir, "jarrah_1_analysis.R")
  expect_true(file.exists(script))
  expect_true(file.exists(file.path(dir, "Sample_Wood_Config.yml")))
  # The sapfluxr the tests use: its source folder when loaded with load_all().
  sapfluxr_dir <- getNamespaceInfo("sapfluxr", "path")
  from_source <- file.exists(file.path(sapfluxr_dir, "R"))
  rerun <- callr::r(function(script, dir, pkg, from_source) {
    if (from_source) suppressMessages(pkgload::load_all(pkg, quiet = TRUE)) else library(sapfluxr)
    setwd(dir)
    env <- new.env()
    suppressWarnings(suppressMessages(sys.source(script, envir = env)))
    list(daily = sapfluxr::flux(env$x, "daily"), steps = sapfluxr::steps(env$x)$step)
  }, args = list(script = script, dir = dir, pkg = sapfluxr_dir, from_source = from_source))
  expect_identical(rerun$steps, expected_steps)
  expect_equal(rerun$daily, sapfluxr::flux(final, "daily"))
})
