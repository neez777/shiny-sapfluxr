# Logger velocities (ICT SFM1 summary): no raw traces, HRM only, so
# calibration and sDMA are reported as not needed.

test_that("logger velocities run through the pages that apply", {
  skip_on_cran()
  shiny::testServer(app_server, {
    session$setInputs(demo_mode = TRUE, `site-load_example` = 1)
    session$setInputs(`heat_pulse-data_type` = "velocity", `heat_pulse-preset` = "auto",
                      `heat_pulse-load_example_velocity` = 1)
    hp <- heat_pulse()
    expect_identical(hp$kind, "velocity")
    expect_true(is.data.frame(hp$data))
    expect_identical(as.character(attr(hp$data, "sapfluxr_call")[[1]]), "apply_clock_offset")

    session$setInputs(`setup-probe_source` = "preset", `setup-probe_preset` = "symmetrical",
                      `setup-wood_source` = "tree", `setup-tree_id` = "sfm1")
    session$setInputs(`setup-create` = 1)
    x <- project()
    expect_identical(x$capabilities$input_type, "velocity")

    cal <- step_state(status(), "calibrate_methods")
    expect_identical(cal$state, "blocked")
    expect_match(cal$reason, "two velocity methods")

    session$setInputs(`quality-flag_negative` = TRUE, `quality-check_position` = FALSE,
                      `quality-cross_sensor` = FALSE, `quality-run_flags` = 1)
    session$setInputs(`zero_flow-approach` = "stable", `zero_flow-sources` = "velocity",
                      `zero_flow-add` = FALSE, `zero_flow-run` = 1)
    session$setInputs(`spacing-model` = "segment", `spacing-math` = "burgess", `spacing-run` = 1)
    session$setInputs(`water_use-temperature` = "constant", `water_use-run_density` = 1)
    expect_true("calc_flux_density" %in% sapfluxr::steps(project())$step)

    script <- app_script(project(), session_dir(session))
    expect_true(any(grepl('system.file("extdata", "Sample_SFM1_Summary.csv"', script, fixed = TRUE)))
    expect_false(any(grepl("calibrate_methods", script, fixed = TRUE)))
  })
})
