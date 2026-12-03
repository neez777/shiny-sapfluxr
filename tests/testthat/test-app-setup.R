# The Setup pages (the probe, the wood and tree) and the analysis built from them.

test_that("a tree YAML loaded on the Site page is used for the wood and tree", {
  skip_on_cran()
  shiny::testServer(app_server, {
    session$setInputs(demo_mode = TRUE, `site-load_example` = 1)
    w <- wood()
    expect_identical(w$name, "Sample_Wood_Config.yml")
    expect_false(w$edited)
    expect_equal(w$cfg$tree_measurements$dbh, 47.3)

    # The default probe is the symmetrical preset, unedited.
    p <- probe()
    expect_identical(p$preset, "symmetrical")
    expect_false(p$edited)

    geom <- probe_tree_geometry(p$cfg, w$cfg)
    expect_identical(geom$outer_tissue, "sapwood")
    expect_identical(geom$inner_tissue, "heartwood")
  })
})

test_that("edited settings are written to YAML for the script", {
  skip_on_cran()
  shiny::testServer(app_server, {
    session$setInputs(demo_mode = TRUE, `site-load_example` = 1)
    session$setInputs(`wood-dbh` = 50)
    w <- wood()
    expect_true(w$edited)
    expect_equal(w$cfg$tree_measurements$dbh, 50)

    dir <- tempfile("settings_")
    dir.create(dir)
    path <- settings_file_arg(w, "wood", "jarrah 1", dir)
    expect_identical(basename(path), "jarrah_1_wood.yml")
    saved <- yaml::read_yaml(path)
    expect_equal(saved$tree_measurements$dbh, 50)
    expect_match(saved$metadata$config_name, "edited in the app")

    # Unedited settings keep the preset name or the file's own name.
    expect_identical(settings_file_arg(probe(), "probe", "jarrah 1", dir), "symmetrical")
  })
})

test_that("the wood page calculates the derived properties", {
  cfg <- yaml::read_yaml(system.file("extdata", "Sample_Wood_Config.yml", package = "sapfluxr"))
  d <- derive_wood_properties(cfg)$value
  expect_true(is.numeric(d$sap_flux_conversion_factor))
  expect_equal(d$rho_dw_kg_m3, 0.117 / 0.193 * 1000, tolerance = 1e-6)
  # Sapwood area from DBH 47.3 cm, bark 1.1 cm and sapwood 2 cm.
  expect_equal(d$sapwood_area_cm2, pi * (22.55^2 - 20.55^2), tolerance = 1e-6)

  # Without the wood measurements the sapwood area is still calculated.
  cfg$wood_measurements <- NULL
  d2 <- derive_wood_properties(cfg)$value
  expect_null(d2$sap_flux_conversion_factor)
  expect_equal(d2$sapwood_area_cm2, d$sapwood_area_cm2)
})

test_that("the sapwood area is calculated, not entered", {
  skip_on_cran()
  expect_false("sapwood_area" %in% wood_fields()$id)
  shiny::testServer(app_server, {
    session$setInputs(demo_mode = TRUE, `site-load_example` = 1)
    session$setInputs(`wood-sapwood_thickness` = 3)
    w <- wood()
    expect_null(w$cfg$tree_measurements$sapwood_area)
    expect_equal(derive_wood_properties(w$cfg)$value$sapwood_area_cm2,
                 pi * (22.55^2 - 19.55^2), tolerance = 1e-6)
  })
})

test_that("the probe summary shows the sapwood area", {
  cfg <- yaml::read_yaml(system.file("extdata", "Sample_Wood_Config.yml", package = "sapfluxr"))
  probe <- yaml::read_yaml(system.file("configurations", "probe_symmetrical.yaml", package = "sapfluxr"))
  geom <- probe_tree_geometry(probe, cfg)
  html <- as.character(probe_assessment_ui(geom, 270.8))
  expect_match(html, "Sapwood area: 270.8 cm²", fixed = TRUE)
  expect_no_match(as.character(probe_assessment_ui(geom)), "Sapwood area")
})

test_that("the analysis follows the inputs until a step has run", {
  skip_on_cran()
  shiny::testServer(app_server, {
    session$setInputs(demo_mode = TRUE, `site-load_example` = 1)
    expect_null(project())
    session$setInputs(`heat_pulse-load_example` = 1)
    expect_s3_class(project(), "sapflow")

    # Before any step, a changed setting rebuilds the analysis.
    session$setInputs(`wood-dbh` = 50)
    expect_equal(project()$tree$wood$tree_measurements$dbh, 50)
    expect_false(analysis$stale())

    session$setInputs(`velocity-methods` = "HRM", `velocity-smoothing` = "none",
                      `velocity-fill_missing` = TRUE, `velocity-run` = 1)
    expect_identical(analysis_steps_run(project()), 1L)

    # After a step, a change marks it out of date and leaves it alone.
    session$setInputs(`wood-dbh` = 55)
    expect_true(analysis$stale())
    expect_equal(project()$tree$wood$tree_measurements$dbh, 50)

    # Running a step asks first; keeping the analysis runs it on the old one.
    session$setInputs(`quality-flag_negative` = TRUE, `quality-check_position` = FALSE,
                      `quality-cross_sensor` = FALSE, `quality-run_flags` = 1)
    expect_identical(analysis_steps_run(project()), 1L)
    session$setInputs(analysis_keep = 1)
    expect_identical(analysis_steps_run(project()), 2L)

    # Starting again uses the new settings and removes the steps.
    session$setInputs(analysis_restart_banner = 1)
    session$setInputs(analysis_restart = 1)
    expect_identical(analysis_steps_run(project()), 0L)
    expect_equal(project()$tree$wood$tree_measurements$dbh, 55)
    expect_false(analysis$stale())
  })
})
