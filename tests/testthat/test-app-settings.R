# Settings inputs start at the values the analysis would use.

test_that("one element of a vector setting can be read", {
  expect_identical(analysis_setting(NULL, "predawn.mode"), "static")
  expect_equal(analysis_setting(NULL, "predawn.window[1]"), 2)
  expect_equal(analysis_setting(NULL, "predawn.window[2]"), 6)
  expect_null(analysis_setting(NULL, "predawn.window[3]"))
  expect_null(analysis_setting(NULL, "no.such.setting"))
})

test_that("the wound and tree boxes start at the wood properties", {
  expect_null(wood_wound_diameter(NULL))
  x <- list(tree = list(wood = list(wound_correction = list(drill_bit_diameter_mm = 2,
                                                            wound_addition_mm = 0.3))))
  expect_equal(wood_wound_diameter(x), 0.26)
  x$tree$wood$wound_correction$wound_diameter_cm <- 0.3
  expect_equal(wood_wound_diameter(x), 0.3)

  x$tree$wood$tree_measurements <- list(dbh = 40, bark_thickness_dbh = NULL,
                                        sapwood_thickness = 2.5)
  dims <- tree_dimensions(x)
  expect_named(dims, c("dbh", "bark_thickness_dbh", "bark_thickness_probe", "sapwood_thickness"))
  expect_equal(dims$dbh, 40)
  expect_null(dims$bark_thickness_dbh)
  expect_equal(dims$sapwood_thickness, 2.5)
})

test_that("zero-flow settings are passed only when changed", {
  skip_on_cran()
  x <- sapfluxr::sapflow(pulses = sapfluxr::example_heat_pulse, probe = "symmetrical",
                         wood = "eucalyptus", site = list(tz = "UTC"))
  x <- sapfluxr::calc_velocity(x, methods = "HRM")
  project <- shiny::reactiveVal(x)
  shiny::testServer(mod_zero_flow_server, args = list(
    project = project, status = shiny::reactive(sapfluxr::pipeline_status(project()))
  ), {
    expect_equal(settings()$window_start, 2)
    expect_equal(settings()$window_end, 6)
    expect_identical(settings()$predawn_mode, "static")

    session$setInputs(approach = "stable", sources = "velocity", predawn_mode = "static",
                      window_start = 2, window_end = 6, min_n_points = 4,
                      min_segment_days = 7, limit_anchors = FALSE, add = FALSE, run = 1)
    args <- step_args(project(), "find_zero_flow")
    expect_null(args$predawn_window)
    expect_null(args$min_segment_days)
    expect_null(args$max_anchors)

    session$setInputs(window_start = 1, min_segment_days = 3, limit_anchors = TRUE,
                      max_anchors = 2, run = 2)
    args <- step_args(project(), "find_zero_flow")
    expect_equal(args$predawn_window, c(1, 6))
    expect_equal(args$min_segment_days, 3)
    expect_equal(args$max_anchors, 2)
  })
})
