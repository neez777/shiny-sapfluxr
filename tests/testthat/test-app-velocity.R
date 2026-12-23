# Logger velocities (ICT SFM1 summary): no raw traces, HRM only, so
# calibration and sDMA are reported as not needed.

test_that("logger velocities run through the pages that apply", {
  skip_on_cran()
  shiny::testServer(app_server, {
    session$setInputs(demo_mode = TRUE, `site-load_example` = 1)
    session$setInputs(`heat_pulse-data_type` = "velocity", `heat_pulse-preset` = "auto",
                      `heat_pulse-load_example_velocity` = 1)
    session$setInputs(`heat_pulse-deployment_table_rows_selected` = 1,
                      `heat_pulse-use_deployment` = 1)
    hp <- heat_pulse()
    expect_identical(hp$kind, "velocity")
    expect_true(is.data.frame(hp$data))
    expect_identical(as.character(attr(hp$data, "sapfluxr_call")[[1]]), "apply_clock_offset")

    session$setInputs(`probe-source` = "preset", `probe-preset` = "symmetrical",
                      `tree-source` = "tree", `site-tree_id` = "sfm1")
    x <- project()
    expect_identical(x$capabilities$input_type, "velocity")

    cal <- step_state(status(), "calibrate_methods")
    expect_identical(cal$state, "blocked")
    expect_match(cal$reason, "two velocity methods")

    # HRM only: no other method can be calculated or recalculated, and the
    # calibration and sDMA pages say they do not apply and hide their settings.
    expect_identical(analysis_methods(x)$methods, "HRM")
    expect_identical(logger_ratio_methods(x), "HRM")
    expect_identical(output$`velocity-ratio_methods`, "HRM")
    expect_identical(skipped_tabs(x), c("calibration", "sdma"))
    expect_identical(output$`calibration-applies`, "no")
    expect_identical(output$`sdma-applies`, "no")
    expect_match(output$`calibration-banner`$html, "does not apply", fixed = TRUE)
    expect_match(output$`sdma-banner`$html, "does not apply", fixed = TRUE)

    session$setInputs(`quality-flag_negative` = TRUE, `quality-check_position` = FALSE,
                      `quality-cross_sensor` = FALSE, `quality-run_flags` = 1)
    session$setInputs(`zero_flow-approach` = "stable", `zero_flow-sources` = "velocity",
                      `zero_flow-find` = 1)
    session$setInputs(`zero_flow-add` = FALSE, `zero_flow-use` = 1)
    session$setInputs(`spacing-model` = "segment", `spacing-math` = "burgess", `spacing-run` = 1)
    session$setInputs(`water_use-temperature` = "constant", `water_use-run_density` = 1)
    expect_true("calc_flux_density" %in% sapfluxr::steps(project())$step)

    script <- app_script(project(), session_dir(session))
    expect_true(any(grepl('system.file("extdata", "Sample_SFM1_Summary.csv"', script, fixed = TRUE)))
    expect_false(any(grepl("calibrate_methods", script, fixed = TRUE)))
  })
})

test_that("logger velocities need no calculating, and k comes from the settings", {
  skip_on_cran()
  shiny::testServer(app_server, {
    session$setInputs(demo_mode = TRUE, `site-load_example` = 1)
    session$setInputs(`heat_pulse-data_type` = "velocity", `heat_pulse-preset` = "auto",
                      `heat_pulse-load_example_velocity` = 1)
    session$setInputs(`heat_pulse-deployment_table_rows_selected` = 1,
                      `heat_pulse-use_deployment` = 1)
    x <- project()
    expect_identical(x$capabilities$input_type, "velocity")
    expect_identical(output$`velocity-input_kind`, "velocity")

    d <- velocity_defaults(x)
    expect_equal(d$k, x$tree$settings$derived$thermal_diffusivity_cm2_s)
    expect_identical(d$k_source, "Calculated from the wood sample")
    expect_true(is.numeric(d$device_k))
    expect_equal(d$spacing, x$tree$device$probe_spacing)
    expect_match(output$`velocity-banner`$html, "nothing", fixed = TRUE)

    # Recalculating with the k shown (the tree's) leaves k out of the call.
    session$setInputs(`velocity-recalc` = TRUE, `velocity-k` = d$k,
                      `velocity-probe_spacing` = d$spacing, `velocity-run` = 1)
    expect_true("calc_velocity" %in% sapfluxr::steps(project())$step)
    expect_null(step_args(project(), "calc_velocity")$k)
  })
})

test_that("a settings input is passed only when it differs from the setting", {
  expect_null(setting_arg(0.0025, 0.0025))
  expect_equal(setting_arg(0.0027, 0.0025), 0.0027)
  expect_equal(setting_arg(0.0027, NULL), 0.0027)
  expect_null(setting_arg(NULL, 0.0025))
  expect_null(setting_arg(NA, 11))
  expect_null(setting_arg("mean_30s", "mean_30s"))
  expect_identical(setting_arg("mean_3s", "mean_30s"), "mean_3s")
  expect_null(setting_arg(11L, 11))
})

test_that("the velocity page starts at the settings and follows the chosen pulse", {
  skip_on_cran()
  hp <- sapfluxr::example_heat_pulse
  x <- sapfluxr::sapflow(pulses = hp, probe = "symmetrical", tree = "generic",
                         site = list(tz = "UTC"))
  project <- shiny::reactiveVal(x)
  shiny::testServer(mod_velocity_server, args = list(
    project = project, status = shiny::reactive(sapfluxr::pipeline_status(project()))
  ), {
    # Settings come from the analysis settings, not blanks.
    expect_identical(settings()$baseline, "mean_30s")
    expect_equal(settings()$sg_window, 11)
    expect_equal(settings()$sg_order, 3)

    # Left at the settings, nothing is passed; a changed baseline is.
    session$setInputs(methods = c("HRM", "MHR"), baseline = "mean_30s", smoothing = "none",
                      k = NA, probe_spacing = NA, run = 1)
    expect_null(step_args(project(), "calc_velocity")$baseline)
    session$setInputs(baseline = "mean_3s", run = 2)
    expect_identical(step_args(project(), "calc_velocity")$baseline, "mean_3s")

    # The HRM options follow the settings too; only a change is passed.
    expect_identical(settings()$hrm_timing, "pulse_end")
    expect_identical(settings()$hrm_averaging, "mean_of_ratios")
    expect_null(step_args(project(), "calc_velocity")$hrm_averaging)
    session$setInputs(hrm_timing = "pulse_start", hrm_averaging = "ratio_of_means", run = 3)
    expect_identical(step_args(project(), "calc_velocity")$hrm_timing, "pulse_start")
    expect_identical(step_args(project(), "calc_velocity")$hrm_averaging, "ratio_of_means")
    session$setInputs(hrm_timing = "pulse_end", hrm_averaging = "mean_of_ratios", run = 4)
    expect_null(step_args(project(), "calc_velocity")$hrm_timing)

    # The picker lists every pulse by time; choosing one shows its trace with
    # the windows and peaks the calculation recorded.
    tab <- pulse_table()
    expect_identical(tab$label[1], "2024-11-01 00:00 (pulse 1)")
    session$setInputs(pulse = as.character(tab$pulse_id[40]))
    expect_identical(selected_pulse(), tab$pulse_id[40])
    df <- pulse_data()
    expect_identical(attr(df, "baseline_method"), "mean_3s")
    expect_true(all(c("Pre-pulse baseline", "Heat pulse", "HRM") %in% attr(df, "windows")$window))
    # The heat pulse is shaded light red from 0 s for the pulse duration.
    shapes <- plotly::plotly_build(pulse_plotly(df, "together", "pulse"))$x$layout$shapes
    red <- Filter(function(sh) identical(sh$fillcolor, "rgba(227,26,28,0.15)"), shapes)
    expect_length(red, 1)
    pulse <- attr(df, "windows")[attr(df, "windows")$window == "Heat pulse", ]
    expect_equal(c(red[[1]]$x0, red[[1]]$x1), c(0, pulse$end_s[[1]]))
    # One peak per thermistor: MHR and Tmax share the downstream peak, so
    # the legend has a downstream and an upstream peak and nothing per method.
    m <- attr(df, "markers")
    expect_setequal(m$label, c("Downstream peak", "Upstream peak"))
    expect_equal(nrow(m), nrow(unique(m[c("sensor_position", "direction")])))
    b <- plotly::plotly_build(pulse_plotly(df, "separate", "peaks"))
    peak_names <- unique(vapply(b$x$data, function(tr) tr$name %||% "", ""))
    expect_false(any(grepl("MHR|Tmax", peak_names)))

    # Smoothed (SG) peaks are drawn under their own overlay only.
    m_sg <- m
    m_sg$smoothing <- "sg"
    m_sg$label <- paste(m_sg$label, "(SG)")
    m_sg$time_s <- m_sg$time_s + 0.4
    df_sg <- df
    attr(df_sg, "markers") <- rbind(m, m_sg)
    trace_names <- function(show) {
      b <- plotly::plotly_build(pulse_plotly(df_sg, "separate", show))
      unique(vapply(b$x$data, function(tr) tr$name %||% "", ""))
    }
    expect_false(any(grepl("SG", trace_names("peaks"))))
    expect_true(all(c("Downstream peak (SG)", "Upstream peak (SG)") %in%
                      trace_names("peaks_sg")))
    expect_false(any(c("Downstream peak", "Upstream peak") %in% trace_names("peaks_sg")))
    expect_false("peaks_sg" %in% pulse_show_choices(FALSE))
    expect_true("peaks_sg" %in% pulse_show_choices(TRUE))

    session$setInputs(next_pulse = 1)
    expect_identical(selected_pulse(), tab$pulse_id[41])
    session$setInputs(prev_pulse = 1)
    expect_identical(selected_pulse(), tab$pulse_id[40])

    session$setInputs(plot_methods = c("HRM", "MHR"), plot_layout = "separate",
                      pulse_layout = "together", pulse_show = c("baseline", "peaks"))
    expect_s3_class(velocity_plotly(plotted(), "separate", source = "s"), "plotly")
    expect_s3_class(pulse_plotly(df, "together", c("baseline", "peaks")), "plotly")

    # One sensor alone: a single panel with only that sensor's data (the
    # outer and inner plots together hold the separate-panel plot's points).
    n_points <- function(p) sum(vapply(plotly::plotly_build(p)$x$data,
                                       function(tr) length(tr$x), 1L))
    counts <- c()
    for (s in c("outer", "inner")) {
      b <- plotly::plotly_build(velocity_plotly(plotted(), s, source = "s"))
      expect_false("yaxis2" %in% names(b$x$layout))
      expect_identical(vapply(b$x$layout$annotations, `[[`, "", "text"),
                       paste(tools::toTitleCase(s), "sensor"))
      counts[s] <- n_points(velocity_plotly(plotted(), s, source = "s"))
      pb <- plotly::plotly_build(pulse_plotly(df, s))
      expect_false("yaxis2" %in% names(pb$x$layout))
      expect_true(paste(tools::toTitleCase(s), "sensor") %in%
                    vapply(pb$x$layout$annotations, `[[`, "", "text"))
    }
    expect_true(all(counts > 0))
    expect_equal(sum(counts), n_points(velocity_plotly(plotted(), "separate", source = "s")))

    # Same classic look as the step plots: white background, axis lines, no
    # grid, a title with a subtitle; the zero line belongs to the axis so the
    # selected-pulse line sent by the proxy does not remove it.
    for (lay in c("together", "separate")) {
      lb <- plotly::plotly_build(velocity_plotly(plotted(), lay, source = "s",
                                                 selected_time = tab$datetime[40]))$x$layout
      expect_identical(lb$plot_bgcolor, "white")
      expect_match(lb$title$text, "^Heat velocity<br><sup>")
      expect_false(isTRUE(lb$xaxis$showgrid))
      expect_true(lb$yaxis$showline)
      expect_true(lb$yaxis$zeroline)
      expect_identical(lb$uirevision, "velocity")
      expect_length(lb$shapes, 1L)
    }
    pl <- plotly::plotly_build(pulse_plotly(df, "separate"))$x$layout
    expect_identical(pl$plot_bgcolor, "white")
    expect_match(pl$title$text, paste0("pulse ", tab$pulse_id[40]), fixed = TRUE)
    expect_true(pl$yaxis$showline)
  })
})

test_that("the velocity page compares every variant of a method", {
  skip_on_cran()
  # Flow in the example is too slow for a Tmax velocity at the usual k.
  tree <- sapfluxr::load_tree("generic", list(thermal_diffusivity_cm2_s = 0.0014))
  x <- sapfluxr::sapflow(pulses = sapfluxr::example_heat_pulse, probe = "symmetrical",
                         tree = tree, site = list(tz = "UTC"))
  project <- shiny::reactiveVal(x)
  shiny::testServer(mod_velocity_server, args = list(
    project = project, status = shiny::reactive(sapfluxr::pipeline_status(project()))
  ), {
    expect_identical(output$has_variants, "no")
    session$setInputs(methods = c("HRM", "MHR"), baseline = "mean_3s", smoothing = "none",
                      k = NA, probe_spacing = NA, run = 1)
    expect_identical(output$has_variants, "yes")

    session$setInputs(variant_method = "HRM", variant_sensor = "inner")
    v <- variants()
    expect_true(all(v$sensor_position == "inner"))
    expect_length(unique(v$variant), 12L)
    carried <- unique(v$label[v$in_use])
    expect_identical(carried, "HRM (Burgess), from end of pulse (ICT), 3 s mean (in use)")
    # The variant in use is the analysis's own velocity.
    own <- sapfluxr::velocity(project())
    own <- own[own$method == "HRM" & own$sensor_position == "inner" &
                 !is.na(own$prepulse_temp_c), ]
    expect_equal(v$vh_cm_hr[v$label == carried], own$vh_raw_cm_hr)
    expect_identical(nrow(shown_variants()), nrow(v))

    session$setInputs(variant_method = "MHR")
    expect_setequal(unique(variants()$method), c("MHR", "MHR_SG"))
    expect_length(unique(variants()$variant), 6L)
    session$setInputs(variant_method = "Tmax")
    expect_setequal(unique(variants()$variant),
                    c("Tmax (Cohen)", "Tmax (Kluitenberg)", "Tmax (Cohen), smoothed",
                      "Tmax (Kluitenberg), smoothed"))
    p <- variants_plotly(variants(), source = "v")
    expect_s3_class(p, "plotly")
    expect_length(plotly::plotly_build(p)$x$data, 4L)
  })
})

test_that("legend clicks decide which variants are shown", {
  traces <- c("a", "b", "c")
  # One click hides one trace.
  expect_identical(legend_visibility(list(list(visible = "legendonly"), 1L), traces),
                   c("a", "c"))
  # A second click shows it again.
  expect_identical(legend_visibility(list(list(visible = TRUE), 1L), traces, c("a", "c")),
                   traces)
  # A double-click sets every trace.
  ev <- list(list(visible = c("legendonly", "TRUE", "legendonly")), 0:2)
  expect_identical(legend_visibility(ev, traces), "b")
  # Other restyles change nothing.
  expect_null(legend_visibility(list(list(opacity = 0.5), 0L), traces))
})
