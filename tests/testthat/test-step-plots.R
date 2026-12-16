# The interactive plots on the Spacing, Wound, Calibration, sDMA and Water use
# pages.

step_plot_project <- function() {
  wood <- system.file("extdata", "Sample_Wood_Config.yml", package = "sapfluxr")
  x <- sapfluxr::sapflow(pulses = sapfluxr::example_heat_pulse, probe = "symmetrical",
                         wood = wood, site = list(tz = "UTC"))
  x <- sapfluxr::calc_velocity(x, methods = c("HRM", "MHR"))
  x <- sapfluxr::find_zero_flow(x, approach = "stable", sources = "velocity")
  x <- sapfluxr::correct_spacing(x)
  x <- sapfluxr::correct_wound(x)
  x <- suppressMessages(suppressWarnings(sapfluxr::calibrate_methods(x)))
  x <- sapfluxr::apply_sdma(x)
  x <- sapfluxr::calc_flux_density(x)
  x <- suppressWarnings(sapfluxr::integrate_flux(x))
  sapfluxr::aggregate_flux(x)
}

trace_names <- function(b) vapply(b$x$data, function(tr) tr$name %||% "", "")

test_that("the corrections plot shows each stage once, with the page's step in front", {
  skip_on_cran()
  x <- step_plot_project()
  d <- sapfluxr::plot_data(x, "corrections", method = "HRM")
  marks <- zero_flow_marks(x)
  expect_s3_class(marks, "POSIXct")
  expect_equal(marks, sort(x$zero_flow$anchors$timestamp))

  b <- plotly::plotly_build(corrections_plotly(d, focus = "Spacing corrected", marks = marks,
                                               uirevision = "spacing"))
  names <- trace_names(b)
  stages <- c("Raw", "Spacing corrected", "Wound corrected", "sDMA")
  expect_setequal(unique(names), stages)
  # One trace per stage in each sensor panel, one legend entry per stage.
  expect_equal(as.vector(table(names)[stages]), rep(2L, 4))
  shown <- vapply(b$x$data, function(tr) isTRUE(tr$showlegend), TRUE)
  expect_setequal(names[shown], stages)
  expect_length(names[shown], 4)

  visible <- vapply(b$x$data, function(tr) as.character(tr$visible %||% TRUE), "")
  expect_true(all(visible[names %in% c("Raw", "Spacing corrected")] == "TRUE"))
  expect_true(all(visible[names %in% c("Wound corrected", "sDMA")] == "legendonly"))

  # Wall-clock times, two panels in the classic style, zero lines and marks.
  first <- d[d$stage == "Raw" & d$sensor_position == "outer", ]
  expect_identical(b$x$data[[1]]$x[[1]], format(min(first$datetime), "%Y-%m-%d %H:%M:%S"))
  expect_true(isTRUE(b$x$layout$yaxis2$showline))
  expect_identical(b$x$layout$yaxis$linecolor, "black")
  expect_length(b$x$layout$shapes, 2 + length(marks))
  expect_identical(b$x$layout$uirevision, "spacing")
  expect_match(b$x$layout$title$text, "^Corrections<br><sup>")

  # The first stage in focus has nothing before it.
  b <- plotly::plotly_build(corrections_plotly(d, focus = "Raw"))
  visible <- vapply(b$x$data, function(tr) as.character(tr$visible %||% TRUE), "")
  expect_true(all(visible[trace_names(b) == "Raw"] == "TRUE"))
  expect_true(all(visible[trace_names(b) != "Raw"] == "legendonly"))

  # sDMA: the combined velocity and the two methods behind it.
  s <- sdma_plot_series(x)
  expect_identical(attr(s, "secondary"), "MHR")
  expect_equal(nrow(s), sum(x$velocity$method == "HRM"))
  hrm <- x$velocity[x$velocity$method == "HRM", ]
  expect_equal(s$hrm, hrm$vh_wound_cm_hr)
  expect_equal(s$sdma, hrm$vh_sdma_cm_hr)
  b <- plotly::plotly_build(sdma_plotly(s))
  expect_true(all(c("HRM, corrected", "MHR, calibrated", "sDMA from HRM") %in%
                    trace_names(b)))

  # Water use at every level.
  for (level in c("daily", "hourly", "tree", "density", "cumulative")) {
    b <- plotly::plotly_build(flux_plotly(sapfluxr::plot_data(x, "flux", level = level), level))
    expect_setequal(unique(trace_names(b)), c("HRM", "MHR", "sDMA"))
    expect_identical(b$x$layout$uirevision, paste0("water_use_", level))
  }
  b <- plotly::plotly_build(flux_plotly(sapfluxr::plot_data(x, "flux", level = "daily"), "daily"))
  expect_identical(b$x$layout$barmode, "group")
  expect_identical(b$x$data[[1]]$type, "bar")
  expect_identical(b$x$data[[1]]$x[[1]], "2024-11-01")
  b <- plotly::plotly_build(flux_plotly(sapfluxr::plot_data(x, "flux", level = "density"), "density"))
  expect_false(is.null(b$x$layout$yaxis2))

  # sDMA is offered first, labelled with its secondary method.
  choices <- flux_method_choices(x)
  expect_identical(unname(choices), c("sDMA", "HRM", "MHR"))
  expect_identical(names(choices)[1], "sDMA (HRM + MHR)")
  no_sdma <- x
  no_sdma$velocity$vh_sdma_cm_hr <- NULL
  expect_identical(unname(flux_method_choices(no_sdma)), c("HRM", "MHR"))

  # The pages draw them.
  project <- shiny::reactiveVal(x)
  status <- shiny::reactive(sapfluxr::pipeline_status(project()))
  for (mod in list(mod_spacing_server, mod_wound_server, mod_calibration_server,
                   mod_sdma_server)) {
    shiny::testServer(mod, args = list(project = project, status = status), {
      session$setInputs(stages = c("Spacing corrected", "Wound corrected"),
                        plot_methods = "MHR", plot_show = c("sdma", "hrm"))
      expect_match(output$plot, "Heat velocity|Corrected HRM")
    })
  }
  shiny::testServer(mod_flux_server, args = list(project = project, status = status), {
    session$flushReact()
    expect_identical(plot_methods_offered(), c("sDMA", "HRM", "MHR"))
    # sDMA is listed first among the methods to integrate.
    expect_identical(shown_methods(), c("sDMA", "HRM", "MHR"))
    session$setInputs(plot_level = "density", plot_methods = "HRM", plot_layout = "together")
    expect_match(output$plot, "Sap flux density")
    expect_match(output$plot, "HRM (inner)", fixed = TRUE)
    expect_setequal(unique(plotted()$method), "HRM")
  })
  shiny::testServer(mod_explore_server, args = list(project = project), {
    session$flushReact()
    expect_identical(water_offered(), c("sDMA", "HRM", "MHR"))
    # sDMA is a velocity method here too, drawn from its own rows.
    session$setInputs(column = "vh_cm_hr", methods = c("sDMA", "HRM"), sensors = "outer",
                      elements = "title")
    expect_setequal(unique(plotted()$method), c("sDMA", "HRM"))
    expect_match(output$plot, "sDMA")
    session$setInputs(water_methods = c("sDMA", "HRM"), water_elements = c("title", "legend"))
    expect_match(output$water_plot, "Cumulative sap flow")
    expect_match(output$water_plot, "Days with no total", fixed = TRUE)

    # The velocity CSV holds the points drawn: the chosen column, methods and
    # sensors, with the value column named after the velocity column.
    session$setInputs(column = "vh_raw_cm_hr", methods = "HRM", sensors = "outer",
                      elements = "title")
    expect_match(output$plot, "Velocity explorer")
    csv <- utils::read.csv(output$download_velocity)
    expect_true("vh_raw_cm_hr" %in% names(csv))
    expect_false("value" %in% names(csv))
    expect_identical(unique(csv$method), "HRM")
    expect_identical(unique(csv$sensor_position), "outer")
    expect_identical(nrow(csv), nrow(plotted()))
    expect_equal(csv$vh_raw_cm_hr, plotted()$value)
    expect_identical(csv$datetime[1], format(plotted()$datetime[1], "%Y-%m-%d %H:%M:%S"))
  })
  shiny::testServer(mod_flux_server, args = list(project = project, status = status), {
    session$setInputs(plot_level = "cumulative", plot_methods = "sDMA",
                      plot_elements = c("title", "subtitle"))
    expect_match(output$plot, "Running total of daily tree sap flow")
  })
  shiny::testServer(mod_quality_server, args = list(project = project, status = status), {
    session$setInputs(plot_methods = "HRM", plot_layout = "separate", plot_elements = "title")
    expect_match(output$flags_plot, "Quality flags")
    expect_setequal(unique(plotted()$method), "HRM")
  })

  # A zoom on one plot sets the shared time window; the other plots draw it.
  shiny::testServer(mod_spacing_server, args = list(project = project, status = status), {
    session$setInputs(stages = c("Spacing corrected", "Wound corrected"))
    zoom <- shared_time_zoom(session)
    expect_null(zoom())
    expect_match(output$plot, '"autorange":true')
    expect_match(output$plot, "plotly_relayout")
    event <- paste0("plotly_relayout-", session$ns("plot"))
    relayout <- function(json) {
      do.call(session$rootScope()$setInputs, stats::setNames(list(json), event))
    }
    relayout('{"xaxis.range[0]":"2024-11-03 06:00:00.25","xaxis.range[1]":"2024-11-05 18:00:00"}')
    expect_identical(zoom(), c("2024-11-03 06:00:00", "2024-11-05 18:00:00"))

    # Set on another page: this plot is redrawn at that window.
    zoom(c("2024-11-06 00:00:00", "2024-11-07 00:00:00"))
    session$flushReact()
    expect_match(output$plot, '"range":["2024-11-06 00:00:00","2024-11-07 00:00:00"]', fixed = TRUE)
    # A y zoom leaves the time window alone; a double-click resets it.
    relayout('{"yaxis.range[0]":0,"yaxis.range[1]":5}')
    expect_identical(zoom(), c("2024-11-06 00:00:00", "2024-11-07 00:00:00"))
    relayout('{"xaxis.autorange":true,"yaxis.autorange":true}')
    expect_null(zoom())
  })
})

test_that("relayout events are read as time windows", {
  expect_null(relayout_time_range(NULL))
  expect_null(relayout_time_range(list(width = 800, height = 400)))
  expect_null(relayout_time_range(list(`yaxis.range[0]` = 0, `yaxis.range[1]` = 5)))
  expect_identical(relayout_time_range(list(`xaxis.autorange` = TRUE)), character(0))
  expect_identical(
    relayout_time_range(list(`xaxis.range` = c("2024-11-03 06:00:00.123", "2024-11-04"))),
    c("2024-11-03 06:00:00", "2024-11-04")
  )
  b <- plotly::plotly_build(apply_time_zoom(plotly::plot_ly(x = 1:2, y = 1:2, type = "scatter",
                                                             mode = "lines"),
                                            c("2024-11-03 06:00:00", "2024-11-04 00:00:00")))
  expect_identical(unlist(b$x$layout$xaxis$range), c("2024-11-03 06:00:00", "2024-11-04 00:00:00"))
  expect_false(b$x$layout$xaxis$autorange)
})

test_that("calibration panels form a grid with each fit's equation", {
  set.seed(1)
  n <- 60
  d <- do.call(rbind, lapply(c("outer", "inner"), function(s) {
    do.call(rbind, lapply(c("MHR", "Tmax_Klu"), function(m) {
      sec <- seq(0, 20, length.out = n)
      data.frame(sensor_position = s, method = m, secondary = sec,
                 primary = 0.5 + 0.9 * sec + stats::rnorm(n, sd = 0.2))
    }))
  }))
  fits <- data.frame(sensor_position = rep(c("outer", "inner"), each = 2),
                     method = rep(c("MHR", "Tmax_Klu"), 2),
                     intercept = c(0.5, -0.4, 0.5, 0.5), slope = 0.9,
                     quadratic = c(NA, 0.01, NA, NA), r_squared = 0.99, n_points = n,
                     calibrated = c(TRUE, TRUE, TRUE, NA))
  b <- plotly::plotly_build(calibration_plotly(d, fits))
  # Two rows of two: the inner Tmax_Klu cell is empty but keeps the grid.
  expect_false(is.null(b$x$layout$xaxis3))
  labels <- vapply(b$x$layout$annotations, `[[`, "", "text")
  expect_setequal(labels[!grepl("^y =", labels)],
                  c("Outer sensor, MHR", "Outer sensor, Tmax_Klu", "Inner sensor, MHR"))
  expect_true("y = 0.0100 x\u00b2 + 0.90 x - 0.40<br>R\u00b2 = 0.990, n = 60" %in% labels)
  refs <- vapply(b$x$layout$annotations, `[[`, "", "xref")
  expect_setequal(unique(refs), c("x domain", "x2 domain", "x3 domain"))
  expect_equal(sum(trace_names(b) == "Fit"), 3)
  expect_equal(sum(vapply(b$x$data, function(tr) isTRUE(tr$showlegend), TRUE)), 3)

  # Together: one panel per method, both sensors in it.
  b <- plotly::plotly_build(calibration_plotly(d, fits, layout = "together"))
  expect_null(b$x$layout$xaxis3)
  labels <- vapply(b$x$layout$annotations, `[[`, "", "text")
  expect_setequal(labels[!grepl("y =", labels)], c("MHR", "Tmax_Klu"))
  expect_true(any(grepl("^Outer sensor: y = .*<br>Inner sensor: y = ", labels)))
  expect_setequal(unique(trace_names(b)),
                  c("Paired readings, outer sensor", "Paired readings, inner sensor",
                    "Fit, outer sensor", "Fit, inner sensor", "1:1 line"))
  inner_fit <- b$x$data[trace_names(b) == "Fit, inner sensor"]
  expect_true(all(vapply(inner_fit, function(tr) tr$line$dash, "") == "dot"))

  # One sensor alone.
  b <- plotly::plotly_build(calibration_plotly(d, fits, layout = "inner"))
  labels <- vapply(b$x$layout$annotations, `[[`, "", "text")
  expect_identical(labels[!grepl("^y =", labels)], "Inner sensor, MHR")

  # Nothing calibrated says so.
  fits$calibrated <- FALSE
  b <- plotly::plotly_build(calibration_plotly(d, fits))
  expect_identical(b$x$layout$title$text, "No calibrated methods to show")
})

test_that("the sDMA line is coloured by the method each reading came from", {
  d <- data.frame(datetime = as.POSIXct("2024-11-01", tz = "Australia/Perth") + 0:7 * 1800,
                  sensor_position = "outer", hrm = 1:8, secondary = 1:8 + 0.5,
                  sdma = c(1, 2, 3.5, 4.5, 5.5, 6.5, 7, 8),
                  source = c("HRM", "HRM", "MHR", "MHR", "MHR", "MHR", "HRM", "HRM"))
  attr(d, "secondary") <- "MHR"
  b <- plotly::plotly_build(sdma_plotly(d))
  tr <- function(name) b$x$data[[which(trace_names(b) == name)]]
  # Each source keeps the readings either side of a switch, so the line joins
  # up, and leaves a gap where the other source is used.
  mhr <- tr("sDMA from MHR")
  expect_equal(as.vector(unlist(mhr$y)), c(2, 3.5, 4.5, 5.5, 6.5, 7))
  expect_identical(as.vector(unlist(mhr$x))[1], "2024-11-01 00:30:00")
  expect_equal(as.vector(unlist(tr("sDMA from HRM")$y)), c(1, 2, 3.5, NA, 6.5, 7, 8))
  cols <- method_colours(c("HRM", "MHR"))
  line_of <- function(name) b$x$data[[which(trace_names(b) == name)]]$line$color
  expect_identical(line_of("sDMA from MHR"), unname(cols[["MHR"]]))
  expect_identical(line_of("sDMA from HRM"), unname(cols[["HRM"]]))
  expect_match(b$x$layout$title$text, "coloured by the method")

  d$source <- "HRM"
  b <- plotly::plotly_build(sdma_plotly(d))
  expect_false("sDMA from MHR" %in% trace_names(b))

  # "Methods to show" picks what is drawn, so HRM can be compared with sDMA.
  b <- plotly::plotly_build(sdma_plotly(d, show = "sdma"))
  expect_identical(unique(trace_names(b)), "sDMA from HRM")
  b <- plotly::plotly_build(sdma_plotly(d, show = c("sdma", "hrm")))
  expect_setequal(unique(trace_names(b)), c("sDMA from HRM", "HRM, corrected"))
  expect_true(all(vapply(b$x$data, function(t) !identical(t$visible, "legendonly"), logical(1))))
  b <- plotly::plotly_build(sdma_plotly(d, show = "hrm"))
  expect_identical(unique(trace_names(b)), "HRM, corrected")
  expect_identical(sdma_show_choices("MHR"),
                   c("sDMA" = "sdma", "HRM, corrected" = "hrm", "MHR, calibrated" = "secondary"))
  expect_identical(unname(sdma_show_choices(NA_character_)), c("sdma", "hrm"))

  # Sensors together: one panel, inner dotted.
  d2 <- rbind(d, transform(d, sensor_position = "inner"))
  attr(d2, "secondary") <- "MHR"
  b <- plotly::plotly_build(sdma_plotly(d2, layout = "together"))
  inner <- b$x$data[[which(trace_names(b) == "sDMA from HRM (inner)")]]
  expect_identical(inner$line$dash, "dot")
  b <- plotly::plotly_build(sdma_plotly(d2, layout = "inner"))
  expect_false(any(grepl("outer", trace_names(b))))

  expect_null(zero_flow_marks(NULL))
  x <- list(zero_flow = list(anchors = data.frame(timestamp = as.POSIXct(NA)),
                             breaks = as.Date(c("2024-11-09", "2024-11-02"))))
  expect_equal(zero_flow_marks(x), as.Date(c("2024-11-02", "2024-11-09")))
})

test_that("the calibration page finds breakpoints and passes a changed window", {
  skip_on_cran()
  project <- shiny::reactiveVal(step_plot_project())
  status <- shiny::reactive(sapfluxr::pipeline_status(project()))
  shiny::testServer(mod_calibration_server, args = list(project = project, status = status), {
    session$setInputs(secondary = "MHR", enhanced = FALSE, find = 1)
    expect_false(is.null(found()))
    expect_match(output$threshold_controls$html, "win_lower_MHR", fixed = TRUE)

    # Left at the settings, no window is passed.
    session$setInputs(win_lower_MHR = 0.3, win_upper_mode_MHR = "threshold")
    expect_null(window_args(windows(), project()))

    session$setInputs(win_lower_MHR = 0.2, run = 1)
    expect_identical(step_args(project(), "calibrate_methods")$window,
                     list(MHR = c("0.2", "threshold")))
    fits <- project()$calibration$fits
    expect_true(all(fits$window_lower_pe[fits$calibrated] == 0.2))
  })
})

test_that("the Explore figures draw from the most processed sap flow", {
  skip_on_cran()
  x <- step_plot_project()
  expect_identical(unname(figure_sources(x)), c("tree", "density", "velocity"))
  expect_length(figure_sources(NULL), 0L)
  project <- shiny::reactiveVal(x)

  shiny::testServer(mod_figures_server, args = list(project = project), {
    session$setInputs(figure = "diel", source = "tree", group = "none")
    session$flushReact()
    # sDMA is offered first, as on the Water use page.
    expect_identical(offered(), c("sDMA", "HRM", "MHR"))
    session$setInputs(methods = c("sDMA", "HRM"))
    expect_s3_class(figure_plot(), "ggplot")
    expect_setequal(unique(figure_plot()$data$method), c("sDMA", "HRM"))
    for (f in c("fingerprint", "seasonal", "night_day")) {
      session$setInputs(figure = f)
      expect_s3_class(figure_plot(), "ggplot")
    }
    # This project has no weather or dendrometer: the figures say so.
    session$setInputs(figure = "hysteresis")
    expect_error(figure_plot(), "No VPD")
    session$setInputs(figure = "dendro_flux")
    expect_error(figure_plot(), "No dendrometer")

    session$setInputs(figure = "diel", source = "density", sensors = "outer")
    expect_identical(unique(figure_plot()$data$sensor_position), "outer")

    # The radial profile uses whole-tree flow, whichever source was chosen.
    session$setInputs(figure = "radial_profile", methods = "HRM")
    p <- figure_plot()
    expect_s3_class(p, "ggplot")
    expect_true(all(c("ring", "share") %in% names(p$data)))
    expect_equal(sum(p$data$share), 1)
    days <- record_days()
    session$setInputs(period = c(days[1], days[1]))
    expect_equal(attr(figure_plot()$data, "dates"), c(days[1], days[1]))

    session$setInputs(figure = "diel", methods = character(0))
    expect_error(figure_plot(), "Select at least one method")
  })

  # The clicked pulse's HRM window check sits under its trace.
  shiny::testServer(mod_explore_server, args = list(project = project), {
    clicked_pulse(x$velocity$pulse_id[[50]])
    session$flushReact()
    expect_match(output$pulse_window_ui$html, "pulse_window_plot")
    expect_true(nzchar(output$pulse_window_plot$src))
  })
})

test_that("a sensor panel with nothing to draw raises no axis warning", {
  t <- as.POSIXct("2024-11-01", tz = "Australia/Perth") + 0:47 * 1800
  # MHR calibrated for the outer sensor only, and only MHR shown.
  d <- data.frame(datetime = rep(t, 2), sensor_position = rep(c("outer", "inner"), each = 48),
                  hrm = 1, secondary = c(rep(2, 48), rep(NA, 48)), sdma = 1, source = "HRM")
  attr(d, "secondary") <- "MHR"
  expect_no_warning(b <- plotly::plotly_build(sdma_plotly(d, show = "secondary")))
  expect_identical(unique(trace_names(b)[nzchar(trace_names(b))]), "MHR, calibrated")
  expect_no_warning(plotly::plotly_build(sdma_plotly(d, show = "secondary", layout = "inner")))
})

test_that("plots send constant hover settings once and no build data", {
  t <- as.POSIXct("2024-01-01", tz = "UTC") + 0:99
  y <- c(1:50, NA, 52:100)
  p <- plotly::add_trace(plotly::plot_ly(), x = t, y = y, type = "scattergl", mode = "lines",
                         hovertemplate = "%{y}<extra></extra>")
  p <- plotly::subplot(p, p, nrows = 2, shareX = TRUE)
  expect_length(plotly::plotly_build(p)$x$data[[1]]$hovertemplate, 100L)

  cp <- compact_plotly(p)
  expect_identical(cp$x$data[[1]]$hovertemplate, "%{y}<extra></extra>")
  expect_null(cp$x$attrs)
  expect_identical(cp$x$data[[1]]$y, plotly::plotly_build(p)$x$data[[1]]$y)
  # Building again, as renderPlotly() does, keeps it compact.
  expect_identical(plotly::plotly_build(cp)$x$data[[1]]$hovertemplate, "%{y}<extra></extra>")
  expect_identical(compact_plotly("not a plot"), "not a plot")
})
