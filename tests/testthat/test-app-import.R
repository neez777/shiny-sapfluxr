# The data input pages: file-type detection, column mapping report, choosing
# a series, clock defaults and trimming to a chosen period.

ex <- function(name) system.file("extdata", name, package = "sapfluxr")

test_that("choosing a heat pulse file works out what it holds", {
  skip_on_cran()
  shiny::testServer(app_server, {
    session$setInputs(demo_mode = TRUE, `site-load_example` = 1)
    session$setInputs(`heat_pulse-file` = data.frame(
      name = "Sample_SFM1_Summary.csv", size = 1, type = "text/csv",
      datapath = ex("Sample_SFM1_Summary.csv")
    ))
    expect_match(paste(as.character(output$`heat_pulse-detected`$html)), "velocities calculated")
    # Four deployments, found after reading; none used until chosen.
    expect_null(heat_pulse())
    expect_match(paste(as.character(output$`heat_pulse-deployment_status`$html)),
                 "Select a deployment")
    expect_match(output$`heat_pulse-summary`, "Select a deployment")
    session$setInputs(`heat_pulse-deployment_table_rows_selected` = 2,
                      `heat_pulse-use_deployment` = 1)
    expect_identical(heat_pulse()$kind, "velocity")
    call <- attr(heat_pulse()$data, "sapfluxr_call")
    expect_identical(as.character(call[[2]][[1]]), "select_deployment")
    expect_identical(call[[2]][[3]], "SFM1TEST1_20231127")
    expect_match(paste(as.character(output$`heat_pulse-deployment_status`$html)),
                 "Using deployment")
    expect_equal(nrow(heat_pulse()$data), 2 * 72)

    # A longer limit joins them into one record, used without a choice.
    session$setInputs(`heat_pulse-gap_hours` = 24 * 365)
    expect_equal(nrow(heat_pulse()$data),
                 nrow(sapfluxr::read_velocity(ex("Sample_SFM1_Summary.csv"))))
    expect_identical(as.character(attr(heat_pulse()$data, "sapfluxr_call")[[2]][[1]]),
                     "read_velocity")

    session$setInputs(`heat_pulse-file` = data.frame(
      name = "Sample_HeatPulse_Data.txt.gz", size = 1, type = "text/plain",
      datapath = ex("Sample_HeatPulse_Data.txt.gz")
    ))
    expect_identical(heat_pulse()$kind, "pulses")
    # The recorded call reads the file by its own name, then aligns the clock.
    call <- attr(heat_pulse()$data, "sapfluxr_call")
    expect_identical(as.character(call[[1]]), "apply_clock_offset")
    expect_identical(call[[2]]$file, "Sample_HeatPulse_Data.txt.gz")

    # The summary shows each thermistor's temperature, pulse by pulse.
    expect_identical(output$`heat_pulse-has_temperatures`, "yes")
    expect_match(output$`heat_pulse-temperature_plot`$src, "^data:image/png")
  })
})

test_that("units and deployments in a logger file are listed with their dates and details", {
  sfm1 <- sapfluxr::read_velocity(ex("Sample_SFM1_Summary.csv"))
  tbl <- deployment_table(sapfluxr::find_deployments(sfm1))
  expect_identical(names(tbl),
                   c("Deployment", "Serial", "Start", "End", "Days", "Pulses",
                     "Interval (min)", "Complete (%)", "Gap before (h)"))
  expect_equal(nrow(tbl), 4)
  expect_identical(tbl$Start[1], "2023-07-17 13:00")
  expect_identical(unique(tbl$Serial), "SFM1TEST1")

  no_serial <- deployment_table(sapfluxr::find_deployments(sapfluxr::example_heat_pulse))
  expect_false("Serial" %in% names(no_serial))

  implexx <- sapfluxr::read_velocity(ex("Sample_Implexx_TOA5.dat"))
  tbl <- summarise_velocity_units(implexx)
  expect_identical(names(tbl)[1], "Probe")
  expect_identical(tbl$Probe, c("a", "b"))
  expect_false("Serial number" %in% names(tbl))
})

test_that("weather shows its column mapping and where VPD comes from", {
  skip_on_cran()
  shiny::testServer(app_server, {
    session$setInputs(demo_mode = TRUE, `site-load_example` = 1)
    session$setInputs(`weather-load_example` = 1)
    report <- paste(as.character(output$`weather-mapping_report`$html))
    expect_match(report, "Column mapping")
    expect_match(report, "VPD")

    f <- tempfile(fileext = ".csv")
    times <- format(as.POSIXct("2024-11-01", tz = "UTC") + 600 * 0:143, "%d/%m/%Y %H:%M")
    writeLines(c("Date_Time,Air Temperature_C,Relative Humidity_%",
                 paste0(times, ",20,50")), f)
    session$setInputs(`weather-file` = data.frame(name = "w.csv", size = 1, type = "text/csv",
                                                  datapath = f))
    expect_match(paste(as.character(output$`weather-mapping_report`$html)),
                 "will be calculated from air temperature and relative humidity")
  })
})

test_that("a dendrometer file with several trees waits for the tree to be chosen", {
  skip_on_cran()
  shiny::testServer(app_server, {
    session$setInputs(demo_mode = TRUE, `site-load_example` = 1)
    session$setInputs(`dendrometer-load_example` = 1)
    expect_null(dendro())
    session$setInputs(`dendrometer-series_table_rows_selected` = 2, `dendrometer-use_series` = 1)
    d <- dendro()$data
    expect_identical(unique(d$series), "tree_b")
    # TOMST loggers record UTC, so no offset is applied by default.
    expect_identical(attr(d, "sapfluxr_call")$utc_offset, 0)
  })
})

test_that("dendrometer sensor checks are found after loading and applied by button", {
  skip_on_cran()
  shiny::testServer(app_server, {
    session$setInputs(demo_mode = TRUE, `site-load_example` = 1)
    session$setInputs(`dendrometer-load_example` = 1)
    session$setInputs(`dendrometer-series_table_rows_selected` = 1, `dendrometer-use_series` = 1)
    # Checked but not applied: the record is used as read.
    expect_false("quality_flag" %in% names(dendro()$data))
    status <- paste(as.character(output$`dendrometer-cleaning_summary`$html))
    expect_match(status, "Days flagged")
    expect_match(status, "Apply sensor checks")

    session$setInputs(`dendrometer-apply_checks` = 1)
    d <- dendro()$data
    expect_true(all(c("value_clean", "twd", "quality_flag") %in% names(d)))
    expect_identical(as.character(attr(d, "sapfluxr_call")[[1]]), "clean_dendro")
    expect_match(paste(as.character(output$`dendrometer-cleaning_summary`$html)),
                 "Sensor checks applied")

    session$setInputs(`dendrometer-undo_checks` = 1)
    expect_false("quality_flag" %in% names(dendro()$data))

    # A different series starts unchecked again.
    session$setInputs(`dendrometer-apply_checks` = 2)
    expect_true("twd" %in% names(dendro()$data))
    session$setInputs(`dendrometer-series_table_rows_selected` = 2, `dendrometer-use_series` = 2)
    expect_identical(unique(dendro()$data$series), "tree_b")
    expect_false("twd" %in% names(dendro()$data))
  })
})

test_that("days chosen on the timeline trim every source", {
  skip_on_cran()
  shiny::testServer(app_server, {
    session$setInputs(demo_mode = TRUE, `site-load_example` = 1)
    session$setInputs(`heat_pulse-load_example` = 1, `weather-load_example` = 1)
    session$setInputs(`trim-period` = as.Date(c("2024-11-03", "2024-11-05")))
    session$setInputs(`trim-apply` = 1)
    days <- attr(trimmed(), "days")
    expect_equal(days, seq(as.Date("2024-11-03"), as.Date("2024-11-05"), by = "day"))
    w <- trimmed()$weather
    expect_equal(sort(unique(as.Date(w$datetime, tz = site$site()$tz))), days)

    # Reloading a source keeps the trim: the days are still in the data.
    session$setInputs(`weather-load_example` = 2)
    expect_equal(attr(trimmed(), "days"), days)
    expect_equal(sort(unique(as.Date(trimmed()$weather$datetime, tz = site$site()$tz))), days)

    # A changed selection warns until it is applied.
    expect_false(grepl("not applied|differs", paste(as.character(output$`trim-apply_status`$html))))
    session$setInputs(`trim-period` = as.Date(c("2024-11-03", "2024-11-04")))
    expect_match(paste(as.character(output$`trim-apply_status`$html)), "differs from the days applied")

    session$setInputs(`trim-use_all` = 1)
    expect_null(attr(trimmed(), "days"))
    expect_match(paste(as.character(output$`trim-apply_status`$html)), "selected but not applied")
  })
})

test_that("the not-applied warning follows the selection and the applied days", {
  days <- seq(as.Date("2024-11-03"), as.Date("2024-11-05"), by = "day")
  period <- range(days)
  expect_null(trim_pending_note(NULL, NULL, as.Date(character())))
  expect_null(trim_pending_note(days, period, days))
  expect_match(as.character(trim_pending_note(NULL, period, days)), "not applied")
  expect_match(as.character(trim_pending_note(days[1:2], period, days)), "differs")
})

test_that("the parts of a split heat pulse file are read together", {
  skip_on_cran()
  expect_identical(is_file_part(c("SFM1B70P_part2.bin", "tree-Part12.txt.gz",
                                  "counterpart1.txt", "data.csv")),
                   c(TRUE, TRUE, FALSE, FALSE))

  txt <- paste(readLines(ex("Sample_HeatPulse_Data.txt.gz"), warn = FALSE), collapse = "\n")
  starts <- gregexpr('{"date"', txt, fixed = TRUE)[[1]]
  up <- withr::local_tempdir()
  # Shiny's own upload names, which carry no part numbers.
  writeLines(substr(txt, 1, starts[200] - 1), file.path(up, "0.txt"))
  writeLines(paste0("[", substr(txt, starts[200], nchar(txt))), file.path(up, "1.txt"))
  full <- sapfluxr::read_heat_pulse(ex("Sample_HeatPulse_Data.txt.gz"))

  shiny::testServer(app_server, {
    session$setInputs(demo_mode = TRUE, `site-load_example` = 1)
    session$setInputs(`heat_pulse-file` = data.frame(
      name = c("tree_part2.txt", "tree_part1.txt"), size = 1, type = "text/plain",
      datapath = file.path(up, c("1.txt", "0.txt"))
    ))
    expect_identical(heat_pulse()$kind, "pulses")
    d <- heat_pulse()$data$diagnostics
    expect_equal(nrow(d), nrow(full$diagnostics))
    expect_identical(sort(unique(d$source_file)), c("tree_part1.txt", "tree_part2.txt"))
    call <- attr(heat_pulse()$data, "sapfluxr_call")
    expect_identical(call[[2]]$file, c("tree_part2.txt", "tree_part1.txt"))
  })
})
