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
    expect_identical(heat_pulse()$kind, "velocity")
    expect_match(paste(as.character(output$`heat_pulse-detected`$html)), "velocities calculated")

    session$setInputs(`heat_pulse-file` = data.frame(
      name = "Sample_HeatPulse_Data.txt.gz", size = 1, type = "text/plain",
      datapath = ex("Sample_HeatPulse_Data.txt.gz")
    ))
    expect_identical(heat_pulse()$kind, "pulses")
    # The recorded call reads the file by its own name, then aligns the clock.
    call <- attr(heat_pulse()$data, "sapfluxr_call")
    expect_identical(as.character(call[[1]]), "apply_clock_offset")
    expect_identical(call[[2]]$file, "Sample_HeatPulse_Data.txt.gz")
  })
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

    session$setInputs(`trim-use_all` = 1)
    expect_null(attr(trimmed(), "days"))
  })
})
