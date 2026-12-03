# The import summary says how complete each record is.

test_that("completeness is worked out from the times of a regular record", {
  t0 <- as.POSIXct("2024-01-01 00:00", tz = "UTC")
  times <- t0 + seq(0, by = 600, length.out = 20)
  expect_match(completeness_lines(times)[2], "missing: 0 (100.0% complete)", fixed = TRUE)
  expect_identical(completeness_lines(times)[3], "Gaps: none")

  gappy <- times[-c(5, 6, 7, 12)]
  lines <- completeness_lines(gappy, "Readings")
  expect_identical(lines[1], "Interval: 10 min")
  expect_match(lines[2], "Readings expected: 20; recorded: 16; missing: 4 (80.0% complete)",
               fixed = TRUE)
  expect_identical(lines[3], "Gaps: 2, the longest 30 min without readings")
  expect_identical(completeness_lines(times[1:2]), character())
  expect_identical(format_duration(5400), "1.5 h")
})

test_that("raw heat pulse data report the missing pulses found on import", {
  hp <- suppressMessages(sapfluxr::read_heat_pulse(
    system.file("extdata", "Sample_HeatPulse_Data.txt.gz", package = "sapfluxr")))
  hp <- sapfluxr::apply_clock_offset(hp, utc_offset = 8, tz = "Etc/GMT-8")
  lines <- source_summary(hp, "pulses")
  expect_true("Pulse interval: 30 min" %in% lines)
  expect_true(any(grepl("Pulses expected: 480; recorded: 479; missing: 1 (99.8% complete)",
                        lines, fixed = TRUE)))
  expect_true("Gaps: 1, the longest 30 min without pulses (1 missing)" %in% lines)
})
