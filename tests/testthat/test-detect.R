# Telling raw temperature traces from logger velocities by the file contents.

ex <- function(name) system.file("extdata", name, package = "sapfluxr")

test_that("raw temperature traces are recognised", {
  expect_identical(detect_heat_pulse_kind(ex("Sample_HeatPulse_Data.txt.gz"))$kind, "pulses")
  expect_identical(detect_heat_pulse_kind(ex("Sample_Vine_7mm.csv"))$kind, "pulses")

  f <- tempfile(fileext = ".csv")
  times <- format(as.POSIXct("2024-08-02 12:00:00", tz = "UTC") + 0:59, "%Y-%m-%d %H:%M:%S")
  writeLines(c("time,OD,ID,OU,IU", paste0(times, ",20.1,20.0,20.1,20.0")), f)
  res <- detect_heat_pulse_kind(f)
  expect_identical(res$kind, "pulses")
  expect_equal(res$interval_s, 1)
})

test_that("logger velocities are recognised", {
  expect_identical(detect_heat_pulse_kind(ex("Sample_SFM1_Summary.csv"))$kind, "velocity")
  expect_identical(detect_heat_pulse_kind(ex("Sample_Implexx_TOA5.dat"))$kind, "velocity")

  f <- tempfile(fileext = ".csv")
  times <- format(as.POSIXct("2024-08-02 12:00:00", tz = "UTC") + 1800 * 0:19, "%d/%m/%Y %H:%M")
  writeLines(c("Date Time,Vh outer,Vh inner", paste0(times, ",5.1,3.2")), f)
  res <- detect_heat_pulse_kind(f)
  expect_identical(res$kind, "velocity")
  expect_equal(res$interval_s, 1800)
})

test_that("an unreadable or ambiguous file gives NA and a reason", {
  f <- tempfile(fileext = ".csv")
  writeLines(c("a,b", "1,2"), f)
  res <- detect_heat_pulse_kind(f)
  expect_true(is.na(res$kind))
  expect_true(nzchar(res$reason))
  expect_true(is.na(detect_heat_pulse_kind(tempfile())$kind))

  bin <- tempfile(fileext = ".bin")
  on.exit(unlink(bin), add = TRUE)
  writeBin(as.raw(c(0xFF, 0xAA, 0xFE, 0xCD, 0x0F, 0x00, 0x01)), bin)
  expect_identical(detect_heat_pulse_kind(bin)$kind, "pulses")
})

test_that("intervals read naturally", {
  expect_identical(format_interval(1 / 3), "0.33 s")
  expect_identical(format_interval(1), "1 s")
  expect_identical(format_interval(1800), "30 min")
  expect_identical(format_interval(7200), "2 h")
})
