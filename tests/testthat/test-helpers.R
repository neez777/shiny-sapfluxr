# App helpers: running steps, source names, series, scripts.

example_velocity <- function() {
  data.frame(
    datetime = as.POSIXct("2024-11-01 00:00", tz = "UTC") + rep(0:5 * 1800, 2),
    pulse_id = rep(1:6, 2), method = "HRM",
    sensor_position = rep(c("outer", "inner"), each = 6),
    vh_raw_cm_hr = c(1:6, 1:6 / 2)
  )
}

test_that("capture_conditions collects messages, warnings and errors", {
  r <- capture_conditions(function() {
    message("hello")
    warning("careful")
    42
  })
  expect_identical(r$value, 42)
  expect_identical(r$messages, "hello")
  expect_identical(r$warnings, "careful")
  expect_null(r$error)

  r <- capture_conditions(function() stop("broken"))
  expect_null(r$value)
  expect_identical(r$error, "broken")
})

test_that("run_step replaces the object on success and keeps it on error", {
  project <- shiny::reactiveVal(sapfluxr::sapflow(velocity = example_velocity()))
  ok <- shiny::isolate(run_step(project, "flag_quality", list(check_position = FALSE)))
  expect_true(ok)
  x <- shiny::isolate(project())
  expect_true("flag_quality" %in% sapfluxr::steps(x)$step)

  ok <- shiny::isolate(run_step(project, "correct_spacing"))
  expect_false(ok)
  expect_identical(shiny::isolate(project()), x)

  # NULL arguments are dropped so the package default applies.
  ok <- shiny::isolate(run_step(project, "fill_gaps", list(method = NULL)))
  expect_true(ok)

  empty <- shiny::reactiveVal(NULL)
  expect_false(shiny::isolate(run_step(empty, "flag_quality")))
})

test_that("step_state reads the pipeline status", {
  x <- sapfluxr::sapflow(velocity = example_velocity())
  st <- sapfluxr::pipeline_status(x)
  expect_identical(step_state(NULL, "calc_velocity")$state, "no_analysis")
  expect_identical(step_state(st, "flag_quality")$state, "ready")
  blocked <- step_state(st, "calibrate_methods")
  expect_identical(blocked$state, "blocked")
  expect_match(blocked$reason, "two velocity methods")
  x <- sapfluxr::flag_quality(x, check_position = FALSE)
  expect_identical(step_state(sapfluxr::pipeline_status(x), "flag_quality")$state, "done")
  expect_identical(step_args(x, "flag_quality")$check_position, FALSE)
  expect_null(step_args(x, "fill_gaps"))
})

test_that("set_source_name replaces the file in the recorded call", {
  path <- system.file("extdata", "Sample_Meteorological_Data.txt", package = "sapfluxr")
  w <- sapfluxr::read_weather(path)
  w <- set_source_name(w, "my_weather.csv")
  expect_identical(attr(w, "sapfluxr_call")$file, "my_weather.csv")
  w <- set_source_name(w, example_file_call("Sample_Meteorological_Data.txt"))
  expect_true(is.call(attr(w, "sapfluxr_call")$file))
  expect_null(set_source_name(NULL, "x"))
})

test_that("dendrometer and soil tables combine with a recorded rbind", {
  d <- sapfluxr::read_series(example_file_path("Sample_Dendrometer_Data.csv"), "dendrometer")
  s <- sapfluxr::read_series(example_file_path("Sample_SoilMoisture_Data.csv"), "soil_moisture")
  d <- set_source_name(d, "dendro.csv")
  s <- set_source_name(s, "soil.csv")
  both <- combine_series(list(d, NULL, s))
  expect_setequal(unique(both$variable), c("dendrometer", "soil_moisture"))
  call <- attr(both, "sapfluxr_call")
  expect_identical(as.character(call[[1]]), "rbind")
  rebuilt <- eval(call, list(read_series = function(file, ...) {
    if (file == "dendro.csv") d else s
  }))
  expect_identical(nrow(rebuilt), nrow(both))
  expect_identical(combine_series(list(NULL, d)), d)
  expect_null(combine_series(list(NULL, NULL)))
})

test_that("a cleaned dendrometer combines with soil, keeping its extra columns", {
  d <- sapfluxr::read_series(example_file_path("Sample_Dendrometer_Data.csv"), "dendrometer")
  s <- sapfluxr::read_series(example_file_path("Sample_SoilMoisture_Data.csv"), "soil_moisture")
  d <- sapfluxr::clean_dendro(set_source_name(d, "dendro.csv"))
  s <- set_source_name(s, "soil.csv")
  both <- combine_series(list(d, s))
  expect_true(all(c("value_clean", "twd", "quality_flag") %in% names(both)))
  is_soil <- both$variable == "soil_moisture"
  expect_true(all(is.na(both$twd[is_soil])))
  expect_type(both$quality_flag, "character")
  call <- attr(both, "sapfluxr_call")
  expect_identical(deparse(call[[1]]), "dplyr::bind_rows")
  expect_identical(as.character(call[[2]][[1]]), "clean_dendro")
})

test_that("flagged dendrometer days are listed once per source and day", {
  t <- as.POSIXct("2024-11-01 00:00", tz = "UTC") + seq(0, 3 * 86400 - 900, by = 900)
  d <- data.frame(datetime = t, quality_flag = "OK", flag_reason = NA_character_)
  first_day <- as.Date(t, tz = "UTC") == as.Date("2024-11-01")
  d$quality_flag[first_day] <- "SUSPECT"
  d$flag_reason[first_day] <- "settling in"
  flagged <- flagged_series_days(list(Dendrometer = d, Weather = data.frame(x = 1)))
  expect_identical(nrow(flagged), 1L)
  expect_identical(flagged$source, "Dendrometer")
  expect_identical(flagged$date, as.Date("2024-11-01"))
  expect_identical(flagged$reason, "settling in")
  expect_match(timeline_flag_text("settling in"), "settling in")
  expect_match(timeline_flag_text(NA), "likely not usable")
})

test_that("the script uses bare file names for session settings", {
  dir <- normalizePath(tempfile("session_"), winslash = "/", mustWork = FALSE)
  dir.create(dir)
  wood_path <- file.path(dir, "Sample_Wood_Config.yml")
  file.copy(example_file_path("Sample_Wood_Config.yml"), wood_path)
  x <- sapfluxr::sapflow(velocity = example_velocity(), wood = wood_path, tree_id = "t1")
  script <- app_script(x, dir)
  expect_true(any(grepl('wood = "Sample_Wood_Config.yml"', script, fixed = TRUE)))
  expect_false(any(grepl(dir, script, fixed = TRUE)))
  expect_identical(basename(script_settings_files(x, dir)), "Sample_Wood_Config.yml")

  zipfile <- tempfile(fileext = ".zip")
  write_script_zip(x, zipfile, dir)
  contents <- zip::zip_list(zipfile)$filename
  expect_setequal(contents, c("t1_analysis.R", "Sample_Wood_Config.yml", "README.txt"))
})

test_that("small formatting helpers", {
  expect_identical(utc_offset_label(8), "UTC+08:00")
  expect_identical(utc_offset_label(-3.5), "UTC-03:30")
  expect_identical(zone_offset_hours("Etc/GMT-8"), 8)
  expect_identical(zone_offset_hours("Australia/Sydney"), 10)
  expect_null(num_or_null(NA))
  expect_identical(num_or_null(2), 2)
  expect_null(text_or_null("  "))
  expect_identical(make_file_stem("Tree 1/a"), "Tree_1_a")
  # TOA5 files keep their column names on the second line.
  expect_identical(file_header(example_file_path("Sample_Implexx_TOA5.dat"))[1], "TIMESTAMP")
  expect_true(length(file_header(example_file_path("Sample_Meteorological_Data.txt"))) > 2)
})
