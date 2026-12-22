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
  ok <- shiny::isolate(run_step(project, "fill_gaps", list(max_gap_readings = NULL)))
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
  expect_setequal(basename(script_settings_files(x, dir)),
                  c("Sample_Wood_Config.yml", "t1_settings.yaml"))
  # The analysis settings are pinned in a file next to the script, and the
  # script checks the version and defaults it runs with.
  expect_true(any(grepl('config = "t1_settings.yaml"', script, fixed = TRUE)))
  expect_true(any(grepl('check_settings\\([^)]*settings_file = "t1_settings.yaml" *\\)',
                        paste(script, collapse = " "))))
  expect_identical(yaml::read_yaml(file.path(dir, "t1_settings.yaml")), x$config)

  zipfile <- tempfile(fileext = ".zip")
  write_script_zip(x, zipfile, dir)
  contents <- zip::zip_list(zipfile)$filename
  expect_setequal(contents, c("t1_analysis.R", "Sample_Wood_Config.yml", "t1_settings.yaml",
                              "README.txt"))
  unzipped <- tempfile("unzipped_")
  zip::unzip(zipfile, exdir = unzipped)
  readme <- readLines(file.path(unzipped, "README.txt"))
  expect_true(any(grepl("t1_settings.yaml", readme, fixed = TRUE)))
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

test_that("plot commands are written as sapfluxr calls", {
  expect_identical(r_literal(c("HRM", "MHR")), 'c("HRM", "MHR")')
  expect_identical(r_literal(5L), "5L")
  expect_identical(r_literal(as.Date(c("2024-10-01", "2024-10-03"))),
                   'as.Date(c("2024-10-01", "2024-10-03"))')

  expect_identical(format_plot_call("f", list(a = 1, b = NULL)), "f(x, a = 1)")
  long <- format_plot_call("sapfluxr::plot_velocity",
                           list(column = "vh_raw_cm_hr", methods = c("HRM", "MHR", "Tmax_Coh"),
                                show_flags = FALSE))
  expect_identical(long, c("sapfluxr::plot_velocity(", "  x,", '  column = "vh_raw_cm_hr",',
                           '  methods = c("HRM", "MHR", "Tmax_Coh"),', "  show_flags = FALSE",
                           ")"))

  # Every element shown and no window: the call alone.
  expect_identical(plot_command("plot_pulse", list(pulse_id = 5L),
                                elements = c("title", "subtitle", "legend")),
                   "sapfluxr::plot_pulse(x, pulse_id = 5L)")
  # A plot without an Elements control keeps its parts.
  expect_identical(plot_command("plot_figure", list(figure = "diel")),
                   'sapfluxr::plot_figure(x, figure = "diel")')
  expect_identical(
    as.character(plot_command("plot_flux", list(level = "daily"), elements = NULL,
                 window = time_window_code(c("2024-10-01 06:00", "2024-10-03"), "date"))),
    c('sapfluxr::plot_flux(x, level = "daily") +',
      '  ggplot2::coord_cartesian(xlim = as.Date(c("2024-10-01", "2024-10-03"))) +',
      "  ggplot2::labs(title = NULL, subtitle = NULL) +",
      '  ggplot2::theme(legend.position = "none")')
  )

  w <- time_window_code(c("2024-10-01", "2024-10-02 12:30:15"), tz = "Etc/GMT-8")
  expect_identical(as.character(w), paste0('as.POSIXct(c("2024-10-01 00:00:00", ',
                                           '"2024-10-02 12:30:15"), tz = "Etc/GMT-8")'))
  expect_identical(attr(w, "label"), "2024-10-01 00:00 to 2024-10-02 12:30")
  # On the minute: no seconds, and a long window line is wrapped.
  w <- time_window_code(c("2024-10-01 06:00:00", "2024-10-03"), tz = "Australia/Perth")
  cmd <- plot_command("plot_corrections", list(), elements = NA, window = w)
  expect_identical(as.character(cmd), c(
    "sapfluxr::plot_corrections(x) +",
    "  ggplot2::coord_cartesian(xlim = as.POSIXct(",
    '    c("2024-10-01 06:00", "2024-10-03 00:00"), tz = "Australia/Perth"',
    "  ))"
  ))
  expect_identical(attr(cmd, "window"), "2024-10-01 06:00 to 2024-10-03 00:00")
  expect_null(time_window_code(NULL))
  expect_null(time_window_code(c("2024-10-01", "not a time")))
  expect_null(layout_sensors("together"))
  expect_identical(layout_sensors("inner"), "inner")

  expect_identical(plot_script_lines(list()), character(0))
  lines <- plot_script_lines(list(list(id = 1L, label = "Velocity", code = "plot_velocity(x)")))
  expect_identical(tail(lines, 3), c("", "# Velocity", "plot_velocity(x)"))
})

test_that("wound_coefficients_label() names the source, spacing and needles", {
  expect_identical(
    wound_coefficients_label(list(coefficients_source = "sapfluxrwound 0.1.0",
                                  spacing_mm = 7.5, needle_diameter_mm = 1.27)),
    "Coefficients: sapfluxrwound 0.1.0, 7.5 mm spacing, 1.27 mm needles."
  )
  expect_identical(
    wound_coefficients_label(list(coefficients_source = "user-supplied table",
                                  spacing_mm = NA_real_, needle_diameter_mm = NA_real_)),
    "Coefficients: user-supplied table."
  )
})

test_that("the longest common period skips days flagged as likely not usable", {
  t <- as.POSIXct("2024-11-01 00:00", tz = "UTC") + seq(0, 6 * 86400 - 900, by = 900)
  dendro <- data.frame(datetime = t, value = 1, quality_flag = "OK",
                       flag_reason = NA_character_)
  # Days 1 and 2 are settling in; day 4 is flagged too.
  day <- as.Date(t, tz = "UTC")
  bad <- day %in% as.Date(c("2024-11-01", "2024-11-02", "2024-11-04"))
  dendro$quality_flag[bad] <- "SUSPECT"
  dendro$flag_reason[bad] <- "settling in"
  weather <- data.frame(datetime = t, temp = 20)
  sources <- shiny::reactiveVal(list(heat_pulse = NULL, weather = weather,
                                     dendrometer = dendro, soil_moisture = NULL))
  shiny::testServer(mod_trim_server, args = list(
    sources = sources, site = shiny::reactive(list(tz = "UTC"))
  ), {
    session$setInputs(min_complete = 90, skip_incomplete = FALSE)
    expect_equal(common_days(), as.Date(c("2024-11-03", "2024-11-05", "2024-11-06")))
    session$setInputs(select_common = 1)
    expect_equal(period(), as.Date(c("2024-11-05", "2024-11-06")))
  })
})
