# A coefficient file for a 12 mm probe, as sapfluxrwound writes it, and the
# value of the file input that loads it.
coefficient_upload <- function(env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".csv", .local_envir = env)
  writeLines(c(
    "# Wound correction coefficients for heat ratio method sap flow probes",
    "spacing_mm,needle_diameter_mm,pulse_s,wound_diameter_cm,b,c,d,B_linear,r_squared,source",
    "12,1.3,2,0.20,1.9,0,0,2.0,1,sapfluxrwound 0.1.0",
    "12,1.3,2,0.30,2.1,0,0,2.2,1,sapfluxrwound 0.1.0"
  ), path)
  data.frame(name = "wound_12mm.csv", datapath = path)
}

# An analysis at the wound correction step with the given needle spacing (mm).
analysis_at <- function(spacing_mm) {
  vh <- data.frame(datetime = as.POSIXct("2024-10-03", tz = "UTC") + 0:3 * 1800,
                   pulse_id = 1:4, method = "HRM", sensor_position = "outer",
                   vh_raw_cm_hr = c(0.5, 2, 6, 10))
  probe <- sapfluxr::load_probe(overrides = list(
    upstream_distance_mm = spacing_mm, downstream_distance_mm = spacing_mm
  ))
  sapfluxr::sapflow(velocity = vh, probe = probe, tree = "generic", tree_id = "t1",
                    site = list(tz = "UTC"))
}

html <- function(ui) paste(as.character(ui), collapse = " ")

test_that("the probe page says when the probe has no wound coefficients", {
  probe <- function(up, down = up, needle = 1.3) {
    list(upstream_distance_mm = up, downstream_distance_mm = down, needle_diameter_mm = needle)
  }
  expect_null(probe_wound_note(probe(5)))
  expect_null(probe_wound_note(probe(8, needle = 1.8)))
  expect_match(html(probe_wound_note(probe(7))), "no wound coefficients for 7 mm")
  expect_match(html(probe_wound_note(probe(7))), "sapfluxrwound::wound_coefficients(spacing = 7",
               fixed = TRUE)
  expect_match(html(probe_wound_note(probe(5, needle = 2))), "these are 2 mm")
  # Unequal distances, or no usable probe, have nothing to say.
  expect_null(probe_wound_note(probe(5, 10)))
  expect_null(probe_wound_note(NULL))

  shiny::testServer(mod_probe_server, {
    session$setInputs(source = "preset", preset = "symmetrical")
    do.call(session$setInputs, settings_form_values(base_settings(), probe_fields()))
    expect_no_match(html(output$wound_note), "wound-coverage-note")
    session$setInputs(upstream_distance_mm = 7, downstream_distance_mm = 7)
    expect_match(html(output$wound_note), "no wound coefficients for 7 mm")
  })
})

test_that("the wound page loads a coefficient file and corrects with it", {
  project <- shiny::reactiveVal(analysis_at(12))
  status <- shiny::reactive(sapfluxr::pipeline_status(project()))
  shiny::testServer(mod_wound_server, args = list(project = project, status = status), {
    session$setInputs(diameter_source = "fixed", wound_diameter = 0.25, math = "linear",
                      coefficients = "")
    expect_match(html(output$coverage), "no wound coefficients for 12 mm")

    # Choosing a file without loading one runs nothing.
    session$setInputs(coefficients = "file", run = 1)
    expect_match(html(output$coverage), "Load the coefficient file")
    expect_null(project()$tree$wound)

    session$setInputs(coefficient_file = coefficient_upload())
    expect_match(html(output$coverage), "Using wound_12mm.csv")
    session$setInputs(run = 2)
    expect_equal(sapfluxr::velocity(project())$vh_wound_cm_hr, c(0.5, 2, 6, 10) * 2.1)
    expect_identical(project()$tree$wound$coefficients, "wound_12mm.csv")

    # The script names the file, and the zip carries it.
    dir <- session_dir(session)
    script <- app_script(project(), dir)
    expect_true(any(grepl('coefficients = "wound_12mm.csv"', script, fixed = TRUE)))
    zipfile <- withr::local_tempfile(fileext = ".zip")
    write_script_zip(project(), zipfile, dir)
    expect_true("wound_12mm.csv" %in% zip::zip_list(zipfile)$filename)
  })
})

test_that("the wound page warns about a file for another thermal diffusivity", {
  seen <- character()
  local_mocked_bindings(notify = function(text, type = "message", ...) {
    seen <<- c(seen, paste0(type, ": ", text))
  })
  upload <- coefficient_upload()
  tbl <- cbind(sapfluxr::read_wound_coefficients(upload$datapath), diffusivity_cm2_s = 0.0020)
  utils::write.csv(tbl, upload$datapath, row.names = FALSE)
  x <- analysis_at(12)
  x$tree$velocity_parameters <- list(k = 0.0025, probe_spacing = 1.2)
  project <- shiny::reactiveVal(x)
  status <- shiny::reactive(sapfluxr::pipeline_status(project()))
  shiny::testServer(mod_wound_server, args = list(project = project, status = status), {
    session$setInputs(diameter_source = "fixed", wound_diameter = 0.25, math = "linear",
                      coefficients = "")
    # The commands on the page ask for the velocities' diffusivity.
    expect_match(html(output$coverage), "diffusivity = 0.0025", fixed = TRUE)
    session$setInputs(coefficient_file = upload)
    session$setInputs(coefficients = "file", run = 1)
    expect_match(seen, "^warning: .*wound_12mm.csv.* diffusivity of 0.002 cm.*with 0.0025",
                 all = FALSE)
    expect_equal(sapfluxr::velocity(project())$vh_wound_cm_hr, c(0.5, 2, 6, 10) * 2.1)
  })
})

test_that("a file that isn't a coefficient file is refused", {
  dir <- withr::local_tempdir()
  good <- coefficient_upload()
  path <- keep_coefficient_file(good, dir)
  before <- readLines(path)
  bad <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("a,b", "1,2"), bad)
  expect_error(keep_coefficient_file(data.frame(name = "wound_12mm.csv", datapath = bad), dir),
               "\"wound_12mm.csv\" is not a wound coefficient file")
  # The good file of the same name is still there.
  expect_identical(readLines(path), before)
})
