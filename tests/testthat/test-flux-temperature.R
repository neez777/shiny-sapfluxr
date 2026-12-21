# Wood temperature for Z on the Water use page.

flux_velocity <- function(prepulse = TRUE) {
  vh <- data.frame(
    datetime = as.POSIXct("2024-01-01", tz = "UTC") + 0:5 * 1800,
    pulse_id = 1:6, method = "HRM", sensor_position = "outer",
    vh_raw_cm_hr = 10
  )
  if (prepulse) vh$prepulse_temp_c <- 20
  sapfluxr::sapflow(velocity = vh)
}

test_that("each pulse's pre-pulse temperature is listed first and chosen", {
  html <- as.character(mod_flux_ui("water_use"))
  radios <- regmatches(html, gregexpr('value="(dynamic|static|constant)"[^>]*', html))[[1]]
  expect_match(radios[1], 'value="dynamic" checked', fixed = TRUE)
  expect_match(radios[2], 'value="static"', fixed = TRUE)
  expect_match(radios[3], 'value="constant"', fixed = TRUE)
})

test_that("has_prepulse_temperature() knows when Z can follow each pulse", {
  expect_true(is.na(has_prepulse_temperature(NULL)))
  expect_true(has_prepulse_temperature(flux_velocity()))
  expect_false(has_prepulse_temperature(flux_velocity(prepulse = FALSE)))
  x <- flux_velocity()
  x$velocity$prepulse_temp_c <- NA_real_
  expect_false(has_prepulse_temperature(x))
})

test_that("velocities without a pre-pulse temperature switch to the constant factor", {
  project <- shiny::reactiveVal(flux_velocity(prepulse = FALSE))
  status <- shiny::reactive(sapfluxr::pipeline_status(project()))
  shiny::testServer(mod_flux_server, args = list(project = project, status = status), {
    session$setInputs(temperature = "dynamic")
    session$flushReact()
    expect_false(prepulse_known())
    expect_true(switched_to_constant())

    # Switched back when a record with pre-pulse temperatures is loaded.
    session$setInputs(temperature = "constant")
    project(flux_velocity())
    session$flushReact()
    expect_true(prepulse_known())
    expect_false(switched_to_constant())
  })

  # A choice made by hand is left alone.
  project <- shiny::reactiveVal(flux_velocity())
  shiny::testServer(mod_flux_server, args = list(project = project, status = status), {
    session$setInputs(temperature = "static")
    session$flushReact()
    project(flux_velocity(prepulse = FALSE))
    session$flushReact()
    expect_false(prepulse_known())
    expect_false(switched_to_constant())
  })
})
