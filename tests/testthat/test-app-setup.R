# The Setup pages (the probe and the tree) and the analysis built from them.

example_tree <- function(...) {
  sapfluxr::load_tree(example_file_path("Sample_Tree.yaml"), overrides = list(...))
}

# The script on one line, so a wrapped call can be matched.
one_line <- function(script) {
  text <- gsub(" +", " ", paste(script, collapse = " "))
  gsub(" )", ")", gsub("( ", "(", text, fixed = TRUE), fixed = TRUE)
}

test_that("a tree file loaded on the Site page is used on the Tree page", {
  skip_on_cran()
  shiny::testServer(app_server, {
    session$setInputs(demo_mode = TRUE, `site-load_example` = 1)
    expect_identical(tree()$name, "Sample_Tree.yaml")
    expect_false(tree()$edited)
    expect_equal(tree()$settings$tree$dbh_cm, 47.3)
    expect_match(output$`site-tree_summary`$html, "DBH 47.3 cm", fixed = TRUE)

    # The default probe is the symmetrical preset, unedited, given by name.
    expect_false(probe()$edited)
    expect_identical(settings_arg(probe()), "symmetrical")

    geom <- probe_tree_geometry(probe()$settings, tree()$settings)
    expect_identical(geom$outer_tissue, "sapwood")
    expect_identical(geom$inner_tissue, "heartwood")
  })
})

test_that("edited settings are given as changes to the original file", {
  skip_on_cran()
  shiny::testServer(app_server, {
    session$setInputs(demo_mode = TRUE, `site-load_example` = 1)
    session$setInputs(`tree-dbh_cm` = 50, `tree-temperature_c` = 18, `tree-species` = "")
    expect_true(tree()$edited)
    settings <- settings_arg(tree())
    expect_equal(settings$tree$dbh_cm, 50)
    expect_equal(settings$wood$temperature_c, 18)
    expect_null(settings$tree$species)
    expect_match(paste(output$`tree-settings_note`$html), "Edited in the app")

    # The script names the original, which goes with it, and lists the changes.
    dir <- session_dir(session)
    velocity <- data.frame(datetime = as.POSIXct("2024-10-03", tz = "UTC"), pulse_id = 1L,
                           method = "HRM", sensor_position = "outer", vh_raw_cm_hr = 1)
    x <- sapfluxr::sapflow(velocity = velocity, tree = settings)
    script <- one_line(app_script(x, dir))
    expect_match(script, paste0('tree = load_tree("Sample_Tree.yaml", overrides = ',
                                "list(dbh_cm = 50, temperature_c = 18, species = NULL))"),
                 fixed = TRUE)
    expect_true("Sample_Tree.yaml" %in% basename(script_settings_files(x, dir)))
  })
})

test_that("an edited preset is loaded by name, with the change", {
  base <- list(name = "symmetrical", source = "symmetrical", preset = "symmetrical")
  edited <- page_settings(base, list(needle_diameter_mm = 1.5), sapfluxr::load_probe)
  velocity <- data.frame(datetime = as.POSIXct("2024-10-03", tz = "UTC"), pulse_id = 1L,
                         method = "HRM", sensor_position = "outer", vh_raw_cm_hr = 1)
  x <- sapfluxr::sapflow(velocity = velocity, probe = settings_arg(edited))
  expect_match(one_line(sapfluxr::write_script(x)),
               'probe = load_probe("symmetrical", overrides = list(needle_diameter_mm = 1.5))',
               fixed = TRUE)
})

test_that("form changes are found by comparing with the settings loaded", {
  tree <- example_tree()
  values <- settings_form_values(tree, tree_fields())
  expect_length(settings_form_changes(tree, values, tree_fields()), 0)
  # An input the browser hasn't drawn yet is no change.
  expect_length(settings_form_changes(tree, list(), tree_fields()), 0)

  values$dbh_cm <- 50
  values$bark_at_probe_cm <- NA
  values$species <- "  "
  values$thermal_diffusivity_cm2_s <- 0.002
  expect_identical(settings_form_changes(tree, values, tree_fields()),
                   list(species = NULL, dbh_cm = 50, bark_at_probe_cm = NULL,
                        thermal_diffusivity_cm2_s = 0.002))
})

test_that("every form field is a setting sapfluxr knows", {
  set <- function(fields, loader) {
    values <- lapply(fields$type, function(type) if (type == "num") 0.002 else "2024-01-01")
    loader(overrides = stats::setNames(values, fields$id))
  }
  probe <- set(probe_fields(), sapfluxr::load_probe)
  expect_setequal(names(probe), probe_fields()$id)
  tree <- suppressWarnings(set(tree_fields(), sapfluxr::load_tree))
  for (i in seq_len(nrow(tree_fields()))) {
    field <- tree_fields()[i, ]
    expect_true(field$id %in% names(tree[[field$section]]), label = field$id)
  }
})

test_that("settings that can't be used say why, and stop the analysis", {
  skip_on_cran()
  shiny::testServer(app_server, {
    session$setInputs(demo_mode = TRUE, `site-load_example` = 1,
                      `heat_pulse-load_example` = 1)
    expect_s3_class(project(), "sapflow")
    session$setInputs(`tree-dbh_cm` = -5)
    expect_null(tree()$settings)
    expect_match(tree()$problem, "`dbh_cm` must be a number more than 0", fixed = TRUE)
    expect_no_match(tree()$problem, "overrides")
    expect_match(paste(output$`tree-settings_note`$html), "can't be used")
    expect_null(project())
    expect_match(output$analysis_banner$html, "the tree settings can't be used")

    session$setInputs(`tree-dbh_cm` = 45)
    expect_equal(project()$tree$settings$tree$dbh_cm, 45)

    # A file in the wrong layout.
    f <- withr::local_tempfile(fileext = ".yaml")
    writeLines("tree_measurements:\n  dbh: 40", f)
    session$setInputs(`tree-file` = data.frame(name = "old.yaml", size = 1, type = "",
                                               datapath = f), `tree-source` = "upload")
    expect_match(tree()$problem, "`tree_measurements` is not a section", fixed = TRUE)
  })
})

test_that("only the part of the form in use counts", {
  skip_on_cran()
  shiny::testServer(app_server, {
    session$setInputs(demo_mode = TRUE, `site-load_example` = 1)
    expect_equal(tree()$settings$installation$final_wound_diameter_mm,
                 example_tree()$installation$final_wound_diameter_mm)
    # A date taken out leaves the final width unused, and the page says so.
    installed <- input$`tree-installed`
    session$setInputs(`tree-installed` = "")
    expect_match(paste(output$`tree-settings_note`$html),
                 "final_wound_diameter_mm is not used.*add installed")
    session$setInputs(`tree-installed` = installed)
    expect_no_match(paste(output$`tree-settings_note`$html), "final_wound_diameter_mm")
    # Growth switched off.
    session$setInputs(`tree-track_wound` = FALSE)
    expect_named(tree()$settings$installation,
                 c("drill_bit_diameter_mm", "wound_addition_mm"))
    # Densities instead of weights.
    session$setInputs(`tree-sample_kind` = "densities", `tree-dry_density_kg_m3` = 600,
                      `tree-fresh_density_kg_m3` = 1100)
    expect_named(tree()$settings$wood,
                 c("dry_density_kg_m3", "fresh_density_kg_m3", "temperature_c"),
                 ignore.order = TRUE)
    expect_equal(tree()$settings$derived$moisture_content_kg_kg, 500 / 600)
    expect_length(tree()$notes, 0)
  })
})

test_that("the tree page shows the diffusivity in use and the calculated values", {
  skip_on_cran()
  shiny::testServer(app_server, {
    session$setInputs(demo_mode = TRUE, `site-load_example` = 1)
    expect_match(output$`tree-k_note`$html, "(calculated from the wood sample)", fixed = TRUE)
    expect_match(output$`tree-sample_values`$html, "606.2 kg/m", fixed = TRUE)
    session$setInputs(`tree-thermal_diffusivity_cm2_s` = 0.0019)
    expect_match(output$`tree-k_note`$html, "0.0019 cm", fixed = TRUE)
    expect_match(output$`tree-k_note`$html, "(given in the tree settings)", fixed = TRUE)
    expect_match(output$`tree-derived`$html, "k from the wood sample")

    # Sapwood area from DBH 47.3 cm, bark 1.1 cm and sapwood 3 cm.
    session$setInputs(`tree-sapwood_thickness_cm` = 3)
    expect_match(output$`tree-derived`$html,
                 sprintf("%.1f cm", pi * (22.55^2 - 19.55^2)), fixed = TRUE)
    session$setInputs(`tree-source` = "none")
    expect_null(tree())
    expect_match(paste(output$`tree-note`$html), "stops at velocity")
  })
})

test_that("the probe summary shows the sapwood area", {
  geom <- probe_tree_geometry(sapfluxr::load_probe(), example_tree())
  html <- as.character(probe_assessment_ui(geom, 270.8))
  expect_match(html, "Sapwood area: 270.8 cm\u00b2", fixed = TRUE)
  expect_no_match(as.character(probe_assessment_ui(geom)), "Sapwood area")

  # A tree without its size: the probe alone, and what is missing.
  geom <- probe_tree_geometry(sapfluxr::load_probe(), sapfluxr::load_tree())
  expect_false(geom$complete)
  expect_identical(geom$missing, c("DBH", "bark left at the probe", "sapwood thickness"))
  expect_equal(c(geom$outer_sensor_depth, geom$inner_sensor_depth), c(1.25, 2.75))
})

test_that("the analysis follows the inputs until a step has run", {
  skip_on_cran()
  shiny::testServer(app_server, {
    session$setInputs(demo_mode = TRUE, `site-load_example` = 1)
    expect_null(project())
    session$setInputs(`heat_pulse-load_example` = 1)
    expect_s3_class(project(), "sapflow")

    # Before any step, a changed setting rebuilds the analysis.
    session$setInputs(`tree-dbh_cm` = 50)
    expect_equal(project()$tree$settings$tree$dbh_cm, 50)
    expect_false(analysis$stale())

    session$setInputs(`velocity-methods` = "HRM", `velocity-smoothing` = "none",
                      `velocity-run` = 1)
    expect_identical(analysis_steps_run(project()), 1L)

    # After a step, a change marks it out of date and leaves it alone.
    session$setInputs(`tree-dbh_cm` = 55)
    expect_true(analysis$stale())
    expect_equal(project()$tree$settings$tree$dbh_cm, 50)

    # Running a step asks first; keeping the analysis runs it on the old one.
    session$setInputs(`quality-flag_negative` = TRUE, `quality-check_position` = FALSE,
                      `quality-cross_sensor` = FALSE, `quality-run_flags` = 1)
    expect_identical(analysis_steps_run(project()), 1L)
    session$setInputs(analysis_keep = 1)
    expect_identical(analysis_steps_run(project()), 2L)

    # Starting again uses the new settings and removes the steps.
    session$setInputs(analysis_restart_banner = 1)
    session$setInputs(analysis_restart = 1)
    expect_identical(analysis_steps_run(project()), 0L)
    expect_equal(project()$tree$settings$tree$dbh_cm, 55)
    expect_false(analysis$stale())
  })
})

test_that("the tree file download records the tree name and site location", {
  skip_on_cran()
  saved <- withr::local_tempfile(fileext = ".yaml")
  shiny::testServer(app_server, {
    session$setInputs(`site-tree_id` = "CB15-T2", `site-latitude` = -22.612345,
                      `site-longitude` = 118.0, `site-timezone` = "Australia/Perth")
    session$setInputs(`site-apply` = 1, `tree-source` = "manual")
    # A tree entered by hand starts at the usual wood temperature, drill bit and
    # about 0.3 mm of wound on each side, and nothing else.
    expect_identical(tree()$settings$wood, list(temperature_c = 20))
    expect_identical(tree()$settings$installation,
                     list(drill_bit_diameter_mm = 2, wound_addition_mm = 0.3))
    session$setInputs(`tree-dbh_cm` = 40, `tree-species` = "Eucalyptus victrix")
    file.copy(output$`tree-download`, saved, overwrite = TRUE)
  })
  expect_match(readLines(saved)[1], "^# Tree settings for sapfluxr")
  loaded <- sapfluxr::load_tree(saved)
  expect_identical(loaded$tree, list(id = "CB15-T2", species = "Eucalyptus victrix",
                                     dbh_cm = 40))
  expect_identical(loaded$site, list(latitude = -22.612345, longitude = 118,
                                     timezone = "Australia/Perth"))

  # Loaded again on the Site page, the file fills in the tree and the site.
  shiny::testServer(app_server, {
    session$setInputs(`site-tree_file` = data.frame(name = "CB15-T2.yaml", size = 1,
                                                    type = "", datapath = saved))
    expect_equal(site$site()$latitude, -22.612345)
    expect_equal(tree()$settings$tree$dbh_cm, 40)
  })
  expect_null(add_tree_details(list(), NULL, NULL)$site)
  expect_null(add_tree_details(list(), "  ", NULL)$tree)
})

test_that("saved settings load back the same", {
  file <- withr::local_tempfile(fileext = ".yaml")
  trees <- list(
    example_tree(),
    sapfluxr::load_tree(overrides = list(
      reinstalled = c("2024-06-15", "2024-09-01 10:30"), wound_when_removed_mm = c(NA, 2.7),
      thermal_diffusivity_cm2_s = 0.001234567891
    ))
  )
  for (tree in trees) {
    write_settings_file(settings_as_list(tree), file, "Tree")
    expect_equal(sapfluxr::load_tree(file), tree, ignore_attr = "source", tolerance = 1e-14)
  }
  probe <- sapfluxr::load_probe("asymmetrical")
  write_settings_file(settings_as_list(probe), file, "Probe")
  expect_equal(sapfluxr::load_probe(file), probe, ignore_attr = "source")
  expect_identical(settings_file_name("my tree", "tree.yaml"), "my tree.yaml")
  expect_identical(settings_file_name("a.yml", "tree.yaml"), "a.yml")
  expect_identical(settings_file_name(" ", "tree.yaml"), "tree.yaml")
})
