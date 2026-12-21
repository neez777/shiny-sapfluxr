# Wood and tree settings page.
#
# Settings come from the tree YAML loaded on the Site page, a sapfluxr preset,
# an uploaded YAML file, or manual entry, and can be edited here before creating
# the analysis or downloaded as YAML.

#' Editable wood and tree fields
#'
#' @return Data frame with columns `id`, `section`, `key`, `label` and `type`
#'   (`"num"` or `"text"`).
#' @keywords internal
#' @noRd
wood_fields <- function() {
  keys <- c(
    "species", "wood_type",
    "fresh_weight_g", "dry_weight_g", "fresh_volume_cm3",
    "density_dry_kg_m3", "density_fresh_kg_m3",
    "dbh", "bark_thickness_dbh", "bark_thickness_probe",
    "sapwood_thickness",
    "drill_bit_diameter_mm", "wound_addition_mm",
    "initial_date", "final_date", "final_diameter_mm",
    "thermal_diffusivity_default_cm2_s", "rho_sap_kg_m3", "c_sap_J_kg_K",
    "K_sap_W_m_K", "rho_cell_wall_kg_m3", "c_dry_wood_J_kg_K",
    "temperature"
  )
  data.frame(
    id = keys,
    section = c(
      rep("wood_property", 2),
      rep("wood_measurements", 5),
      rep("tree_measurements", 4),
      rep("wound_correction", 5),
      rep("wood_constants", 6),
      "wood_property"
    ),
    key = keys,
    label = c(
      "Species",
      "Wood type",
      "Core fresh weight (g)",
      "Core dry weight (g)",
      "Core fresh volume (cm\u00b3)",
      "Dry wood density (kg/m\u00b3)",
      "Fresh wood density (kg/m\u00b3)",
      "DBH (cm)",
      "Bark thickness at DBH (cm)",
      "Bark left at the probe after shaving (cm)",
      "Sapwood thickness (cm)",
      "Drill bit diameter (mm)",
      "Wound addition per side (mm)",
      "Installed",
      "Removed or last checked",
      "Final wound diameter (mm)",
      "Default thermal diffusivity k (cm\u00b2/s)",
      "Sap density (kg/m\u00b3)",
      "Sap specific heat (J/(kg\u00b7K))",
      "Sap thermal conductivity (W/(m\u00b7K))",
      "Cell wall density (kg/m\u00b3)",
      "Dry wood specific heat (J/(kg\u00b7K))",
      "Representative wood temperature (\u00b0C)"
    ),
    type = c(rep("text", 2), rep("num", 11), rep("text", 2), rep("num", 8)),
    stringsAsFactors = FALSE
  )
}

#' Build one input widget for a row of `wood_fields()`
#'
#' @param ns Namespace function.
#' @param fields Data frame from `wood_fields()`.
#' @param id Field `id`.
#' @return A Shiny input tag.
#' @keywords internal
#' @noRd
wood_field_input <- function(ns, fields, id) {
  row <- fields[fields$id == id, , drop = FALSE]
  if (id == "wood_type") {
    return(shiny::selectInput(
      ns(id), row$label,
      choices = c("Hardwood" = "hardwood", "Softwood" = "softwood", "Unknown" = "unknown"),
      selected = "unknown"
    ))
  }
  if (id %in% c("initial_date", "final_date")) {
    return(shiny::textInput(ns(id), row$label, placeholder = "YYYY-MM-DD"))
  }
  if (row$type == "num") {
    shiny::numericInput(ns(id), row$label, value = NA)
  } else {
    shiny::textInput(ns(id), row$label)
  }
}

#' Choose the density input method implied by a wood configuration
#'
#' @param cfg Wood configuration list, or `NULL`.
#' @return `"method2"` when densities are present without weights, else
#'   `"method1"`.
#' @keywords internal
#' @noRd
wood_density_method <- function(cfg) {
  wm <- if (is.list(cfg)) cfg$wood_measurements else NULL
  has <- function(x) !is.null(x) && length(x) > 0 && !is.na(x[1])
  has_weights <- has(wm$fresh_weight_g) || has(wm$dry_weight_g) || has(wm$fresh_volume_cm3)
  has_densities <- has(wm$density_dry_kg_m3) || has(wm$density_fresh_kg_m3)
  if (has_densities && !has_weights) "method2" else "method1"
}

#' Whether a wood configuration records wound growth over time
#'
#' @param cfg Wood configuration list, or `NULL`.
#' @return Logical scalar.
#' @keywords internal
#' @noRd
wood_has_wound_growth <- function(cfg) {
  wc <- if (is.list(cfg)) cfg$wound_correction else NULL
  has <- function(x) {
    !is.null(x) && length(x) > 0 && !is.na(x[1]) && nzchar(trimws(as.character(x[1])))
  }
  has(wc$final_date) || has(wc$final_diameter_mm)
}

#' Starting configuration for manual wood entry
#'
#' Uses the `wood_constants` and `quality_thresholds` sections from the
#' `generic_sw` preset, with its wood temperature, drill bit diameter and
#' wound addition.
#'
#' @return Wood configuration list.
#' @keywords internal
#' @noRd
wood_manual_base <- function() {
  presets <- sapfluxr::list_presets("wood")
  sw_file <- presets$file[presets$name == "generic_sw"]
  sw <- if (length(sw_file) > 0) {
    tryCatch(yaml::read_yaml(sw_file[1]), error = function(e) list())
  } else {
    list()
  }
  list(
    metadata = list(config_name = "Wood entered by hand"),
    # The preset's representative wood temperature, which sapfluxr also uses
    # when none is given.
    wood_property = list(temperature = sw$wood_property$temperature %||% 20),
    # The drill bit and the wound tissue added on each side (about 0.3 mm),
    # the values sapfluxr uses when a wood file has no wound section.
    wound_correction = list(
      drill_bit_diameter_mm = sw$wound_correction$drill_bit_diameter_mm %||% 2,
      wound_addition_mm = sw$wound_correction$wound_addition_mm %||% 0.3
    ),
    wood_constants = sw$wood_constants,
    quality_thresholds = sw$quality_thresholds
  )
}

#' Add the tree name and site location to wood settings
#'
#' The downloaded YAML records the tree and site set on the Site page, so
#' loading it there again fills them in.
#'
#' @param cfg Wood configuration list.
#' @param tree_id Tree name, or `NULL`.
#' @param site `NULL` or the Site page's location: a list with `latitude`,
#'   `longitude` and `timezone`.
#' @return `cfg` with `metadata$tree_id` and `site_location` set when given.
#' @keywords internal
#' @noRd
wood_tree_details <- function(cfg, tree_id = NULL, site = NULL) {
  if (!is.list(cfg$metadata)) cfg$metadata <- list()
  if (is.character(tree_id) && length(tree_id) == 1L && !is.na(tree_id) &&
      nzchar(trimws(tree_id))) {
    cfg$metadata$tree_id <- trimws(tree_id)
  }
  if (is.list(site) && is.numeric(site$latitude) && is.numeric(site$longitude)) {
    cfg$site_location <- list(latitude = site$latitude, longitude = site$longitude,
                              timezone = site$timezone)
  }
  cfg
}

#' Derive wood properties via sapfluxr from a configuration list
#'
#' Writes the configuration without `derived_properties` to a temporary YAML
#' file and loads it through `sapfluxr::load_wood_properties()`.
#'
#' @param cfg Wood configuration list.
#' @return Output of `capture_conditions()`, with `value` replaced by
#'   `derived_properties`, or `NULL` when `cfg` is `NULL`.
#' @keywords internal
#' @noRd
derive_wood_properties <- function(cfg) {
  if (is.null(cfg)) return(NULL)
  cfg$derived_properties <- NULL
  tmp <- tempfile(fileext = ".yaml")
  on.exit(unlink(tmp), add = TRUE)
  yaml::write_yaml(cfg, tmp)
  res <- capture_conditions(function() sapfluxr::load_wood_properties(tmp))
  if (!is.null(res$error) || is.null(res$value)) return(res)
  res$value <- res$value$derived_properties
  res
}

#' Wood and tree page UI
#'
#' @param id Module id.
#' @return A `fluidRow`.
#' @keywords internal
#' @noRd
mod_wood_ui <- function(id) {
  ns <- shiny::NS(id)
  fields <- wood_fields()
  presets <- sapfluxr::list_presets("wood")
  inp <- function(field_id) wood_field_input(ns, fields, field_id)

  shiny::fluidRow(
    shiny::column(
      5,
      shinydashboard::box(
        width = NULL, title = "Wood and tree settings", status = "primary", solidHeader = TRUE,
        shiny::radioButtons(
          ns("source"), "Settings from",
          choices = c(
            "The tree YAML (Site page)" = "tree",
            "A preset" = "preset",
            "A YAML file" = "upload",
            "Enter by hand" = "manual",
            "None" = "none"
          ),
          selected = "preset",
          inline = TRUE
        ),
        shiny::conditionalPanel(
          "input.source == 'preset'", ns = ns,
          shiny::selectInput(
            ns("preset"), NULL,
            choices = stats::setNames(
              presets$name,
              paste0(presets$name, ": ", presets$description)
            )
          )
        ),
        shiny::conditionalPanel(
          "input.source == 'upload'", ns = ns,
          shiny::fileInput(ns("file"), NULL, accept = c(".yml", ".yaml"))
        ),
        shiny::uiOutput(ns("note")),
        shiny::conditionalPanel(
          "input.source != 'none'", ns = ns,
          shiny::tabsetPanel(
            id = ns("tabs"),
            shiny::tabPanel(
              "Tree",
              shiny::br(),
              help_text("Whole-tree water use needs the DBH, the bark thickness and the sapwood thickness.",
                        "The sapwood area is calculated from them: see the Calculated properties tab."),
              inp("species"),
              inp("wood_type"),
              inp("dbh"),
              inp("bark_thickness_dbh"),
              inp("bark_thickness_probe"),
              inp("sapwood_thickness")
            ),
            shiny::tabPanel(
              "Wood",
              shiny::br(),
              shiny::radioButtons(
                ns("density_method"), "Input method",
                choices = c(
                  "Method 1: core weights and volume" = "method1",
                  "Method 2: dry and fresh density" = "method2"
                ),
                selected = "method1"
              ),
              shiny::conditionalPanel(
                "input.density_method == 'method1'", ns = ns,
                help_text(
                  "Measure fresh weight immediately after sampling, oven-dry to constant weight, ",
                  "and measure fresh core volume."
                ),
                inp("fresh_weight_g"),
                inp("dry_weight_g"),
                inp("fresh_volume_cm3"),
                shiny::uiOutput(ns("method1_calc"))
              ),
              shiny::conditionalPanel(
                "input.density_method == 'method2'", ns = ns,
                help_text(
                  "Measure both dry and fresh density on the same sample. Volume cancels out and ",
                  "moisture content is back-calculated from the density ratio."
                ),
                inp("density_dry_kg_m3"),
                inp("density_fresh_kg_m3")
              )
            ),
            shiny::tabPanel(
              "Wound",
              shiny::br(),
              help_text(
                "The wound correction uses the wound width. With growth tracking, ",
                "it grows linearly between the two dates."
              ),
              inp("drill_bit_diameter_mm"),
              inp("wound_addition_mm"),
              shiny::uiOutput(ns("initial_wound")),
              shiny::checkboxInput(ns("track_wound"), "Track wound growth over time", value = FALSE),
              shiny::conditionalPanel(
                "input.track_wound == true", ns = ns,
                inp("initial_date"),
                inp("final_date"),
                inp("final_diameter_mm")
              )
            ),
            shiny::tabPanel(
              "Thermal constants",
              shiny::br(),
              help_text("Physical constants for wood and sap. The defaults suit most wood."),
              shiny::fluidRow(
                shiny::column(
                  6,
                  inp("thermal_diffusivity_default_cm2_s"),
                  inp("rho_sap_kg_m3"),
                  inp("c_sap_J_kg_K"),
                  inp("K_sap_W_m_K")
                ),
                shiny::column(
                  6,
                  inp("rho_cell_wall_kg_m3"),
                  inp("c_dry_wood_J_kg_K"),
                  inp("temperature")
                )
              )
            ),
            shiny::tabPanel(
              "Calculated properties",
              shiny::br(),
              shiny::uiOutput(ns("derived"))
            )
          ),
          shiny::uiOutput(ns("edited_note")),
          shiny::hr(),
          shiny::textInput(ns("filename"), "File name", value = "wood_settings.yaml"),
          shiny::downloadButton(ns("download"), "Download YAML")
        )
      )
    ),
    shiny::column(7, mod_probe_diagram_ui(ns("diagram")))
  )
}

#' Wood and tree page server
#'
#' @param id Module id.
#' @param tree_yaml Reactive returning `NULL` or `list(path, name, file, wood)`
#'   from the Site page.
#' @param probe_cfg Reactive returning the current probe configuration list, or
#'   `NULL`.
#' @param site,tree_id Reactives from the Site page: the location (or `NULL`)
#'   and the tree name, written into the downloaded YAML.
#' @return Reactive returning `NULL` when no wood settings are active, or
#'   `list(cfg, name, preset, file, edited)`.
#' @keywords internal
#' @noRd
mod_wood_server <- function(id, tree_yaml = shiny::reactive(NULL),
                            probe_cfg = shiny::reactive(NULL),
                            site = shiny::reactive(NULL),
                            tree_id = shiny::reactive(NULL)) {
  shiny::moduleServer(id, function(input, output, session) {
    fields <- wood_fields()
    method1_keys <- c("fresh_weight_g", "dry_weight_g", "fresh_volume_cm3")
    method2_keys <- c("density_dry_kg_m3", "density_fresh_kg_m3")
    wound_growth_keys <- c("initial_date", "final_date", "final_diameter_mm")

    # Where the settings come from, kept on the server so a tree YAML loaded on
    # the Site page is used straight away, without waiting for the browser.
    settings_source <- shiny::reactiveVal("preset")
    shiny::observeEvent(input$source, settings_source(input$source))
    shiny::observeEvent(tree_yaml(), {
      if (!is.null(tree_yaml())) {
        settings_source("tree")
        shiny::updateRadioButtons(session, "source", selected = "tree")
      }
    }, ignoreNULL = TRUE)

    base <- shiny::reactive({
      presets <- sapfluxr::list_presets("wood")
      switch(
        settings_source(),
        none = NULL,
        tree = {
          ty <- tree_yaml()
          if (is.null(ty)) return(NULL)
          list(name = ty$name, preset = NULL, file = ty$path)
        },
        preset = {
          p <- input$preset %||% presets$name[1]
          file <- presets$file[presets$name == p]
          if (length(file) == 0) return(NULL)
          list(name = p, preset = p, file = file[1])
        },
        upload = {
          shiny::req(input$file)
          list(name = input$file$name, preset = NULL, file = input$file$datapath)
        },
        manual = list(name = "Entered by hand", preset = NULL, file = NULL)
      )
    })

    base_cfg <- shiny::reactive({
      b <- base()
      if (is.null(b)) return(NULL)
      if (identical(settings_source(), "manual") || is.null(b$file)) {
        return(wood_manual_base())
      }
      tryCatch(yaml::read_yaml(b$file), error = function(e) {
        notify(paste("Could not read", b$name, ":", conditionMessage(e)), "error")
        NULL
      })
    })

    fill_form <- function(cfg) {
      vals <- if (is.null(cfg)) {
        stats::setNames(
          lapply(fields$type, function(tp) if (tp == "num") NA_real_ else ""),
          fields$id
        )
      } else {
        settings_form_values(cfg, fields)
      }
      for (i in seq_len(nrow(fields))) {
        f <- fields[i, ]
        v <- vals[[f$id]]
        if (f$id == "wood_type") {
          sel <- if (is.character(v) && length(v) == 1 &&
                     v %in% c("hardwood", "softwood", "unknown")) {
            v
          } else {
            "unknown"
          }
          shiny::updateSelectInput(session, f$id, selected = sel)
        } else if (f$type == "num") {
          shiny::updateNumericInput(session, f$id, value = v)
        } else {
          shiny::updateTextInput(session, f$id, value = v)
        }
      }
      shiny::updateRadioButtons(session, "density_method", selected = wood_density_method(cfg))
      shiny::updateCheckboxInput(session, "track_wound", value = wood_has_wound_growth(cfg))
    }

    shiny::observeEvent(base_cfg(), fill_form(base_cfg()), ignoreNULL = FALSE)

    output$note <- shiny::renderUI({
      if (identical(settings_source(), "tree") && is.null(tree_yaml())) {
        return(shiny::p(class = "warning-message", "No tree YAML was loaded on the Site page."))
      }
      if (identical(settings_source(), "none")) {
        return(help_text(
          "Without wood properties the analysis stops at velocity: sap flux density needs them."
        ))
      }
      NULL
    })

    output$method1_calc <- shiny::renderUI({
      pos_num <- function(v) {
        if (is.null(v) || length(v) == 0 || is.na(v[1]) || !is.finite(v[1]) || v[1] <= 0) {
          NULL
        } else {
          as.numeric(v[1])
        }
      }
      fw <- pos_num(input$fresh_weight_g)
      dw <- pos_num(input$dry_weight_g)
      fv <- pos_num(input$fresh_volume_cm3)
      if (is.null(fw) || is.null(dw) || is.null(fv)) {
        return(help_text(
          "Enter fresh weight, dry weight and fresh volume to see the densities and moisture content."
        ))
      }
      if (fw < dw) {
        return(shiny::p(
          class = "warning-message",
          "Fresh weight should be greater than or equal to dry weight."
        ))
      }
      rho_dry <- dw / fv * 1000
      rho_fresh <- fw / fv * 1000
      mc_pct <- (fw - dw) / dw * 100
      shiny::div(
        style = "background: #f5f7f9; padding: 8px 12px; border-radius: 4px; margin-top: 8px;",
        shiny::tags$table(
          class = "table table-condensed",
          style = "margin-bottom: 0;",
          shiny::tags$tbody(
            shiny::tags$tr(shiny::tags$th("Dry wood density"),
                           shiny::tags$td(sprintf("%.1f kg/m\u00b3", rho_dry))),
            shiny::tags$tr(shiny::tags$th("Fresh wood density"),
                           shiny::tags$td(sprintf("%.1f kg/m\u00b3", rho_fresh))),
            shiny::tags$tr(shiny::tags$th("Moisture content"),
                           shiny::tags$td(sprintf("%.1f%%", mc_pct)))
          )
        )
      )
    })

    output$initial_wound <- shiny::renderUI({
      drill <- input$drill_bit_diameter_mm
      add <- input$wound_addition_mm
      if (is.null(drill) || length(drill) == 0 || is.na(drill[1]) ||
          is.null(add) || length(add) == 0 || is.na(add[1])) {
        return(NULL)
      }
      width <- drill[1] + 2 * add[1]
      shiny::div(
        style = "background: #f5f7f9; padding: 8px 12px; border-radius: 4px; margin: 8px 0 12px 0;",
        shiny::strong(sprintf("Initial wound width: %.2f mm", width)),
        shiny::tags$span(
          class = "help-text",
          style = "margin-left: 6px;",
          sprintf("(%.2f + 2 \u00d7 %.2f mm)", drill[1], add[1])
        )
      )
    })

    drop_keys <- function(cfg, section, keys) {
      removed <- FALSE
      if (is.list(cfg[[section]])) {
        for (k in keys) {
          if (!is.null(cfg[[section]][[k]])) {
            cfg[[section]][[k]] <- NULL
            removed <- TRUE
          }
        }
        if (length(cfg[[section]]) == 0) cfg[[section]] <- NULL
      }
      list(cfg = cfg, removed = removed)
    }

    current <- shiny::reactive({
      src <- settings_source()
      if (identical(src, "none")) return(NULL)
      b <- base()
      cfg <- base_cfg()
      if (is.null(b) || is.null(cfg)) return(NULL)

      method <- input$density_method %||% wood_density_method(cfg)
      track <- if (is.null(input$track_wound)) {
        wood_has_wound_growth(cfg)
      } else {
        isTRUE(input$track_wound)
      }

      excluded_meas <- if (identical(method, "method1")) method2_keys else method1_keys
      excluded_wound <- if (track) character() else wound_growth_keys
      excluded <- c(excluded_meas, excluded_wound)

      values <- stats::setNames(lapply(fields$id, function(k) input[[k]]), fields$id)
      for (k in excluded) values[k] <- list(NULL)
      if (!identical(src, "manual") && is.null(cfg$wood_property$wood_type) &&
          identical(values$wood_type, "unknown")) {
        values["wood_type"] <- list(NULL)
      }

      applied <- apply_settings_form(cfg, values, fields)
      out_cfg <- applied$cfg
      edited <- isTRUE(applied$edited)

      d_meas <- drop_keys(out_cfg, "wood_measurements", excluded_meas)
      out_cfg <- d_meas$cfg
      d_wound <- drop_keys(out_cfg, "wound_correction", excluded_wound)
      out_cfg <- d_wound$cfg

      out_cfg$derived_properties <- NULL
      # Calculated by sapfluxr from the DBH, bark and sapwood thickness.
      if (is.list(out_cfg$tree_measurements)) out_cfg$tree_measurements$sapwood_area <- NULL
      edited <- edited || d_meas$removed || d_wound$removed || identical(src, "manual")

      list(
        cfg = out_cfg,
        name = b$name,
        preset = b$preset,
        file = b$file,
        edited = edited
      )
    })

    output$derived <- shiny::renderUI({
      cur <- current()
      empty_msg <- help_text(
        "Enter the DBH, the bark thickness at DBH and the sapwood thickness for the sapwood area,",
        "and the core weights and volume, or the dry and fresh densities, for the wood properties."
      )
      if (is.null(cur) || is.null(cur$cfg)) return(empty_msg)

      res <- derive_wood_properties(cur$cfg)
      if (is.null(res)) return(empty_msg)
      if (!is.null(res$error)) {
        return(shiny::p(class = "warning-message", res$error))
      }
      d <- res$value
      if (!is.list(d)) return(empty_msg)

      specs <- list(
        list(key = "sapwood_area_cm2", label = "Sapwood area",
             fmt = function(v) sprintf("%.1f cm\u00b2", v)),
        list(key = "mc_kg_kg", label = "Moisture content",
             fmt = function(v) sprintf("%.1f%%", v * 100)),
        list(key = "rho_dw_kg_m3", label = "Dry wood density",
             fmt = function(v) sprintf("%.1f kg/m\u00b3", v)),
        list(key = "rho_fw_kg_m3", label = "Fresh wood density",
             fmt = function(v) sprintf("%.1f kg/m\u00b3", v)),
        list(key = "basic_density_kg_m3", label = "Basic density",
             fmt = function(v) sprintf("%.1f kg/m\u00b3", v)),
        list(key = "specific_gravity", label = "Specific gravity",
             fmt = function(v) sprintf("%.3f", v)),
        list(key = "thermal_diffusivity_actual_cm2_s", label = "Measured thermal diffusivity",
             fmt = function(v) {
               paste0(format(signif(v, 5), scientific = FALSE, trim = TRUE), " cm\u00b2/s")
             }),
        list(key = "thermal_diffusivity_correction_factor",
             label = "Diffusivity correction factor (Y)",
             fmt = function(v) sprintf("%.4f", v)),
        list(key = "sap_flux_conversion_factor",
             label = "Sap flux conversion factor (Z)",
             fmt = function(v) sprintf("%.4f", v))
      )

      rows <- Filter(Negate(is.null), lapply(specs, function(s) {
        v <- d[[s$key]]
        if (is.null(v) || length(v) == 0 || is.na(v[1])) return(NULL)
        shiny::tags$tr(shiny::tags$th(s$label), shiny::tags$td(s$fmt(as.numeric(v[1]))))
      }))

      if (length(rows) == 0) return(empty_msg)
      shiny::tagList(
        shiny::tags$table(class = "table table-condensed", shiny::tags$tbody(rows)),
        if (is.null(d$sapwood_area_cm2)) help_text(
          "Enter the DBH, the bark thickness at DBH and the sapwood thickness to calculate the sapwood area."
        ),
        if (is.null(d$sap_flux_conversion_factor)) help_text(
          "Enter the core weights and volume, or the dry and fresh densities, to calculate the wood properties."
        ),
        help_text("The sapwood area is the ring between the cambium (half the DBH less the bark at DBH)",
                  "and the heartwood, one sapwood thickness further in.")
      )
    })

    output$edited_note <- shiny::renderUI({
      cur <- current()
      if (is.null(cur) || !isTRUE(cur$edited)) return(NULL)
      help_text("Edited in the app: the analysis uses these settings, saved with the script download.")
    })

    output$download <- shiny::downloadHandler(
      filename = function() {
        name <- text_or_null(input$filename) %||% "wood_settings.yaml"
        if (!grepl("\\.ya?ml$", name, ignore.case = TRUE)) {
          name <- paste0(name, ".yaml")
        }
        name
      },
      content = function(file) {
        cur <- current()
        if (is.null(cur) || is.null(cur$cfg)) {
          notify("There are no wood settings to download.", "warning")
          return()
        }
        out <- wood_tree_details(cur$cfg, tree_id(), site())
        out$derived_properties <- NULL
        out$metadata$created_date <- format(Sys.Date(), "%Y-%m-%d")
        yaml::write_yaml(out, file)
      }
    )

    mod_probe_diagram_server(
      "diagram",
      probe_cfg = probe_cfg,
      wood_cfg = shiny::reactive({
        cur <- current()
        if (is.null(cur)) NULL else cur$cfg
      })
    )

    current
  })
}
