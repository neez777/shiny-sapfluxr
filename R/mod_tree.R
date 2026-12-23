# Tree settings page: the tree's size, wood sample and probe installation.
#
# Settings come from the tree file loaded on the Site page, sapfluxr's typical
# tree, another tree file, or hand entry. They can be changed here and saved as
# a tree file. The site's location is on the Site page.

#' Editable tree settings
#'
#' @return Data frame with columns `id` (the setting's name in a tree file),
#'   `section`, `label` and `type` (`"num"` or `"text"`).
#' @keywords internal
#' @noRd
tree_fields <- function() {
  field <- function(section, id, label, type = "num") {
    data.frame(id = id, section = section, label = label, type = type,
               stringsAsFactors = FALSE)
  }
  rbind(
    field("tree", "species", "Species", "text"),
    field("tree", "dbh_cm", "DBH (cm)"),
    field("tree", "bark_at_dbh_cm", "Bark thickness at DBH (cm)"),
    field("tree", "bark_at_probe_cm", "Bark left at the probe after shaving (cm)"),
    field("tree", "sapwood_thickness_cm", "Sapwood thickness (cm)"),
    field("wood", "fresh_weight_g", "Fresh weight (g)"),
    field("wood", "dry_weight_g", "Oven-dry weight (g)"),
    field("wood", "fresh_volume_cm3", "Fresh volume (cm\u00b3)"),
    field("wood", "dry_density_kg_m3", "Dry density (kg/m\u00b3)"),
    field("wood", "fresh_density_kg_m3", "Fresh density (kg/m\u00b3)"),
    field("wood", "thermal_diffusivity_cm2_s", "Thermal diffusivity k, if known (cm\u00b2/s)"),
    field("wood", "temperature_c", "Typical wood temperature (\u00b0C)"),
    field("installation", "drill_bit_diameter_mm", "Drill bit diameter (mm)"),
    field("installation", "wound_addition_mm", "Wound addition on each side (mm)"),
    field("installation", "installed", "Installed", "text"),
    field("installation", "removed", "Removed or last checked", "text"),
    field("installation", "final_wound_diameter_mm", "Final wound diameter (mm)")
  )
}

#' Hover help for the tree settings that need explaining
#'
#' @return Named character vector: setting name = help.
#' @keywords internal
#' @noRd
tree_field_help <- function() {
  c(
    bark_at_dbh_cm = "Full, unshaved bark where the DBH was measured.",
    bark_at_probe_cm = "Bark left at the probe site after shaving; no more than the bark at DBH.",
    sapwood_thickness_cm = "From the cambium (inner bark) to the sapwood-heartwood boundary; bark not included.",
    temperature_c = "The temperature the sap flux conversion uses when the Water use page is set to a fixed wood temperature. Nothing else uses it.",
    wound_addition_mm = "Wood killed beyond the drilled hole. The wound starts at the drill bit's width plus twice this.",
    installed = "The date the probe went in, when the wound starts to grow. A time can follow the date.",
    removed = "The date the final wound diameter was measured.",
    final_wound_diameter_mm = "The wound's width when the probe came out or was last checked. The wound grows evenly to it from its starting width, so it needs both dates."
  )
}

#' Whether a tree's wood sample is given as densities
#'
#' @param tree Tree settings, or `NULL`.
#' @return `"densities"` when there are densities and no weights, else
#'   `"weights"`.
#' @keywords internal
#' @noRd
wood_sample_kind <- function(tree) {
  given <- names(tree$wood)
  weights <- c("fresh_weight_g", "dry_weight_g", "fresh_volume_cm3")
  densities <- c("dry_density_kg_m3", "fresh_density_kg_m3")
  if (any(densities %in% given) && !any(weights %in% given)) "densities" else "weights"
}

#' Whether a tree's wound grows over time
#'
#' @param tree Tree settings, or `NULL`.
#' @return `TRUE` or `FALSE`.
#' @keywords internal
#' @noRd
wound_grows <- function(tree) {
  any(c("removed", "final_wound_diameter_mm") %in% names(tree$installation))
}

#' Settings a tree entered by hand starts at
#'
#' The typical tree's wood temperature, drill bit and wound addition.
#'
#' @return List laid out like a tree file.
#' @keywords internal
#' @noRd
tree_by_hand <- function() {
  typical <- sapfluxr::load_tree("generic")
  list(description = "Entered by hand", wood = typical$wood["temperature_c"],
       installation = typical$installation)
}

#' The starting width of the wound
#'
#' @param tree Tree settings, or `NULL`.
#' @return Width (mm): the measured width when there is one for the whole
#'   record, else the drill bit's width plus the wound addition on each side,
#'   else `NULL`.
#' @keywords internal
#' @noRd
starting_wound_mm <- function(tree) {
  installation <- tree$installation
  if (length(installation$wound_diameter_mm) == 1L) return(installation$wound_diameter_mm)
  if (is.null(installation$drill_bit_diameter_mm)) return(NULL)
  addition <- installation$wound_addition_mm %||% analysis_setting(NULL, "wound.addition_mm")
  installation$drill_bit_diameter_mm + 2 * addition
}

#' Where the thermal diffusivity comes from, in words
#'
#' @param derived The tree settings' `derived` values.
#' @return Text, or `NULL`.
#' @keywords internal
#' @noRd
diffusivity_source_text <- function(derived) {
  if (is.null(derived$thermal_diffusivity_source)) return(NULL)
  switch(derived$thermal_diffusivity_source,
         given = "Given in the tree settings",
         `wood sample` = "Calculated from the wood sample",
         default = "The default, with no wood sample")
}

#' Table of a tree's calculated values
#'
#' @param derived The tree settings' `derived` values.
#' @param keys Names of the values to show, in order.
#' @return A table tag, or `NULL` when none of them could be calculated.
#' @keywords internal
#' @noRd
tree_values_table <- function(derived, keys) {
  k_text <- function(v) paste0(format(signif(v, 5), scientific = FALSE, trim = TRUE), " cm\u00b2/s")
  labels <- c(
    sapwood_area_cm2 = "Sapwood area",
    moisture_content_kg_kg = "Moisture content",
    dry_density_kg_m3 = "Dry density",
    fresh_density_kg_m3 = "Fresh density",
    thermal_diffusivity_cm2_s = "Thermal diffusivity (k)",
    sample_diffusivity_cm2_s = "k from the wood sample",
    thermal_diffusivity_correction_factor = "Diffusivity correction factor (Y)",
    sap_flux_conversion_factor = "Sap flux conversion factor (Z)"
  )
  text <- list(
    sapwood_area_cm2 = function(v) sprintf("%.1f cm\u00b2", v),
    moisture_content_kg_kg = function(v) sprintf("%.1f%%", v * 100),
    dry_density_kg_m3 = function(v) sprintf("%.1f kg/m\u00b3", v),
    fresh_density_kg_m3 = function(v) sprintf("%.1f kg/m\u00b3", v),
    thermal_diffusivity_cm2_s = k_text,
    sample_diffusivity_cm2_s = k_text,
    thermal_diffusivity_correction_factor = function(v) sprintf("%.4f", v),
    sap_flux_conversion_factor = function(v) sprintf("%.4f", v)
  )
  keys <- keys[vapply(keys, function(key) !is.null(derived[[key]]), logical(1))]
  if (length(keys) == 0L) return(NULL)
  shiny::tags$table(
    class = "table table-condensed", style = "margin-bottom: 0;",
    shiny::tags$tbody(lapply(keys, function(key) {
      shiny::tags$tr(shiny::tags$th(labels[[key]]),
                     shiny::tags$td(text[[key]](derived[[key]])))
    }))
  )
}

#' Add the tree's name and site to its settings
#'
#' The saved tree file records the name and location set on the Site page, so
#' loading it there again fills them in.
#'
#' @param settings List laid out like a tree file.
#' @param tree_id Tree name, or `NULL`.
#' @param site `NULL` or the Site page's location: a list with `latitude`,
#'   `longitude` and `timezone`.
#' @return `settings` with them added, sections in the usual order.
#' @keywords internal
#' @noRd
add_tree_details <- function(settings, tree_id = NULL, site = NULL) {
  id <- text_or_null(tree_id)
  if (!is.null(id)) {
    settings$tree <- c(list(id = id), settings$tree[setdiff(names(settings$tree), "id")])
  }
  if (!is.null(site)) settings$site <- site[c("latitude", "longitude", "timezone")]
  settings[intersect(c("description", "tree", "site", "wood", "installation"),
                     names(settings))]
}

#' Tree page UI
#'
#' @param id Module id.
#' @return A `fluidRow`.
#' @keywords internal
#' @noRd
mod_tree_ui <- function(id) {
  ns <- shiny::NS(id)
  fields <- tree_fields()
  inp <- function(field_id) {
    row <- fields[fields$id == field_id, ]
    help <- tree_field_help()
    label <- if (field_id %in% names(help)) label_help(row$label, help[[field_id]]) else row$label
    if (row$type == "num") return(shiny::numericInput(ns(field_id), label, value = NA))
    shiny::textInput(ns(field_id), label,
                     placeholder = if (field_id %in% c("installed", "removed")) "YYYY-MM-DD")
  }

  shiny::fluidRow(
    shiny::column(
      5,
      shinydashboard::box(
        width = NULL, title = "Tree settings", status = "primary", solidHeader = TRUE,
        shiny::radioButtons(
          ns("source"), "Settings from",
          choices = c(
            "The tree file (Site page)" = "tree",
            "A typical tree" = "preset",
            "Another tree file" = "upload",
            "Enter by hand" = "manual",
            "None" = "none"
          ),
          selected = "preset",
          inline = TRUE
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
              "Size",
              shiny::br(),
              help_text("Whole-tree water use needs the DBH, the bark thickness and the sapwood thickness.",
                        "The sapwood area is calculated from them: see the Calculated values tab."),
              inp("species"),
              inp("dbh_cm"),
              inp("bark_at_dbh_cm"),
              inp("bark_at_probe_cm"),
              inp("sapwood_thickness_cm")
            ),
            shiny::tabPanel(
              "Wood",
              shiny::br(),
              shiny::radioButtons(
                ns("sample_kind"), "Wood sample",
                choices = c("Weights and volume" = "weights",
                            "Dry and fresh density" = "densities"),
                selected = "weights", inline = TRUE
              ),
              shiny::conditionalPanel(
                "input.sample_kind == 'weights'", ns = ns,
                help_text(
                  "Weigh the sample straight after taking it, measure its fresh volume, then",
                  "oven-dry it to a constant weight and weigh it again."
                ),
                inp("fresh_weight_g"),
                inp("dry_weight_g"),
                inp("fresh_volume_cm3")
              ),
              shiny::conditionalPanel(
                "input.sample_kind == 'densities'", ns = ns,
                help_text("Both densities are for the fresh volume, from the same sample."),
                inp("dry_density_kg_m3"),
                inp("fresh_density_kg_m3")
              ),
              shiny::uiOutput(ns("sample_values")),
              shiny::hr(),
              inp("thermal_diffusivity_cm2_s"),
              shiny::uiOutput(ns("k_note")),
              inp("temperature_c")
            ),
            shiny::tabPanel(
              "Installation",
              shiny::br(),
              help_text(
                "The wound correction uses the wound's width. When it is tracked over time,",
                "it grows evenly between the two dates."
              ),
              inp("drill_bit_diameter_mm"),
              inp("wound_addition_mm"),
              shiny::uiOutput(ns("starting_wound")),
              shiny::checkboxInput(ns("track_wound"), "Track wound growth over time", value = FALSE),
              shiny::conditionalPanel(
                "input.track_wound == true", ns = ns,
                inp("installed"),
                inp("removed"),
                inp("final_wound_diameter_mm")
              )
            ),
            shiny::tabPanel(
              "Calculated values",
              shiny::br(),
              shiny::uiOutput(ns("derived"))
            )
          ),
          shiny::uiOutput(ns("settings_note")),
          shiny::hr(),
          shiny::textInput(ns("filename"), "File name", value = "tree.yaml"),
          shiny::downloadButton(ns("download"), "Download tree file")
        )
      )
    ),
    shiny::column(7, mod_probe_diagram_ui(ns("diagram")))
  )
}

#' Tree page server
#'
#' @param id Module id.
#' @param tree_file Reactive returning `NULL` or `list(path, name, settings)`
#'   from the Site page.
#' @param probe Reactive returning the probe settings, or `NULL`.
#' @param site,tree_id Reactives from the Site page: the location (or `NULL`)
#'   and the tree name, written into the saved tree file.
#' @return Reactive returning `NULL` when no tree settings are used, or the list
#'   from `page_settings()`.
#' @keywords internal
#' @noRd
mod_tree_server <- function(id, tree_file = shiny::reactive(NULL),
                            probe = shiny::reactive(NULL),
                            site = shiny::reactive(NULL),
                            tree_id = shiny::reactive(NULL)) {
  shiny::moduleServer(id, function(input, output, session) {
    fields <- tree_fields()

    # Where the settings come from, kept on the server so a tree file loaded on
    # the Site page is used straight away, without waiting for the browser.
    settings_source <- shiny::reactiveVal("preset")
    shiny::observeEvent(input$source, settings_source(input$source))
    shiny::observeEvent(tree_file(), {
      settings_source("tree")
      shiny::updateRadioButtons(session, "source", selected = "tree")
    }, ignoreNULL = TRUE)

    base <- shiny::reactive({
      switch(
        settings_source(),
        none = NULL,
        tree = {
          file <- tree_file()
          if (is.null(file)) NULL else list(name = file$name, source = file$path)
        },
        preset = list(name = "generic", source = "generic", preset = "generic"),
        upload = {
          file <- input$file
          if (is.null(file)) return(NULL)
          list(name = file$name, source = keep_settings_file(file$datapath, file$name))
        },
        manual = list(name = "Entered by hand", source = tree_by_hand())
      )
    })

    # The settings before any change made here; NULL when they can't be loaded.
    base_settings <- shiny::reactive({
      if (is.null(base())) NULL else page_settings(base(), list(), sapfluxr::load_tree)$settings
    })

    shiny::observeEvent(base_settings(), {
      tree <- base_settings()
      fill_settings_form(session, tree, fields)
      shiny::updateRadioButtons(session, "sample_kind", selected = wood_sample_kind(tree))
      shiny::updateCheckboxInput(session, "track_wound", value = wound_grows(tree))
    }, ignoreNULL = FALSE)

    current <- shiny::reactive({
      if (is.null(base())) return(NULL)
      tree <- base_settings()
      if (is.null(tree)) return(page_settings(base(), list(), sapfluxr::load_tree))

      # What the form hides isn't used.
      kind <- input$sample_kind %||% wood_sample_kind(tree)
      hidden <- c(
        if (kind == "weights") c("dry_density_kg_m3", "fresh_density_kg_m3")
        else c("fresh_weight_g", "dry_weight_g", "fresh_volume_cm3"),
        if (!(input$track_wound %||% wound_grows(tree))) {
          c("installed", "removed", "final_wound_diameter_mm")
        }
      )
      values <- lapply(stats::setNames(fields$id, fields$id), function(k) input[[k]])
      values[hidden] <- lapply(fields$type[match(hidden, fields$id)],
                               function(type) if (type == "num") NA else "")
      page_settings(base(), settings_form_changes(tree, values, fields), sapfluxr::load_tree)
    })
    derived <- shiny::reactive(current()$settings$derived)

    output$note <- shiny::renderUI({
      switch(
        settings_source(),
        tree = if (is.null(tree_file())) {
          shiny::p(class = "warning-message", "No tree file was loaded on the Site page.")
        },
        preset = help_text("Typical softwood, for trying things out before a tree is measured."),
        none = help_text(
          "Without tree settings the analysis stops at velocity: sap flux density needs the wood sample."
        )
      )
    })

    output$sample_values <- shiny::renderUI({
      values <- tree_values_table(
        derived(), c("dry_density_kg_m3", "fresh_density_kg_m3", "moisture_content_kg_kg")
      )
      if (is.null(values)) {
        return(help_text("Fill in the whole sample to see its density and moisture content."))
      }
      shiny::div(style = "background: #f5f7f9; padding: 8px 12px; border-radius: 4px;", values)
    })

    output$k_note <- shiny::renderUI({
      d <- derived()
      if (is.null(d)) return(NULL)
      help_text(sprintf(
        "Leave empty to calculate k from the wood sample. In use: %s cm\u00b2/s (%s).",
        format_k(d$thermal_diffusivity_cm2_s),
        sub("^(.)", "\\L\\1", diffusivity_source_text(d), perl = TRUE)
      ))
    })

    output$starting_wound <- shiny::renderUI({
      width <- starting_wound_mm(current()$settings)
      if (is.null(width)) return(NULL)
      shiny::div(
        style = "background: #f5f7f9; padding: 8px 12px; border-radius: 4px; margin: 8px 0 12px 0;",
        shiny::strong(sprintf("Starting wound width: %.2f mm", width))
      )
    })

    output$derived <- shiny::renderUI({
      d <- derived()
      if (is.null(d)) return(help_text("Correct the settings to see the values calculated from them."))
      given_k <- identical(d$thermal_diffusivity_source, "given")
      shiny::tagList(
        tree_values_table(d, c(
          "sapwood_area_cm2", "moisture_content_kg_kg", "dry_density_kg_m3",
          "fresh_density_kg_m3", "thermal_diffusivity_cm2_s",
          if (given_k) "sample_diffusivity_cm2_s",
          "thermal_diffusivity_correction_factor", "sap_flux_conversion_factor"
        )),
        help_text(paste0("Thermal diffusivity: ", diffusivity_source_text(d), ".")),
        if (is.null(d$sapwood_area_cm2)) help_text(
          "Enter the DBH, the bark thickness at DBH and the sapwood thickness to calculate the sapwood area."
        ) else help_text(
          "The sapwood area is the ring between the cambium (half the DBH less the bark at DBH)",
          "and the heartwood, one sapwood thickness further in."
        ),
        if (is.null(d$sap_flux_conversion_factor)) help_text(
          "Fill in the wood sample to calculate the sap flux conversion factor."
        )
      )
    })

    output$settings_note <- shiny::renderUI(settings_note(current()))

    output$download <- shiny::downloadHandler(
      filename = function() settings_file_name(input$filename, "tree.yaml"),
      content = function(file) {
        settings <- current()$settings
        if (is.null(settings)) {
          notify("There are no usable tree settings to download.", "warning")
          return(invisible(NULL))
        }
        write_settings_file(add_tree_details(settings_as_list(settings), tree_id(), site()),
                            file, "Tree")
      }
    )

    mod_probe_diagram_server("diagram", probe = probe,
                             tree = shiny::reactive(current()$settings))

    current
  })
}
