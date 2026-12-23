# Probe settings page.
#
# Probe settings come from a preset, a probe file, the logger file or hand
# entry, and can be changed on the page alongside the probe diagram.

#' Editable probe settings
#'
#' @return Data frame with columns `id` (the setting's name in a probe file),
#'   `section` (`NA`: probe settings have none), `label` and `type` (`"num"` or
#'   `"text"`).
#' @keywords internal
#' @noRd
probe_fields <- function() {
  labels <- c(
    name = "Name",
    description = "Description",
    manufacturer = "Manufacturer",
    model = "Model",
    upstream_distance_mm = "Upstream needle distance from the heater (mm)",
    downstream_distance_mm = "Downstream needle distance from the heater (mm)",
    spacer_thickness_mm = "Spacer thickness (mm)",
    needle_length_mm = "Needle length (mm)",
    needle_diameter_mm = "Needle diameter (mm)",
    inner_sensor_from_tip_mm = "Inner sensor, distance from the tip (mm)",
    outer_sensor_from_tip_mm = "Outer sensor, distance from the tip (mm)",
    heat_pulse_duration_s = "Heat pulse duration (s)"
  )
  data.frame(id = names(labels), section = NA_character_, label = unname(labels),
             type = c(rep("text", 4), rep("num", 8)), stringsAsFactors = FALSE)
}

#' Hover help for the probe settings that need explaining
#'
#' @return Named character vector: setting name = help.
#' @keywords internal
#' @noRd
probe_field_help <- function() {
  c(
    spacer_thickness_mm = "The gap between the needle hub and the shaved bark. 0 when the probe is pushed right in. A gap makes each sensor shallower.",
    needle_diameter_mm = "Used to choose the wound coefficients.",
    inner_sensor_from_tip_mm = "The inner sensor is the deeper one, nearest the needle's tip.",
    outer_sensor_from_tip_mm = "The outer sensor is the shallower one, nearest the bark.",
    heat_pulse_duration_s = "How long the heater is on. It sets where the HRM window falls when it is counted from the end of the pulse, and Tmax (Kluitenberg) uses it."
  )
}

#' Lay out one group of probe inputs in two columns
#'
#' @param ns Namespace function.
#' @param heading Group heading text.
#' @param fields Output of `probe_fields()`.
#' @param ids Character vector of field `id` values to include, in order.
#' @param help Optional UI tag shown below the inputs.
#' @return A `tagList`.
#' @keywords internal
#' @noRd
probe_form_group <- function(ns, heading, fields, ids, help = NULL) {
  sub <- fields[match(ids, fields$id), , drop = FALSE]
  inputs <- lapply(seq_len(nrow(sub)), function(i) {
    f <- sub[i, ]
    texts <- probe_field_help()
    label <- if (f$id %in% names(texts)) label_help(f$label, texts[[f$id]]) else f$label
    if (f$type == "num") {
      shiny::numericInput(ns(f$id), label, value = NA)
    } else {
      shiny::textInput(ns(f$id), label)
    }
  })
  half <- ceiling(length(inputs) / 2)
  shiny::tagList(
    shiny::h5(heading),
    shiny::fluidRow(
      shiny::column(6, inputs[seq_len(half)]),
      shiny::column(6, inputs[-seq_len(half)])
    ),
    help
  )
}

#' Wound coefficient note for probe settings
#'
#' @param probe Probe settings, or `NULL`.
#' @return UI, or `NULL` when the probe is covered, or its needle spacing is not
#'   the same on both sides (the coefficients are for symmetrical probes).
#' @keywords internal
#' @noRd
probe_wound_note <- function(probe) {
  up <- probe$upstream_distance_mm
  down <- probe$downstream_distance_mm
  if (is.null(up) || is.null(down) || abs(up - down) > 1e-6) return(NULL)
  wound_coverage_note(tryCatch(sapfluxr::wound_coverage(up, probe$needle_diameter_mm),
                               error = function(e) NULL))
}

#' Probe page UI
#'
#' @param id Module id.
#' @return A `fluidRow` containing the probe settings box and probe diagram.
#' @keywords internal
#' @noRd
mod_probe_ui <- function(id) {
  ns <- shiny::NS(id)
  fields <- probe_fields()
  presets <- sapfluxr::list_presets("probe")
  preset_choices <- stats::setNames(
    presets$name,
    paste0(presets$name, ": ", presets$description)
  )
  default_preset <- if ("symmetrical" %in% presets$name) "symmetrical" else presets$name[1]

  shiny::fluidRow(
    shiny::column(
      5,
      shinydashboard::box(
        width = NULL,
        title = "Probe settings",
        status = "primary",
        solidHeader = TRUE,
        shiny::radioButtons(
          ns("source"),
          "Probe settings from",
          choices = c(
            "A preset" = "preset",
            "A probe file" = "upload",
            "The logger file" = "device",
            "Enter by hand" = "manual"
          ),
          inline = TRUE
        ),
        shiny::conditionalPanel(
          "input.source == 'preset'",
          ns = ns,
          shiny::selectInput(
            ns("preset"),
            NULL,
            choices = preset_choices,
            selected = default_preset
          )
        ),
        shiny::conditionalPanel(
          "input.source == 'upload'",
          ns = ns,
          shiny::fileInput(ns("file"), NULL, accept = c(".yml", ".yaml"))
        ),
        shiny::uiOutput(ns("note")),
        probe_form_group(
          ns, "Description", fields,
          c("name", "description", "manufacturer", "model")
        ),
        probe_form_group(
          ns, "Needle spacing", fields,
          c("upstream_distance_mm", "downstream_distance_mm", "spacer_thickness_mm"),
          help = help_text(
            "Upstream (below) and downstream (above) are distances from the heater needle along the stem."
          )
        ),
        probe_form_group(
          ns, "Needles and sensors", fields,
          c("needle_length_mm", "needle_diameter_mm", "inner_sensor_from_tip_mm",
            "outer_sensor_from_tip_mm", "heat_pulse_duration_s")
        ),
        shiny::uiOutput(ns("wound_note")),
        shiny::uiOutput(ns("settings_note")),
        shiny::hr(),
        shiny::textInput(ns("filename"), "File name", value = "probe.yaml"),
        shiny::downloadButton(ns("download"), "Download probe file")
      )
    ),
    shiny::column(
      7,
      mod_probe_diagram_ui(ns("diagram"))
    )
  )
}

#' Probe page server
#'
#' @param id Module id.
#' @param device_probe Reactive returning a preset name identified from a logger
#'   velocity file, or `NULL`.
#' @param device_pulse_duration Reactive returning the heat pulse duration (s)
#'   recorded by the logger file, or `NULL`. It replaces the preset's value, as
#'   `sapflow()` does; a probe file's own value is kept.
#' @param tree Reactive returning the tree settings (or `NULL`), for the probe
#'   diagram.
#' @return Reactive returning the list from `page_settings()`, or `NULL` when no
#'   probe is chosen.
#' @keywords internal
#' @noRd
mod_probe_server <- function(id,
                             device_probe = shiny::reactive(NULL),
                             device_pulse_duration = shiny::reactive(NULL),
                             tree = shiny::reactive(NULL)) {
  shiny::moduleServer(id, function(input, output, session) {
    fields <- probe_fields()

    # Where the settings come from, kept on the server so a switch made here
    # (the logger names its probe) takes effect without waiting for the browser.
    settings_source <- shiny::reactiveVal("preset")
    shiny::observeEvent(input$source, settings_source(input$source))

    # Switch to the logger's probe when a velocity file names one.
    shiny::observeEvent(device_probe(), {
      if (!is.null(device_probe())) {
        settings_source("device")
        shiny::updateRadioButtons(session, "source", selected = "device")
      }
    })

    # The logger's heat pulse duration replaces a preset's, so the form starts
    # at the value sapflow() will use and an edit keeps it.
    base <- shiny::reactive({
      start <- if (!is.null(device_pulse_duration())) {
        list(heat_pulse_duration_s = device_pulse_duration())
      }
      preset <- function(name) {
        if (is.null(name) || !name %in% sapfluxr::list_presets("probe")$name) return(NULL)
        list(name = name, source = name, preset = name, start = start)
      }
      switch(
        settings_source(),
        preset = preset(input$preset %||% "symmetrical"),
        device = preset(device_probe()),
        upload = {
          file <- input$file
          if (is.null(file)) return(NULL)
          list(name = file$name, source = keep_settings_file(file$datapath, file$name))
        },
        manual = {
          usual <- sapfluxr::load_probe("symmetrical", list(
            name = "Entered by hand", description = NULL, manufacturer = NULL, model = NULL
          ))
          list(name = "Entered by hand", source = settings_as_list(usual), start = start)
        }
      )
    })

    # The settings before any change made here; NULL when they can't be loaded.
    base_settings <- shiny::reactive({
      if (is.null(base())) NULL else page_settings(base(), list(), sapfluxr::load_probe)$settings
    })

    shiny::observeEvent(base_settings(), fill_settings_form(session, base_settings(), fields),
                        ignoreNULL = FALSE)

    current <- shiny::reactive({
      if (is.null(base())) return(NULL)
      probe <- base_settings()
      values <- lapply(stats::setNames(fields$id, fields$id), function(k) input[[k]])
      changes <- if (is.null(probe)) list() else settings_form_changes(probe, values, fields)
      page_settings(base(), changes, sapfluxr::load_probe)
    })

    output$note <- shiny::renderUI({
      d <- device_pulse_duration()
      duration_note <- if (!is.null(d)) {
        help_text(if (identical(settings_source(), "upload")) {
          paste0("The logger file records a ", format(d), " s heat pulse; the probe file's ",
                 "value is used.")
        } else {
          paste0("Heat pulse duration ", format(d), " s, from the logger file.")
        })
      }
      source_note <- if (identical(settings_source(), "device")) {
        if (is.null(base())) {
          shiny::p(class = "warning-message",
                   "The logger file doesn't name a probe. Choose a preset or a probe file.")
        } else {
          help_text(paste0("Using probe preset from the logger file: ", base()$name, "."))
        }
      }
      shiny::tagList(source_note, duration_note)
    })

    # Say straight away when the wound correction has no coefficients for the
    # probe, so they can be made before the analysis reaches that step.
    output$wound_note <- shiny::renderUI(probe_wound_note(current()$settings))

    output$settings_note <- shiny::renderUI(settings_note(current()))

    output$download <- shiny::downloadHandler(
      filename = function() settings_file_name(input$filename, "probe.yaml"),
      content = function(file) {
        settings <- current()$settings
        if (is.null(settings)) {
          notify("There are no usable probe settings to download.", "warning")
          return(invisible(NULL))
        }
        write_settings_file(settings_as_list(settings), file, "Probe")
      }
    )

    mod_probe_diagram_server("diagram", probe = shiny::reactive(current()$settings),
                             tree = tree)

    current
  })
}
