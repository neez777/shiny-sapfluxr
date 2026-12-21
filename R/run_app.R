#' Run the sapfluxr app
#'
#' Opens the interactive interface to \pkg{sapfluxr}: import heat pulse,
#' weather and other logger data, configure the probe and wood, run each
#' processing step, and export the analysis as a reproducible R script.
#'
#' @param ... Passed to `shiny::shinyApp()` `options`, for example
#'   `launch.browser = TRUE` or `port = 3838`.
#' @return A `shiny.appobj`.
#' @export
#' @examples
#' if (interactive()) run_app()
run_app <- function(...) {
  options(shiny.maxRequestSize = 1024^3)
  shiny::addResourcePath("www", system.file("app", "www", package = "shinysapfluxr"))
  shiny::shinyApp(ui = app_ui(), server = app_server, options = list(...))
}

#' Sidebar tabs and the steps whose completion ticks them
#'
#' @return Named character vector: tab name to step name.
#' @keywords internal
#' @noRd
tab_steps <- function() {
  c(velocity = "calc_velocity", quality = "flag_quality",
    zero_flow = "find_zero_flow", spacing = "correct_spacing",
    wound = "correct_wound", calibration = "calibrate_methods",
    sdma = "apply_sdma", water_use = "aggregate_flux")
}

#' App theme
#'
#' @return A fresh theme.
#' @keywords internal
#' @noRd
app_theme <- function() {
  fresh::create_theme(
    fresh::adminlte_color(light_blue = "#6C757D", aqua = "#6C757D",
                          green = "#a0af6f", red = "#DC3545", yellow = "#78909c"),
    fresh::adminlte_sidebar(width = "250px", dark_bg = "#263238",
                            dark_hover_bg = "#37474f", dark_color = "#E4E6EB"),
    fresh::adminlte_global(content_bg = "#F8F9FA", box_bg = "#E4E6EB",
                           info_box_bg = "#ffffff")
  )
}

#' App user interface
#'
#' @return A UI definition.
#' @keywords internal
#' @noRd
app_ui <- function() {
  sd <- shinydashboard::menuSubItem
  sidebar <- shinydashboard::dashboardSidebar(
    width = 250,
    shinydashboard::sidebarMenu(
      id = "sidebar",
      shinydashboard::menuItem(
        "Data input", icon = shiny::icon("upload"), startExpanded = TRUE,
        sd("Site", tabName = "site", icon = shiny::icon("map-marker-alt")),
        sd("Heat pulse data", tabName = "heat_pulse", icon = shiny::icon("heartbeat")),
        sd("Weather", tabName = "weather", icon = shiny::icon("cloud-sun")),
        sd("Dendrometer", tabName = "dendrometer", icon = shiny::icon("ruler-vertical")),
        sd("Soil moisture", tabName = "soil_moisture", icon = shiny::icon("water")),
        sd("Trim days", tabName = "trim", icon = shiny::icon("cut"))
      ),
      shinydashboard::menuItem(
        "Setup", icon = shiny::icon("cog"), startExpanded = TRUE,
        sd("Probe", tabName = "probe", icon = shiny::icon("thermometer-half")),
        sd("Wood and tree", tabName = "wood", icon = shiny::icon("tree"))
      ),
      shinydashboard::menuItem(
        "Processing", icon = shiny::icon("stream"), startExpanded = TRUE,
        sd("Velocity", tabName = "velocity", icon = shiny::icon("calculator")),
        sd("Quality", tabName = "quality", icon = shiny::icon("flag")),
        sd("Zero flow detection", tabName = "zero_flow", icon = shiny::icon("moon")),
        sd("Spacing correction", tabName = "spacing", icon = shiny::icon("ruler-horizontal")),
        sd("Wound correction", tabName = "wound", icon = shiny::icon("band-aid")),
        sd("Calibration", tabName = "calibration", icon = shiny::icon("balance-scale")),
        sd("sDMA", tabName = "sdma", icon = shiny::icon("exchange-alt")),
        sd("Water use", tabName = "water_use", icon = shiny::icon("tint"))
      ),
      shinydashboard::menuItem("Explore", tabName = "explore", icon = shiny::icon("chart-line")),
      shinydashboard::menuItem("Script & export", tabName = "export", icon = shiny::icon("code")),
      shinydashboard::menuItem("User guide", href = "www/guide.html", newtab = TRUE,
                               icon = shiny::icon("book")),
      shiny::tags$li(shiny::actionLink("start_over", "Start over", icon = shiny::icon("redo")))
    ),
    shiny::div(
      style = "padding: 0 15px 15px 15px; font-size: 0.8em; color: #999;",
      shiny::p(shiny::strong("shinysapfluxr "), as.character(utils::packageVersion("shinysapfluxr"))),
      shiny::p(shiny::strong("sapfluxr "), getNamespaceVersion("sapfluxr")),
      shiny::p(shiny::a("Report issues", href = "https://github.com/neez777/sapfluxr/issues",
                        target = "_blank"))
    ),
    logo_footer()
  )

  page <- function(tab, title, ...) {
    shinydashboard::tabItem(tabName = tab, shiny::h2(title), ...)
  }

  body <- shinydashboard::dashboardBody(
    fresh::use_theme(app_theme()),
    shiny::tags$head(
      shiny::tags$link(rel = "stylesheet", type = "text/css", href = "www/custom.css"),
      shiny::tags$link(rel = "icon", type = "image/png", href = "www/sapfluxr.png"),
      background_style(),
      shiny::tags$script(src = "www/app.js")
    ),
    shiny::uiOutput("analysis_banner"),
    shinydashboard::tabItems(
      page("site", "Site", mod_site_ui("site")),
      page("heat_pulse", "Heat pulse data", mod_import_ui("heat_pulse", "heat_pulse")),
      page("weather", "Weather", mod_import_ui("weather", "weather")),
      page("dendrometer", "Dendrometer",
           help_text("Stem radius records can be used to find zero-flow nights."),
           mod_import_ui("dendrometer", "dendrometer")),
      page("soil_moisture", "Soil moisture",
           help_text("Soil moisture records can be used to find zero-flow nights."),
           mod_import_ui("soil_moisture", "soil_moisture")),
      page("trim", "Trim days", mod_trim_ui("trim")),
      page("probe", "Probe", mod_probe_ui("probe")),
      page("wood", "Wood and tree", mod_wood_ui("wood")),
      page("velocity", "Velocity", mod_velocity_ui("velocity")),
      page("quality", "Quality", mod_quality_ui("quality")),
      page("zero_flow", "Zero flow detection", mod_zero_flow_ui("zero_flow")),
      page("spacing", "Spacing correction", mod_spacing_ui("spacing")),
      page("wound", "Wound correction", mod_wound_ui("wound")),
      page("calibration", "Calibration", mod_calibration_ui("calibration")),
      page("sdma", "sDMA", mod_sdma_ui("sdma")),
      page("water_use", "Water use", mod_flux_ui("water_use")),
      page("explore", "Explore", mod_explore_ui("explore")),
      page("export", "Script & export", mod_export_ui("export"))
    )
  )

  shiny::tagList(
    shinydashboard::dashboardPage(
      shinydashboard::dashboardHeader(
        title = "sapfluxr", titleWidth = 250,
        # Demo mode (top right): shows the example-data buttons and turns the
        # header amber (body.demo-mode rules in custom.css).
        shiny::tags$li(
          class = "dropdown demo-switch",
          shiny::checkboxInput("demo_mode", "Demo mode (example data)", value = FALSE)
        )
      ),
      sidebar,
      body,
      title = "sapfluxr"
    )
  )
}

#' Package logos under the sidebar menu
#'
#' @return A tag.
#' @keywords internal
#' @noRd
logo_footer <- function() {
  logo <- function(href, src) {
    shiny::tags$a(href = href, target = "_blank",
                  shiny::tags$img(src = src, height = "60px", style = "margin: 5px;"))
  }
  shiny::tags$footer(
    id = "fixed-logo-footer",
    shiny::div(style = "padding: 5px; text-align: center;",
               logo("https://github.com/neez777/sapfluxr", "www/sapfluxr.png"),
               logo("https://github.com/neez777/shiny-sapfluxr", "www/shiny_sapfluxr.png"))
  )
}

#' Faint tree image in the bottom-right corner of every page
#'
#' Written inline rather than in custom.css so the image path resolves the
#' same way behind a reverse proxy.
#'
#' @return A style tag.
#' @keywords internal
#' @noRd
background_style <- function() {
  shiny::tags$style(shiny::HTML(
    ".content-wrapper { position: relative; z-index: 0; }
     .content-wrapper::before {
       content: \"\"; position: fixed; bottom: 0; right: 0;
       width: 702px; height: 473px;
       background-image: url('www/sapfluxr_bg.png');
       background-repeat: no-repeat; background-position: bottom right;
       background-size: contain; opacity: 0.10; z-index: 0; pointer-events: none;
     }"
  ))
}

#' App server
#'
#' @param input,output,session Shiny server arguments.
#' @return `NULL`.
#' @keywords internal
#' @noRd
app_server <- function(input, output, session) {
  project <- shiny::reactiveVal(NULL)
  status <- shiny::reactive(analysis_status(project()))
  demo <- shiny::reactive(isTRUE(input$demo_mode))

  # Data input --------------------------------------------------------------
  site <- mod_site_server("site", demo = demo)
  heat_pulse <- mod_import_server("heat_pulse", "heat_pulse", site = site$site, demo = demo)
  weather <- mod_import_server("weather", "weather", site = site$site, demo = demo)
  dendro <- mod_import_server("dendrometer", "dendrometer", site = site$site, demo = demo)
  soil <- mod_import_server("soil_moisture", "soil_moisture", site = site$site, demo = demo)

  sources <- shiny::reactive({
    hp <- heat_pulse()
    list(
      heat_pulse = if (!is.null(hp)) hp$data,
      weather = weather()$data,
      dendrometer = dendro()$data,
      soil_moisture = soil()$data
    )
  })
  trimmed <- mod_trim_server("trim", sources = sources, site = site$site)

  inputs <- shiny::reactive({
    t <- trimmed()
    hp <- heat_pulse()
    list(
      kind = if (is.null(hp)) NULL else hp$kind,
      data = t$heat_pulse,
      device_probe = if (!is.null(hp)) hp$device_probe,
      weather = t$weather,
      series = combine_series(list(t$dendrometer, t$soil_moisture)),
      days = attr(t, "days")
    )
  })

  # The probe page draws the probe in the tree from the wood page's settings,
  # and the wood page draws it from the probe page's settings.
  probe <- mod_probe_server(
    "probe",
    device_probe = shiny::reactive({
      hp <- heat_pulse()
      if (is.null(hp)) NULL else hp$device_probe
    }),
    device_pulse_duration = shiny::reactive({
      hp <- heat_pulse()
      if (is.null(hp)) NULL else hp$device_pulse_duration
    }),
    wood_cfg = shiny::reactive({
      w <- wood()
      if (is.null(w)) NULL else w$cfg
    })
  )
  wood <- mod_wood_server(
    "wood", tree_yaml = site$tree_yaml, site = site$site, tree_id = site$tree_id,
    probe_cfg = shiny::reactive({
      p <- probe()
      if (is.null(p)) NULL else p$cfg
    })
  )
  # The analysis is built from all of the above; there is no page for it.
  analysis <- analysis_manager(input, output, session, inputs = inputs, site = site$site,
                               tree_id = site$tree_id, probe = probe, wood = wood,
                               project = project)

  # Processing ----------------------------------------------------------------
  mod_velocity_server("velocity", project = project, status = status)
  mod_quality_server("quality", project = project, status = status)
  mod_zero_flow_server("zero_flow", project = project, status = status)
  mod_spacing_server("spacing", project = project, status = status)
  mod_wound_server("wound", project = project, status = status)
  mod_calibration_server("calibration", project = project, status = status)
  mod_sdma_server("sdma", project = project, status = status)
  mod_flux_server("water_use", project = project, status = status)
  mod_explore_server("explore", project = project)
  mod_export_server("export", project = project, status = status)

  # Sidebar ticks -------------------------------------------------------------
  shiny::observe({
    st <- status()
    done <- if (is.null(st)) character() else st$step[st$done]
    ticks <- c(
      site = !is.null(site$site()),
      heat_pulse = !is.null(heat_pulse()),
      weather = !is.null(weather()),
      dendrometer = !is.null(dendro()),
      soil_moisture = !is.null(soil()),
      trim = !is.null(attr(trimmed(), "days")),
      probe = !is.null(probe()),
      wood = !is.null(wood()),
      vapply(tab_steps(), function(s) s %in% done, logical(1))
    )
    # Logger velocities need no calculating.
    if (identical(project()$capabilities$input_type, "velocity")) ticks[["velocity"]] <- TRUE
    ticks <- as.list(ticks)
    # Pages that do not apply (one velocity method) are marked, not ticked.
    for (tab in skipped_tabs(project())) ticks[[tab]] <- "skip"
    session$sendCustomMessage("stage-ticks", ticks)
  })

  # Demo mode and start over -------------------------------------------------
  shiny::observe({
    session$sendCustomMessage("demo-mode", demo())
  })
  shiny::observeEvent(input$start_over, {
    shiny::showModal(shiny::modalDialog(
      title = "Start over?",
      "This clears all loaded data and every step of the analysis.",
      footer = shiny::tagList(
        shiny::modalButton("Cancel"),
        shiny::actionButton("start_over_confirm", "Start over", class = "btn-danger")
      )
    ))
  })
  shiny::observeEvent(input$start_over_confirm, {
    session$reload()
  })

  invisible(NULL)
}
