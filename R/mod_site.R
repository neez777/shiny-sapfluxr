#' Site page UI
#'
#' The site location gives the analysis time zone: the local standard time of
#' the site (no daylight saving), used for every data source. An optional
#' tree file fills in the name, the location and the Tree page. The tree name
#' is used in the analysis, its file names and the exported script.
#'
#' @param id Module id.
#' @return UI.
#' @keywords internal
#' @noRd
mod_site_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::fluidRow(
    shiny::column(
      5,
      shinydashboard::box(
        width = NULL, title = "Tree",
        status = "primary", solidHeader = TRUE,
        shiny::textInput(ns("tree_id"), "Tree name", value = "tree"),
        help_text("The name is used for the analysis, its files and the script."),
        shiny::tags$label("Tree file (optional)"),
        help_text("A tree file (YAML) fills in the name and location here and the settings",
                  "on the Tree page. Or skip this and set the location below."),
        shiny::fileInput(ns("tree_file"), NULL, accept = c(".yml", ".yaml"),
                         placeholder = "No file selected"),
        shiny::div(class = "demo-only", style = "margin-bottom: 10px;",
                   shiny::actionButton(ns("load_example"), "Load the example tree",
                                       icon = shiny::icon("flask"), class = "btn-info btn-sm")),
        shiny::uiOutput(ns("tree_summary"))
      ),
      shinydashboard::box(
        width = NULL, title = "Site location", status = "primary", solidHeader = TRUE,
        help_text("The location sets the time zone used for every data source.",
                  "Click the map or type the coordinates."),
        shiny::fluidRow(
          shiny::column(6, shiny::numericInput(ns("latitude"), "Latitude (decimal degrees, south negative)",
                                               value = NA, min = -90, max = 90, step = 0.0001)),
          shiny::column(6, shiny::numericInput(ns("longitude"), "Longitude (decimal degrees, east positive)",
                                               value = NA, min = -180, max = 180, step = 0.0001))
        ),
        shiny::selectizeInput(ns("timezone"), "Time zone",
                              choices = c("(not set)" = "", OlsonNames()), selected = "",
                              options = list(placeholder = "Search time zones")),
        shiny::actionButton(ns("apply"), "Use this location", icon = shiny::icon("map-marker-alt"),
                            class = "btn-success", style = "width: 100%;"),
        shiny::uiOutput(ns("status"))
      )
    ),
    shiny::column(
      7,
      shinydashboard::box(width = NULL, title = "Map", status = "info", solidHeader = TRUE,
                          leaflet::leafletOutput(ns("map"), height = "520px"))
    )
  )
}

#' Site page server
#'
#' @param id Module id.
#' @param demo Reactive: demo mode on.
#' @return List of reactives: `site` (`NULL` or list with `latitude`,
#'   `longitude`, `timezone` and `tz`, the analysis zone), `tree_file` (`NULL` or
#'   list with `path`, the copy in the session folder, `name` and `settings`)
#'   and `tree_id` (the tree name).
#' @keywords internal
#' @noRd
mod_site_server <- function(id, demo = shiny::reactive(FALSE)) {
  shiny::moduleServer(id, function(input, output, session) {
    site <- shiny::reactiveVal(NULL)
    tree_file <- shiny::reactiveVal(NULL)

    output$map <- leaflet::renderLeaflet({
      leaflet::setView(leaflet::addTiles(leaflet::leaflet()), lng = 133, lat = -25, zoom = 4)
    })

    shiny::observeEvent(input$map_click, {
      click <- input$map_click
      lng <- ((click$lng + 180) %% 360) - 180
      shiny::updateNumericInput(session, "latitude", value = round(click$lat, 4))
      shiny::updateNumericInput(session, "longitude", value = round(lng, 4))
    })

    # Coordinates change: look up the zone and move the marker.
    shiny::observe({
      lat <- input$latitude
      lng <- input$longitude
      shiny::req(!is.null(lat), !is.na(lat), !is.null(lng), !is.na(lng))
      zone <- lookup_zone(lat, lng)
      if (!is.null(zone)) shiny::updateSelectizeInput(session, "timezone", selected = zone)
      leaflet::setView(
        leaflet::addMarkers(leaflet::clearMarkers(leaflet::leafletProxy("map", session)),
                            lng = lng, lat = lat),
        lng = lng, lat = lat, zoom = 8
      )
    })

    commit <- function(lat, lng, zone) {
      if (is.null(lat) || is.null(lng) || is.na(lat) || is.na(lng)) {
        notify("Enter both latitude and longitude.", "warning")
        return(invisible(FALSE))
      }
      if (abs(lat) > 90 || abs(lng) > 180) {
        notify("Latitude must be between -90 and 90, and longitude between -180 and 180.", "error")
        return(invisible(FALSE))
      }
      if (is.null(zone) || !nzchar(zone) || !zone %in% OlsonNames()) {
        notify("No time zone was found for this location. Choose one from the list.", "warning")
        return(invisible(FALSE))
      }
      result <- capture_conditions(function() sapfluxr::site_standard_tz(zone))
      if (!report_conditions(result)) return(invisible(FALSE))
      site(list(latitude = lat, longitude = lng, timezone = zone, tz = result$value))
      invisible(TRUE)
    }

    shiny::observeEvent(input$apply, commit(input$latitude, input$longitude, input$timezone))

    use_tree_file <- function(path, name) {
      path <- keep_settings_file(path, name)
      result <- capture_conditions(function() sapfluxr::load_tree(path))
      if (!report_conditions(result)) return(invisible(NULL))
      settings <- result$value
      tree_file(list(path = path, name = name, settings = settings))
      if (!is.null(settings$tree$id)) {
        shiny::updateTextInput(session, "tree_id", value = settings$tree$id)
      }
      loc <- settings$site
      if (!is.null(loc$latitude) && !is.null(loc$longitude)) {
        zone <- loc$timezone %||% lookup_zone(loc$latitude, loc$longitude)
        shiny::updateNumericInput(session, "latitude", value = loc$latitude)
        shiny::updateNumericInput(session, "longitude", value = loc$longitude)
        if (!is.null(zone)) shiny::updateSelectizeInput(session, "timezone", selected = zone)
        commit(loc$latitude, loc$longitude, zone)
      } else {
        notify("That tree file has no site location. Set the location below.", "warning")
      }
    }

    shiny::observeEvent(input$tree_file, {
      use_tree_file(input$tree_file$datapath, input$tree_file$name)
    })
    shiny::observeEvent(input$load_example, {
      use_tree_file(example_file_path("Sample_Tree.yaml"), "Sample_Tree.yaml")
    })

    output$tree_summary <- shiny::renderUI({
      file <- tree_file()
      shiny::req(file)
      size <- file$settings$tree
      val <- function(v) if (is.null(v)) "not set" else paste(format(v), "cm")
      shiny::div(
        class = "derived-info",
        shiny::icon("check-circle"), shiny::strong(" ", file$name),
        shiny::tags$ul(
          if (!is.null(file$settings$description)) shiny::tags$li(file$settings$description),
          if (!is.null(size$species)) shiny::tags$li(shiny::tags$em(size$species)),
          shiny::tags$li(sprintf("DBH %s, sapwood %s, bark %s (%s at the probe)",
                                 val(size$dbh_cm), val(size$sapwood_thickness_cm),
                                 val(size$bark_at_dbh_cm), val(size$bark_at_probe_cm)))
        ),
        "Its settings are used on the Tree page."
      )
    })

    output$status <- shiny::renderUI({
      loc <- site()
      if (is.null(loc)) {
        return(shiny::div(
          style = "margin-top: 10px; padding: 8px 12px; background: #fcf8e3; border-radius: 4px; color: #8a6d3b;",
          shiny::icon("info-circle"),
          " No location set. Data keep the time labels they were read with, and the clock checks are unavailable."
        ))
      }
      shiny::div(
        style = "margin-top: 10px; padding: 8px 12px; background: #dff0d8; border-radius: 4px; color: #3c763d;",
        shiny::icon("check-circle"),
        sprintf(" %.4f, %.4f (%s)", loc$latitude, loc$longitude, loc$timezone), shiny::tags$br(),
        sprintf("Analysis time: %s, %s (local standard time, no daylight saving)",
                loc$tz, utc_offset_label(zone_offset_hours(loc$tz)))
      )
    })

    tree_id <- shiny::reactive(text_or_null(input$tree_id) %||% "tree")

    list(site = site, tree_file = tree_file, tree_id = tree_id)
  })
}

#' Time zone at a location
#'
#' @param lat,lng Coordinates in decimal degrees.
#' @return IANA zone name, or `NULL` when it can't be found (or lutz is not
#'   installed).
#' @keywords internal
#' @noRd
lookup_zone <- function(lat, lng) {
  if (!requireNamespace("lutz", quietly = TRUE)) return(NULL)
  zone <- tryCatch(lutz::tz_lookup_coords(lat, lng, method = "fast", warn = FALSE),
                   error = function(e) NULL)
  if (is.null(zone) || is.na(zone) || !zone %in% OlsonNames()) NULL else zone
}
