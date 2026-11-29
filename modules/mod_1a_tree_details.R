#' Tree Details Module
#'
#' First page of data input. The site location (latitude and longitude) gives the
#' time zone; the analysis then uses that zone's local standard time for every
#' data source. A tree/wood YAML can be uploaded to fill in the location and the
#' tree measurements in one step.
#'
#' @param id Module ID
#' @param code_tracker Code tracker for the reproducibility script
#' @return A list of reactives:
#'   \item{site_location}{NULL, or list(latitude, longitude, timezone, analysis_tz)}
#'   \item{tree_yaml}{NULL, or the WoodProperties object read from an uploaded YAML}
#'   \item{yaml_name}{NULL, or the file name (or system.file expression) of that YAML}

# UI ----
treeDetailsUI <- function(id) {
  ns <- NS(id)

  tagList(
    fluidRow(
      column(
        width = 5,
        box(
          width = NULL,
          title = "Tree Configuration File",
          status = "primary",
          solidHeader = TRUE,

          p(class = "help-text",
            "Upload a tree/wood YAML to fill in the site location and the tree",
            "measurements together. Or skip this and enter the location below."),
          fileInput(
            ns("yaml_file"),
            label = NULL,
            accept = c(".yml", ".yaml"),
            buttonLabel = "Browse...",
            placeholder = "No YAML selected"
          ),
          tags$div(
            class = "demo-only",
            style = "margin-bottom: 10px;",
            tags$span(class = "help-text", "No file of your own? "),
            actionButton(ns("load_sample"), "Load Sample Tree",
                         icon = icon("flask"), class = "btn-info btn-sm")
          ),
          uiOutput(ns("yaml_summary"))
        ),

        box(
          width = NULL,
          title = "Site Location",
          status = "primary",
          solidHeader = TRUE,

          p(class = "help-text",
            "The location sets the time zone used for every data source.",
            "Click the map, or type coordinates."),
          fluidRow(
            column(6, numericInput(ns("latitude"), "Latitude (°N):",
                                   value = NULL, min = -90, max = 90, step = 0.0001)),
            column(6, numericInput(ns("longitude"), "Longitude (°E):",
                                   value = NULL, min = -180, max = 180, step = 0.0001))
          ),
          selectizeInput(
            ns("timezone"), "Time zone (detected from the location):",
            choices = c("(not set)" = "", OlsonNames()), selected = "",
            options = list(placeholder = "Search time zones...")
          ),
          actionButton(ns("apply_location"), "Use This Location",
                       icon = icon("map-marker"), class = "btn-success",
                       style = "width: 100%;"),
          uiOutput(ns("location_status"))
        )
      ),
      column(
        width = 7,
        box(
          width = NULL,
          title = "Map",
          status = "info",
          solidHeader = TRUE,
          leaflet::leafletOutput(ns("map"), height = "520px")
        )
      )
    )
  )
}

# Server ----
treeDetailsServer <- function(id, code_tracker = TRUE) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    site_location <- reactiveVal(NULL)
    tree_yaml <- reactiveVal(NULL)
    yaml_name <- reactiveVal(NULL)

    # ---- Map ---------------------------------------------------------------
    output$map <- leaflet::renderLeaflet({
      leaflet::leaflet() %>%
        leaflet::addTiles() %>%
        leaflet::setView(lng = 133, lat = -25, zoom = 4)
    })

    observeEvent(input$map_click, {
      click <- input$map_click
      updateNumericInput(session, "latitude", value = round(max(-90, min(90, click$lat)), 4L))
      updateNumericInput(session, "longitude", value = round(wrap_longitude(click$lng), 4L))
    })

    # Coordinates change: detect the IANA zone and move the marker
    observe({
      lat <- input$latitude
      lng <- input$longitude
      req(!is.null(lat), !is.na(lat), !is.null(lng), !is.na(lng))

      if (requireNamespace("lutz", quietly = TRUE)) {
        detected <- tryCatch(
          lutz::tz_lookup_coords(lat, lng, method = "fast", warn = FALSE),
          error = function(e) NULL
        )
        if (!is.null(detected) && nzchar(detected) && detected %in% OlsonNames()) {
          updateSelectizeInput(session, "timezone", selected = detected)
        }
      }

      leaflet::leafletProxy("map", session) %>%
        leaflet::clearMarkers() %>%
        leaflet::addMarkers(lng = lng, lat = lat) %>%
        leaflet::setView(lng = lng, lat = lat, zoom = 8L)
    })

    # ---- Commit a location -------------------------------------------------
    alert <- function(title, text, type = "warning") {
      shinyWidgets::sendSweetAlert(session, title = title, text = text, type = type)
    }

    # Validates, derives the analysis (local standard time) zone and stores it.
    commit_location <- function(lat, lon, tz) {
      if (is.null(lat) || is.null(lon) || is.na(lat) || is.na(lon)) {
        alert("Missing Values", "Please enter both latitude and longitude.")
        return(invisible(FALSE))
      }
      if (abs(lat) > 90 || abs(lon) > 180) {
        alert("Invalid Coordinates",
              "Latitude must be -90 to 90 and longitude -180 to 180.", "error")
        return(invisible(FALSE))
      }
      if (is.null(tz) || is.na(tz) || !nzchar(tz) || !tz %in% OlsonNames()) {
        alert("Time Zone Needed",
              "No time zone was detected for this location. Please choose one.")
        return(invisible(FALSE))
      }

      note <- NULL
      analysis_tz <- withCallingHandlers(
        sapfluxr::site_standard_tz(tz),
        warning = function(w) {
          note <<- conditionMessage(w)
          invokeRestart("muffleWarning")
        }
      )
      site_location(list(latitude = lat, longitude = lon, timezone = tz,
                         analysis_tz = analysis_tz, note = note))

      if (!isTRUE(code_tracker)) {
        code_tracker$add_step(
          step_name = "Set Site Location",
          code = sprintf(paste0(
            "# The site location sets the analysis time zone: local standard time\n",
            "# (fixed offset, no daylight saving), used for every data source\n",
            "site_location <- list(latitude = %s, longitude = %s, timezone = \"%s\")\n",
            "analysis_tz <- sapfluxr::site_standard_tz(site_location$timezone)"),
            format(lat), format(lon), tz),
          description = sprintf("Site %.4f, %.4f (%s); analysis zone %s", lat, lon, tz, analysis_tz)
        )
      }
      invisible(TRUE)
    }

    observeEvent(input$apply_location, {
      commit_location(input$latitude, input$longitude, input$timezone)
    })

    # ---- YAML --------------------------------------------------------------
    load_yaml <- function(path, name, code_expr) {
      cfg <- tryCatch(
        sapfluxr::load_wood_properties(path),
        error = function(e) {
          alert("Could Not Read YAML", e$message, "error")
          NULL
        }
      )
      if (is.null(cfg)) return(invisible(NULL))

      tree_yaml(cfg)
      yaml_name(list(name = name, code = code_expr))

      loc <- cfg$site_location
      if (!is.null(loc$latitude) && !is.null(loc$longitude)) {
        tz <- loc$timezone
        if ((is.null(tz) || !nzchar(tz)) && requireNamespace("lutz", quietly = TRUE)) {
          tz <- tryCatch(lutz::tz_lookup_coords(loc$latitude, loc$longitude,
                                                method = "fast", warn = FALSE),
                         error = function(e) NULL)
        }
        updateNumericInput(session, "latitude", value = loc$latitude)
        updateNumericInput(session, "longitude", value = loc$longitude)
        if (!is.null(tz) && nzchar(tz)) updateSelectizeInput(session, "timezone", selected = tz)
        commit_location(loc$latitude, loc$longitude, tz)
      } else {
        showNotification(
          "That YAML has no site location. Enter the coordinates below.",
          type = "warning", duration = 8)
      }
    }

    observeEvent(input$yaml_file, {
      req(input$yaml_file)
      load_yaml(input$yaml_file$datapath, input$yaml_file$name,
                sprintf("\"%s\"", input$yaml_file$name))
    })

    observeEvent(input$load_sample, {
      path <- system.file("extdata", "Sample_Wood_Config.yml", package = "sapfluxr")
      if (!nzchar(path)) {
        alert("Sample Not Found", "Is a current version of sapfluxr installed?", "error")
        return()
      }
      load_yaml(path, "Sample_Wood_Config.yml",
                "system.file(\"extdata\", \"Sample_Wood_Config.yml\", package = \"sapfluxr\")")
    })

    output$yaml_summary <- renderUI({
      cfg <- tree_yaml()
      req(cfg)
      tm <- cfg$tree_measurements
      val <- function(x) if (is.null(x) || is.na(x)) "not set" else format(x)
      div(
        style = "margin-top: 5px; padding: 8px 12px; background: #dff0d8; border-radius: 4px; color: #3c763d;",
        icon("check-circle"), strong(" ", yaml_name()$name),
        tags$ul(
          style = "margin: 5px 0 0 0; padding-left: 18px;",
          tags$li("Configuration: ", cfg$config_name),
          tags$li(sprintf("DBH %s cm, sapwood %s cm, bark %s cm (probe site %s cm)",
                          val(tm$dbh), val(tm$sapwood_thickness),
                          val(tm$bark_thickness_dbh), val(tm$bark_thickness_probe)))
        ),
        p(style = "margin: 5px 0 0 0;",
          "These are used on the Configuration page (choose ",
          em("From Tree Details"), ").")
      )
    })

    # ---- Status ------------------------------------------------------------
    output$location_status <- renderUI({
      loc <- site_location()
      if (is.null(loc)) {
        return(div(
          style = "margin-top: 10px; padding: 8px 12px; background: #fcf8e3; border-radius: 4px; color: #8a6d3b;",
          icon("info-circle"),
          " No location set. Data will be used with the time labels they were",
          " read with, and the clock alignment tools are unavailable."
        ))
      }
      div(
        style = "margin-top: 10px; padding: 8px 12px; background: #dff0d8; border-radius: 4px; color: #3c763d;",
        icon("check-circle"),
        sprintf(" %.4f°N, %.4f°E — %s", loc$latitude, loc$longitude, loc$timezone),
        tags$br(),
        sprintf("Analysis time: %s (%s, local standard time, no daylight saving)",
                loc$analysis_tz,
                sapfluxr::format_utc_offset(sapfluxr::standard_utc_offset(loc$analysis_tz))),
        if (!is.null(loc$note)) {
          div(style = "margin-top: 6px; color: #8a6d3b;", icon("exclamation-triangle"), " ", loc$note)
        }
      )
    })

    list(site_location = site_location, tree_yaml = tree_yaml, yaml_name = yaml_name)
  })
}
