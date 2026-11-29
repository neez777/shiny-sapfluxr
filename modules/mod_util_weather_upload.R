#' Weather Data Upload Module
#'
#' Imports a weather file, takes vapour pressure deficit (VPD) from the file when
#' it has a VPD column (otherwise offers to calculate it from temperature and
#' humidity), and lets the user check and align the logger clock. No data are
#' trimmed here: the days used are chosen on the Data Trimming page.
#'
#' @param id Module ID
#' @param code_tracker Code tracker for the reproducibility script
#' @param site_location Reactive: NULL or list(latitude, longitude, timezone, analysis_tz)
#' @param trim_days Reactive: NULL, or the local days to keep (from Data Trimming)
#' @return List of reactives: weather_data (aligned, trimmed), weather_vpd (the same
#'   with vpd_kpa, or NULL), daily_vpd, aligned (aligned, not trimmed) and offset.

# UI ----
weatherUploadUI <- function(id) {
  ns <- NS(id)

  tagList(
    fluidRow(
      column(
        width = 5,
        box(
          width = NULL,
          title = "Upload Weather Data",
          status = "primary",
          solidHeader = TRUE,
        div(
          class = "file-upload-area",
          fileInput(
            ns("file"),
            label = NULL,
            accept = c(".csv", ".txt"),
            buttonLabel = "Browse...",
            placeholder = "No file selected"
          ),
          p(class = "help-text",
            "CSV with a datetime column and either VPD, or temperature and relative humidity"),
          tags$div(
            class = "demo-only",
            style = "margin-top: 10px;",
            tags$span(class = "help-text", "No data of your own? "),
            actionButton(
              ns("load_example"),
              label = "Load Example Weather",
              icon = icon("flask"),
              class = "btn-info btn-sm"
            )
          )
        ),

        # Column specification (optional)
        div(
          id = ns("col_spec_section"),
          style = "display: none;",
          h5("Column Specification (Optional)"),
          p(class = "text-muted", "Select the correct columns from the dropdowns below."),
          fluidRow(
            column(6, selectInput(ns("datetime_col"), "Datetime Column:", choices = character(0))),
            column(6, selectInput(ns("vpd_col"), "VPD Column (optional):", choices = character(0)))
          ),
          fluidRow(
            column(6, selectInput(ns("temp_col"), "Temperature Column:", choices = character(0))),
            column(6, selectInput(ns("rh_col"), "Humidity Column:", choices = character(0)))
          ),
          fluidRow(
            column(6, selectInput(ns("pressure_col"), "Pressure Column (optional):",
                                  choices = character(0)))
          ),
          actionButton(ns("reprocess"), "Update Column Mapping", icon = icon("sync"))
        ),

        uiOutput(ns("upload_status"))
        )
      ),
      column(
        width = 7,
        conditionalPanel(
          condition = "output.weather_loaded",
          ns = ns,
          box(
            width = NULL,
            title = "Vapour Pressure Deficit",
            status = "primary",
            solidHeader = TRUE,
            uiOutput(ns("vpd_options"))
          )
        ),
        uiOutput(ns("vpd_status"))
      )
    ),

    fluidRow(
      box(
        width = 12,
        title = "Clock Alignment",
        status = "success",
        solidHeader = TRUE,
        collapsible = TRUE,

        p(class = "help-text",
          "Check what the weather station's clock reads. The daily peak of",
          "temperature or VPD should follow solar noon (dashed line) by a few hours."),
        clockAlignmentUI(ns("align"))
      )
    )
  )
}

# Server ----
weatherUploadServer <- function(id, code_tracker = TRUE,
                                site_location = reactive(NULL),
                                trim_days = reactive(NULL),
                                trim_tz = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Quote a column name for code generation, or "NULL" when unset (auto-detected).
    quote_col <- function(x) {
      if (is.null(x) || !nzchar(x)) "NULL" else sprintf('"%s"', x)
    }

    rv <- reactiveValues(
      weather_raw = NULL,     # as read (may include vpd_kpa from the file)
      calc_requested = FALSE, # user asked to calculate VPD from temperature and RH
      file_uploaded = FALSE,
      path = NULL, display_name = NULL, code_path = NULL
    )

    read_with_mapping <- function(path, use_mapping) {
      pick <- function(x) if (use_mapping && nzchar(x %||% "")) x else NULL
      sapfluxr::read_weather_data(
        path,
        datetime_col = pick(input$datetime_col),
        temp_col = pick(input$temp_col),
        rh_col = pick(input$rh_col),
        pressure_col = pick(input$pressure_col),
        vpd_col = pick(input$vpd_col),
        confirm = FALSE
      )
    }

    # Shared import routine used by the upload, the example loader and re-mapping.
    # code_path is the R expression (as text) that names the file in the generated script.
    load_weather <- function(path, display_name, code_path, use_mapping = FALSE) {
      rv$weather_raw <- NULL
      rv$calc_requested <- FALSE
      rv$file_uploaded <- FALSE
      if (!isTRUE(code_tracker)) {
        code_tracker$remove_steps_named(c("Align Weather Clock", "Calculate VPD"))
      }

      tryCatch({
        showNotification("Loading weather data...", type = "message",
                         duration = NULL, id = "weather_load")
        weather <- read_with_mapping(path, use_mapping)
        attr(weather, "source_file") <- display_name

        rv$weather_raw <- weather
        rv$file_uploaded <- TRUE
        rv$path <- path
        rv$display_name <- display_name
        rv$code_path <- code_path

        if (!isTRUE(code_tracker)) {
          mapping <- attr(weather, "column_mapping")
          code_tracker$add_step(
            step_name = "Upload Weather Data",
            code = sprintf(
              paste0(
                "# Load weather data (VPD, or temperature and relative humidity)\n",
                "weather <- sapfluxr::read_weather_data(\n",
                "  file_path = %s,\n",
                "  datetime_col = %s,\n",
                "  temp_col = %s,\n",
                "  rh_col = %s,\n",
                "  pressure_col = %s,\n",
                "  vpd_col = %s,\n",
                "  confirm = FALSE\n)"
              ),
              code_path, quote_col(mapping$datetime), quote_col(mapping$temperature),
              quote_col(mapping$humidity), quote_col(mapping$pressure),
              quote_col(mapping$vpd)
            ),
            description = sprintf("Imported %s (%d records)", display_name, nrow(weather))
          )
        }

        # Offer the file's own column names in the mapping dropdowns
        mapping <- attr(weather, "column_mapping")
        raw_names <- names(readr::read_csv(path, n_max = 0, show_col_types = FALSE))
        with_none <- c("None" = "", raw_names)
        updateSelectInput(session, "datetime_col", choices = raw_names, selected = mapping$datetime)
        updateSelectInput(session, "temp_col", choices = with_none, selected = mapping$temperature %||% "")
        updateSelectInput(session, "rh_col", choices = with_none, selected = mapping$humidity %||% "")
        updateSelectInput(session, "pressure_col", choices = with_none, selected = mapping$pressure %||% "")
        updateSelectInput(session, "vpd_col", choices = with_none, selected = mapping$vpd %||% "")
        shinyjs::show("col_spec_section")

        removeNotification("weather_load")
        showNotification(paste("Weather data loaded:", nrow(weather), "records"),
                         type = "message", duration = 5)
      }, error = function(e) {
        removeNotification("weather_load")
        showNotification(paste("Error loading weather data:", e$message),
                         type = "error", duration = 10)
      })
    }

    observeEvent(input$file, {
      req(input$file)
      load_weather(input$file$datapath, input$file$name,
                   code_path = sprintf('"%s"', input$file$name))
    })

    observeEvent(input$load_example, {
      example_path <- system.file("extdata", "Sample_Meteorological_Data.txt", package = "sapfluxr")
      if (!nzchar(example_path)) {
        showNotification("Bundled example weather file not found. Is sapfluxr installed?",
                         type = "error", duration = 10)
        return()
      }
      load_weather(
        example_path, "Sample_Meteorological_Data.txt",
        code_path = 'system.file("extdata", "Sample_Meteorological_Data.txt", package = "sapfluxr")'
      )
    })

    observeEvent(input$reprocess, {
      req(rv$path)
      load_weather(rv$path, rv$display_name, rv$code_path, use_mapping = TRUE)
    })

    # ---- Vapour pressure deficit --------------------------------------------
    has_file_vpd <- reactive({
      w <- rv$weather_raw
      !is.null(w) && "vpd_kpa" %in% names(w)
    })
    can_calculate <- reactive({
      w <- rv$weather_raw
      !is.null(w) && all(c("air_temp_c", "relative_humidity") %in% names(w))
    })

    output$vpd_options <- renderUI({
      req(rv$weather_raw)
      if (has_file_vpd()) {
        mapping <- attr(rv$weather_raw, "column_mapping")
        tagList(
          radioButtons(
            ns("vpd_source"), NULL,
            choices = c(
              "Use the VPD column from the file" = "file",
              if (can_calculate()) c("Calculate from temperature and humidity instead" = "calculate")
            ),
            selected = isolate(input$vpd_source) %||% "file"
          ),
          p(class = "help-text", icon("info-circle"),
            sprintf(" VPD read from column \"%s\" and converted to kPa.", mapping$vpd))
        )
      } else if (can_calculate()) {
        tagList(
          p("This file has no VPD column. VPD drives the dual-criterion spacing",
            "correction and the VPD overlay on plots. Calculate it from air",
            "temperature and relative humidity (Magnus equation)."),
          if (isTRUE(rv$calc_requested)) {
            p(icon("check-circle", class = "text-success"), " VPD calculated.")
          } else {
            actionButton(ns("calc_vpd"), "Calculate VPD", icon = icon("calculator"),
                         class = "btn-primary")
          }
        )
      } else {
        p(class = "text-warning", icon("exclamation-triangle"),
          " This file has no VPD column and no temperature and humidity to calculate it from.")
      }
    })

    observeEvent(input$calc_vpd, rv$calc_requested <- TRUE)

    # The weather data as read, with VPD resolved (from the file or calculated)
    weather_source <- reactive({
      w <- rv$weather_raw
      if (is.null(w)) return(NULL)
      choice <- input$vpd_source %||% "file"
      if (has_file_vpd()) {
        if (identical(choice, "calculate") && can_calculate()) return(sapfluxr::calc_vpd(w))
        return(w)
      }
      if (isTRUE(rv$calc_requested) && can_calculate()) return(sapfluxr::calc_vpd(w))
      w
    })

    # ---- Clock alignment, then trimming --------------------------------------
    align <- clockAlignmentServer(
      "align",
      source = weather_source,
      site_location = site_location,
      default_clock = "local",
      step_name = "Align Weather Clock",
      data_var = "weather",
      code_tracker = code_tracker
    )

    weather_final <- reactive({
      a <- tryCatch(align$aligned(), error = function(e) NULL)
      if (is.null(a)) return(NULL)
      days <- trim_days()
      if (is.null(days)) a else sapfluxr::trim_to_days(a, days, tz = trim_tz())
    })

    weather_vpd <- reactive({
      w <- weather_final()
      if (!is.null(w) && "vpd_kpa" %in% names(w)) w else NULL
    })

    daily_vpd <- reactive({
      w <- weather_vpd()
      if (is.null(w)) return(NULL)
      tryCatch(sapfluxr::calculate_daily_vpd_minima(w), error = function(e) NULL)
    })

    # Record how VPD was obtained
    observe({
      w <- weather_source()
      req(w, "vpd_kpa" %in% names(w))
      if (isTRUE(code_tracker)) return()
      from_file <- has_file_vpd() && !identical(input$vpd_source %||% "file", "calculate")
      code_tracker$add_step(
        step_name = "Calculate VPD",
        code = paste0(
          if (from_file) {
            "# VPD was read from the weather file (kPa)\nweather_vpd <- weather\n"
          } else {
            "# Calculate vapour pressure deficit from temperature and humidity\nweather_vpd <- sapfluxr::calc_vpd(weather)\n"
          },
          "daily_vpd  <- sapfluxr::calculate_daily_vpd_minima(weather_vpd)"
        ),
        description = if (from_file) "VPD from the weather file" else "Calculated VPD from temperature and humidity"
      )
    })

    # ---- Status ----------------------------------------------------------------
    output$upload_status <- renderUI({
      req(rv$file_uploaded, rv$weather_raw)
      weather <- rv$weather_raw
      date_range <- range(weather$datetime)
      mapping <- attr(weather, "column_mapping")
      issues <- attr(weather, "validation_issues")

      tagList(
        div(class = "alert alert-success",
          icon("check-circle"), strong("Weather data loaded successfully"), br(),
          sprintf("%s records from %s to %s", format(nrow(weather), big.mark = ","),
                  format(date_range[1]), format(date_range[2])),
          br(), em("Times shown as read; use Clock Alignment below to set the logger clock.")
        ),
        div(class = "well well-sm",
          h5("Column Mapping"),
          tags$ul(
            tags$li(strong("Datetime: "), mapping$datetime),
            if (!is.null(mapping$vpd)) tags$li(strong("VPD: "), mapping$vpd),
            if (!is.null(mapping$temperature)) tags$li(strong("Temperature: "), mapping$temperature),
            if (!is.null(mapping$humidity)) tags$li(strong("Humidity: "), mapping$humidity),
            if (!is.null(mapping$pressure)) tags$li(strong("Pressure: "), mapping$pressure)
          )
        ),
        if (length(issues) > 0) {
          div(class = "alert alert-warning",
            icon("exclamation-triangle"), strong("Validation Warnings:"),
            tags$ul(lapply(issues, function(issue) tags$li(issue))))
        }
      )
    })

    output$vpd_status <- renderUI({
      w <- weather_vpd()
      d <- daily_vpd()
      req(w, d)
      vpd_range <- range(w$vpd_kpa, na.rm = TRUE)
      daily_range <- range(d$min_vpd, na.rm = TRUE)
      div(class = "alert alert-info",
        icon("chart-line"), strong("VPD available"), br(),
        sprintf("Range: %.3f - %.3f kPa", vpd_range[1], vpd_range[2]), br(),
        sprintf("Daily minimum range: %.3f - %.3f kPa", daily_range[1], daily_range[2]), br(),
        sprintf("%d days available for VPD-based changepoint detection", nrow(d)))
    })

    output$weather_loaded <- reactive(!is.null(rv$weather_raw))
    outputOptions(output, "weather_loaded", suspendWhenHidden = FALSE)

    list(
      weather_data = weather_final,
      weather_vpd = weather_vpd,
      daily_vpd = daily_vpd,
      aligned = reactive(tryCatch(align$aligned(), error = function(e) NULL)),
      offset = align$offset
    )
  })
}
