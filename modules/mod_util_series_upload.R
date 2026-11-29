#' Logger Time-Series Upload Module (dendrometer and soil moisture)
#'
#' Imports a dendrometer or soil moisture logger file, lists the series in it,
#' lets the user pick the one that belongs to the tree being analysed, and checks
#' and aligns that series' clock. Values stay in the logger's raw units.
#'
#' @param id Module ID
#' @param variable "dendrometer" or "soil_moisture"
#' @param code_tracker Code tracker for the reproducibility script
#' @param site_location Reactive: NULL or list(latitude, longitude, timezone, analysis_tz)
#' @param trim_days Reactive: NULL, or the local days to keep (from Data Trimming)
#' @param trim_tz Reactive: the analysis time zone
#' @return List of reactives: series_data (aligned, trimmed), aligned (not trimmed), offset

series_labels <- function(variable) {
  switch(variable,
    dendrometer = list(
      title = "Dendrometer", reader = "read_dendrometer_data", var = "dendro",
      load_step = "Load Dendrometer Data", align_step = "Align Dendrometer Clock",
      example = "Sample_Dendrometer_Data.csv"),
    soil_moisture = list(
      title = "Soil Moisture", reader = "read_soil_moisture_data", var = "soil",
      load_step = "Load Soil Moisture Data", align_step = "Align Soil Moisture Clock",
      example = "Sample_SoilMoisture_Data.csv"),
    stop("Unknown variable: ", variable)
  )
}

# UI ----
seriesUploadUI <- function(id, variable = "dendrometer") {
  ns <- NS(id)
  lab <- series_labels(variable)

  tagList(
    if (identical(variable, "soil_moisture")) {
      div(
        class = "alert alert-info",
        icon("flask"),
        strong(" Import and inspection only."),
        " Soil moisture analysis is planned future work. Values stay in the",
        " logger's raw units, and no calibration to volumetric water content is applied."
      )
    },
    fluidRow(
      column(
        width = 5,
        box(
          width = NULL,
          title = sprintf("Upload %s Data", lab$title),
          status = "primary",
          solidHeader = TRUE,

          div(
            class = "file-upload-area",
            fileInput(ns("file"), label = NULL, accept = c(".csv", ".txt"),
                      buttonLabel = "Browse...", placeholder = "No file selected"),
            p(class = "help-text",
              "TOMST logger files (combined or single downloads), or a CSV with a",
              "datetime column and a value column."),
            tags$div(
              class = "demo-only",
              style = "margin-top: 10px;",
              tags$span(class = "help-text", "No data of your own? "),
              actionButton(ns("load_example"), sprintf("Load Example %s", lab$title),
                           icon = icon("flask"), class = "btn-info btn-sm")
            )
          ),
          uiOutput(ns("mapping_ui")),
          uiOutput(ns("upload_status"))
        )
      ),
      column(
        width = 7,
        conditionalPanel(
          condition = "output.has_series",
          ns = ns,
          box(
            width = NULL,
            title = "Series in the File",
            status = "primary",
            solidHeader = TRUE,
            p(class = "help-text",
              "Choose the series that belongs to the tree you are analysing."),
            DT::dataTableOutput(ns("series_table")),
            div(style = "margin-top: 10px;",
                actionButton(ns("use_series"), "Use Selected Series", icon = icon("check"),
                             class = "btn-success")),
            uiOutput(ns("series_status"))
          )
        )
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
          "Check what this logger's clock reads. TOMST loggers record UTC. The check",
          "uses the logger's temperature where it has one (shown below the reading)."),
        clockAlignmentUI(ns("align"))
      )
    )
  )
}

# Server ----
seriesUploadServer <- function(id, variable = "dendrometer", code_tracker = TRUE,
                               site_location = reactive(NULL),
                               trim_days = reactive(NULL), trim_tz = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    lab <- series_labels(variable)
    reader <- get(lab$reader, envir = asNamespace("sapfluxr"))

    rv <- reactiveValues(
      all = NULL,           # every series in the file
      selected = NULL,      # name of the chosen series
      path = NULL, display_name = NULL, code_path = NULL, mapping = NULL,
      need_mapping = FALSE, header = NULL, error = NULL
    )

    # ---- Reading ---------------------------------------------------------------
    read_file <- function(path, display_name, code_path, mapping = NULL) {
      rv$all <- NULL
      rv$selected <- NULL
      rv$error <- NULL
      rv$need_mapping <- FALSE
      if (!isTRUE(code_tracker)) {
        code_tracker$remove_steps_named(c(lab$load_step, lab$align_step))
      }

      res <- tryCatch(do.call(reader, c(list(path), mapping)), error = function(e) e)

      if (inherits(res, "error")) {
        rv$error <- conditionMessage(res)
        rv$path <- path
        rv$display_name <- display_name
        rv$code_path <- code_path
        # Other CSV layouts can be mapped by hand
        rv$header <- tryCatch(names(readr::read_csv(path, n_max = 0, show_col_types = FALSE)),
                              error = function(e) NULL)
        rv$need_mapping <- !is.null(rv$header)
        showNotification(paste("Could not read the file:", rv$error), type = "error", duration = 10)
        return(invisible(NULL))
      }

      attr(res, "source_file") <- display_name
      rv$all <- res
      rv$path <- path
      rv$display_name <- display_name
      rv$code_path <- code_path
      rv$mapping <- mapping
      series <- unique(res$series)
      if (length(series) == 1L) choose_series(series)
      showNotification(sprintf("Read %s readings in %d series.",
                               format(nrow(res), big.mark = ","), length(series)),
                       type = "message", duration = 5)
    }

    choose_series <- function(name) {
      rv$selected <- name
      if (!isTRUE(code_tracker)) {
        m <- rv$mapping
        extra <- if (length(m) > 0) {
          paste0(",\n", paste(sprintf("  %s = \"%s\"", names(m), unlist(m)), collapse = ",\n"))
        } else ""
        code_tracker$add_step(
          step_name = lab$load_step,
          code = sprintf(paste0(
            "# Load %s data (values stay in the logger's raw units)\n",
            "%s <- sapfluxr::%s(\n  file_path = %s%s\n)\n\n",
            "# Keep the series that belongs to this tree\n",
            "%s <- sapfluxr::select_series(%s, \"%s\")"),
            tolower(lab$title), lab$var, lab$reader, rv$code_path, extra,
            lab$var, lab$var, name),
          description = sprintf("Imported %s, series %s", rv$display_name, name)
        )
      }
    }

    observeEvent(input$file, {
      req(input$file)
      read_file(input$file$datapath, input$file$name, sprintf("\"%s\"", input$file$name))
    })

    observeEvent(input$load_example, {
      path <- system.file("extdata", lab$example, package = "sapfluxr")
      if (!nzchar(path)) {
        showNotification("The bundled example file was not found. Is a current sapfluxr installed?",
                         type = "error", duration = 10)
        return()
      }
      read_file(path, lab$example,
                sprintf("system.file(\"extdata\", \"%s\", package = \"sapfluxr\")", lab$example))
    })

    # Hand mapping for CSV files the reader could not interpret
    output$mapping_ui <- renderUI({
      req(rv$need_mapping, rv$header)
      none <- c("None" = "", rv$header)
      div(
        class = "well well-sm",
        p(icon("exclamation-triangle"), strong(" Choose the columns."), br(),
          span(class = "help-text", rv$error)),
        selectInput(ns("map_datetime"), "Datetime column:", choices = rv$header),
        selectInput(ns("map_value"), "Value column:", choices = rv$header),
        selectInput(ns("map_series"), "Series column (optional):", choices = none),
        selectInput(ns("map_temp"), "Temperature column (optional):", choices = none),
        actionButton(ns("read_mapped"), "Read With This Mapping", icon = icon("sync"))
      )
    })

    observeEvent(input$read_mapped, {
      req(rv$path)
      opt <- function(x) if (nzchar(x %||% "")) x else NULL
      mapping <- Filter(Negate(is.null), list(
        datetime_col = input$map_datetime, value_col = input$map_value,
        series_col = opt(input$map_series), temperature_col = opt(input$map_temp)))
      read_file(rv$path, rv$display_name, rv$code_path, mapping = mapping)
    })

    # ---- Series table and choice -------------------------------------------------
    output$has_series <- reactive(!is.null(rv$all))
    outputOptions(output, "has_series", suspendWhenHidden = FALSE)

    series_summary <- reactive({
      req(rv$all)
      sapfluxr::summarise_logger_series(rv$all)
    })

    output$series_table <- DT::renderDataTable({
      s <- series_summary()
      d <- data.frame(
        Series = s$series,
        Start = format(s$start, "%Y-%m-%d %H:%M"),
        End = format(s$end, "%Y-%m-%d %H:%M"),
        Readings = s$n,
        `Interval (min)` = s$interval_min,
        Temperature = ifelse(s$has_temperature, "yes", "no"),
        check.names = FALSE
      )
      DT::datatable(d, rownames = FALSE, selection = list(mode = "single", selected = 1),
                    options = list(dom = "t", pageLength = 50, scrollX = TRUE))
    })

    observeEvent(input$use_series, {
      row <- input$series_table_rows_selected
      if (length(row) != 1L) {
        showNotification("Select one series first.", type = "warning")
        return()
      }
      choose_series(series_summary()$series[row])
    })

    # The chosen series, before alignment
    selected_data <- reactive({
      req(rv$all, rv$selected)
      sapfluxr::select_series(rv$all, rv$selected)
    })

    # ---- Clock alignment, then trimming ------------------------------------------
    align <- clockAlignmentServer(
      "align",
      source = reactive(if (is.null(rv$selected)) NULL else selected_data()),
      site_location = site_location,
      default_clock = function() {
        if (is.null(rv$all)) "UTC" else attr(rv$all, "default_clock") %||% "UTC"
      },
      step_name = lab$align_step,
      data_var = lab$var,
      code_tracker = code_tracker
    )

    series_final <- reactive({
      a <- tryCatch(align$aligned(), error = function(e) NULL)
      if (is.null(a)) return(NULL)
      days <- trim_days()
      if (is.null(days)) a else sapfluxr::trim_to_days(a, days, tz = trim_tz())
    })

    # ---- Status --------------------------------------------------------------------
    output$upload_status <- renderUI({
      req(rv$all)
      x <- rv$all
      div(class = "alert alert-success",
        icon("check-circle"), strong(" ", rv$display_name), br(),
        sprintf("%s readings, %d series, %s to %s",
                format(nrow(x), big.mark = ","), length(unique(x$series)),
                format(min(x$datetime), "%Y-%m-%d"), format(max(x$datetime), "%Y-%m-%d")),
        br(), sprintf("Format: %s. Default clock: %s.", attr(x, "format"),
                      if (identical(attr(x, "default_clock"), "UTC")) "UTC" else "local time"))
    })

    output$series_status <- renderUI({
      req(rv$selected)
      div(style = "margin-top: 10px; padding: 8px 12px; background: #dff0d8; border-radius: 4px; color: #3c763d;",
          icon("check-circle"), " Using series ", strong(rv$selected))
    })

    list(
      series_data = series_final,
      aligned = reactive(tryCatch(align$aligned(), error = function(e) NULL)),
      offset = align$offset
    )
  })
}
