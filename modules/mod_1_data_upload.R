#' Data Upload Module
#'
#' Shiny module for uploading heat pulse data files
#'
#' @param id Module ID
#' @return List of reactives: `heat_pulse_data` (raw traces) and `summary_vh`
#'   (a single logger-summary deployment). At most one is non-NULL.
#'

# UI ----
dataUploadUI <- function(id) {
  ns <- NS(id)

  tagList(
    # File upload area
    div(
      class = "file-upload-area",
      fileInput(
        ns("file"),
        label = NULL,
        accept = c(".txt", ".csv", ".json", ".dat"),
        buttonLabel = "Browse...",
        placeholder = "No file selected"
      ),
      p(class = "help-text",
        "Supported formats: ICT JSON, CSV, Legacy text files (.txt, .csv, .json, .dat), and ICT SFM1 logger-summary CSV exports"),
      tags$div(
        class = "demo-only",
        style = "margin-top: 10px;",
        tags$span(class = "help-text", "No data of your own? "),
        actionButton(
          ns("load_example"),
          label = "Load Example Data",
          icon = icon("flask"),
          class = "btn-info btn-sm"
        ),
        actionButton(
          ns("load_example_summary"),
          label = "Load Example Logger-Summary Data",
          icon = icon("flask"),
          class = "btn-info btn-sm"
        )
      )
    ),

    # Logger-summary exports: deployment chooser and status
    uiOutput(ns("summary_picker")),
    uiOutput(ns("summary_status")),

    # Upload status
    uiOutput(ns("upload_status")),

    # Validation results
    uiOutput(ns("validation_results"))
  )
}

# Server ----
dataUploadServer <- function(id, code_tracker = TRUE) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Reactive to store uploaded data
    heat_pulse_data <- reactiveVal(NULL)

    # Logger-summary exports (processed pulses, no raw traces) are held apart from
    # heat_pulse_data: the full parsed file (every deployment) and the one
    # deployment the user chose, which is what the rest of the app consumes.
    summary_all <- reactiveVal(NULL)
    summary_vh <- reactiveVal(NULL)
    summary_source <- reactiveVal(NULL)

    # Shared import routine used by both the file upload and the example loader.
    # code_path_expr is the R expression (as text) inserted into the generated
    # reproducibility script, so the example produces a runnable system.file() call.
    import_and_store <- function(path, display_name, code_path_expr) {

      # Clear previous data immediately
      heat_pulse_data(NULL)
      summary_all(NULL)
      summary_vh(NULL)
      if (!isTRUE(code_tracker)) {
        code_tracker$remove_steps_named(c("Apply Clock Drift Correction", "Align Heat Pulse Clock"))
      }

      tryCatch({
        # Debug: print file info
        cat("Loading file:", display_name, "\n")
        cat("Path:", path, "\n")

        # Show loading notification
        shinyWidgets::sendSweetAlert(
          session = session,
          title = "Loading File...",
          text = "Please wait while your data is being imported and validated.",
          type = "info",
          showConfirmButton = FALSE
        )

        # Read and validate data
        # Suppress progressr to prevent blue toast notifications
        data <- progressr::without_progress({
          sapfluxr::read_heat_pulse_data(path)
        })

        # Use a friendly display name
        data$metadata$file_name <- display_name

        # Close loading notification
        shinyWidgets::closeSweetAlert(session = session)

        # Debug: check what we got
        cat("File name:", display_name, "\n")
        cat("Pulse count (n_pulses):", data$metadata$n_pulses, "\n")
        cat("Format:", data$metadata$format, "\n")
        cat("Measurements rows:", nrow(data$measurements), "\n")
        cat("Has gap_detection:", !is.null(data$gap_detection), "\n")
        if (!is.null(data$gap_detection)) {
          cat("Gap detection summary:\n")
          cat("  n_actual:", data$gap_detection$summary$n_actual, "\n")
          cat("  n_missing:", data$gap_detection$summary$n_missing, "\n")
          cat("  n_filled:", data$gap_detection$summary$n_filled, "\n")
          cat("  n_expected:", data$gap_detection$summary$n_expected, "\n")
          cat("  completeness_pct:", data$gap_detection$summary$completeness_pct, "\n")
        }
        cat("==================================\n\n")

        # Store data
        heat_pulse_data(data)

        # Track code generation
        if (!isTRUE(code_tracker)) {
          code_tracker$add_step(
            step_name = "Load Heat Pulse Data",
            code = sprintf('# Load heat pulse data\nheat_pulse_data <- sapfluxr::read_heat_pulse_data(\n  file_path = %s\n)', code_path_expr),
            description = sprintf("Imported %s (%d pulses, format: %s)",
                                 display_name,
                                 data$metadata$n_pulses,
                                 data$metadata$format)
          )
        }

        # Show success message with auto-close
        pulse_msg <- if (!is.null(data$metadata$n_pulses)) {
          paste("Successfully loaded", data$metadata$n_pulses, "pulses")
        } else {
          "File loaded (pulse count: NULL - check console for debug info)"
        }

        shinyWidgets::sendSweetAlert(
          session = session,
          title = "File Loaded!",
          text = pulse_msg,
          type = "success",
          timer = 3000
        )

      }, error = function(e) {
        # Error occurred during file reading
        cat("\n=== ERROR in file reading ===\n")
        cat("Error:", e$message, "\n")
        cat("Call stack:\n")
        print(sys.calls())
        cat("=============================\n\n")

        # Show error message with more detail
        error_text <- paste0(
          "Error: ", e$message, "\n\n",
          "This might be a Unicode/regex issue. ",
          "Please ensure sapfluxr is up to date.\n\n",
          "Try running in R console:\n",
          'remotes::install_github("neez777/sapfluxr")'
        )

        shinyWidgets::sendSweetAlert(
          session = session,
          title = "File Read Error",
          text = error_text,
          type = "error",
          html = TRUE
        )

        heat_pulse_data(NULL)
      })
    }

    # ---- Logger-summary exports ---------------------------------------------
    # Read a processed export (one row per pulse, velocity already calculated by
    # the logger). It is split into deployments; the user chooses which to load.
    import_summary <- function(path, display_name, code_path_expr) {

      heat_pulse_data(NULL)
      summary_all(NULL)
      summary_vh(NULL)
      if (!isTRUE(code_tracker)) {
        code_tracker$remove_steps_named(c("Apply Clock Drift Correction", "Align Heat Pulse Clock"))
      }

      tryCatch({
        shinyWidgets::sendSweetAlert(
          session = session,
          title = "Loading File...",
          text = "Reading the logger-summary export.",
          type = "info",
          showConfirmButton = FALSE
        )

        # Keep the importer warnings (non-default asymmetry, conflicting
        # duplicates, ...) so they can be shown beside the deployment list.
        warns <- character(0)
        x <- withCallingHandlers(
          sapfluxr::read_vh_summary(path, verbose = FALSE),
          warning = function(w) {
            warns <<- c(warns, conditionMessage(w))
            invokeRestart("muffleWarning")
          }
        )

        shinyWidgets::closeSweetAlert(session = session)
        summary_all(x)
        summary_source(list(
          display_name = display_name,
          code_path_expr = code_path_expr,
          warnings = warns
        ))

        shinyWidgets::sendSweetAlert(
          session = session,
          title = "File Read",
          text = sprintf("Found %d deployment(s). Choose one to analyse.",
                         length(unique(x$deployment_id))),
          type = "success",
          timer = 3000
        )
      }, error = function(e) {
        shinyWidgets::sendSweetAlert(
          session = session,
          title = "File Read Error",
          text = e$message,
          type = "error"
        )
        summary_all(NULL)
      })
    }

    # Deployment chooser
    output$summary_picker <- renderUI({
      x <- summary_all()
      req(x)
      src <- summary_source()

      tagList(
        hr(),
        h4(icon("check-circle"), "Logger-Summary File Read",
           style = "color: #4CAF50;"),
        p("This export holds processed pulses: the logger has already calculated ",
          "the heat ratio and velocity, so there are no raw traces to recalculate ",
          "or view. A file often holds several separate campaigns, possibly on ",
          "different trees. Choose one to analyse, then repeat for the others."),
        if (length(src$warnings) > 0) {
          div(
            class = "warning-message",
            h5(icon("exclamation-triangle"), "Warnings:"),
            tags$ul(lapply(src$warnings, tags$li))
          )
        },
        DT::dataTableOutput(ns("summary_table")),
        div(
          style = "margin-top: 10px;",

          actionButton(
            ns("load_deployment"),
            "Load selected deployment",
            icon = icon("download"),
            class = "btn-success"
          )
        )
      )
    })

    output$summary_table <- DT::renderDataTable({
      x <- summary_all()
      req(x)
      s <- sapfluxr::summarise_deployments(x)
      d <- s[, c("deployment_id", "serial_number", "start", "end", "n_pulses",
                 "n_days", "pct_valid_outer", "pct_valid_inner", "status")]
      d$start <- format(d$start, "%Y-%m-%d %H:%M")
      d$end <- format(d$end, "%Y-%m-%d %H:%M")
      names(d) <- c("Deployment", "Logger", "Start", "End", "Pulses", "Days",
                    "Outer valid %", "Inner valid %", "Status")
      DT::datatable(
        d,
        rownames = FALSE,
        selection = list(mode = "single", selected = 1),
        options = list(dom = "t", pageLength = 100, scrollX = TRUE)
      )
    })

    # Status of the loaded deployment
    output$summary_status <- renderUI({
      dep <- summary_vh()
      req(dep)
      s <- sapfluxr::summarise_deployments(dep)

      single_note <- if (identical(s$status, "check")) {
        " Neither sensor has enough valid pulses. This deployment is probably unusable."
      } else if (!identical(s$status, "ok")) {
        sprintf(" Only the %s sensor has enough valid pulses. Use single-sensor integration on the radial integration tab.",
                sub(" only", "", s$status))
      }

      tagList(
        hr(),
        h4(icon("check-circle"), "Deployment Loaded", style = "color: #4CAF50;"),
        tags$table(
          style = "width: 100%; margin-top: 10px;",
          tags$tr(tags$td(strong("Deployment:")), tags$td(s$deployment_id)),
          tags$tr(tags$td(strong("Logger:")),
                  tags$td(paste0(s$instrument_name, " (", s$serial_number, ")"))),
          tags$tr(tags$td(strong("Pulses:")),
                  tags$td(format(s$n_pulses, big.mark = ","))),
          tags$tr(tags$td(strong("Date Range:")),
                  tags$td(paste(format(s$start, "%Y-%m-%d"), "to",
                                format(s$end, "%Y-%m-%d")))),
          tags$tr(tags$td(strong("Valid velocities:")),
                  tags$td(sprintf("outer %.0f%%, inner %.0f%%",
                                  s$pct_valid_outer, s$pct_valid_inner))),
          tags$tr(tags$td(strong("Sensors usable:")), tags$td(s$status)),
          tags$tr(tags$td(strong("Logger k:")),
                  tags$td(sprintf("%.4f cm^2/s (replace it on the calculation tab if you have a better value)",
                                  s$logger_k)))
        ),
        if (!is.null(single_note)) {
          div(class = "warning-message", style = "margin-top: 10px;",
              icon("exclamation-triangle"), single_note)
        }
      )
    })

    # Observe file upload
    observeEvent(input$file, {
      req(input$file)
      code_path <- sprintf('"%s"', input$file$name)
      if (!is.na(sapfluxr::detect_vh_summary_format(input$file$datapath))) {
        import_summary(input$file$datapath, input$file$name, code_path)
      } else {
        import_and_store(
          path = input$file$datapath,
          display_name = input$file$name,
          code_path_expr = code_path
        )
      }
    })

    # Load the chosen deployment: this is what the rest of the app consumes
    observeEvent(input$load_deployment, {
      x <- summary_all()
      req(x)
      row <- input$summary_table_rows_selected
      if (length(row) != 1L) {
        showNotification("Select one deployment first.", type = "warning")
        return()
      }

      s <- sapfluxr::summarise_deployments(x)
      id <- s$deployment_id[row]
      tryCatch({
        dep <- sapfluxr::select_deployment(x, id)
        summary_vh(dep)

        src <- summary_source()
        if (!isTRUE(code_tracker)) {
          code_tracker$add_step(
            step_name = "Load Heat Pulse Data",
            code = sprintf(
              paste0(
                "# Load logger-summary export (processed pulses, no raw traces)\n",
                "vh_results <- sapfluxr::read_vh_summary(\n  file_path = %s\n)\n\n",
                "# Analyse one deployment at a time\n",
                "vh_results <- sapfluxr::select_deployment(\n",
                "  vh_results,\n  deployment_id = \"%s\"\n)"
              ),
              src$code_path_expr, id
            ),
            description = sprintf("Imported %s, deployment %s (%d pulses)",
                                  src$display_name, id,
                                  length(unique(dep$pulse_id)))
          )
        }

        shinyWidgets::sendSweetAlert(
          session = session,
          title = "Deployment Loaded",
          text = sprintf("%s: %d pulses", id, length(unique(dep$pulse_id))),
          type = "success",
          timer = 3000
        )
      }, error = function(e) {
        shinyWidgets::sendSweetAlert(
          session = session,
          title = "Could Not Load Deployment",
          text = e$message,
          type = "error"
        )
      })
    })

    # Bundled synthetic example (demo mode)
    observeEvent(input$load_example_summary, {
      example_path <- system.file(
        "extdata", "Sample_SFM1_Summary.csv", package = "sapfluxr"
      )
      if (!nzchar(example_path)) {
        shinyWidgets::sendSweetAlert(
          session = session,
          title = "Example Not Found",
          text = paste("The bundled logger-summary example could not be located.",
                       "Is a current version of sapfluxr installed?"),
          type = "error"
        )
        return()
      }
      import_summary(
        path = example_path,
        display_name = "Sample_SFM1_Summary.csv",
        code_path_expr =
          "system.file(\"extdata\", \"Sample_SFM1_Summary.csv\", package = \"sapfluxr\")"
      )
    })

    # Observe "Load Example Data" button
    observeEvent(input$load_example, {
      example_path <- system.file(
        "extdata", "Sample_HeatPulse_Data.txt", package = "sapfluxr"
      )
      if (!nzchar(example_path)) {
        shinyWidgets::sendSweetAlert(
          session = session,
          title = "Example Not Found",
          text = paste(
            "The bundled example file could not be located.",
            "Is the sapfluxr package installed?"
          ),
          type = "error"
        )
        return()
      }
      import_and_store(
        path = example_path,
        display_name = "Sample_HeatPulse_Data.txt",
        code_path_expr =
          'system.file("extdata", "Sample_HeatPulse_Data.txt", package = "sapfluxr")'
      )
    })

    # Upload status UI
    output$upload_status <- renderUI({
      req(heat_pulse_data())

      data <- heat_pulse_data()

      # Debug: check reactive data
      cat("Pulse count from reactive:", data$metadata$n_pulses, "\n")
      cat("Is NULL?:", is.null(data$metadata$n_pulses), "\n")
      cat("Class:", class(data$metadata$n_pulses), "\n")
      cat("=====================================\n\n")

      # Handle NULL pulse count gracefully
      pulse_display <- if (!is.null(data$metadata$n_pulses)) {
        format(data$metadata$n_pulses, big.mark = ",")
      } else {
        "NULL (see console debug)"
      }

      tagList(
        hr(),
        h4(icon("check-circle"), "File Loaded Successfully",
           style = "color: #4CAF50;"),

        tags$table(
          style = "width: 100%; margin-top: 10px;",
          tags$tr(
            tags$td(strong("Filename:")),
            tags$td(data$metadata$file_name)
          ),
          tags$tr(
            tags$td(strong("Format:")),
            tags$td(data$metadata$format)
          ),
          tags$tr(
            tags$td(strong("Pulses:")),
            tags$td(pulse_display)
          ),
          tags$tr(
            tags$td(strong("Date Range:")),
            tags$td(get_date_range_text(data$measurements))
          ),
          tags$tr(
            tags$td(strong("Duration:")),
            tags$td(get_duration_text(data$measurements))
          )
        )
      )
    })

    # Validation results UI
    output$validation_results <- renderUI({
      req(heat_pulse_data())

      data <- heat_pulse_data()
      validation <- data$validation

      # Determine validation status from the valid field and presence of issues/warnings
      n_issues <- length(validation$issues)
      n_warnings <- length(validation$warnings)

      # Calculate status
      status <- if (!is.null(validation$valid) && validation$valid) {
        if (n_warnings > 0) {
          "WARNING"
        } else {
          "OK"
        }
      } else {
        "ERROR"
      }

      # Determine status colour and icon
      status_info <- switch(
        status,
        "OK" = list(colour = "#4CAF50", icon = "check-circle", label = "Passed"),
        "WARNING" = list(colour = "#FF9800", icon = "exclamation-triangle", label = "Warnings"),
        "ERROR" = list(colour = "#F44336", icon = "times-circle", label = "Failed"),
        list(colour = "#666", icon = "question-circle", label = status)
      )

      div(
        hr(),
        h4(icon(status_info$icon),
           paste("Validation:", status_info$label),
           style = paste0("color: ", status_info$colour, ";")),

        # Show summary if validation passed or has warnings (not errors)
        if ((status == "OK" || status == "WARNING") && !is.null(validation$summary)) {
          cat("n_expected_pulses:", validation$summary$n_expected_pulses, "\n")
          cat("overall_completeness:", validation$summary$overall_completeness, "\n")
          cat("Names in summary:", paste(names(validation$summary), collapse = ", "), "\n")
          cat("================================\n\n")

          div(
            style = "margin-top: 10px; padding: 10px; background-color: #E8F5E9; border-radius: 3px;",
            p(strong("Data Quality Summary:")),
            tags$ul(
              # Show pulse completeness if available (accounts for missing pulses)
              if (!is.null(validation$summary$pulse_completeness)) {
                tags$li(paste("Pulse Completeness:",
                             round(validation$summary$pulse_completeness * 100, 2), "%",
                             sprintf("(%d of %d expected pulses)",
                                    validation$summary$n_actual_pulses,
                                    validation$summary$n_expected_pulses)))
              } else {
                tags$li(paste("Overall Completeness:",
                             round(validation$summary$overall_completeness * 100, 2), "%"))
              },
              if (!is.null(validation$summary$n_missing_pulses) && validation$summary$n_missing_pulses > 0) {
                tags$li(
                  style = "color: #FF6F00;",
                  paste("Missing Pulses:", validation$summary$n_missing_pulses,
                       "gap(s) detected in pulse sequence")
                )
              },
              tags$li(paste("Sensor Completeness:")),
              tags$ul(
                lapply(names(validation$summary$data_completeness), function(sensor) {
                  tags$li(paste(toupper(sensor), ":",
                               round(validation$summary$data_completeness[sensor] * 100, 2), "%"))
                })
              ),
              tags$li(paste("Total Records:", format(validation$summary$n_measurements, big.mark = ",")))
            )
          )
        },

        # Show warnings if present
        if (n_warnings > 0) {
          div(
            class = "warning-message",
            style = "margin-top: 10px;",
            h5(icon("exclamation-triangle"), "Warnings:"),
            tags$ul(
              lapply(validation$warnings, function(w) {
                tags$li(w)
              })
            )
          )
        },

        # Show issues if present
        if (n_issues > 0) {
          div(
            class = "error-message",
            style = "margin-top: 10px;",
            h5(icon("times-circle"), "Issues:"),
            tags$ul(
              lapply(validation$issues, function(i) {
                tags$li(i)
              })
            )
          )
        }
      )
    })

    # Return the raw-trace data and the logger-summary deployment (one is NULL)
    return(list(heat_pulse_data = heat_pulse_data, summary_vh = summary_vh))
  })
}
