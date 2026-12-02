#' Calibration module UI
#'
#' @param id Module namespace identifier.
#' @keywords internal
#' @noRd
mod_calibration_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::fluidRow(
    shiny::column(
      4,
      shinydashboard::box(
        width = NULL,
        title = "Settings",
        status = "primary",
        solidHeader = TRUE,
        shiny::checkboxGroupInput(
          ns("secondary"),
          "Methods to calibrate to HRM",
          choices = character(0),
          selected = character(0)
        ),
        shiny::uiOutput(ns("no_secondary_note")),
        shiny::radioButtons(
          ns("threshold_mode"),
          "Threshold",
          choices = c(
            "Estimate from segmented regression" = "auto",
            "Set a threshold" = "manual"
          ),
          selected = "auto"
        ),
        shiny::conditionalPanel(
          condition = "input.threshold_mode == 'manual'",
          ns = ns,
          shiny::numericInput(
            ns("threshold"),
            "Threshold velocity (cm/hr)",
            value = NA,
            min = 0
          )
        ),
        shiny::selectInput(
          ns("regression"),
          "Breakpoint regression",
          choices = c(
            "Default" = "",
            "Segmented" = "segmented",
            "Enhanced" = "enhanced"
          ),
          selected = ""
        ),
        shiny::numericInput(
          ns("handover_pct"),
          "Handover window proportion (0-1, blank = default)",
          value = NA,
          min = 0,
          max = 1,
          step = 0.05
        ),
        shiny::selectInput(
          ns("fit"),
          "Calibration model",
          choices = c(
            "Default" = "",
            "Automatic" = "auto",
            "Linear" = "linear",
            "Quadratic" = "quadratic"
          ),
          selected = ""
        ),
        shiny::numericInput(
          ns("min_points"),
          "Minimum points in handover window (blank = default)",
          value = NA,
          min = 1,
          step = 1
        ),
        shiny::checkboxInput(
          ns("check_flow"),
          "Leave a sensor uncalibrated when it shows no daily flow",
          value = TRUE
        ),
        shiny::actionButton(
          ns("run"),
          "Calibrate",
          icon = shiny::icon("play"),
          class = "btn-primary"
        )
      )
    ),
    shiny::column(
      8,
      shiny::uiOutput(ns("banner")),
      shinydashboard::box(
        width = NULL,
        title = "Fits",
        status = "info",
        solidHeader = TRUE,
        DT::DTOutput(ns("fits")),
        help_text(
          "Reason \"no_daily_flow\" means the sensor's HRM trace shows no clear daily cycle (for example an inner sensor in heartwood), so a fit would describe noise."
        )
      ),
      shinydashboard::box(
        width = NULL,
        title = "Calibration",
        status = "info",
        solidHeader = TRUE,
        shiny::plotOutput(ns("plot"), height = "480px")
      )
    )
  )
}

#' Calibration module server
#'
#' @param id Module namespace identifier.
#' @param project Reactive value holding the sapflow object.
#' @param status Reactive returning pipeline status.
#' @keywords internal
#' @noRd
mod_calibration_server <- function(id, project, status) {
  shiny::moduleServer(id, function(input, output, session) {
    output$banner <- shiny::renderUI({
      step_banner(step_state(status(), "calibrate_methods"), "Calibration")
    })

    shiny::observe({
      x <- project()
      sec_methods <- setdiff(analysis_methods(x)$methods, "HRM")
      current <- shiny::isolate(input$secondary)
      valid <- intersect(current, sec_methods)
      selected <- if (length(valid) > 0) valid else sec_methods
      shiny::updateCheckboxGroupInput(
        session,
        "secondary",
        choices = sec_methods,
        selected = selected
      )
    })

    output$no_secondary_note <- shiny::renderUI({
      x <- project()
      if (is.null(x)) {
        return(NULL)
      }
      all_methods <- analysis_methods(x)$methods
      sec_methods <- setdiff(all_methods, "HRM")
      if (length(all_methods) > 0 && length(sec_methods) == 0) {
        help_text("Only HRM is present, so calibration is not needed.")
      }
    })

    shiny::observeEvent(input$run, {
      sec <- input$secondary
      if (length(sec) == 0) {
        sec <- NULL
      }
      args <- list(
        secondary = sec,
        threshold = if (identical(input$threshold_mode, "manual")) {
          num_or_null(input$threshold)
        } else {
          NULL
        },
        regression = text_or_null(input$regression),
        handover_pct = num_or_null(input$handover_pct),
        fit = text_or_null(input$fit),
        min_points = num_or_null(input$min_points),
        check_flow = isTRUE(input$check_flow)
      )
      run_step(project, "calibrate_methods", args, label = "Calibration")
    })

    output$fits <- DT::renderDT({
      x <- project()
      shiny::req(x)
      fits <- if (!is.null(x$calibration)) x$calibration$fits else NULL
      shiny::validate(
        shiny::need(
          is.data.frame(fits) && nrow(fits) > 0,
          "Run calibration to see the calibration fits."
        )
      )
      cols <- c(
        "sensor_position", "method", "threshold", "threshold_source",
        "fit_type", "slope", "intercept", "r_squared", "n_points",
        "calibrated", "reason"
      )
      keep <- intersect(cols, names(fits))
      app_table(fits[, keep, drop = FALSE])
    })

    output$plot <- shiny::renderPlot({
      x <- project()
      shiny::req(x)
      shiny::validate(
        shiny::need(
          !is.null(x$calibration) && !is.null(x$calibration$fits),
          "Run calibration to see the calibration plot."
        )
      )
      tryCatch(
        sapfluxr::plot_calibration(x),
        error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e)))
      )
    })
  })
}
