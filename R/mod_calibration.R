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
        shiny::conditionalPanel(
          condition = "output.applies == 'yes'",
          ns = ns,
          shiny::checkboxGroupInput(
            ns("secondary"),
            "Methods to calibrate to HRM",
            choices = character(0),
            selected = character(0)
          ),
          shiny::radioButtons(
            ns("threshold_mode"),
            label_help(
              "Threshold",
              "The velocity below which HRM is reliable and the secondary method is calibrated against it. Estimating finds it for each sensor and method as the breakpoint of a segmented regression; setting one applies your value to all of them."
            ),
            choices = c(
              "Estimate from segmented regression" = "auto",
              "Set a threshold" = "manual"
            ),
            selected = "auto"
          ),
          shiny::conditionalPanel(
            condition = "input.threshold_mode == 'manual'",
            ns = ns,
            setting_numeric(
              ns("threshold"), "Threshold velocity (cm/hr)",
              "The upper limit of the handover window for every sensor and method. It starts at the fallback threshold used when no breakpoint can be found.",
              min = 0
            )
          ),
          shiny::conditionalPanel(
            condition = "input.threshold_mode == 'auto'",
            ns = ns,
            setting_select(
              ns("regression"), "Breakpoint regression",
              "Segmented fits two straight lines and takes the break between them. Enhanced also checks the residuals after the break for curvature and fits a curved second segment when it finds it.",
              choices = c("Segmented" = "segmented", "Enhanced" = "enhanced")
            )
          ),
          setting_numeric(
            ns("handover_pct"), "Handover window (proportion, 0-1)",
            "The share of the range below the threshold used for the calibration fit: 1 uses everything from 0 to the threshold, 0.5 only the upper half.",
            min = 0, max = 1, step = 0.05
          ),
          setting_select(
            ns("fit"), "Calibration model",
            "Linear or quadratic relation between the secondary method and HRM in the handover window. Automatic fits both and keeps the quadratic only when it raises R2 by more than 0.02.",
            choices = c("Automatic" = "auto", "Linear" = "linear", "Quadratic" = "quadratic")
          ),
          setting_numeric(
            ns("min_points"), "Fewest points in the handover window",
            "A sensor and method with fewer paired readings than this in the handover window are left uncalibrated.",
            min = 1, step = 1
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
        ),
        shiny::conditionalPanel(
          condition = "output.applies != 'yes'",
          ns = ns,
          help_text("Nothing to set: this step does not apply to the analysis.")
        )
      )
    ),
    shiny::column(
      8,
      shiny::uiOutput(ns("banner")),
      shiny::conditionalPanel(
        condition = "output.applies == 'yes'",
        ns = ns,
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
          plotly::plotlyOutput(ns("plot"), height = "480px")
        )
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
      x <- project()
      if ("calibration" %in% skipped_tabs(x)) {
        return(not_needed_banner(x, "calibration"))
      }
      step_banner(step_state(status(), "calibrate_methods"), "Calibration")
    })

    output$applies <- shiny::renderText({
      if ("calibration" %in% skipped_tabs(project())) "no" else "yes"
    })
    shiny::outputOptions(output, "applies", suspendWhenHidden = FALSE)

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

    settings <- follow_settings(
      session, project,
      numeric = c(
        threshold = "calibration.fallback_threshold_cm_hr",
        handover_pct = "calibration.handover_pct",
        min_points = "calibration.min_points"
      ),
      select = c(regression = "calibration.regression", fit = "calibration.fit")
    )
    changed <- function(id) setting_arg(input[[id]], settings()[[id]])

    shiny::observeEvent(input$run, {
      sec <- input$secondary
      if (length(sec) == 0) {
        sec <- NULL
      }
      manual <- identical(input$threshold_mode, "manual")
      if (manual && is.null(num_or_null(input$threshold))) {
        notify("Enter the threshold velocity (cm/hr).", type = "error")
        return()
      }
      args <- list(
        secondary = sec,
        threshold = if (manual) num_or_null(input$threshold) else NULL,
        regression = if (manual) NULL else changed("regression"),
        handover_pct = changed("handover_pct"),
        fit = changed("fit"),
        min_points = changed("min_points"),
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

    output$plot <- plotly::renderPlotly({
      x <- project()
      shiny::req(x)
      shiny::validate(
        shiny::need(
          !is.null(x$calibration) && !is.null(x$calibration$fits),
          "Run calibration to see the calibration plot."
        )
      )
      d <- tryCatch(
        sapfluxr::plot_data(x, "calibration"),
        error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e)))
      )
      calibration_plotly(d, attr(d, "fits"))
    })
  })
}
