#' Calibration module UI
#'
#' Modelled on the earlier app: find each sensor and method's breakpoint,
#' review the segmented regression and its residuals, keep the breakpoint or
#' set a threshold by hand, then calibrate.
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
          shiny::checkboxInput(
            ns("enhanced"),
            label_help(
              "Enhanced regression (detect curvature)",
              "The breakpoint is where a segmented regression of each method on HRM bends. Enhanced also tests whether the relation above the breakpoint is curved, and fits a curve when it is."
            ),
            value = FALSE
          ),
          shiny::actionButton(
            ns("find"),
            "Find breakpoints",
            icon = shiny::icon("magnifying-glass"),
            class = "btn-primary"
          )
        ),
        shiny::conditionalPanel(
          condition = "output.applies != 'yes'",
          ns = ns,
          help_text("Nothing to set: this step does not apply to the analysis.")
        )
      ),
      shiny::conditionalPanel(
        condition = "output.applies == 'yes'",
        ns = ns,
        shinydashboard::box(
          width = NULL,
          title = "Thresholds",
          status = "primary",
          solidHeader = TRUE,
          help_text(
            "The threshold is the velocity below which HRM is reliable; each method",
            "is calibrated to HRM below it. Keep the breakpoint found (Auto) or",
            "enter your own (Manual) after looking at the plots."
          ),
          shiny::uiOutput(ns("threshold_controls")),
          shiny::actionButton(
            ns("run"),
            "Calibrate",
            icon = shiny::icon("play"),
            class = "btn-success"
          )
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
          title = "Breakpoints",
          status = "info",
          solidHeader = TRUE,
          shiny::radioButtons(ns("diag_sensor"), "Sensor",
                              choices = c("Outer" = "outer", "Inner" = "inner"),
                              selected = "outer", inline = TRUE),
          shiny::uiOutput(ns("diagnostics"))
        ),
        shinydashboard::box(
          width = NULL,
          title = "Calibration",
          status = "info",
          solidHeader = TRUE,
          plot_controls(elements = plot_elements_input(ns("plot_elements"))),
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
    ns <- session$ns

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

    # The regression starts at the analysis setting.
    regression_default <- shiny::reactive(
      analysis_setting(project(), "calibration.regression") %||% "segmented"
    )
    # Follow the setting only when it changes, so a tick the user made stays.
    last_default <- shiny::reactiveVal(NULL)
    shiny::observe({
      def <- regression_default()
      if (identical(def, shiny::isolate(last_default()))) return()
      last_default(def)
      shiny::updateCheckboxInput(session, "enhanced", value = identical(def, "enhanced"))
    })
    regression <- shiny::reactive(if (isTRUE(input$enhanced)) "enhanced" else "segmented")

    # Breakpoints found on a copy of the analysis, before calibrating.
    found <- shiny::reactiveVal(NULL)
    shiny::observeEvent(project(), {
      f <- found()
      if (!is.null(f) && !identical(f$key, calibration_key(project()))) found(NULL)
    }, ignoreNULL = FALSE)

    shiny::observeEvent(input$find, {
      x <- project()
      if (is.null(x)) {
        notify("Load the data and run the corrections first.", "warning")
        return()
      }
      sec <- input$secondary
      if (length(sec) == 0L) {
        notify("Tick at least one method to calibrate.", "warning")
        return()
      }
      result <- shiny::withProgress(
        message = "Finding breakpoints", value = 0.5,
        capture_conditions(function() {
          sapfluxr::calibrate_methods(x, secondary = sec, regression = regression())
        })
      )
      if (!is.null(result$error)) {
        notify(paste("Could not find the breakpoints:", result$error), "error")
        return()
      }
      cal <- result$value$calibration
      found(list(fits = cal$fits, comparisons = cal$comparisons, secondary = sec,
                 regression = regression(), key = calibration_key(x)))
    })

    output$threshold_controls <- shiny::renderUI({
      f <- found()
      if (is.null(f)) {
        return(help_text("Press \"Find breakpoints\" to see them here, or calibrate",
                         "straight away with the breakpoints found automatically."))
      }
      fits <- f$fits
      rows <- lapply(unique(fits$method), function(m) {
        sensor_rows <- lapply(plot_sensor_order(fits$sensor_position[fits$method == m]), function(s) {
          fit <- fits[fits$method == m & fits$sensor_position == s, , drop = FALSE][1, ]
          id <- paste0(s, "_", m)
          found_txt <- if (is.finite(fit$threshold)) {
            sprintf("%.1f cm/hr%s", fit$threshold,
                    if (is.finite(fit$r_squared)) sprintf(" (R\u00b2 %.2f)", fit$r_squared) else "")
          } else {
            "none found"
          }
          if (!isTRUE(fit$calibrated) && identical(fit$reason, "no_daily_flow")) {
            found_txt <- "no daily flow: left uncalibrated"
          }
          mode_id <- ns(paste0("thr_mode_", id))
          shiny::div(
            style = "margin-bottom: 8px;",
            shiny::div(shiny::tags$strong(paste0(plot_sensor_label(s), ":")), found_txt),
            shiny::fluidRow(
              shiny::column(
                6,
                shiny::radioButtons(mode_id, NULL,
                                    choices = c("Auto" = "auto", "Manual" = "manual"),
                                    selected = "auto", inline = TRUE)
              ),
              shiny::column(
                6,
                shiny::conditionalPanel(
                  condition = sprintf("input['%s'] == 'manual'", mode_id),
                  shiny::numericInput(ns(paste0("thr_value_", id)), NULL,
                                      value = if (is.finite(fit$threshold)) round(fit$threshold, 1) else 5,
                                      min = 0, step = 0.5, width = "100%")
                )
              )
            )
          )
        })
        shiny::tagList(shiny::tags$h5(m, style = "border-bottom: 1px solid #ddd;"), sensor_rows)
      })
      shiny::tagList(rows)
    })

    # Manual thresholds as calibrate_methods() takes them: c(outer_MHR = 7).
    manual_thresholds <- shiny::reactive({
      f <- found()
      if (is.null(f)) return(NULL)
      pairs <- unique(paste0(f$fits$sensor_position, "_", f$fits$method))
      out <- numeric(0)
      for (id in pairs) {
        if (identical(input[[paste0("thr_mode_", id)]], "manual")) {
          v <- num_or_null(input[[paste0("thr_value_", id)]])
          if (!is.null(v)) out[[id]] <- v
        }
      }
      if (length(out) == 0L) NULL else out
    })

    output$diagnostics <- shiny::renderUI({
      f <- found()
      if (is.null(f)) {
        return(help_text("Find the breakpoints to see each method's segmented regression."))
      }
      s <- input$diag_sensor %||% "outer"
      methods <- unique(f$fits$method[f$fits$sensor_position == s])
      if (length(methods) == 0L) return(help_text("No calibration for this sensor."))
      shiny::tagList(lapply(methods, function(m) {
        shiny::fluidRow(
          shiny::column(7, shiny::plotOutput(ns(paste0("seg_", m)), height = "320px")),
          shiny::column(5, shiny::plotOutput(ns(paste0("res_", m)), height = "320px"))
        )
      }))
    })

    # One segmented and one residuals plot per method, following the sensor
    # and the threshold chosen.
    shiny::observe({
      f <- found()
      shiny::req(f)
      for (m in unique(f$fits$method)) {
        local({
          method <- m
          diag <- shiny::reactive({
            s <- input$diag_sensor %||% "outer"
            id <- paste0(s, "_", method)
            comp <- f$comparisons[[id]]
            shiny::validate(shiny::need(
              !is.null(comp) && is.data.frame(comp$merged_data),
              paste("No regression for", method, "on the", s, "sensor.")
            ))
            fit <- f$fits[f$fits$sensor_position == s & f$fits$method == method, , drop = FALSE]
            manual <- identical(input[[paste0("thr_mode_", id)]], "manual")
            threshold <- if (manual) num_or_null(input[[paste0("thr_value_", id)]]) else fit$threshold[1]
            calibration_diagnostic_data(comp, threshold, manual = manual)
          })
          output[[paste0("seg_", method)]] <- shiny::renderPlot({
            calibration_segmented_ggplot(diag(), method, input$diag_sensor %||% "outer")
          })
          output[[paste0("res_", method)]] <- shiny::renderPlot({
            calibration_residuals_ggplot(diag(), method)
          })
        })
      }
    })

    shiny::observeEvent(input$run, {
      sec <- input$secondary
      if (length(sec) == 0) sec <- NULL
      args <- list(
        secondary = sec,
        threshold = manual_thresholds(),
        regression = setting_arg(regression(), regression_default())
      )
      run_step(project, "calibrate_methods", args, label = "Calibration")
    })

    output$plot <- plotly::renderPlotly({
      x <- project()
      shiny::req(x)
      shiny::validate(
        shiny::need(
          !is.null(x$calibration) && !is.null(x$calibration$fits),
          "Calibrate to see the calibration fits."
        )
      )
      d <- tryCatch(
        sapfluxr::plot_data(x, "calibration"),
        error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e)))
      )
      apply_plot_elements(calibration_plotly(d, attr(d, "fits")), input$plot_elements)
    })
  })
}

#' What the breakpoints depend on
#'
#' @param x A `sapflow` object or `NULL`.
#' @return The history up to calibration, to tell when found breakpoints are
#'   out of date.
#' @keywords internal
#' @noRd
calibration_key <- function(x) {
  if (is.null(x)) return(NULL)
  steps <- vapply(x$history, function(h) h$step %||% "", character(1))
  keep <- !steps %in% c("calibrate_methods", "apply_sdma", "calc_flux_density",
                        "integrate_flux", "aggregate_flux")
  x$history[keep]
}

#' Paired readings and the two-segment fit for one sensor and method
#'
#' @param comp A breakpoint regression from `x$calibration$comparisons`.
#' @param threshold The breakpoint or the threshold entered (cm/hr).
#' @param manual Whether the threshold was entered by hand: the two segments
#'   are then fitted either side of it; otherwise the segmented regression's
#'   own fit is used where it can be.
#' @return Data frame of `primary` (HRM), `secondary`, `fitted` and
#'   `residual` (cm/hr), with attributes `"threshold"`, `"r_squared"` and
#'   `"manual"`.
#' @keywords internal
#' @noRd
calibration_diagnostic_data <- function(comp, threshold, manual = FALSE) {
  md <- comp$merged_data
  d <- data.frame(primary = as.numeric(md$Vh_cm_hr_primary),
                  secondary = as.numeric(md$Vh_cm_hr_secondary))
  d <- d[is.finite(d$primary) & is.finite(d$secondary), , drop = FALSE]
  fitted <- NULL
  if (!manual && !is.null(comp$segmented_model)) {
    fitted <- tryCatch(
      as.numeric(stats::predict(comp$segmented_model,
                                newdata = data.frame(Vh_cm_hr_primary = d$primary))),
      error = function(e) NULL
    )
  }
  if (is.null(fitted) || length(fitted) != nrow(d)) {
    fitted <- rep(NA_real_, nrow(d))
    if (length(threshold) == 1L && is.finite(threshold)) {
      for (side in list(d$primary <= threshold, d$primary > threshold)) {
        if (sum(side) >= 5L) {
          fit <- stats::lm(secondary ~ primary, data = d[side, , drop = FALSE])
          fitted[side] <- stats::predict(fit, newdata = d[side, , drop = FALSE])
        }
      }
    } else {
      fitted <- as.numeric(stats::fitted(stats::lm(secondary ~ primary, data = d)))
    }
  }
  d$fitted <- fitted
  d$residual <- d$secondary - d$fitted
  ok <- is.finite(d$residual)
  r2 <- 1 - sum(d$residual[ok]^2) / sum((d$secondary[ok] - mean(d$secondary[ok]))^2)
  attr(d, "threshold") <- threshold
  attr(d, "r_squared") <- r2
  attr(d, "manual") <- manual
  d
}

#' Segmented regression of a method on HRM
#'
#' @param d Data frame from `calibration_diagnostic_data()`.
#' @param method The secondary method.
#' @param sensor The sensor position.
#' @return A ggplot.
#' @keywords internal
#' @noRd
calibration_segmented_ggplot <- function(d, method, sensor) {
  threshold <- attr(d, "threshold")
  has_thr <- length(threshold) == 1L && is.finite(threshold)
  subtitle <- paste0(
    plot_sensor_label(sensor),
    if (has_thr) sprintf("; %s threshold %.1f cm/hr (dashed)",
                         if (isTRUE(attr(d, "manual"))) "chosen" else "breakpoint", threshold),
    sprintf("\nR\u00b2 %.3f; 1:1 line dotted", attr(d, "r_squared"))
  )
  ord <- order(d$primary)
  line <- d[ord, , drop = FALSE]
  p <- ggplot2::ggplot(d, ggplot2::aes(x = primary, y = secondary)) +
    ggplot2::geom_point(alpha = 0.25, colour = "grey40", size = 0.8) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dotted", colour = "#0072B2") +
    ggplot2::geom_line(data = line[is.finite(line$fitted), , drop = FALSE],
                       ggplot2::aes(y = fitted), colour = "#D55E00", linewidth = 1) +
    ggplot2::labs(x = "HRM (cm/hr)", y = paste0(method, " (cm/hr)"),
                  title = paste(method, "against HRM"), subtitle = subtitle) +
    ggplot2::theme_classic(base_size = 11) +
    ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5),
                   plot.subtitle = ggplot2::element_text(hjust = 0.5))
  if (has_thr) {
    p <- p + ggplot2::geom_vline(xintercept = threshold, linetype = "dashed",
                                 colour = "#009E73", linewidth = 0.8)
  }
  p
}

#' Residuals of the segmented regression
#'
#' @param d Data frame from `calibration_diagnostic_data()`.
#' @param method The secondary method.
#' @return A ggplot.
#' @keywords internal
#' @noRd
calibration_residuals_ggplot <- function(d, method) {
  threshold <- attr(d, "threshold")
  d <- d[is.finite(d$residual), , drop = FALSE]
  p <- ggplot2::ggplot(d, ggplot2::aes(x = primary, y = residual)) +
    ggplot2::geom_point(alpha = 0.25, colour = "grey40", size = 0.8) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = "#D55E00") +
    ggplot2::labs(x = "HRM (cm/hr)", y = "Residual (cm/hr)", title = "Residuals",
                  subtitle = paste(method, "minus the segmented fit")) +
    ggplot2::theme_classic(base_size = 11) +
    ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5),
                   plot.subtitle = ggplot2::element_text(hjust = 0.5))
  if (length(threshold) == 1L && is.finite(threshold)) {
    p <- p + ggplot2::geom_vline(xintercept = threshold, linetype = "dashed",
                                 colour = "#009E73")
  }
  p
}
