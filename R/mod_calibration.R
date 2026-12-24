#' Calibration module UI
#'
#' Modelled on the earlier app: find each sensor and method's breakpoint,
#' review the segmented regression and its residuals, keep the breakpoint or
#' set one by hand, choose each method's calibration window in Peclet
#' numbers, then calibrate.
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
              "The breakpoint is where HRM stops keeping up with the other method: a plot of one against the other bends there. Ticking this also tests whether the relation is curved above the breakpoint, and keeps the result with the analysis. The breakpoint and the calibration are the same either way."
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
          title = "Breakpoints and windows",
          status = "primary",
          solidHeader = TRUE,
          help_text(
            "HRM is reliable below the breakpoint. Look at the plots, then keep the",
            "one found (Auto) or enter your own (Manual). Each method is",
            "fitted to HRM only inside its window. The window is set in",
            label_help("Peclet numbers.", peclet_help())
          ),
          shiny::uiOutput(ns("breakpoint_controls")),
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
          plot_controls(
            left = shiny::checkboxGroupInput(ns("plot_methods"), "Methods to show",
                                             choices = character(0), inline = TRUE),
            sensors = plot_sensors_input(ns("plot_layout")),
            elements = plot_elements_input(ns("plot_elements"))
          ),
          plotly::plotlyOutput(ns("plot"), height = "480px"),
          plot_download(ns("download_plot"), ns("recreate_plot"))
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
      # The breakpoints do not depend on the window, so they are found with
      # every reading up to the breakpoint: a narrow window cannot hide them.
      result <- shiny::withProgress(
        message = "Finding breakpoints", value = 0.5,
        capture_conditions(function() {
          sapfluxr::calibrate_methods(x, secondary = sec, regression = regression(),
                                      window = c(0, "breakpoint"), min_points = 1)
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

    output$breakpoint_controls <- shiny::renderUI({
      f <- found()
      if (is.null(f)) {
        return(help_text("Press \"Find breakpoints\" to see them here, or calibrate",
                         "straight away with the breakpoints found automatically."))
      }
      fits <- f$fits
      x <- shiny::isolate(project())
      rows <- lapply(unique(fits$method), function(m) {
        sensor_rows <- lapply(plot_sensor_order(fits$sensor_position[fits$method == m]), function(s) {
          fit <- fits[fits$method == m & fits$sensor_position == s, , drop = FALSE][1, ]
          id <- paste0(s, "_", m)
          seg_r2 <- f$comparisons[[id]]$r_squared %||% NA_real_
          found_txt <- if (is.finite(fit$breakpoint)) {
            sprintf("%.1f cm/hr%s", fit$breakpoint,
                    if (is.finite(seg_r2)) sprintf(" (R\u00b2 %.2f)", seg_r2) else "")
          } else {
            "none found"
          }
          if (!isTRUE(fit$calibrated) && identical(fit$reason, "no_daily_flow")) {
            found_txt <- "no daily flow: left uncalibrated"
          }
          mode_id <- ns(paste0("bp_mode_", id))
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
                  shiny::numericInput(ns(paste0("bp_value_", id)), NULL,
                                      value = if (is.finite(fit$breakpoint)) round(fit$breakpoint, 1) else 5,
                                      min = 0, step = 0.5, width = "100%")
                )
              )
            )
          )
        })
        shiny::tagList(shiny::tags$h5(m, style = "border-bottom: 1px solid #ddd;"),
                       sensor_rows, window_controls(ns, m, default_window(x, m)))
      })
      shiny::tagList(rows)
    })

    # Each method's window as entered, by method name.
    windows <- shiny::reactive({
      f <- found()
      if (is.null(f)) return(NULL)
      methods <- unique(f$fits$method)
      stats::setNames(lapply(methods, function(m) {
        mode <- input[[paste0("win_upper_mode_", m)]] %||% "breakpoint"
        list(lower = num_or_null(input[[paste0("win_lower_", m)]]),
             upper = if (identical(mode, "peclet")) {
               num_or_null(input[[paste0("win_upper_", m)]]) %||% NA_real_
             } else {
               NA_real_
             })
      }), methods)
    })

    # Manual breakpoints as calibrate_methods() takes them: c(outer_MHR = 7).
    manual_breakpoints <- shiny::reactive({
      f <- found()
      if (is.null(f)) return(NULL)
      pairs <- unique(paste0(f$fits$sensor_position, "_", f$fits$method))
      out <- numeric(0)
      for (id in pairs) {
        if (identical(input[[paste0("bp_mode_", id)]], "manual")) {
          v <- num_or_null(input[[paste0("bp_value_", id)]])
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
    # and the breakpoint chosen.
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
            manual <- identical(input[[paste0("bp_mode_", id)]], "manual")
            breakpoint <- if (manual) num_or_null(input[[paste0("bp_value_", id)]]) else fit$breakpoint[1]
            calibration_diagnostic_data(comp, breakpoint, manual = manual)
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
        breakpoint = manual_breakpoints(),
        regression = setting_arg(regression(), regression_default()),
        window = window_args(windows(), project())
      )
      run_step(project, "calibrate_methods", args, label = "Calibration")
    })

    # The calibrated methods, offered in "Methods to show".
    plot_methods_offered <- shiny::reactiveVal(NULL)
    shiny::observe({
      x <- project()
      fits <- if (!is.null(x) && !is.null(x$calibration)) x$calibration$fits
      avail <- if (is.data.frame(fits)) {
        sort(unique(as.character(fits$method[fits$calibrated %in% TRUE])))
      } else {
        character(0)
      }
      if (identical(avail, shiny::isolate(plot_methods_offered()))) return()
      plot_methods_offered(avail)
      selected <- intersect(shiny::isolate(input$plot_methods), avail)
      if (length(selected) == 0L) selected <- avail
      shiny::updateCheckboxGroupInput(session, "plot_methods", choices = avail,
                                      selected = selected, inline = TRUE)
    })

    plotted <- shiny::reactive({
      x <- project()
      shiny::req(x)
      shiny::validate(
        shiny::need(
          !is.null(x$calibration) && !is.null(x$calibration$fits),
          "Calibrate to see the calibration fits."
        ),
        shiny::need(length(input$plot_methods) > 0L, "Select at least one method to show.")
      )
      d <- tryCatch(
        sapfluxr::plot_data(x, "calibration"),
        error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e)))
      )
      fits <- attr(d, "fits")
      d <- d[d$method %in% input$plot_methods, , drop = FALSE]
      attr(d, "fits") <- fits[fits$method %in% input$plot_methods, , drop = FALSE]
      d
    })

    output$plot <- render_plotly({
      d <- plotted()
      p <- calibration_plotly(d, attr(d, "fits"), layout = input$plot_layout %||% "separate")
      apply_plot_elements(p, input$plot_elements)
    })

    output$download_plot <- shiny::downloadHandler(
      filename = function() paste0(project()$tree$tree_id %||% "tree", "_calibration.csv"),
      content = function(file) {
        d <- plotted()
        if ("datetime" %in% names(d)) d$datetime <- format(d$datetime, "%Y-%m-%d %H:%M:%S")
        utils::write.csv(as.data.frame(d), file, row.names = FALSE)
      }
    )

    shiny::observeEvent(input$recreate_plot, {
      d <- recreate_data(session, plotted)
      if (is.null(d)) return()
      all_methods <- plot_methods_offered()
      add_plot_command(session, "Calibration (Calibration page)", plot_command(
        "plot_calibration",
        list(methods = if (!setequal(input$plot_methods, all_methods)) input$plot_methods),
        elements = input$plot_elements
      ))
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

#' The configured calibration window for a method
#'
#' As `calibrate_methods()` looks it up: the method, the method without its
#' `_SG` suffix, then the default.
#'
#' @param x A `sapflow` object or `NULL` (package settings).
#' @param method Secondary method name.
#' @return `list(lower, upper)` in Peclet numbers; `upper` is `NA` for "up to
#'   the breakpoint".
#' @keywords internal
#' @noRd
default_window <- function(x, method) {
  config <- analysis_setting(x, "calibration.window") %||% list()
  for (key in unique(c(method, sub("_SG$", "", method), "default"))) {
    if (key %in% names(config)) {
      w <- unlist(config[[key]], use.names = FALSE)
      if (length(w) != 2L) break
      up <- w[[2L]]
      return(list(
        lower = as.numeric(w[[1L]]),
        upper = if (identical(tolower(as.character(up)), "breakpoint")) NA_real_ else as.numeric(up)
      ))
    }
  }
  list(lower = 0, upper = NA_real_)
}

#' The window argument for calibrate_methods()
#'
#' Only the methods whose window differs from the settings, so the script
#' stays short.
#'
#' @param windows Named list by method of `list(lower, upper)`, as entered.
#' @param x A `sapflow` object, for the settings.
#' @return A named list such as `list(MHR = c(0.2, "breakpoint"))`, or `NULL`.
#' @keywords internal
#' @noRd
window_args <- function(windows, x) {
  out <- list()
  for (m in names(windows)) {
    w <- windows[[m]]
    if (is.null(w$lower) || !is.finite(w$lower)) next
    d <- default_window(x, m)
    same_upper <- if (is.na(w$upper)) is.na(d$upper) else isTRUE(all.equal(w$upper, d$upper))
    if (isTRUE(all.equal(w$lower, d$lower)) && same_upper) next
    out[[m]] <- if (is.na(w$upper)) c(w$lower, "breakpoint") else c(w$lower, w$upper)
  }
  if (length(out) == 0L) NULL else out
}

#' Window inputs for one method
#'
#' @param ns Namespace function.
#' @param method Secondary method name.
#' @param window Its starting window, from `default_window()`.
#' @return UI tags.
#' @keywords internal
#' @noRd
window_controls <- function(ns, method, window) {
  mode_id <- ns(paste0("win_upper_mode_", method))
  shiny::div(
    style = "margin-bottom: 10px;",
    shiny::tags$strong(label_help(
      "Calibration window (Peclet numbers)",
      paste("Only readings inside this window are used to fit the method to HRM.",
            "The MHR window starts at 0.3 because MHR rises more steeply against HRM",
            "as flow increases, and the Tmax window at 0.7 because Tmax meets HRM only",
            "from about there. Starting lower makes the calibrated method read too",
            "high at fast flow. Choose Breakpoint to end the window at the breakpoint",
            "above, or Peclet to enter a Peclet number.")
    )),
    shiny::fluidRow(
      shiny::column(
        3,
        shiny::numericInput(ns(paste0("win_lower_", method)), "From",
                            value = window$lower, min = 0, step = 0.05, width = "100%")
      ),
      shiny::column(
        5,
        shiny::selectInput(mode_id, "To",
                           choices = c("Breakpoint" = "breakpoint", "Peclet" = "peclet"),
                           selected = if (is.na(window$upper)) "breakpoint" else "peclet",
                           width = "100%")
      ),
      shiny::column(
        4,
        shiny::conditionalPanel(
          condition = sprintf("input['%s'] == 'peclet'", mode_id),
          shiny::numericInput(ns(paste0("win_upper_", method)), "Peclet",
                              value = if (is.na(window$upper)) 1 else window$upper,
                              min = 0, step = 0.05, width = "100%")
        )
      )
    )
  )
}

#' Paired readings and the two-segment fit for one sensor and method
#'
#' @param comp A breakpoint regression from `x$calibration$comparisons`.
#' @param breakpoint The breakpoint found or entered (cm/hr).
#' @param manual Whether the breakpoint was entered by hand: the two segments
#'   are then fitted either side of it; otherwise the segmented regression's
#'   own fit is used where it can be.
#' @return Data frame of `primary` (HRM), `secondary`, `fitted` and
#'   `residual` (cm/hr), with attributes `"breakpoint"`, `"r_squared"` and
#'   `"manual"`.
#' @keywords internal
#' @noRd
calibration_diagnostic_data <- function(comp, breakpoint, manual = FALSE) {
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
    if (length(breakpoint) == 1L && is.finite(breakpoint)) {
      for (side in list(d$primary <= breakpoint, d$primary > breakpoint)) {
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
  attr(d, "breakpoint") <- breakpoint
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
  breakpoint <- attr(d, "breakpoint")
  has_bp <- length(breakpoint) == 1L && is.finite(breakpoint)
  subtitle <- paste0(
    plot_sensor_label(sensor),
    if (has_bp) sprintf("; %s %.1f cm/hr (dashed)",
                        if (isTRUE(attr(d, "manual"))) "your breakpoint" else "breakpoint",
                        breakpoint),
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
  if (has_bp) {
    p <- p + ggplot2::geom_vline(xintercept = breakpoint, linetype = "dashed",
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
  breakpoint <- attr(d, "breakpoint")
  d <- d[is.finite(d$residual), , drop = FALSE]
  p <- ggplot2::ggplot(d, ggplot2::aes(x = primary, y = residual)) +
    ggplot2::geom_point(alpha = 0.25, colour = "grey40", size = 0.8) +
    ggplot2::geom_hline(yintercept = 0, linetype = "dashed", colour = "#D55E00") +
    ggplot2::labs(x = "HRM (cm/hr)", y = "Residual (cm/hr)", title = "Residuals",
                  subtitle = paste(method, "minus the segmented fit")) +
    ggplot2::theme_classic(base_size = 11) +
    ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5),
                   plot.subtitle = ggplot2::element_text(hjust = 0.5))
  if (length(breakpoint) == 1L && is.finite(breakpoint)) {
    p <- p + ggplot2::geom_vline(xintercept = breakpoint, linetype = "dashed",
                                 colour = "#009E73")
  }
  p
}
