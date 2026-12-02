#' Velocity calculation module UI
#'
#' @param id Module namespace identifier.
#'
#' @keywords internal
#' @noRd
mod_velocity_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::fluidRow(
    shiny::column(
      4,
      shinydashboard::box(
        width = NULL,
        title = "Settings",
        status = "primary",
        solidHeader = TRUE,
        shiny::uiOutput(ns("input_note")),
        shiny::checkboxGroupInput(
          ns("methods"),
          "Methods",
          choices = c(
            "Heat ratio (HRM)" = "HRM",
            "Maximum heat ratio (MHR)" = "MHR",
            "Tmax, Cohen" = "Tmax_Coh",
            "Tmax, Kluitenberg" = "Tmax_Klu"
          ),
          selected = c("HRM", "MHR")
        ),
        shiny::selectInput(
          ns("baseline"),
          "Pre-pulse baseline",
          choices = c(
            "Default" = "",
            "Mean of 30 s before the pulse" = "mean_30s",
            "Mean of the last 3 s" = "mean_3s",
            "Slope and intercept" = "slope_intercept"
          )
        ),
        shiny::radioButtons(
          ns("smoothing"),
          "Smoothing",
          choices = c(
            "None" = "none",
            "Savitzky-Golay" = "sg"
          ),
          selected = "none"
        ),
        shiny::conditionalPanel(
          condition = "input.smoothing == 'sg'",
          ns = ns,
          shiny::numericInput(
            ns("sg_window"),
            "Smoothing window (s, blank = default)",
            value = NA,
            min = 1
          ),
          shiny::numericInput(
            ns("sg_order"),
            "Polynomial order (blank = default)",
            value = NA,
            min = 1,
            step = 1
          )
        ),
        shiny::numericInput(
          ns("k"),
          "Thermal diffusivity k (cm2/s, blank = from wood properties)",
          value = NA,
          step = 0.0001
        ),
        shiny::numericInput(
          ns("probe_spacing"),
          "Probe spacing (cm, blank = from probe)",
          value = NA,
          step = 0.05
        ),
        shiny::checkboxInput(
          ns("fill_missing"),
          "Add rows for missing pulses",
          value = TRUE
        ),
        shiny::actionButton(
          ns("run"),
          "Calculate",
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
        title = "Velocity",
        status = "info",
        solidHeader = TRUE,
        shiny::checkboxGroupInput(
          ns("plot_methods"),
          "Methods to show",
          choices = character(0),
          inline = TRUE
        ),
        shiny::plotOutput(ns("velocity_plot"), height = "420px")
      ),
      shinydashboard::box(
        width = NULL,
        title = "Summary",
        status = "info",
        solidHeader = TRUE,
        DT::DTOutput(ns("summary_table"))
      ),
      shinydashboard::box(
        width = NULL,
        title = "Pulse trace",
        status = "info",
        solidHeader = TRUE,
        shiny::conditionalPanel(
          condition = "output.has_pulses == 'yes'",
          ns = ns,
          shiny::fluidRow(
            shiny::column(
              6,
              shiny::numericInput(
                ns("pulse_id"),
                "Pulse ID",
                value = NA,
                step = 1
              )
            ),
            shiny::column(
              6,
              shiny::div(
                style = "margin-top: 25px;",
                shiny::actionButton(
                  ns("random_pulse"),
                  "Random pulse",
                  icon = shiny::icon("random")
                )
              )
            )
          ),
          shiny::plotOutput(ns("pulse_plot"), height = "420px")
        ),
        shiny::conditionalPanel(
          condition = "output.has_pulses != 'yes'",
          ns = ns,
          shiny::uiOutput(ns("pulse_empty_note"))
        )
      )
    )
  )
}

#' Velocity calculation module server
#'
#' @param id Module namespace identifier.
#' @param project A reactiveVal holding the sapflow object or NULL.
#' @param status A reactive returning pipeline_status(project()) or NULL.
#'
#' @keywords internal
#' @noRd
mod_velocity_server <- function(id, project, status) {
  shiny::moduleServer(id, function(input, output, session) {
    output$banner <- shiny::renderUI(
      step_banner(step_state(status(), "calc_velocity"), "Velocity calculation")
    )

    output$input_note <- shiny::renderUI({
      x <- project()
      if (!is.null(x) && identical(x$capabilities$input_type, "velocity")) {
        help_text(
          "The logger already calculated velocities. Running this recalculates HRM and MHR from the stored temperature ratios (for example with a measured thermal diffusivity k), keeping the imported values. Other methods are ignored."
        )
      }
    })

    output$has_pulses <- shiny::renderText({
      x <- project()
      has_raw <- !is.null(x) &&
        !is.null(x$pulses) &&
        !is.null(x$pulses$measurements) &&
        nrow(x$pulses$measurements) > 0L
      if (has_raw) "yes" else "no"
    })
    shiny::outputOptions(output, "has_pulses", suspendWhenHidden = FALSE)

    output$pulse_empty_note <- shiny::renderUI({
      x <- project()
      if (is.null(x)) {
        help_text("Start an analysis to inspect pulse traces.")
      } else {
        help_text("Imported velocities have no raw temperature traces.")
      }
    })

    shiny::observe({
      x <- project()
      avail <- analysis_methods(x)$methods
      current <- shiny::isolate(input$plot_methods)
      selected <- intersect(current, avail)
      if (length(selected) == 0L) {
        selected <- avail
      }
      shiny::updateCheckboxGroupInput(
        session,
        "plot_methods",
        choices = avail,
        selected = selected,
        inline = TRUE
      )
    })

    shiny::observe({
      x <- project()
      if (is.null(x) || is.null(x$pulses) || is.null(x$pulses$measurements)) {
        return()
      }
      ids <- sort(unique(x$pulses$measurements$pulse_id))
      ids <- ids[!is.na(ids)]
      if (length(ids) == 0L) {
        return()
      }
      rng <- range(ids)
      current <- shiny::isolate(input$pulse_id)
      val <- if (!is.null(current) && !is.na(current) && current %in% ids) {
        current
      } else {
        ids[1L]
      }
      shiny::updateNumericInput(
        session,
        "pulse_id",
        min = rng[1L],
        max = rng[2L],
        value = val
      )
    })

    shiny::observeEvent(input$random_pulse, {
      x <- project()
      shiny::req(x, !is.null(x$pulses), !is.null(x$pulses$measurements))
      ids <- unique(x$pulses$measurements$pulse_id)
      ids <- ids[!is.na(ids)]
      shiny::req(length(ids) > 0L)
      chosen <- if (length(ids) == 1L) ids else sample(ids, 1L)
      shiny::updateNumericInput(session, "pulse_id", value = chosen)
    })

    shiny::observeEvent(input$run, {
      x <- project()
      methods <- input$methods
      if (!is.null(x) && identical(x$capabilities$input_type, "velocity")) {
        methods <- intersect(methods, c("HRM", "MHR"))
        if (length(methods) == 0L) {
          notify(
            "Select HRM or MHR to recalculate imported velocities.",
            type = "error"
          )
          return()
        }
      } else if (length(methods) == 0L) {
        notify("Select at least one velocity method.", type = "error")
        return()
      }

      is_sg <- identical(input$smoothing, "sg")
      args <- list(
        methods = methods,
        baseline = text_or_null(input$baseline),
        smoothing = input$smoothing,
        sg_window = if (is_sg) num_or_null(input$sg_window) else NULL,
        sg_order = if (is_sg) num_or_null(input$sg_order) else NULL,
        k = num_or_null(input$k),
        probe_spacing = num_or_null(input$probe_spacing),
        fill_missing = isTRUE(input$fill_missing)
      )
      run_step(project, "calc_velocity", args, label = "Velocity calculation")
    })

    output$velocity_plot <- shiny::renderPlot({
      x <- project()
      shiny::req(x)
      vel <- x$velocity
      shiny::validate(
        shiny::need(
          !is.null(vel) && nrow(vel) > 0L,
          "Run velocity calculation to see this plot."
        )
      )
      sel <- input$plot_methods
      shiny::validate(
        shiny::need(length(sel) > 0L, "Select at least one method to show.")
      )
      tryCatch(
        sapfluxr::plot_velocity(x, column = "vh_raw_cm_hr", methods = sel),
        error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e)))
      )
    })

    output$summary_table <- DT::renderDT({
      x <- project()
      shiny::req(x)
      vel <- x$velocity
      shiny::validate(
        shiny::need(
          !is.null(vel) && nrow(vel) > 0L,
          "Run velocity calculation to see the summary."
        )
      )
      df <- as.data.frame(vel, stringsAsFactors = FALSE)
      grp <- interaction(df$method, df$sensor_position, drop = TRUE)
      parts <- split(df, grp)
      rows <- lapply(parts, function(d) {
        vals <- d$vh_raw_cm_hr
        n_total <- nrow(d)
        n_ok <- sum(!is.na(d$quality_flag) & d$quality_flag == "OK")
        n_val <- sum(!is.na(vals))
        pct_val <- if (n_total > 0L) 100 * n_val / n_total else NA_real_
        med <- if (n_val > 0L) stats::median(vals, na.rm = TRUE) else NA_real_
        p95 <- if (n_val > 0L) {
          unname(stats::quantile(vals, probs = 0.95, na.rm = TRUE))
        } else {
          NA_real_
        }
        data.frame(
          Method = as.character(d$method[1L]),
          Sensor = as.character(d$sensor_position[1L]),
          Pulses = n_total,
          OK = n_ok,
          `With value (%)` = round(pct_val, 1),
          `Median Vh (cm/hr)` = med,
          `95th percentile (cm/hr)` = p95,
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
      })
      summary_df <- do.call(rbind, rows)
      summary_df <- summary_df[order(summary_df$Method, summary_df$Sensor), , drop = FALSE]
      rownames(summary_df) <- NULL
      app_table(summary_df)
    })

    output$pulse_plot <- shiny::renderPlot({
      x <- project()
      shiny::req(x, !is.null(x$pulses))
      pid <- num_or_null(input$pulse_id)
      shiny::validate(
        shiny::need(!is.null(pid), "Enter a pulse ID to plot its trace.")
      )
      tryCatch(
        sapfluxr::plot_pulse(x, pulse_id = pid),
        error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e)))
      )
    })
  })
}
