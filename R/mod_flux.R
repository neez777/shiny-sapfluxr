#' Flux (water use) module UI
#'
#' @param id Module namespace identifier.
#' @keywords internal
#' @noRd
mod_flux_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::fluidRow(
    shiny::column(
      4,
      shinydashboard::box(
        width = NULL,
        title = "1. Sap flux density",
        status = "primary",
        solidHeader = TRUE,
        shiny::radioButtons(
          ns("temperature"),
          "Wood temperature for Z",
          choices = c(
            "Constant (from the wood properties)" = "constant",
            "Fixed wood temperature" = "static",
            "Each pulse's pre-pulse temperature" = "dynamic"
          ),
          selected = "constant"
        ),
        shiny::conditionalPanel(
          condition = "input.temperature == 'static'",
          ns = ns,
          shiny::numericInput(
            ns("temperature_c"),
            "Wood temperature (degrees C)",
            value = 20
          )
        ),
        shiny::actionButton(
          ns("run_density"),
          "Calculate",
          icon = shiny::icon("play"),
          class = "btn-primary"
        )
      ),
      shinydashboard::box(
        width = NULL,
        title = "2. Whole-tree flow",
        status = "primary",
        solidHeader = TRUE,
        shiny::radioButtons(
          ns("method"),
          "Unmeasured inner sapwood",
          choices = c(
            "Linear decay to the heartwood" = "linear_decay",
            "Constant velocity" = "constant_velocity"
          ),
          selected = "linear_decay"
        ),
        shiny::checkboxGroupInput(
          ns("sensors"),
          "Sensors",
          choices = c("Outer" = "outer", "Inner" = "inner"),
          selected = c("outer", "inner")
        ),
        help_text("Leave out a sensor that has failed or sits in heartwood."),
        shiny::checkboxGroupInput(
          ns("methods"),
          "Methods (none ticked = all with values)",
          choices = character(0),
          selected = character(0)
        ),
        shiny::tags$h5("Tree dimensions (blank = from the wood properties)"),
        shiny::numericInput(ns("dbh"), "DBH (cm)", value = NA),
        shiny::numericInput(
          ns("bark_thickness_dbh"),
          "Bark thickness at DBH (cm)",
          value = NA
        ),
        shiny::numericInput(
          ns("bark_thickness_probe"),
          "Bark thickness at probe (cm)",
          value = NA
        ),
        shiny::numericInput(
          ns("sapwood_thickness"),
          "Sapwood thickness (cm)",
          value = NA
        ),
        shiny::actionButton(
          ns("run_integrate"),
          "Integrate",
          icon = shiny::icon("play"),
          class = "btn-primary"
        )
      ),
      shinydashboard::box(
        width = NULL,
        title = "3. Totals",
        status = "primary",
        solidHeader = TRUE,
        shiny::checkboxGroupInput(
          ns("periods"),
          "Periods",
          choices = c("Daily" = "daily", "Hourly" = "hourly"),
          selected = c("daily", "hourly")
        ),
        shiny::numericInput(
          ns("min_completeness"),
          "Minimum completeness (0-1, blank = keep all)",
          value = NA,
          min = 0,
          max = 1,
          step = 0.05
        ),
        shiny::actionButton(
          ns("run_aggregate"),
          "Total",
          icon = shiny::icon("play"),
          class = "btn-primary"
        )
      )
    ),
    shiny::column(
      8,
      shiny::uiOutput(ns("banner_density")),
      shiny::uiOutput(ns("banner_integrate")),
      shiny::uiOutput(ns("banner_aggregate")),
      shinydashboard::box(
        width = NULL,
        title = "Water use",
        status = "info",
        solidHeader = TRUE,
        shiny::selectInput(
          ns("plot_level"),
          "Level",
          choices = c(
            "Daily totals" = "daily",
            "Hourly totals" = "hourly",
            "Whole-tree flow" = "tree",
            "Sap flux density" = "density"
          ),
          selected = "daily"
        ),
        shiny::plotOutput(ns("plot"), height = "420px")
      ),
      shinydashboard::box(
        width = NULL,
        title = "Daily totals",
        status = "info",
        solidHeader = TRUE,
        DT::DTOutput(ns("daily_table"))
      ),
      shinydashboard::box(
        width = NULL,
        title = "Sapwood areas",
        status = "info",
        solidHeader = TRUE,
        shiny::tags$p(shiny::textOutput(ns("total_area"), inline = TRUE)),
        DT::DTOutput(ns("rings_table"))
      )
    )
  )
}

#' Flux (water use) module server
#'
#' @param id Module namespace identifier.
#' @param project ReactiveVal holding the current sapflow object or NULL.
#' @param status Reactive returning pipeline_status(x) or NULL.
#' @keywords internal
#' @noRd
mod_flux_server <- function(id, project, status) {
  shiny::moduleServer(id, function(input, output, session) {
    output$banner_density <- shiny::renderUI(
      step_banner(step_state(status(), "calc_flux_density"), "Sap flux density")
    )
    output$banner_integrate <- shiny::renderUI(
      step_banner(step_state(status(), "integrate_flux"), "Radial integration")
    )
    output$banner_aggregate <- shiny::renderUI(
      step_banner(step_state(status(), "aggregate_flux"), "Aggregation")
    )

    shiny::observe({
      x <- project()
      methods <- analysis_methods(x)$methods
      current <- shiny::isolate(input$methods)
      selected <- intersect(current, methods)
      shiny::updateCheckboxGroupInput(
        session,
        "methods",
        choices = methods,
        selected = selected
      )
    })

    shiny::observeEvent(input$run_density, {
      temp_mode <- input$temperature
      args <- list(
        temperature = temp_mode,
        temperature_c = if (identical(temp_mode, "static")) {
          num_or_null(input$temperature_c)
        } else {
          NULL
        }
      )
      run_step(project, "calc_flux_density", args, label = "Sap flux density")
    })

    shiny::observeEvent(input$run_integrate, {
      selected_sensors <- input$sensors
      if (length(selected_sensors) == 0L) {
        notify("Select at least one sensor to integrate.", type = "warning")
        return()
      }

      geom_raw <- list(
        dbh = num_or_null(input$dbh),
        bark_thickness_dbh = num_or_null(input$bark_thickness_dbh),
        bark_thickness_probe = num_or_null(input$bark_thickness_probe),
        sapwood_thickness = num_or_null(input$sapwood_thickness)
      )
      geom <- Filter(Negate(is.null), geom_raw)
      geometry <- if (length(geom) > 0L) geom else NULL

      selected_methods <- input$methods
      if (length(selected_methods) == 0L) {
        selected_methods <- NULL
      }

      args <- list(
        method = input$method,
        sensors = selected_sensors,
        methods = selected_methods,
        geometry = geometry
      )
      run_step(project, "integrate_flux", args, label = "Radial integration")
    })

    shiny::observeEvent(input$run_aggregate, {
      selected_periods <- input$periods
      if (length(selected_periods) == 0L) {
        notify("Select at least one period to total.", type = "warning")
        return()
      }

      args <- list(
        periods = selected_periods,
        min_completeness = num_or_null(input$min_completeness)
      )
      run_step(project, "aggregate_flux", args, label = "Aggregation")
    })

    output$plot <- shiny::renderPlot({
      x <- project()
      shiny::req(x)
      level <- input$plot_level
      level_label <- switch(
        level,
        daily = "daily totals",
        hourly = "hourly totals",
        tree = "whole-tree flow",
        density = "sap flux density",
        "water use"
      )
      shiny::validate(
        shiny::need(
          !is.null(x$flux) && !is.null(x$flux[[level]]),
          paste0("Run the flux steps to see ", level_label, ".")
        )
      )
      tryCatch(
        sapfluxr::plot_flux(x, level = level),
        error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e)))
      )
    })

    output$daily_table <- DT::renderDT({
      x <- project()
      shiny::req(x)
      shiny::validate(
        shiny::need(
          !is.null(x$flux) && !is.null(x$flux$daily),
          "Run aggregation to see daily totals."
        )
      )
      app_table(sapfluxr::flux(x, "daily"))
    })

    output$total_area <- shiny::renderText({
      x <- project()
      shiny::req(
        x,
        !is.null(x$flux),
        !is.null(x$flux$areas),
        !is.null(x$flux$areas$total_sapwood_area_cm2)
      )
      sprintf(
        "Total sapwood area: %.2f cm2",
        as.numeric(x$flux$areas$total_sapwood_area_cm2)
      )
    })

    output$rings_table <- DT::renderDT({
      x <- project()
      shiny::req(x)
      shiny::validate(
        shiny::need(
          !is.null(x$flux) &&
            !is.null(x$flux$areas) &&
            !is.null(x$flux$areas$rings),
          "Run radial integration to see sapwood areas."
        )
      )
      app_table(x$flux$areas$rings)
    })
  })
}
