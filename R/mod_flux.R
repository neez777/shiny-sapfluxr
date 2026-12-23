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
          label_help(
            "Wood temperature for Z",
            "Z converts heat velocity to sap flux density and depends a little on wood temperature (Becker and Edwards 1999). Pre-pulse evaluates it for each pulse from the wood temperature measured before the pulse; fixed evaluates it at the temperature you give; constant uses the factor calculated from the wood sample. Velocities imported without a pre-pulse temperature start at constant."
          ),
          choices = c(
            "Each pulse's pre-pulse temperature" = "dynamic",
            "Fixed wood temperature" = "static",
            "Constant (from the wood sample)" = "constant"
          ),
          selected = "dynamic"
        ),
        shiny::conditionalPanel(
          condition = "input.temperature == 'static'",
          ns = ns,
          shiny::numericInput(
            ns("temperature_c"),
            label_help(
              "Wood temperature (\u00b0C)",
              "The box starts at the typical wood temperature in the tree settings, or 20 \u00b0C when they have none. Change it to override that for this run: only a changed value is written into the script."
            ),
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
          label_help(
            "Unmeasured inner sapwood",
            paste(
              "Each sensor measures the wood within about 0.5 cm of it, so sapwood deeper",
              "than that has no measurement. Linear decay assumes velocity falls to zero",
              "across it, as sap velocity usually declines with depth. Constant velocity",
              "carries the deepest sensor's velocity to the heartwood, as Sap Flow Tool",
              "does; use it to compare totals with Sap Flow Tool."
            )
          ),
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
          label_help(
            "Methods",
            "When sDMA has been applied it is listed first and is the only method ticked to start with; otherwise every method is ticked. Tick others to compare them. A method with no sap flux density values (for example Tmax when flow was too slow) is left out of the totals rather than shown as zero."
          ),
          choices = character(0),
          selected = character(0)
        ),
        shiny::tags$h5(label_help(
          "Tree dimensions",
          "The boxes start at the sizes in the tree settings. Change one to override it for this run: only changed values are written into the script. A box left empty has no measurement and must be filled in."
        )),
        shiny::numericInput(ns("dbh_cm"), "DBH (cm)", value = NA, min = 0),
        shiny::numericInput(
          ns("bark_at_dbh_cm"),
          label_help("Bark thickness at DBH (cm)", tree_field_help()[["bark_at_dbh_cm"]]),
          value = NA, min = 0
        ),
        shiny::numericInput(
          ns("bark_at_probe_cm"),
          label_help("Bark thickness at probe (cm)", tree_field_help()[["bark_at_probe_cm"]]),
          value = NA, min = 0
        ),
        shiny::numericInput(
          ns("sapwood_thickness_cm"),
          label_help("Sapwood thickness (cm)", tree_field_help()[["sapwood_thickness_cm"]]),
          value = NA, min = 0
        ),
        shiny::numericInput(
          ns("min_completeness"),
          label_help(
            "Minimum completeness of totals (0-1)",
            paste(
              "Integrate also totals the flow for each hour and day. Totals for",
              "periods with a smaller share of their readings than this are set to",
              "missing. 0 (the default) keeps every period; 0.9 keeps periods with",
              "at least 90% of their readings."
            )
          ),
          value = 0,
          min = 0,
          max = 1,
          step = 0.05
        ),
        shiny::actionButton(
          ns("run_integrate"),
          "Integrate",
          icon = shiny::icon("play"),
          class = "btn-primary"
        ),
        help_text("Hourly and daily totals are calculated with the whole-tree flow.")
      )
    ),
    shiny::column(
      8,
      shiny::uiOutput(ns("banner_density")),
      shiny::uiOutput(ns("banner_integrate")),
      shinydashboard::box(
        width = NULL,
        title = "Water use",
        status = "info",
        solidHeader = TRUE,
        plot_controls(
          left = shiny::fluidRow(
            shiny::column(6, shiny::selectInput(
              ns("plot_level"),
              "Level",
              choices = c(
                "Daily totals" = "daily",
                "Cumulative totals" = "cumulative",
                "Hourly totals" = "hourly",
                "Whole-tree flow" = "tree",
                "Sap flux density" = "density"
              ),
              selected = "daily"
            )),
            shiny::column(6, shiny::checkboxGroupInput(
              ns("plot_methods"), "Methods to show", choices = character(0), inline = TRUE
            ))
          ),
          sensors = shiny::conditionalPanel(
            condition = "input.plot_level == 'density'",
            ns = ns,
            plot_sensors_input(ns("plot_layout"))
          ),
          elements = plot_elements_input(ns("plot_elements"))
        ),
        plotly::plotlyOutput(ns("plot"), height = "460px"),
        plot_download(ns("download_plot"), ns("recreate_plot")),
        help_text(
          "Drag to zoom and double-click to zoom out. The camera icon saves the plot",
          "as an image. Sensors applies to sap flux density, the only level kept",
          "per sensor."
        )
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

    # sDMA, when applied, is listed first and is the only method ticked to
    # start with; otherwise every method starts ticked. Methods ticked before
    # stay as they were.
    shown_methods <- shiny::reactiveVal(character(0))
    shiny::observe({
      x <- project()
      choices <- flux_method_choices(x)
      methods <- unname(choices)
      current <- shiny::isolate(input$methods)
      added <- setdiff(methods, shiny::isolate(shown_methods()))
      selected <- intersect(current, methods)
      if ("sDMA" %in% added) {
        selected <- "sDMA"
      } else if (!"sDMA" %in% methods) {
        selected <- union(selected, added)
      }
      shown_methods(methods)
      shiny::updateCheckboxGroupInput(
        session,
        "methods",
        choices = choices,
        selected = selected
      )
    })

    # Tree dimensions start at the tree settings' own.
    # Updated only when the measurements change, so typed values survive the
    # other steps being run.
    measured <- shiny::reactive(tree_dimensions(project()))
    shown_measured <- shiny::reactiveVal(list())
    shiny::observe({
      m <- measured()
      old <- shiny::isolate(shown_measured())
      for (id in names(m)) {
        if (identical(m[[id]], old[[id]]) && id %in% names(old)) next
        shiny::updateNumericInput(session, id, value = if (is.null(m[[id]])) NA else m[[id]])
      }
      shown_measured(m)
    })

    # The fixed wood temperature starts at the tree settings' own.
    tree_temperature <- shiny::reactive(project()$tree$settings$wood$temperature_c)
    shiny::observeEvent(tree_temperature(), {
      shiny::updateNumericInput(session, "temperature_c", value = tree_temperature() %||% 20)
    }, ignoreNULL = FALSE)

    # Each pulse's pre-pulse temperature is the default. Velocities without
    # one (some imported files) switch to the constant factor, and back when
    # a record with pre-pulse temperatures is loaded, unless the choice was
    # changed by hand in between.
    prepulse_known <- shiny::reactiveVal(NA)
    switched_to_constant <- shiny::reactiveVal(FALSE)
    shiny::observe({
      known <- has_prepulse_temperature(project())
      if (is.na(known) || identical(known, shiny::isolate(prepulse_known()))) return()
      prepulse_known(known)
      current <- shiny::isolate(input$temperature)
      if (!known && identical(current, "dynamic")) {
        shiny::updateRadioButtons(session, "temperature", selected = "constant")
        switched_to_constant(TRUE)
      } else if (known && identical(current, "constant") &&
                 shiny::isolate(switched_to_constant())) {
        shiny::updateRadioButtons(session, "temperature", selected = "dynamic")
        switched_to_constant(FALSE)
      }
    })
    shiny::observeEvent(input$temperature, {
      if (!identical(input$temperature, "constant")) switched_to_constant(FALSE)
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$run_density, {
      temp_mode <- input$temperature
      args <- list(
        temperature = temp_mode,
        temperature_c = if (identical(temp_mode, "static")) {
          setting_arg(input$temperature_c, tree_temperature())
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

      measured <- tree_dimensions(project())
      geom_raw <- lapply(stats::setNames(names(measured), names(measured)), function(id) {
        setting_arg(input[[id]], measured[[id]])
      })
      geom <- Filter(Negate(is.null), geom_raw)
      geometry <- if (length(geom) > 0L) geom else NULL

      selected_methods <- input$methods
      if (length(selected_methods) == 0L) {
        notify("Select at least one method to integrate.", type = "warning")
        return()
      }
      # All ticked: leave it to integrate_flux(), which skips methods without values.
      if (setequal(selected_methods, unname(flux_method_choices(project())))) {
        selected_methods <- NULL
      }

      args <- list(
        method = input$method,
        sensors = selected_sensors,
        methods = selected_methods,
        geometry = geometry
      )
      # The hourly and daily totals follow from the whole-tree flow, so they
      # are calculated with it: both steps are recorded, and the script
      # repeats them.
      totals <- list(min_completeness = setting_arg(input$min_completeness, 0))
      run_step(project, "integrate_flux", args, label = "Radial integration",
               then = function() {
                 run_step(project, "aggregate_flux", totals, label = "Hourly and daily totals")
               })
    })

    # Methods to show: those with water use, all ticked when they change.
    flux_methods <- shiny::reactive({
      x <- project()
      fl <- if (!is.null(x)) x$flux else NULL
      tabs <- Filter(is.data.frame, fl[c("density", "tree", "hourly", "daily")])
      m <- unique(unlist(lapply(tabs, function(t) as.character(t$method))))
      m <- sort(m[!is.na(m)])
      c(intersect("sDMA", m), setdiff(m, "sDMA"))
    })
    plot_methods_offered <- shiny::reactiveVal(NULL)
    shiny::observe({
      avail <- flux_methods()
      if (identical(avail, shiny::isolate(plot_methods_offered()))) return()
      plot_methods_offered(avail)
      current <- shiny::isolate(input$plot_methods)
      selected <- intersect(current, avail)
      if (length(selected) == 0L) selected <- avail
      shiny::updateCheckboxGroupInput(session, "plot_methods", choices = avail,
                                      selected = selected, inline = TRUE)
    })

    plotted <- shiny::reactive({
      x <- project()
      shiny::req(x)
      level <- input$plot_level %||% "daily"
      shiny::validate(shiny::need(
        !is.null(x$flux) && !is.null(x$flux[[flux_table(level)]]),
        "Run the flux steps to see this level."
      ))
      d <- tryCatch(
        sapfluxr::plot_data(x, "flux", level = level),
        error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e)))
      )
      methods <- input$plot_methods
      if (!is.null(methods) && "method" %in% names(d)) {
        d <- d[as.character(d$method) %in% methods, , drop = FALSE]
      }
      d
    })

    output$download_plot <- shiny::downloadHandler(
      filename = function() {
        paste0(project()$tree$tree_id %||% "tree", "_water_use_",
               input$plot_level %||% "daily", ".csv")
      },
      content = function(file) {
        d <- as.data.frame(plotted())
        is_time <- vapply(d, function(v) inherits(v, "POSIXct"), logical(1))
        d[is_time] <- lapply(d[is_time], format, "%Y-%m-%d %H:%M:%S")
        utils::write.csv(d, file, row.names = FALSE)
      }
    )

    shiny::observeEvent(input$recreate_plot, {
      d <- recreate_data(session, plotted)
      if (is.null(d) || nrow(d) == 0L) return()
      level <- input$plot_level %||% "daily"
      x_col <- switch(level, daily = , cumulative = "date", hourly = "hour", "datetime")
      add_plot_command(session, paste0("Water use, ", level, " (Water use page)"), plot_command(
        "plot_flux",
        list(level = level, methods = input$plot_methods,
             sensors = if (identical(level, "density")) layout_sensors(input$plot_layout)),
        elements = input$plot_elements,
        window = plot_window_code(session, d[[x_col]])
      ))
    })

    time_zoom <- follow_time_zoom(session, session$ns("plot"))
    output$plot <- render_plotly({
      x <- project()
      shiny::req(x)
      level <- input$plot_level
      level_label <- switch(
        level,
        daily = "daily totals",
        cumulative = "cumulative totals",
        hourly = "hourly totals",
        tree = "whole-tree flow",
        density = "sap flux density",
        "water use"
      )
      shiny::validate(
        shiny::need(
          !is.null(x$flux) && !is.null(x$flux[[flux_table(level)]]),
          paste0("Run the flux steps to see ", level_label, ".")
        )
      )
      shiny::validate(shiny::need(length(input$plot_methods) > 0L,
                                  "Select at least one method to show."))
      d <- plotted()
      p <- flux_plotly(d, level = level, layout = input$plot_layout %||% "separate",
                       source = session$ns("plot"),
                       filename = paste0(x$tree$tree_id %||% "tree", "_water_use_", level))
      p <- apply_plot_elements(p, input$plot_elements)
      apply_time_zoom(p, time_zoom$range())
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

#' Tree dimensions from the tree settings
#'
#' @param x A `sapflow` object or `NULL`.
#' @return Named list (`dbh_cm`, `bark_at_dbh_cm`, `bark_at_probe_cm`,
#'   `sapwood_thickness_cm`); entries without a measurement are `NULL`.
#' @keywords internal
#' @noRd
tree_dimensions <- function(x) {
  ids <- c("dbh_cm", "bark_at_dbh_cm", "bark_at_probe_cm", "sapwood_thickness_cm")
  lapply(stats::setNames(ids, ids), function(id) x$tree$settings$tree[[id]])
}

#' Flux table a water use plot level is drawn from
#'
#' @param level Plot level.
#' @return Name of the table in `x$flux`.
#' @keywords internal
#' @noRd
flux_table <- function(level) {
  if (identical(level, "cumulative")) "daily" else level
}
