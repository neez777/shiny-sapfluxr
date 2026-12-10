#' Quality flags and gap-filling module UI
#'
#' @param id Module namespace identifier.
#'
#' @keywords internal
#' @noRd
mod_quality_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::fluidRow(
    shiny::column(
      4,
      shinydashboard::box(
        width = NULL,
        title = "Quality flags",
        status = "primary",
        solidHeader = TRUE,
        setting_numeric(
          ns("hard_max"), "Largest believable |Vh| (cm/hr)",
          "Velocities larger than this in either direction (or than the species limit in the wood properties, if lower) are flagged ERROR.",
          min = 0
        ),
        setting_numeric(
          ns("outlier_window"), "Outlier window half-width (pulses)",
          "Each pulse is compared with the mean of the values in a moving window this many pulses either side of it.",
          min = 1, step = 1
        ),
        setting_numeric(
          ns("outlier_threshold"), "Outlier threshold (SD)",
          "A pulse more than this many standard deviations from its moving-window mean is flagged SUSPECT as an outlier.",
          min = 0
        ),
        setting_numeric(
          ns("max_change"), "Largest step change (cm/hr)",
          "A change larger than this from the previous pulse is flagged SUSPECT as a rapid change.",
          min = 0
        ),
        shiny::checkboxInput(
          ns("flag_negative"),
          "Mark negative velocities as SUSPECT",
          value = TRUE
        ),
        shiny::checkboxInput(
          ns("cross_sensor"),
          "Compare sensors at each time",
          value = FALSE
        ),
        shiny::conditionalPanel(
          condition = "input.cross_sensor",
          ns = ns,
          setting_numeric(
            ns("cross_sensor_threshold"), "Cross-sensor threshold (SD)",
            "At each time with three or more sensor readings, a reading more than this many standard deviations from their mean is flagged SUSPECT.",
            min = 0
          )
        ),
        shiny::checkboxInput(
          ns("check_position"),
          "Check sensor positions against the sapwood depth",
          value = TRUE
        ),
        shiny::actionButton(
          ns("run_flags"),
          "Flag",
          icon = shiny::icon("play"),
          class = "btn-primary"
        )
      ),
      shinydashboard::box(
        width = NULL,
        title = "Gap filling",
        status = "primary",
        solidHeader = TRUE,
        shiny::checkboxGroupInput(
          ns("reasons"),
          "Flag reasons to replace",
          choices = c(
            "Missing pulses" = "missing_pulse",
            "Outliers" = "outlier",
            "Rapid changes" = "rapid_change",
            "Illogical values" = "illogical_value"
          ),
          selected = c(
            "missing_pulse",
            "outlier",
            "rapid_change",
            "illogical_value"
          )
        ),
        setting_numeric(
          ns("max_gap_hours"), "Longest gap to fill (hours)",
          "Gaps longer than this are left empty rather than filled.",
          min = 0
        ),
        setting_select(
          ns("method"), "Method",
          "Linear joins the readings either side of the gap with a straight line; moving average uses an inverse-distance weighted mean of nearby readings.",
          choices = c("Linear" = "linear", "Moving average" = "moving_average")
        ),
        shiny::div(
          style = "display: flex; gap: 8px;",
          shiny::actionButton(
            ns("preview"),
            "Preview",
            icon = shiny::icon("search")
          ),
          shiny::actionButton(
            ns("run_fill"),
            "Fill gaps",
            icon = shiny::icon("play"),
            class = "btn-primary"
          )
        )
      )
    ),
    shiny::column(
      8,
      shiny::uiOutput(ns("banner_flags")),
      shiny::uiOutput(ns("banner_fill")),
      shinydashboard::box(
        width = NULL,
        title = "Flags",
        status = "info",
        solidHeader = TRUE,
        plot_controls(
          left = shiny::checkboxGroupInput(ns("plot_methods"), "Methods to show",
                                           choices = character(0), inline = TRUE),
          sensors = plot_sensors_input(ns("plot_layout")),
          elements = plot_elements_input(ns("plot_elements"))
        ),
        plotly::plotlyOutput(ns("flags_plot"), height = "460px"),
        plot_download(ns("download_flags"), ns("recreate_flags")),
        help_text(
          "Drag to zoom and double-click to zoom out. Hover over a marked reading to",
          "see why it was flagged."
        ),
        DT::DTOutput(ns("flags_table"))
      ),
      shinydashboard::box(
        width = NULL,
        title = "Sensor position",
        status = "info",
        solidHeader = TRUE,
        help_text(
          "Each sensor's depth from the cambium (from the probe and wood settings) is compared with whether its trace shows a daily cycle. A mismatch suggests checking the sapwood depth, bark thickness at the probe or the probe spacer, or a failed sensor."
        ),
        DT::DTOutput(ns("position_table"))
      ),
      shinydashboard::box(
        width = NULL,
        title = "Gap-filling preview",
        status = "info",
        solidHeader = TRUE,
        shiny::uiOutput(ns("preview_summary")),
        DT::DTOutput(ns("preview_table"))
      )
    )
  )
}

#' Quality flags and gap-filling module server
#'
#' @param id Module namespace identifier.
#' @param project A reactiveVal holding the sapflow object or NULL.
#' @param status A reactive returning pipeline_status(project()) or NULL.
#'
#' @keywords internal
#' @noRd
mod_quality_server <- function(id, project, status) {
  shiny::moduleServer(id, function(input, output, session) {
    preview_data <- shiny::reactiveVal(NULL)

    output$banner_flags <- shiny::renderUI(
      step_banner(step_state(status(), "flag_quality"), "Quality flags")
    )

    output$banner_fill <- shiny::renderUI(
      step_banner(step_state(status(), "fill_gaps"), "Gap filling")
    )

    settings <- follow_settings(
      session, project,
      numeric = c(
        hard_max = "quality_calculation.hard_max_vh_cm_hr",
        outlier_window = "quality_calculation.rolling_window_size",
        outlier_threshold = "quality_calculation.rolling_outlier_threshold",
        max_change = "quality_calculation.max_change_cm_hr",
        cross_sensor_threshold = "quality_calculation.cross_sensor_threshold",
        max_gap_hours = "gap_filling.max_gap_hours"
      ),
      select = c(method = "gap_filling.method")
    )
    changed <- function(id) setting_arg(input[[id]], settings()[[id]])

    shiny::observeEvent(input$run_flags, {
      args <- list(
        hard_max = changed("hard_max"),
        outlier_window = changed("outlier_window"),
        outlier_threshold = changed("outlier_threshold"),
        max_change = changed("max_change"),
        flag_negative = isTRUE(input$flag_negative),
        cross_sensor = isTRUE(input$cross_sensor),
        cross_sensor_threshold = if (isTRUE(input$cross_sensor)) {
          changed("cross_sensor_threshold")
        } else {
          NULL
        },
        check_position = isTRUE(input$check_position)
      )
      run_step(project, "flag_quality", args, label = "Quality flags")
    })

    shiny::observeEvent(input$preview, {
      x <- project()
      if (is.null(x)) {
        notify(
          "Start an analysis and calculate velocities before previewing gap filling.",
          type = "warning"
        )
        return()
      }
      args <- list(
        x = x,
        reasons = if (is.null(input$reasons)) character(0) else input$reasons,
        max_gap_hours = changed("max_gap_hours"),
        method = changed("method"),
        dry_run = TRUE
      )
      args <- Filter(Negate(is.null), args)
      res <- capture_conditions(function() do.call(sapfluxr::fill_gaps, args))
      if (report_conditions(res)) {
        preview_data(res$value)
      }
    })

    shiny::observeEvent(input$run_fill, {
      args <- list(
        reasons = if (is.null(input$reasons)) character(0) else input$reasons,
        max_gap_hours = changed("max_gap_hours"),
        method = changed("method")
      )
      run_step(project, "fill_gaps", args, label = "Filling gaps")
      preview_data(NULL)
    })

    shiny::observe({
      avail <- analysis_methods(project())$methods
      current <- shiny::isolate(input$plot_methods)
      selected <- intersect(current, avail)
      if (length(selected) == 0L) selected <- avail
      shiny::updateCheckboxGroupInput(session, "plot_methods", choices = avail,
                                      selected = selected, inline = TRUE)
    })

    plotted <- shiny::reactive({
      x <- project()
      shiny::req(x)
      vel <- x$velocity
      shiny::validate(
        shiny::need(!is.null(vel) && nrow(vel) > 0L,
                    "Calculate velocities to see quality flags."),
        shiny::need(length(input$plot_methods) > 0L, "Select at least one method to show.")
      )
      tryCatch(
        sapfluxr::plot_data(x, "velocity", column = "vh_raw_cm_hr",
                            methods = input$plot_methods),
        error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e)))
      )
    })

    time_zoom <- follow_time_zoom(session, session$ns("flags_plot"))
    output$flags_plot <- plotly::renderPlotly({
      d <- plotted()
      p <- velocity_plotly(
        d, layout = input$plot_layout %||% "separate", source = session$ns("flags_plot"),
        title = "Quality flags", flags = TRUE,
        filename = paste0(project()$tree$tree_id %||% "tree", "_quality_flags")
      )
      p <- apply_plot_elements(p, input$plot_elements)
      apply_time_zoom(p, time_zoom$range())
    })

    output$download_flags <- shiny::downloadHandler(
      filename = function() paste0(project()$tree$tree_id %||% "tree", "_quality_flags.csv"),
      content = function(file) {
        d <- as.data.frame(plotted())
        d$datetime <- format(d$datetime, "%Y-%m-%d %H:%M:%S")
        names(d)[names(d) == "value"] <- "vh_raw_cm_hr"
        utils::write.csv(d, file, row.names = FALSE)
      }
    )

    shiny::observeEvent(input$recreate_flags, {
      d <- recreate_data(session, plotted)
      if (is.null(d)) return()
      add_plot_command(session, "Quality flags (Quality page)", plot_command(
        "plot_velocity",
        list(column = "vh_raw_cm_hr", methods = input$plot_methods,
             sensors = layout_sensors(input$plot_layout)),
        elements = input$plot_elements,
        window = plot_window_code(session, d$datetime)
      ))
    })

    output$flags_table <- DT::renderDT({
      x <- project()
      shiny::req(x)
      vel <- x$velocity
      shiny::validate(
        shiny::need(
          !is.null(vel) && nrow(vel) > 0L,
          "Calculate velocities to see flag counts."
        )
      )
      method <- as.character(vel$method)
      flag <- as.character(vel$quality_flag)
      flag[is.na(flag) | !nzchar(flag)] <- "-"
      reason <- as.character(vel$flag_reason)
      reason[is.na(reason) | !nzchar(reason)] <- "-"
      tbl <- as.data.frame(
        table(Method = method, Flag = flag, Reason = reason),
        stringsAsFactors = FALSE
      )
      tbl <- tbl[tbl$Freq > 0L, , drop = FALSE]
      names(tbl)[names(tbl) == "Freq"] <- "Count"
      tbl <- tbl[order(tbl$Method, tbl$Flag, tbl$Reason), , drop = FALSE]
      rownames(tbl) <- NULL
      app_table(tbl)
    })

    output$position_table <- DT::renderDT({
      x <- project()
      shiny::req(x)
      pos <- x$checks$sensor_position
      shiny::validate(
        shiny::need(
          !is.null(pos),
          "Run the quality flags with the sensor position check to see this table."
        )
      )
      cols <- intersect(
        c(
          "sensor_position",
          "depth_cm",
          "sapwood_cm",
          "expected",
          "shape_r2",
          "amplitude_cm_hr",
          "relative_amplitude",
          "daily_flow",
          "quality_flag",
          "message"
        ),
        names(pos)
      )
      app_table(as.data.frame(pos[, cols, drop = FALSE], stringsAsFactors = FALSE))
    })

    output$preview_summary <- shiny::renderUI({
      df <- preview_data()
      if (is.null(df)) {
        return(help_text("Click Preview to inspect which gaps would be filled."))
      }
      n_gaps <- nrow(df)
      if (n_gaps == 0L) {
        return(shiny::p("No gaps found."))
      }
      filled_idx <- !is.na(df$filled) & df$filled
      n_filled <- sum(filled_idx)
      n_pulses_total <- sum(df$n_pulses, na.rm = TRUE)
      n_pulses_filled <- sum(df$n_pulses[filled_idx], na.rm = TRUE)
      shiny::p(
        sprintf(
          "%d gap(s) found: %d would be filled (%d of %d pulses).",
          n_gaps,
          n_filled,
          n_pulses_filled,
          n_pulses_total
        )
      )
    })

    output$preview_table <- DT::renderDT({
      df <- preview_data()
      shiny::validate(
        shiny::need(!is.null(df), "Click Preview to see candidate gaps.")
      )
      shiny::validate(
        shiny::need(nrow(df) > 0L, "No gaps found.")
      )
      app_table(as.data.frame(df, stringsAsFactors = FALSE))
    })
  })
}
