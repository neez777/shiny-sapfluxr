#' Build readable velocity column choices for the explorer
#'
#' @param vel Velocity data frame or NULL.
#' @keywords internal
#' @noRd
explore_column_choices <- function(vel) {
  if (is.null(vel) || !is.data.frame(vel)) {
    return(c("Current best" = "vh_cm_hr"))
  }

  nms <- names(vel)
  cols <- nms[startsWith(nms, "vh_") | nms == "peclet"]
  if (length(cols) == 0L) {
    return(c("Current best" = "vh_cm_hr"))
  }

  if ("vh_cm_hr" %in% cols) {
    cols <- c("vh_cm_hr", setdiff(cols, "vh_cm_hr"))
  }

  label_map <- c(
    vh_raw_cm_hr = "Raw",
    vh_filled_cm_hr = "Gap-filled",
    vh_spacing_cm_hr = "Spacing-corrected",
    vh_wound_cm_hr = "Wound-corrected",
    vh_cal_cm_hr = "Calibrated",
    vh_sdma_cm_hr = "sDMA",
    vh_cm_hr = "Current best",
    peclet = "Peclet number"
  )

  labels <- ifelse(cols %in% names(label_map), unname(label_map[cols]), cols)
  stats::setNames(cols, labels)
}

#' Build readable sensor position choices for the explorer
#'
#' @param sensors Character vector of sensor positions.
#' @keywords internal
#' @noRd
explore_sensor_choices <- function(sensors) {
  if (length(sensors) == 0L) {
    return(character(0))
  }
  label_map <- c(outer = "Outer", inner = "Inner")
  labels <- ifelse(sensors %in% names(label_map), unname(label_map[sensors]), sensors)
  stats::setNames(sensors, labels)
}

#' Interactive velocity explorer module UI
#'
#' @param id Module namespace identifier.
#' @keywords internal
#' @noRd
mod_explore_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::fluidRow(
      shinydashboard::box(
        width = 12,
        title = "Controls",
        status = "primary",
        solidHeader = TRUE,
        shiny::fluidRow(
          shiny::column(
            3,
            shiny::selectInput(
              ns("column"),
              label_help("Velocity column", paste(
                "Which stage of the analysis to plot. Current best is the velocity after",
                "the last correction applied.", peclet_help()
              )),
              choices = c("Current best" = "vh_cm_hr"),
              selected = "vh_cm_hr"
            )
          ),
          shiny::column(
            4,
            shiny::checkboxGroupInput(
              ns("methods"),
              "Methods",
              choices = character(0),
              inline = TRUE
            )
          ),
          shiny::column(
            2,
            shiny::checkboxGroupInput(
              ns("sensors"),
              "Sensors",
              choices = character(0),
              inline = TRUE
            )
          ),
          shiny::column(
            3,
            shiny::checkboxInput(
              ns("show_flags"),
              "Mark flagged points",
              value = TRUE
            ),
            shiny::checkboxInput(
              ns("show_vpd"),
              "Show VPD",
              value = FALSE
            ),
            shiny::uiOutput(ns("vpd_note"))
          )
        )
      )
    ),
    shiny::fluidRow(
      shinydashboard::box(
        width = 12,
        title = "Velocity",
        status = "info",
        solidHeader = TRUE,
        plot_controls(elements = plot_elements_input(ns("elements"))),
        plotly::plotlyOutput(ns("plot"), height = "520px"),
        plot_download(ns("download_velocity"), ns("recreate_velocity"))
      )
    ),
    shiny::fluidRow(
      shinydashboard::box(
        width = 12,
        title = "Cumulative water use",
        status = "info",
        solidHeader = TRUE,
        plot_controls(
          left = shiny::checkboxGroupInput(
            ns("water_methods"), "Methods to show", choices = character(0), inline = TRUE
          ),
          elements = plot_elements_input(ns("water_elements"))
        ),
        plotly::plotlyOutput(ns("water_plot"), height = "420px"),
        help_text(
          "Running total of the daily totals from the Water use page. A day with no",
          "total (for example one below the minimum completeness) adds nothing, so",
          "the line runs flat across it; hover to see how many days are missing."
        )
      )
    ),
    shiny::fluidRow(mod_figures_ui(ns("figures"))),
    shiny::fluidRow(
      shinydashboard::box(
        width = 12,
        title = "Pulse trace",
        status = "info",
        solidHeader = TRUE,
        shiny::uiOutput(ns("pulse_info")),
        shiny::uiOutput(ns("pulse_plot_ui")),
        shiny::uiOutput(ns("pulse_window_ui"))
      )
    )
  )
}

#' Interactive velocity explorer module server
#'
#' @param id Module namespace identifier.
#' @param project ReactiveVal holding the current sapflow object or NULL.
#' @keywords internal
#' @noRd
mod_explore_server <- function(id, project) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    prev_methods <- shiny::reactiveVal(character(0))
    prev_sensors <- shiny::reactiveVal(character(0))
    clicked_pulse <- shiny::reactiveVal(NULL)
    # plotly warns if click events are read before the plot has been drawn.
    plot_drawn <- shiny::reactiveVal(FALSE)

    shiny::observe({
      x <- project()
      if (is.null(x)) {
        prev_methods(character(0))
        prev_sensors(character(0))
        clicked_pulse(NULL)
        shiny::updateSelectInput(
          session,
          "column",
          choices = c("Current best" = "vh_cm_hr"),
          selected = "vh_cm_hr"
        )
        shiny::updateCheckboxGroupInput(
          session,
          "methods",
          choices = character(0),
          selected = character(0)
        )
        shiny::updateCheckboxGroupInput(
          session,
          "sensors",
          choices = character(0),
          selected = character(0)
        )
        return()
      }

      vel <- tryCatch(sapfluxr::velocity(x), error = function(e) NULL)
      col_choices <- explore_column_choices(vel)
      current_col <- shiny::isolate(input$column)
      selected_col <- if (!is.null(current_col) && current_col %in% unname(col_choices)) {
        current_col
      } else if ("vh_cm_hr" %in% unname(col_choices)) {
        "vh_cm_hr"
      } else {
        unname(col_choices)[[1L]]
      }
      shiny::updateSelectInput(
        session,
        "column",
        choices = col_choices,
        selected = selected_col
      )

      am <- analysis_methods(x)
      # sDMA, once applied, is a method of its own here (see flux_method_choices()).
      method_choices <- flux_method_choices(x)
      methods <- unname(method_choices)
      old_m <- shiny::isolate(prev_methods())
      cur_m <- shiny::isolate(input$methods)
      sel_m <- if (length(old_m) == 0L) {
        methods
      } else {
        union(intersect(cur_m, methods), setdiff(methods, old_m))
      }
      prev_methods(methods)
      shiny::updateCheckboxGroupInput(
        session,
        "methods",
        choices = method_choices,
        selected = sel_m,
        inline = TRUE
      )

      sensors <- am$sensors
      old_s <- shiny::isolate(prev_sensors())
      cur_s <- shiny::isolate(input$sensors)
      sel_s <- if (length(old_s) == 0L) {
        sensors
      } else {
        union(intersect(cur_s, sensors), setdiff(sensors, old_s))
      }
      prev_sensors(sensors)
      shiny::updateCheckboxGroupInput(
        session,
        "sensors",
        choices = explore_sensor_choices(sensors),
        selected = sel_s,
        inline = TRUE
      )

      pid <- shiny::isolate(clicked_pulse())
      if (is.null(x$pulses) || is.null(pid) || is.null(vel) || !(pid %in% vel$pulse_id)) {
        clicked_pulse(NULL)
      }
    })

    output$vpd_note <- shiny::renderUI({
      x <- project()
      if (is.null(x) || !isTRUE(input$show_vpd)) {
        return(NULL)
      }
      has_vpd <- !is.null(x$weather) &&
        is.data.frame(x$weather) &&
        all(c("datetime", "vpd_kpa") %in% names(x$weather)) &&
        any(!is.na(x$weather$vpd_kpa))
      if (!has_vpd) {
        help_text("No VPD data is available in this analysis.")
      } else {
        NULL
      }
    })

    # The velocity points drawn on the plot: the chosen column for the ticked
    # methods and sensors, in time order. The CSV download writes the same rows.
    plotted <- shiny::reactive({
      x <- project()
      shiny::validate(
        shiny::need(!is.null(x), "Load the heat pulse data and choose the probe first.")
      )

      vel <- tryCatch(sapfluxr::velocity(x), error = function(e) NULL)
      shiny::validate(
        shiny::need(
          is.data.frame(vel) && nrow(vel) > 0L,
          "No velocity data available to plot."
        )
      )

      col_name <- input$column
      shiny::req(col_name)
      shiny::validate(
        shiny::need(
          col_name %in% names(vel),
          "The selected velocity column is not available."
        ),
        shiny::need(
          length(input$methods) > 0L && length(input$sensors) > 0L,
          "Select at least one method and one sensor."
        )
      )

      d <- tryCatch(
        sapfluxr::plot_data(
          x,
          "velocity",
          column = col_name,
          methods = input$methods,
          sensors = input$sensors
        ),
        error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e)))
      )

      shiny::validate(
        shiny::need(
          is.data.frame(d) && nrow(d) > 0L,
          "No velocity points match the current selection."
        )
      )

      d[order(d$datetime), , drop = FALSE]
    })

    output$download_velocity <- shiny::downloadHandler(
      filename = function() {
        paste0(project()$tree$tree_id %||% "tree", "_", input$column %||% "vh_cm_hr", ".csv")
      },
      content = function(file) {
        d <- as.data.frame(plotted())
        d$datetime <- format(d$datetime, "%Y-%m-%d %H:%M:%S")
        names(d)[names(d) == "value"] <- input$column
        utils::write.csv(d, file, row.names = FALSE)
      }
    )

    shiny::observeEvent(input$recreate_velocity, {
      d <- recreate_data(session, plotted)
      if (is.null(d)) return()
      add_plot_command(session, paste0("Velocity, ", input$column, " (Explore page)"), plot_command(
        "plot_velocity",
        list(column = input$column, methods = input$methods, sensors = input$sensors,
             show_flags = if (!isTRUE(input$show_flags)) FALSE),
        elements = input$elements,
        window = plot_window_code(session, d$datetime)
      ))
    })

    time_zoom <- follow_time_zoom(session, ns("velocity_plot"))
    output$plot <- render_plotly({
      x <- project()
      col_name <- input$column
      d <- plotted()
      d$x_time <- format(d$datetime, "%Y-%m-%d %H:%M:%S")

      p <- plotly::plot_ly(source = ns("velocity_plot"))

      combos <- unique(d[, c("method", "sensor_position"), drop = FALSE])
      combos <- combos[order(combos$method, combos$sensor_position), , drop = FALSE]

      colours <- method_colours(unique(as.character(combos$method)))
      for (i in seq_len(nrow(combos))) {
        m <- combos$method[[i]]
        s <- combos$sensor_position[[i]]
        sub <- d[d$method == m & d$sensor_position == s, , drop = FALSE]
        p <- plotly::add_trace(
          p,
          x = sub$x_time,
          y = sub$value,
          type = "scattergl",
          mode = "lines",
          name = paste(m, s),
          line = list(color = unname(colours[[m]]),
                      dash = if (identical(s, "inner")) "dot" else "solid"),
          customdata = I(sub$pulse_id)
        )
      }

      if (isTRUE(input$show_flags) && "quality_flag" %in% names(d)) {
        flag_colours <- c(
          WARNING = "#E69F00",
          SUSPECT = "#7570B3",
          ERROR = "#D95F02"
        )
        for (flag in names(flag_colours)) {
          sub <- d[
            !is.na(d$quality_flag) & d$quality_flag == flag & !is.na(d$value),
            ,
            drop = FALSE
          ]
          if (nrow(sub) > 0L) {
            p <- plotly::add_trace(
              p,
              x = sub$x_time,
              y = sub$value,
              type = "scattergl",
              mode = "markers",
              name = flag,
              customdata = I(sub$pulse_id),
              marker = list(color = unname(flag_colours[[flag]]), size = 6)
            )
          }
        }
      }

      has_vpd <- isTRUE(input$show_vpd) &&
        !is.null(x$weather) &&
        is.data.frame(x$weather) &&
        all(c("datetime", "vpd_kpa") %in% names(x$weather)) &&
        any(!is.na(x$weather$vpd_kpa))

      if (has_vpd) {
        w <- x$weather[
          !is.na(x$weather$datetime) & !is.na(x$weather$vpd_kpa),
          ,
          drop = FALSE
        ]
        w <- w[order(w$datetime), , drop = FALSE]
        w$x_time <- format(w$datetime, "%Y-%m-%d %H:%M:%S")
        p <- plotly::add_trace(
          p,
          x = w$x_time,
          y = w$vpd_kpa,
          type = "scattergl",
          mode = "lines",
          name = "VPD (kPa)",
          yaxis = "y2",
          line = list(dash = "dash", color = "#7F7F7F")
        )
      }

      y_title <- if (identical(col_name, "peclet")) {
        "Peclet number"
      } else {
        "Heat velocity (cm/hr)"
      }

      layout_args <- list(
        p = p,
        title = "Velocity explorer",
        subtitle = paste0("Column ", col_name,
                          " for each selected method; inner sensor dotted"),
        # Keep the y zoom when the plot is redrawn.
        uirevision = "explore",
        xaxis = classic_axis(type = "date"),
        yaxis = classic_axis(y_title, zeroline = TRUE, zerolinecolor = "#BFBFBF",
                             zerolinewidth = 1)
      )
      if (has_vpd) {
        layout_args$yaxis2 <- classic_axis("VPD (kPa)", overlaying = "y", side = "right")
        layout_args$margin <- list(t = 70, r = 70)
      }

      p <- do.call(classic_layout, layout_args)
      p <- apply_plot_elements(p, input$elements)
      plot_drawn(TRUE)
      p <- apply_time_zoom(p, time_zoom$range())
      plotly::event_register(p, "plotly_click")
    })

    shiny::observe({
      x <- project()
      shiny::req(x, !is.null(x$velocity), nrow(x$velocity) > 0L, plot_drawn())
      ev <- plotly_event("plotly_click", source = ns("velocity_plot"))
      if (!is.null(ev) && !is.null(ev$customdata) && length(ev$customdata) > 0L) {
        raw_id <- ev$customdata[[1L]]
        if (!is.null(raw_id) && !is.na(raw_id)) {
          idx <- which(as.character(x$velocity$pulse_id) == as.character(raw_id))
          if (length(idx) > 0L) {
            clicked_pulse(x$velocity$pulse_id[[idx[[1L]]]])
          }
        }
      }
    })

    output$pulse_info <- shiny::renderUI({
      x <- project()
      shiny::req(x)
      if (is.null(x$pulses)) {
        return(help_text("Imported velocities have no raw temperature traces."))
      }

      pid <- clicked_pulse()
      if (is.null(pid)) {
        return(help_text("Click a point on the plot to see its pulse."))
      }

      vel <- tryCatch(sapfluxr::velocity(x), error = function(e) NULL)
      time_text <- ""
      if (is.data.frame(vel) && all(c("pulse_id", "datetime") %in% names(vel))) {
        idx <- which(vel$pulse_id == pid)
        if (length(idx) > 0L && !is.na(vel$datetime[[idx[[1L]]]])) {
          time_text <- paste0(
            " (",
            format(vel$datetime[[idx[[1L]]]], "%Y-%m-%d %H:%M:%S"),
            ")"
          )
        }
      }

      shiny::tags$p(paste0("Pulse ", pid, time_text))
    })

    output$pulse_plot_ui <- shiny::renderUI({
      x <- project()
      shiny::req(x, !is.null(x$pulses), !is.null(clicked_pulse()))
      plotly::plotlyOutput(ns("pulse_plot"), height = "460px")
    })

    # Cumulative water use: the running total of the Water use page's daily
    # totals. sDMA, when present, is the only method ticked to start with.
    water_offered <- shiny::reactiveVal(NULL)
    water_daily <- shiny::reactive({
      x <- project()
      if (is.null(x) || is.null(x$flux) || is.null(x$flux$daily)) NULL else x$flux$daily
    })
    shiny::observe({
      daily <- water_daily()
      avail <- if (is.null(daily)) character(0) else {
        m <- sort(unique(stats::na.omit(as.character(daily$method))))
        c(intersect("sDMA", m), setdiff(m, "sDMA"))
      }
      if (identical(avail, shiny::isolate(water_offered()))) return()
      water_offered(avail)
      selected <- intersect(shiny::isolate(input$water_methods), avail)
      if (length(selected) == 0L) {
        selected <- if ("sDMA" %in% avail) "sDMA" else avail
      }
      shiny::updateCheckboxGroupInput(session, "water_methods", choices = avail,
                                      selected = selected, inline = TRUE)
    })

    output$water_plot <- render_plotly({
      x <- project()
      shiny::validate(shiny::need(
        !is.null(water_daily()),
        "Total the water use (Water use page, step 3) to see cumulative water use."
      ))
      shiny::validate(shiny::need(length(input$water_methods) > 0L,
                                  "Select at least one method to show."))
      d <- tryCatch(
        sapfluxr::plot_data(x, "flux", level = "cumulative"),
        error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e)))
      )
      d <- d[as.character(d$method) %in% input$water_methods, , drop = FALSE]
      p <- flux_plotly(d, level = "cumulative", source = ns("water_plot"),
                       filename = paste0(x$tree$tree_id %||% "tree", "_cumulative_water_use"))
      apply_plot_elements(p, input$water_elements)
    })

    output$pulse_plot <- render_plotly({
      x <- project()
      pid <- clicked_pulse()
      shiny::req(x, !is.null(x$pulses), !is.null(pid))
      df <- tryCatch(
        sapfluxr::plot_data(x, "pulse", pulse_id = pid),
        error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e)))
      )
      pulse_plotly(df, filename = paste0(x$tree$tree_id %||% "tree", "_pulse_", pid))
    })

    # The HRM window check of the clicked pulse: the downstream / upstream
    # rise ratio should be steady through the window.
    output$pulse_window_ui <- shiny::renderUI({
      x <- project()
      shiny::req(x, !is.null(x$pulses), !is.null(clicked_pulse()))
      shiny::tagList(
        shiny::plotOutput(ns("pulse_window_plot"), height = "320px"),
        help_text(
          "The HRM takes the ratio of the downstream to the upstream temperature",
          "rise over its window (shaded). The ratio should be steady there: a",
          "relative standard deviation above 5% or a slope above 0.003 per second",
          "is marked WARNING (Burgess et al. 2001)."
        )
      )
    })
    output$pulse_window_plot <- shiny::renderPlot({
      x <- project()
      pid <- clicked_pulse()
      shiny::req(x, !is.null(x$pulses), !is.null(pid))
      tryCatch(
        sapfluxr::plot_figure(x, "pulse_window", pulse_id = pid),
        error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e)))
      )
    }, res = 96)

    mod_figures_server("figures", project)
  })
}
