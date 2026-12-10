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
      3,
      shinydashboard::box(
        width = NULL,
        title = "Settings",
        status = "primary",
        solidHeader = TRUE,
        shiny::uiOutput(ns("input_note")),
        # Raw temperature traces: the methods and how the traces are read.
        shiny::conditionalPanel(
          condition = "output.input_kind != 'velocity'",
          ns = ns,
          shiny::checkboxGroupInput(
            ns("methods"),
            label_help("Methods", paste(
              "HRM: heat ratio method, from the ratio of the downstream and upstream",
              "temperature rises over a 40 s window (60 to 100 s after the pulse); best",
              "at low and reverse flow. MHR: maximum heat ratio, from the ratio of the two peak",
              "rises; extends the range above HRM. Tmax (Cohen) and Tmax (Kluitenberg):",
              "from the time the downstream rise peaks; suited to high flow, with no",
              "solution at low flow. Calibration and sDMA need a second method."
            )),
            choices = c(
              "Heat ratio (HRM)" = "HRM",
              "Maximum heat ratio (MHR)" = "MHR",
              "Tmax, Cohen" = "Tmax_Coh",
              "Tmax, Kluitenberg" = "Tmax_Klu"
            ),
            selected = c("HRM", "MHR")
          ),
          setting_select(
            ns("baseline"), "Pre-pulse baseline",
            paste(
              "The temperature each rise is measured from. The mean of the 30 s",
              "before the pulse averages out noise. The mean of the 3 s before the",
              "pulse follows a temperature that is drifting. The line fitted to the",
              "30 s before the pulse corrects a steady drift by extending it to the",
              "pulse."
            ),
            choices = c(
              "Mean of the 30 s before the pulse" = "mean_30s",
              "Mean of the 3 s before the pulse" = "mean_3s",
              "Line fitted to the 30 s before the pulse" = "slope_intercept"
            )
          ),
          shiny::conditionalPanel(
            condition = "input.methods && input.methods.indexOf('HRM') > -1",
            ns = ns,
            setting_select(
              ns("hrm_timing"), "HRM window timing",
              paste(
                "Where the 60 to 100 s HRM window is counted from. ICT International",
                "loggers and Sap Flow Tool count from the end of the heat pulse, so",
                "the window starts the pulse duration later. Burgess et al. (2001)",
                "describe it as after the release of the pulse; counting from its",
                "start uses the window as written."
              ),
              choices = c(
                "From the end of the heat pulse" = "pulse_end",
                "From the start of the heat pulse" = "pulse_start"
              )
            ),
            setting_select(
              ns("hrm_averaging"), "HRM averaging",
              paste(
                "How the window is averaged. ICT International and Sap Flow Tool",
                "average the downstream and upstream rises over the window and take",
                "one ratio, which is steadier when the upstream rise is small.",
                "Burgess et al. (2001) take the ratio at each sample and average the",
                "ratios. The two can differ by a few per cent, in either direction,",
                "depending on how the ratio changes across the window."
              ),
              choices = c(
                "Ratio of the mean rises" = "ratio_of_means",
                "Mean of the ratios" = "mean_of_ratios"
              )
            )
          ),
          shiny::radioButtons(
            ns("smoothing"),
            label_help("Smoothing", setting_help(
              "Savitzky-Golay smoothing fits a polynomial to a moving window of each",
              "raw trace, which reduces sensor noise while keeping the peak's shape.",
              "The unsmoothed methods are still calculated; smoothed MHR and Tmax are",
              "added as extra methods (MHR_SG, Tmax_Coh_SG, Tmax_Klu_SG), with the",
              "time to peak found from the fitted curve to a fraction of a second.",
              "HRM is not smoothed: it already averages over 40 s."
            )),
            choices = c("None" = "none", "Savitzky-Golay" = "sg"),
            selected = "none",
            inline = TRUE
          ),
          shiny::conditionalPanel(
            condition = "input.smoothing == 'sg'",
            ns = ns,
            setting_numeric(
              ns("sg_window"), "Smoothing window (s)",
              paste(
                "How much of the trace each polynomial is fitted to. A longer window",
                "smooths more but flattens and delays sharp peaks. It is rounded to an",
                "odd number of samples; 11 s suits traces logged once a second."
              ),
              min = 3, step = 2
            ),
            setting_numeric(
              ns("sg_order"), "Polynomial order",
              paste(
                "The degree of the polynomial fitted in each window. A higher order",
                "follows the peak more closely but smooths less. 2 or 3 is usual, and",
                "it must be smaller than the number of samples in the window."
              ),
              min = 1, max = 6, step = 1
            )
          )
        ),
        # Logger velocities: recalculating is optional.
        shiny::conditionalPanel(
          condition = "output.input_kind == 'velocity' && output.ratio_methods != ''",
          ns = ns,
          shiny::checkboxInput(
            ns("recalc"),
            "Recalculate with a different thermal diffusivity",
            value = FALSE
          )
        ),
        shiny::conditionalPanel(
          condition = paste("output.input_kind != 'velocity' ||",
                            "(input.recalc && output.ratio_methods != '')"),
          ns = ns,
          shiny::numericInput(
            ns("k"),
            label_help("Thermal diffusivity k (cm\u00b2/s)", paste(
              "How quickly heat spreads through the wet sapwood; every heat velocity",
              "is proportional to it. It starts at the value from the wood",
              "properties (measured, else the default for the wood type). Change it",
              "to override that for this run: only a changed value is written into",
              "the script."
            )),
            value = NA,
            step = 0.0001
          ),
          shiny::uiOutput(ns("k_note")),
          shiny::numericInput(
            ns("probe_spacing"),
            label_help("Probe spacing (cm)", paste(
              "The distance from the heater to each temperature needle. It starts at",
              "the probe's spacing, or the spacing the logger used for logger",
              "velocities. Change it to override that for this run: only a changed",
              "value is written into the script."
            )),
            value = NA,
            step = 0.05
          ),
          shiny::uiOutput(ns("spacing_note")),
          shiny::conditionalPanel(
            condition = "output.input_kind != 'velocity'",
            ns = ns,
            shiny::checkboxInput(
              ns("fill_missing"),
              label_help("Add rows for missing pulses", paste(
                "Where the logger skipped a pulse, add a row with no velocity and the",
                "flag missing_pulse, so gaps show in plots and can be filled on the",
                "Quality page."
              )),
              value = TRUE
            )
          ),
          shiny::actionButton(
            ns("run"),
            "Calculate",
            icon = shiny::icon("play"),
            class = "btn-primary"
          )
        )
      )
    ),
    shiny::column(
      9,
      shiny::uiOutput(ns("banner")),
      shinydashboard::box(
        width = NULL,
        title = "Velocity",
        status = "info",
        solidHeader = TRUE,
        plot_controls(
          left = shiny::checkboxGroupInput(ns("plot_methods"), "Methods to show",
                                           choices = character(0), inline = TRUE),
          sensors = plot_sensors_input(ns("plot_layout"), selected = "together"),
          elements = plot_elements_input(ns("plot_elements"))
        ),
        plotly::plotlyOutput(ns("velocity_plot"), height = "460px"),
        plot_download(ns("download_velocity"), ns("recreate_velocity")),
        help_text(
          "Drag to zoom and double-click to zoom out. The camera icon saves the plot",
          "as an image. Click a point to show that pulse's trace below."
        )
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
              5,
              shiny::selectizeInput(
                ns("pulse"),
                label_help("Pulse", paste(
                  "Type a date or time to find a pulse, or click a point on the",
                  "velocity plot above."
                )),
                choices = NULL,
                options = list(placeholder = "Type a date or time")
              )
            ),
            shiny::column(
              7,
              shiny::div(
                style = "margin-top: 25px;",
                shiny::actionButton(ns("prev_pulse"), NULL, icon = shiny::icon("chevron-left"),
                                    title = "Previous pulse"),
                shiny::actionButton(ns("next_pulse"), NULL, icon = shiny::icon("chevron-right"),
                                    title = "Next pulse"),
                shiny::actionButton(ns("random_pulse"), "Random", icon = shiny::icon("random"))
              )
            )
          ),
          plot_controls(
            left = shiny::checkboxGroupInput(
              ns("pulse_show"),
              label_help("Show", paste(
                "Pre-pulse baseline: the period the temperature rise is measured",
                "from. Heat pulse: when the heater is on, from 0 s for the pulse",
                "duration. HRM window: the period HRM averages the temperature ratio",
                "over. Peaks: the largest rise on each thermistor. MHR and Tmax",
                "both use the downstream peak, and MHR also uses the upstream",
                "peak. Peaks (SG), offered when the velocities were calculated with",
                "Savitzky-Golay smoothing: the peaks of the smoothed trace, found",
                "between samples, that the _SG methods use (open circles). Windows",
                "and peaks appear once the velocities are calculated."
              )),
              choices = pulse_show_choices(FALSE),
              selected = c("baseline", "pulse", "hrm", "peaks"),
              inline = TRUE
            ),
            sensors = plot_sensors_input(ns("pulse_layout"), selected = "separate"),
            elements = plot_elements_input(ns("pulse_elements"))
          ),
          plotly::plotlyOutput(ns("pulse_plot"), height = "460px"),
          plot_download(ns("download_pulse"), ns("recreate_pulse"))
        ),
        shiny::conditionalPanel(
          condition = "output.has_pulses != 'yes'",
          ns = ns,
          shiny::uiOutput(ns("pulse_empty_note"))
        )
      ),
      shinydashboard::box(
        width = NULL,
        title = "Summary",
        status = "info",
        solidHeader = TRUE,
        DT::DTOutput(ns("summary_table"))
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
    is_logger <- shiny::reactive(identical(project()$capabilities$input_type, "velocity"))

    output$input_kind <- shiny::renderText(if (is_logger()) "velocity" else "pulses")
    shiny::outputOptions(output, "input_kind", suspendWhenHidden = FALSE)

    output$banner <- shiny::renderUI({
      st <- step_state(status(), "calc_velocity")
      if (is_logger() && st$state != "done") {
        return(shiny::div(
          style = paste("padding: 8px 12px; border-radius: 4px; margin-bottom: 12px;",
                        "background: #dff0d8; color: #3c763d;"),
          shiny::icon("check-circle"),
          paste(" The logger already calculated these velocities, so there is nothing",
                "to calculate. Carry on to the Quality page.")
        ))
      }
      step_banner(st, "Velocity calculation")
    })

    # Logger methods that can be recalculated: HRM and MHR with a ratio.
    ratio_methods <- shiny::reactive(logger_ratio_methods(project()))
    output$ratio_methods <- shiny::renderText(paste(ratio_methods(), collapse = " and "))
    shiny::outputOptions(output, "ratio_methods", suspendWhenHidden = FALSE)
    shiny::observe({
      m <- ratio_methods()
      if (length(m) == 0) return()
      shiny::updateCheckboxInput(
        session, "recalc",
        label = sprintf("Recalculate %s with a different thermal diffusivity",
                        paste(m, collapse = " and "))
      )
    })

    output$input_note <- shiny::renderUI({
      if (!is_logger()) return(NULL)
      m <- ratio_methods()
      present <- paste(analysis_methods(project())$methods, collapse = ", ")
      if (length(m) == 0) {
        return(help_text(sprintf(
          "The file holds %s velocities without temperature ratios, so they can't be recalculated.",
          present
        )))
      }
      help_text(
        sprintf("The file holds %s velocities.", present),
        "To use a different thermal diffusivity, such as the one measured from the wood,",
        sprintf("recalculate %s from the temperature ratios the logger recorded.",
                paste(m, collapse = " and ")),
        "Other methods need raw temperature traces.",
        "The logger's own values are kept, so this can be undone."
      )
    })

    # k and the probe spacing start at the values the analysis would use, and
    # follow the settings until they change; edits in between are kept.
    defaults <- shiny::reactive(velocity_defaults(project()))
    shown_defaults <- shiny::reactiveVal(NULL)
    shiny::observe({
      d <- defaults()
      old <- shiny::isolate(shown_defaults())
      if (identical(d[c("k", "spacing")], old[c("k", "spacing")])) return()
      shown_defaults(d)
      shiny::updateNumericInput(session, "k", value = if (is.null(d$k)) NA else signif(d$k, 5))
      shiny::updateNumericInput(session, "probe_spacing", value = d$spacing %||% NA)
    })

    output$k_note <- shiny::renderUI({
      d <- defaults()
      parts <- c(
        if (!is.null(d$k)) sprintf("%s: %s cm\u00b2/s.", d$k_source, format_k(d$k)),
        if (!is.null(d$device_k)) sprintf("The logger used %s cm\u00b2/s.", format_k(d$device_k))
      )
      if (length(parts) == 0) {
        parts <- "Enter k, or set the wood properties on the Wood and tree page."
      }
      help_text(paste(parts, collapse = " "))
    })

    output$spacing_note <- shiny::renderUI({
      d <- defaults()
      if (is.null(d$spacing)) return(help_text("Enter the spacing, or choose the probe on the Probe page."))
      help_text(sprintf("%s: %s cm.", d$spacing_source, format(d$spacing)))
    })

    shiny::observe({
      shiny::updateActionButton(session, "run",
                                label = if (is_logger()) "Recalculate" else "Calculate")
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

    # Settings filled from the analysis settings ------------------------------
    settings <- follow_settings(
      session, project,
      numeric = c(sg_window = "smoothing.sg_window_s", sg_order = "smoothing.sg_order"),
      select = c(baseline = "baseline.method", hrm_timing = "hrm.timing",
                 hrm_averaging = "hrm.averaging"),
      radio = c(smoothing = "smoothing.method")
    )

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

    # Peaks (SG) is offered only when the analysis has smoothed methods, and
    # is ticked when they first appear.
    had_sg <- FALSE
    shiny::observe({
      has_sg <- any(grepl("_SG$", analysis_methods(project())$methods))
      if (identical(has_sg, had_sg)) return()
      current <- shiny::isolate(input$pulse_show) %||% character()
      selected <- if (has_sg) union(current, "peaks_sg") else setdiff(current, "peaks_sg")
      had_sg <<- has_sg
      shiny::updateCheckboxGroupInput(session, "pulse_show",
                                      choices = pulse_show_choices(has_sg),
                                      selected = selected, inline = TRUE)
    })

    shiny::observeEvent(input$run, {
      d <- shiny::isolate(defaults())
      # Values left at the settings are not passed, so the script reads them
      # from the wood, probe and analysis settings rather than repeating them.
      k <- setting_arg(num_or_null(input$k), d$k)
      spacing <- setting_arg(num_or_null(input$probe_spacing), d$spacing)

      if (is_logger()) {
        run_step(project, "calc_velocity", list(k = k, probe_spacing = spacing),
                 label = "Recalculating velocities")
        return()
      }

      methods <- input$methods
      if (length(methods) == 0L) {
        notify("Select at least one velocity method.", type = "error")
        return()
      }
      s <- settings()
      is_sg <- identical(input$smoothing, "sg")
      args <- list(
        methods = methods,
        baseline = setting_arg(input$baseline, s$baseline),
        hrm_averaging = if ("HRM" %in% methods)
          setting_arg(input$hrm_averaging, s$hrm_averaging),
        hrm_timing = if ("HRM" %in% methods) setting_arg(input$hrm_timing, s$hrm_timing),
        smoothing = setting_arg(input$smoothing, s$smoothing),
        sg_window = if (is_sg) setting_arg(input$sg_window, s$sg_window),
        sg_order = if (is_sg) setting_arg(input$sg_order, s$sg_order),
        k = k,
        probe_spacing = spacing,
        fill_missing = isTRUE(input$fill_missing)
      )
      run_step(project, "calc_velocity", args, label = "Velocity calculation")
    })

    # Velocity plot -------------------------------------------------------------
    plotted <- shiny::reactive({
      x <- project()
      shiny::req(x)
      vel <- x$velocity
      shiny::validate(
        shiny::need(!is.null(vel) && nrow(vel) > 0L,
                    "Run velocity calculation to see this plot."),
        shiny::need(length(input$plot_methods) > 0L, "Select at least one method to show.")
      )
      tryCatch(
        sapfluxr::plot_data(x, "velocity", column = "vh_raw_cm_hr",
                            methods = input$plot_methods),
        error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e)))
      )
    })

    # plotly warns if click events are read before the plot has been drawn.
    plot_drawn <- shiny::reactiveVal(FALSE)
    time_zoom <- follow_time_zoom(session, session$ns("velocity"))
    velocity_ready <- plotly_ready(session, "velocity_plot", session$ns("velocity"))
    output$velocity_plot <- plotly::renderPlotly({
      velocity_ready$redrawing()
      d <- plotted()
      p <- velocity_plotly(
        d, layout = input$plot_layout %||% "together", source = session$ns("velocity"),
        selected_time = shiny::isolate(selected_time()),
        filename = paste0(project()$tree$tree_id %||% "tree", "_velocity")
      )
      p <- apply_plot_elements(p, input$plot_elements)
      plot_drawn(TRUE)
      p <- apply_time_zoom(p, time_zoom$range())
      plotly::event_register(p, "plotly_afterplot")
    })

    output$download_velocity <- shiny::downloadHandler(
      filename = function() paste0(project()$tree$tree_id %||% "tree", "_velocity.csv"),
      content = function(file) {
        d <- plotted()
        d$datetime <- format(d$datetime, "%Y-%m-%d %H:%M:%S")
        names(d)[names(d) == "value"] <- "vh_raw_cm_hr"
        utils::write.csv(d, file, row.names = FALSE)
      }
    )

    shiny::observeEvent(input$recreate_velocity, {
      d <- recreate_data(session, plotted)
      if (is.null(d)) return()
      add_plot_command(session, "Velocity (Velocity page)", plot_command(
        "plot_velocity",
        list(column = "vh_raw_cm_hr", methods = input$plot_methods,
             sensors = layout_sensors(input$plot_layout), show_flags = FALSE),
        elements = input$plot_elements,
        window = plot_window_code(session, d$datetime)
      ))
    })

    # The pulse shown in the trace ---------------------------------------------
    pulse_table <- shiny::reactive({
      x <- project()
      shiny::req(x, !is.null(x$pulses), !is.null(x$pulses$measurements))
      pulse_choices(x)
    })

    selected_pulse <- shiny::reactiveVal(NULL)
    selected_time <- shiny::reactive({
      pid <- selected_pulse()
      tab <- tryCatch(pulse_table(), error = function(e) NULL)
      if (is.null(pid) || is.null(tab)) return(NULL)
      tab$datetime[match(pid, tab$pulse_id)]
    })

    shiny::observe({
      tab <- pulse_table()
      current <- shiny::isolate(selected_pulse())
      pid <- if (!is.null(current) && current %in% tab$pulse_id) {
        current
      } else {
        tab$pulse_id[ceiling(nrow(tab) / 2)]
      }
      shiny::updateSelectizeInput(session, "pulse", choices = stats::setNames(tab$pulse_id, tab$label),
                                  selected = pid, server = TRUE)
      selected_pulse(pid)
    })

    shiny::observeEvent(input$pulse, {
      pid <- suppressWarnings(as.integer(input$pulse))
      if (length(pid) == 1L && !is.na(pid)) selected_pulse(pid)
    })

    show_pulse <- function(pid) {
      selected_pulse(pid)
      tab <- pulse_table()
      shiny::updateSelectizeInput(session, "pulse", choices = stats::setNames(tab$pulse_id, tab$label),
                                  selected = pid, server = TRUE)
    }

    step_pulse <- function(by) {
      tab <- pulse_table()
      i <- match(selected_pulse(), tab$pulse_id)
      if (is.na(i)) i <- 1L
      show_pulse(tab$pulse_id[min(max(i + by, 1L), nrow(tab))])
    }
    shiny::observeEvent(input$prev_pulse, step_pulse(-1L))
    shiny::observeEvent(input$next_pulse, step_pulse(1L))
    shiny::observeEvent(input$random_pulse, {
      tab <- pulse_table()
      show_pulse(tab$pulse_id[sample.int(nrow(tab), 1L)])
    })

    # Clicking a point on the velocity plot shows that pulse.
    shiny::observe({
      shiny::req(plot_drawn())
      ev <- suppressWarnings(plotly::event_data("plotly_click", source = session$ns("velocity")))
      if (is.null(ev) || is.null(ev$customdata) || length(ev$customdata) == 0L) return()
      pid <- suppressWarnings(as.integer(ev$customdata[[1L]]))
      tab <- shiny::isolate(tryCatch(pulse_table(), error = function(e) NULL))
      if (!is.na(pid) && !is.null(tab) && pid %in% tab$pulse_id) {
        shiny::isolate(show_pulse(pid))
      }
    })

    # Mark the selected pulse on the velocity plot without redrawing it, once
    # the browser has drawn the plot and its page is shown.
    shiny::observe({
      tm <- selected_time()
      shiny::req(velocity_ready$ready())
      plotly::plotlyProxy("velocity_plot", session) |>
        plotly::plotlyProxyInvoke("relayout", list(shapes = pulse_line_shapes(tm)))
    })

    pulse_data <- shiny::reactive({
      x <- project()
      pid <- selected_pulse()
      shiny::req(x, !is.null(x$pulses), !is.null(pid))
      tryCatch(
        sapfluxr::plot_data(x, "pulse", pulse_id = pid),
        error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e)))
      )
    })

    output$pulse_plot <- plotly::renderPlotly({
      df <- pulse_data()
      p <- pulse_plotly(
        df, layout = input$pulse_layout %||% "separate",
        show = input$pulse_show %||% character(),
        filename = paste0(project()$tree$tree_id %||% "tree", "_pulse_", attr(df, "pulse_id"))
      )
      apply_plot_elements(p, input$pulse_elements)
    })

    output$download_pulse <- shiny::downloadHandler(
      filename = function() {
        paste0(project()$tree$tree_id %||% "tree", "_pulse_", selected_pulse(), ".csv")
      },
      content = function(file) {
        df <- pulse_data()
        out <- data.frame(pulse_id = attr(df, "pulse_id"),
                          pulse_time = format(attr(df, "datetime"), "%Y-%m-%d %H:%M:%S"),
                          baseline_method = attr(df, "baseline_method"),
                          as.data.frame(df))
        utils::write.csv(out, file, row.names = FALSE)
      }
    )

    shiny::observeEvent(input$recreate_pulse, {
      df <- recreate_data(session, pulse_data)
      if (is.null(df)) return()
      add_plot_command(session, paste("Pulse trace", attr(df, "pulse_id"), "(Velocity page)"),
                       plot_command("plot_pulse", list(pulse_id = attr(df, "pulse_id")),
                                    elements = input$pulse_elements))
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
  })
}

#' Pulses with raw traces, for the pulse picker
#'
#' @param x A `sapflow` object with raw traces.
#' @return Data frame of `pulse_id`, `datetime` and `label` (the pulse's time
#'   and number), in time order.
#' @keywords internal
#' @noRd
pulse_choices <- function(x) {
  m <- x$pulses$measurements
  first <- !duplicated(m$pulse_id) & !is.na(m$pulse_id)
  tab <- data.frame(pulse_id = m$pulse_id[first], datetime = m$datetime[first])
  tab <- tab[order(tab$datetime), , drop = FALSE]
  tab$label <- sprintf("%s (pulse %s)", format(tab$datetime, "%Y-%m-%d %H:%M"), tab$pulse_id)
  rownames(tab) <- NULL
  tab
}

#' Vertical line marking a time across every panel of a plotly plot
#'
#' Stacked panels share the `x` axis, so one line spanning the plot's height
#' marks them all.
#'
#' @param time POSIXct or `NULL`.
#' @return List of plotly shapes (empty when `time` is `NULL`).
#' @keywords internal
#' @noRd
pulse_line_shapes <- function(time) {
  if (is.null(time) || length(time) == 0L || is.na(time)) return(list())
  at <- format(time, "%Y-%m-%d %H:%M:%S")
  list(list(type = "line", x0 = at, x1 = at, xref = "x", y0 = 0, y1 = 1, yref = "paper",
            line = list(color = "#666666", dash = "dash", width = 1.5)))
}

#' Thermal diffusivity and probe spacing an analysis would use
#'
#' Mirrors the defaults of `sapfluxr::calc_velocity()`: k from the wood
#' properties (measured, else the default for the wood type); the spacing the
#' logger used for imported velocities, else the probe's.
#'
#' @param x A `sapflow` object or `NULL`.
#' @return List with `k`, `k_source`, `spacing`, `spacing_source` and
#'   `device_k` (the logger's k), each `NULL` when unknown.
#' @keywords internal
#' @noRd
velocity_defaults <- function(x) {
  if (is.null(x)) return(list())
  number <- function(v) {
    if (is.numeric(v) && length(v) == 1 && is.finite(v) && v > 0) as.numeric(v) else NULL
  }
  wood <- x$tree$wood
  device <- x$tree$device %||% list()
  logger <- identical(x$capabilities$input_type, "velocity")

  k_measured <- if (!is.null(wood)) number(wood$derived_properties$thermal_diffusivity_actual_cm2_s)
  k_default <- if (!is.null(wood)) number(wood$wood_constants$thermal_diffusivity_default_cm2_s)
  probe_x <- if (!is.null(x$tree$probe)) number(x$tree$probe$required_parameters$x)
  device_x <- if (logger) number(device$probe_spacing)

  list(
    k = k_measured %||% k_default,
    k_source = if (!is.null(k_measured)) "Measured, from the wood properties"
               else if (!is.null(k_default)) "Default for the wood type",
    spacing = device_x %||% probe_x,
    spacing_source = if (!is.null(device_x)) "The spacing the logger used"
                     else if (!is.null(probe_x)) "From the probe settings",
    device_k = if (logger) number(device$k)
  )
}

#' A thermal diffusivity for display
#'
#' @param k Number (cm^2/s).
#' @return Character, five significant figures.
#' @keywords internal
#' @noRd
format_k <- function(k) format(signif(k, 5), scientific = FALSE, trim = TRUE)

#' Logger velocity methods that can be recalculated
#'
#' HRM and MHR velocities can be recalculated from the temperature ratio the
#' logger recorded; no other method can, and no new method can be added
#' without the raw temperature traces.
#'
#' @param x A `sapflow` object or `NULL`.
#' @return Character vector, possibly empty.
#' @keywords internal
#' @noRd
logger_ratio_methods <- function(x) {
  v <- if (is.null(x)) NULL else x$velocity
  if (!identical(x$capabilities$input_type, "velocity") || is.null(v) ||
      !"temp_ratio" %in% names(v)) {
    return(character())
  }
  intersect(c("HRM", "MHR"), unique(v$method[!is.na(v$temp_ratio)]))
}

#' Overlays offered on the pulse trace
#'
#' @param has_sg `TRUE` when the analysis has Savitzky-Golay (`_SG`) methods.
#' @return Named character vector of checkbox choices.
#' @keywords internal
#' @noRd
pulse_show_choices <- function(has_sg) {
  c("Pre-pulse baseline" = "baseline", "Heat pulse" = "pulse", "HRM window" = "hrm",
    "Peaks" = "peaks",
    if (has_sg) c("Peaks (SG)" = "peaks_sg"))
}
