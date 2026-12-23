#' sDMA module UI
#'
#' @param id Module namespace identifier.
#' @keywords internal
#' @noRd
mod_sdma_ui <- function(id) {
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
          shiny::selectInput(
            ns("secondary"),
            label_help(
              "Secondary method",
              "The method used instead of HRM when flow is fast. Only methods calibrated on the Calibration page are listed."
            ),
            choices = character(0)
          ),
          setting_numeric(
            ns("threshold"), "Peclet threshold",
            paste(
              peclet_help(),
              "Pulses at or above this threshold use the secondary method; those below",
              "keep HRM."
            ),
            min = 0, step = 0.1
          ),
          help_text(
            "sDMA is the selectable dual method approach. Pulse by pulse, it uses HRM",
            "while flow is slow and the secondary method once flow is fast. A sensor",
            "whose secondary method was not calibrated keeps HRM throughout."
          ),
          shiny::actionButton(
            ns("run"),
            "Apply sDMA",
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
          title = "Velocity",
          status = "info",
          solidHeader = TRUE,
          plot_controls(
            left = shiny::checkboxGroupInput(ns("plot_show"), "Methods to show",
                                             choices = c("sDMA" = "sdma"),
                                             selected = "sdma"),
            sensors = plot_sensors_input(ns("plot_layout")),
            elements = plot_elements_input(ns("plot_elements"))
          ),
          plotly::plotlyOutput(ns("plot"), height = "500px"),
          plot_download(ns("download_plot"), ns("recreate_plot"))
        ),
        shinydashboard::box(
          width = NULL,
          title = "Method used",
          status = "info",
          solidHeader = TRUE,
          DT::DTOutput(ns("method_counts")),
          shiny::uiOutput(ns("peclet_ui"))
        )
      )
    )
  )
}

#' sDMA module server
#'
#' @param id Module namespace identifier.
#' @param project Reactive value holding the sapflow object.
#' @param status Reactive returning pipeline status.
#' @keywords internal
#' @noRd
mod_sdma_server <- function(id, project, status) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$banner <- shiny::renderUI({
      x <- project()
      if ("sdma" %in% skipped_tabs(x)) {
        return(not_needed_banner(x, "sDMA"))
      }
      step_banner(step_state(status(), "apply_sdma"), "sDMA")
    })

    output$applies <- shiny::renderText({
      if ("sdma" %in% skipped_tabs(project())) "no" else "yes"
    })
    shiny::outputOptions(output, "applies", suspendWhenHidden = FALSE)

    settings <- follow_settings(session, project, numeric = c(threshold = "sdma.peclet_threshold"))

    calibrated_methods <- shiny::reactive({
      x <- project()
      cal_methods <- character(0)
      if (!is.null(x) && !is.null(x$calibration) && is.data.frame(x$calibration$fits)) {
        fits <- x$calibration$fits
        if (all(c("calibrated", "method") %in% names(fits))) {
          is_cal <- !is.na(fits$calibrated) & as.logical(fits$calibrated)
          cal_methods <- sort(unique(as.character(fits$method[is_cal])))
        }
      }
      cal_methods
    })

    shiny::observe({
      cal_methods <- calibrated_methods()
      choices <- stats::setNames(cal_methods, cal_methods)
      current <- shiny::isolate(input$secondary)
      selected <- if (!is.null(current) && current %in% cal_methods) current else cal_methods[1]
      shiny::updateSelectInput(
        session,
        "secondary",
        choices = choices,
        selected = selected
      )
    })

    shiny::observeEvent(input$run, {
      args <- list(
        # With one calibrated method apply_sdma() picks it, so it is left out.
        secondary = if (length(calibrated_methods()) > 1L) text_or_null(input$secondary) else NULL,
        threshold = setting_arg(input$threshold, settings()$threshold)
      )
      run_step(project, "apply_sdma", args, label = "sDMA")
    })

    # sDMA, and the HRM and secondary velocities it is combined from.
    sdma_series <- shiny::reactive({
      d <- sdma_plot_series(project())
      shiny::validate(
        shiny::need(!is.null(d), "Apply sDMA to see the combined velocity plot.")
      )
      d
    })
    shiny::observe({
      d <- tryCatch(sdma_series(), error = function(e) NULL)
      secondary <- if (!is.null(d)) attr(d, "secondary")
      choices <- sdma_show_choices(secondary)
      selected <- intersect(shiny::isolate(input$plot_show) %||% "sdma", choices)
      shiny::updateCheckboxGroupInput(session, "plot_show", choices = choices,
                                      selected = selected)
    })

    time_zoom <- follow_time_zoom(session, session$ns("plot"))
    output$plot <- render_plotly({
      d <- sdma_series()
      shiny::validate(shiny::need(length(input$plot_show) > 0L,
                                  "Select at least one method to show."))
      p <- sdma_plotly(d, layout = input$plot_layout %||% "separate",
                       source = session$ns("plot"), show = input$plot_show)
      p <- apply_plot_elements(p, input$plot_elements)
      apply_time_zoom(p, time_zoom$range())
    })

    output$download_plot <- shiny::downloadHandler(
      filename = function() paste0(project()$tree$tree_id %||% "tree", "_sdma.csv"),
      content = function(file) {
        d <- sdma_series()
        secondary <- attr(d, "secondary")
        out <- data.frame(datetime = format(d$datetime, "%Y-%m-%d %H:%M:%S"),
                          sensor_position = d$sensor_position,
                          vh_sdma_cm_hr = d$sdma, sdma_source = d$source,
                          stringsAsFactors = FALSE)
        if ("hrm" %in% input$plot_show) out$vh_hrm_corrected_cm_hr <- d$hrm
        if ("secondary" %in% input$plot_show && !is.na(secondary %||% NA)) {
          out[[paste0("vh_", secondary, "_calibrated_cm_hr")]] <- d$secondary
        }
        utils::write.csv(out, file, row.names = FALSE)
      }
    )

    shiny::observeEvent(input$recreate_plot, {
      d <- recreate_data(session, sdma_series)
      if (is.null(d)) return()
      secondary <- attr(d, "secondary")
      methods <- c(if ("sdma" %in% input$plot_show) "sDMA",
                   if ("hrm" %in% input$plot_show) "HRM",
                   if ("secondary" %in% input$plot_show && !is.na(secondary %||% NA)) secondary)
      add_plot_command(session, "sDMA (sDMA page)", plot_command(
        "plot_velocity",
        list(methods = methods, sensors = layout_sensors(input$plot_layout),
             show_flags = FALSE),
        elements = input$plot_elements,
        window = plot_window_code(session, d$datetime)
      ))
    })

    output$method_counts <- DT::renderDT({
      x <- project()
      shiny::req(x)
      vel <- x$velocity
      shiny::validate(
        shiny::need(
          !is.null(vel) && "sdma_source" %in% names(vel),
          "Apply sDMA to see the methods used."
        )
      )
      hrm <- vel[vel$method == "HRM", , drop = FALSE]
      shiny::validate(
        shiny::need(nrow(hrm) > 0, "No HRM velocity rows are available.")
      )
      sensors <- unique(hrm$sensor_position)
      rows <- lapply(sensors, function(s) {
        sub <- hrm[hrm$sensor_position == s, , drop = FALSE]
        src <- ifelse(is.na(sub$sdma_source), "Missing", as.character(sub$sdma_source))
        counts <- table(src)
        total <- nrow(sub)
        data.frame(
          sensor_position = rep(s, length(counts)),
          sdma_source = names(counts),
          n = as.integer(counts),
          percent = round(100 * as.numeric(counts) / total, 1),
          stringsAsFactors = FALSE
        )
      })
      tbl <- do.call(rbind, rows)
      rownames(tbl) <- NULL
      app_table(tbl)
    })

    output$peclet_ui <- shiny::renderUI({
      x <- project()
      shiny::req(x)
      vel <- x$velocity
      if (is.null(vel) || !"peclet" %in% names(vel)) {
        return(NULL)
      }
      hrm <- vel[vel$method == "HRM", , drop = FALSE]
      if (nrow(hrm) == 0) {
        return(NULL)
      }
      shiny::tagList(
        shiny::tags$hr(),
        shiny::tags$h5("Peclet number quantiles"),
        DT::DTOutput(ns("peclet_quantiles"))
      )
    })

    output$peclet_quantiles <- DT::renderDT({
      x <- project()
      shiny::req(x)
      vel <- x$velocity
      shiny::req(!is.null(vel), "peclet" %in% names(vel))
      hrm <- vel[vel$method == "HRM", , drop = FALSE]
      shiny::req(nrow(hrm) > 0)
      sensors <- unique(hrm$sensor_position)
      rows <- lapply(sensors, function(s) {
        pe <- hrm$peclet[hrm$sensor_position == s]
        pe <- pe[!is.na(pe)]
        if (length(pe) == 0) {
          qs <- c(NA_real_, NA_real_, NA_real_, NA_real_)
        } else {
          qs <- as.numeric(stats::quantile(pe, probs = c(0, 0.5, 0.95, 1), names = FALSE))
        }
        data.frame(
          sensor_position = s,
          min = qs[1],
          median = qs[2],
          p95 = qs[3],
          max = qs[4],
          stringsAsFactors = FALSE
        )
      })
      tbl <- do.call(rbind, rows)
      rownames(tbl) <- NULL
      app_table(tbl)
    })
  })
}
