#' Spacing correction module UI
#'
#' @param id Module namespace identifier.
#' @keywords internal
#' @noRd
mod_spacing_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::fluidRow(
    shiny::column(
      4,
      shinydashboard::box(
        width = NULL,
        title = "Settings",
        status = "primary",
        solidHeader = TRUE,
        shiny::radioButtons(
          ns("model"),
          "Offset model",
          choices = c(
            "Segments (constant offset between breaks)" = "segment",
            "Gradient (offset changes between anchors)" = "gradient"
          ),
          selected = "segment"
        ),
        shiny::conditionalPanel(
          condition = "input.model == 'gradient'",
          ns = ns,
          shiny::radioButtons(
            ns("edge"),
            "Outside anchor range",
            choices = c(
              "Extend the nearest anchor" = "extend",
              "No correction" = "zero"
            ),
            selected = "extend"
          )
        ),
        shiny::radioButtons(
          ns("math"),
          "Correction method",
          choices = c(
            "Burgess (a Vh + b)" = "burgess",
            "Linear (Vh - offset)" = "linear",
            "Needle distances from Tmax (Forster 2020)" = "tmax_geometry"
          ),
          selected = "burgess"
        ),
        help_text(
          "Needle distances from Tmax needs raw temperature traces and an independently measured thermal diffusivity (k), and ignores the model."
        ),
        setting_numeric(
          ns("measurement_time"), "Measurement time (s)",
          "Time after the heat pulse at which the Burgess spacing coefficients are evaluated; normally the middle of the HRM window (60 to 100 s gives 80 s).",
          min = 0
        ),
        shiny::actionButton(
          ns("run"),
          "Correct",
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
        title = "Corrections",
        status = "info",
        solidHeader = TRUE,
        plotly::plotlyOutput(ns("plot"), height = "500px")
      ),
      shinydashboard::box(
        width = NULL,
        title = "Offsets",
        status = "info",
        solidHeader = TRUE,
        DT::DTOutput(ns("offsets")),
        shiny::uiOutput(ns("distances_ui"))
      )
    )
  )
}

#' Spacing correction module server
#'
#' @param id Module namespace identifier.
#' @param project Reactive value holding the sapflow object.
#' @param status Reactive returning pipeline status.
#' @keywords internal
#' @noRd
mod_spacing_server <- function(id, project, status) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$banner <- shiny::renderUI({
      step_banner(step_state(status(), "correct_spacing"), "Spacing correction")
    })

    settings <- follow_settings(
      session, project,
      numeric = c(measurement_time = "burgess.default_midpoint_time_s")
    )

    shiny::observeEvent(input$run, {
      args <- list(
        model = input$model,
        math = input$math,
        edge = if (identical(input$model, "gradient")) input$edge else NULL,
        measurement_time = setting_arg(input$measurement_time, settings()$measurement_time)
      )
      run_step(project, "correct_spacing", args, label = "Spacing correction")
    })

    time_zoom <- follow_time_zoom(session, session$ns("plot"))
    output$plot <- plotly::renderPlotly({
      x <- project()
      shiny::req(x)
      vel <- x$velocity
      shiny::validate(
        shiny::need(
          !is.null(vel) && ("vh_spacing_cm_hr" %in% names(vel) || !is.null(x$tree$spacing)),
          "Run spacing correction to see the corrections plot."
        )
      )
      d <- tryCatch(
        sapfluxr::plot_data(x, "corrections", method = "HRM"),
        error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e)))
      )
      marks <- zero_flow_marks(x)
      p <- corrections_plotly(
        d,
        focus = "Spacing corrected",
        marks = marks,
        subtitle = paste0(
          "HRM heat velocity before and after spacing correction",
          if (length(marks) > 0L) "; dotted lines mark the zero-flow days" else ""
        ),
        source = session$ns("plot"),
        filename = "spacing_correction",
        uirevision = "spacing"
      )
      apply_time_zoom(p, time_zoom$range())
    })

    output$offsets <- DT::renderDT({
      x <- project()
      shiny::req(x)
      vel <- x$velocity
      needed <- c("sensor_position", "zero_offset_cm_hr", "spacing_a", "spacing_b")
      shiny::validate(
        shiny::need(
          !is.null(vel) && all(needed %in% names(vel)),
          "Run spacing correction to see offsets."
        )
      )
      hrm <- vel[vel$method == "HRM", , drop = FALSE]
      shiny::validate(
        shiny::need(nrow(hrm) > 0, "No HRM velocity rows are available.")
      )
      key_part <- function(v) ifelse(is.na(v), "<NA>", as.character(v))
      key <- paste(
        key_part(hrm$sensor_position),
        key_part(hrm$zero_offset_cm_hr),
        key_part(hrm$spacing_a),
        key_part(hrm$spacing_b),
        sep = "\r"
      )
      groups <- split(seq_len(nrow(hrm)), key)
      rows <- lapply(groups, function(idx) {
        sub <- hrm[idx, , drop = FALSE]
        dts <- sub$datetime[!is.na(sub$datetime)]
        first_dt <- if (length(dts) > 0) min(dts) else hrm$datetime[NA_integer_]
        last_dt <- if (length(dts) > 0) max(dts) else hrm$datetime[NA_integer_]
        data.frame(
          sensor_position = sub$sensor_position[1],
          first_datetime = first_dt,
          last_datetime = last_dt,
          zero_offset_cm_hr = sub$zero_offset_cm_hr[1],
          spacing_a = sub$spacing_a[1],
          spacing_b = sub$spacing_b[1],
          stringsAsFactors = FALSE
        )
      })
      tbl <- do.call(rbind, rows)
      ord <- order(tbl$sensor_position, tbl$first_datetime)
      tbl <- tbl[ord, , drop = FALSE]
      rownames(tbl) <- NULL
      app_table(tbl)
    })

    output$distances_ui <- shiny::renderUI({
      x <- project()
      shiny::req(x)
      dist_tbl <- if (!is.null(x$tree) && !is.null(x$tree$spacing)) {
        x$tree$spacing$distances
      } else {
        NULL
      }
      if (is.null(dist_tbl) || !is.data.frame(dist_tbl) || nrow(dist_tbl) == 0) {
        return(NULL)
      }
      shiny::tagList(
        shiny::tags$hr(),
        shiny::tags$h5("Needle distances"),
        DT::DTOutput(ns("distances"))
      )
    })

    output$distances <- DT::renderDT({
      x <- project()
      shiny::req(x)
      dist_tbl <- if (!is.null(x$tree) && !is.null(x$tree$spacing)) {
        x$tree$spacing$distances
      } else {
        NULL
      }
      shiny::req(is.data.frame(dist_tbl), nrow(dist_tbl) > 0)
      app_table(dist_tbl)
    })
  })
}

#' Times to mark on the corrections plot
#'
#' @param x A `sapflow` object or `NULL`.
#' @return The zero-flow anchor times (`POSIXct`) where there are any, else the
#'   segment breaks (`Date`), else `NULL`.
#' @keywords internal
#' @noRd
zero_flow_marks <- function(x) {
  zf <- if (!is.null(x)) x$zero_flow else NULL
  if (is.null(zf)) return(NULL)
  ts <- if (is.data.frame(zf$anchors)) zf$anchors$timestamp else NULL
  ts <- ts[!is.na(ts)]
  if (length(ts) > 0L) return(sort(ts))
  br <- zf$breaks[!is.na(zf$breaks)]
  if (length(br) > 0L) sort(br) else NULL
}
