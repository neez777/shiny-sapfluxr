#' Zero-flow detection module UI
#'
#' @param id Module namespace identifier.
#'
#' @keywords internal
#' @noRd
mod_zero_flow_ui <- function(id) {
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
          ns("approach"),
          "Approach",
          choices = c(
            "Stable nights" = "stable",
            "Changepoints" = "changepoint",
            "Dates I choose" = "manual",
            "Cut stem at the end" = "cut_stem"
          ),
          selected = "stable"
        ),
        shiny::uiOutput(ns("approach_help")),
        shiny::conditionalPanel(
          condition = "input.approach == 'stable'",
          ns = ns,
          shiny::checkboxGroupInput(
            ns("sources"),
            "Sources",
            choices = c(
              "Sap flow" = "velocity",
              "VPD" = "vpd",
              "Soil moisture" = "soil",
              "Wind" = "wind",
              "Dendrometer" = "dendro"
            ),
            selected = c("velocity", "vpd")
          ),
          setting_select(
            ns("predawn_mode"), "Predawn window",
            "Fixed clock hours judges the same hours every night. Hours around dawn moves the window with the sunrise, which suits long records where dawn shifts with the season (needs the site's latitude and longitude).",
            choices = c("Fixed clock hours" = "static", "Hours around dawn" = "dynamic")
          ),
          shiny::fluidRow(
            shiny::column(
              6,
              setting_numeric(
                ns("window_start"), "Start (hours)",
                "Fixed clock hours: the first hour judged (2 = from 02:00). Hours around dawn: hours before dawn."
              )
            ),
            shiny::column(
              6,
              setting_numeric(
                ns("window_end"), "End (hours)",
                "Fixed clock hours: the hour the window ends, not included (6 = up to 05:59); the window may wrap midnight. Hours around dawn: hours after dawn."
              )
            )
          ),
          setting_numeric(
            ns("min_n_points"), "Fewest readings in the window",
            "A night with fewer readings than this in the predawn window is not judged.",
            min = 1, step = 1
          ),
          shiny::checkboxInput(ns("limit_anchors"), "Limit the number of zero-flow days", value = FALSE),
          shiny::conditionalPanel(
            condition = "input.limit_anchors",
            ns = ns,
            shiny::numericInput(
              ns("max_anchors"),
              label_help(
                "Most zero-flow days",
                "Keep at most this many of the nights that pass, those with the lowest predawn velocity first. Leave the box above unticked to keep every night that passes."
              ),
              value = 10, min = 1, step = 1
            )
          )
        ),
        shiny::conditionalPanel(
          condition = "input.approach == 'stable' || input.approach == 'changepoint'",
          ns = ns,
          setting_numeric(
            ns("min_segment_days"), "Fewest days between zero-flow days",
            "Stable nights: selected days are at least this far apart, keeping those with the lowest predawn velocity first. Changepoints: the shortest segment between breaks.",
            min = 1, step = 1
          )
        ),
        shiny::conditionalPanel(
          condition = "input.approach == 'changepoint'",
          ns = ns,
          setting_select(
            ns("penalty"), "Penalty",
            "The PELT penalty for adding a changepoint. MBIC is the most cautious and finds the fewest breaks; AIC finds the most.",
            choices = c("MBIC" = "MBIC", "BIC" = "BIC", "AIC" = "AIC")
          )
        ),
        shiny::conditionalPanel(
          condition = "input.approach == 'manual'",
          ns = ns,
          shiny::textAreaInput(
            ns("dates"),
            "Zero-flow dates (YYYY-MM-DD, one per line or comma-separated)",
            rows = 4
          )
        ),
        shiny::conditionalPanel(
          condition = "input.approach == 'cut_stem'",
          ns = ns,
          shiny::textInput(
            ns("cut_time"),
            "When the stem was cut (YYYY-MM-DD HH:MM, site standard time)"
          ),
          setting_numeric(
            ns("settle_hours"), "Settling time after the cut (hours)",
            "Readings this long after the cut are left out while the trace settles; the offset is the mean velocity after that.",
            min = 0
          )
        ),
        shiny::checkboxInput(
          ns("add"),
          "Add to the zero-flow results already found",
          value = FALSE
        ),
        shiny::actionButton(
          ns("run"),
          "Find zero flow",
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
        title = "Zero flow",
        status = "info",
        solidHeader = TRUE,
        shiny::plotOutput(ns("zero_flow_plot"), height = "420px")
      ),
      shinydashboard::box(
        width = NULL,
        title = "Anchors",
        status = "info",
        solidHeader = TRUE,
        shiny::uiOutput(ns("breaks_text")),
        DT::DTOutput(ns("anchors_table"))
      ),
      shinydashboard::box(
        width = NULL,
        title = "Nights judged",
        status = "info",
        solidHeader = TRUE,
        DT::DTOutput(ns("nights_table"))
      )
    )
  )
}

#' Zero-flow detection module server
#'
#' @param id Module namespace identifier.
#' @param project A reactiveVal holding the sapflow object or NULL.
#' @param status A reactive returning pipeline_status(project()) or NULL.
#'
#' @keywords internal
#' @noRd
mod_zero_flow_server <- function(id, project, status) {
  shiny::moduleServer(id, function(input, output, session) {
    output$banner <- shiny::renderUI(
      step_banner(step_state(status(), "find_zero_flow"), "Zero-flow detection")
    )

    output$approach_help <- shiny::renderUI({
      desc <- switch(
        input$approach,
        stable = "Selects nights when all chosen sources meet zero-flow stability criteria during the predawn window.",
        changepoint = "Finds abrupt shifts in daily minimum velocity using PELT changepoints to place segment breaks.",
        manual = "Uses the dates you specify directly as zero-flow anchors and segment breaks.",
        cut_stem = "Calculates the end-of-deployment offset from the mean velocity after the stem was cut below the sensor.",
        ""
      )
      help_text(desc)
    })

    settings <- follow_settings(
      session, project,
      numeric = c(
        window_start = "predawn.window[1]",
        window_end = "predawn.window[2]",
        min_n_points = "zero_flow.min_n_points",
        min_segment_days = "zero_flow.min_segment_days",
        settle_hours = "zero_flow.cut_stem_settle_hours"
      ),
      select = c(predawn_mode = "predawn.mode", penalty = "zero_flow.changepoint_penalty")
    )
    changed <- function(id) setting_arg(input[[id]], settings()[[id]])

    # The window hours mean different things in the two modes, so switching
    # mode starts the hours at the setting (same mode) or a typical window.
    shiny::observeEvent(input$predawn_mode, {
      d <- settings()
      window <- if (identical(input$predawn_mode, d$predawn_mode)) {
        c(d$window_start, d$window_end)
      } else if (identical(input$predawn_mode, "dynamic")) {
        c(4, 1)
      } else {
        c(2, 6)
      }
      shiny::updateNumericInput(session, "window_start", value = window[1])
      shiny::updateNumericInput(session, "window_end", value = window[2])
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$run, {
      approach <- input$approach
      x <- project()
      args <- list(
        approach = approach,
        add = isTRUE(input$add)
      )

      if (identical(approach, "stable")) {
        sources <- input$sources
        if (length(sources) == 0L) {
          notify(
            "Select at least one source for stable-night detection.",
            type = "error"
          )
          return()
        }
        if (!is.null(x)) {
          missing_sources <- character(0)
          if ("vpd" %in% sources && (is.null(x$weather) || is.null(x$weather$vpd_kpa))) {
            missing_sources <- c(missing_sources, "vpd")
          }
          if ("soil" %in% sources && is.null(x$series)) {
            missing_sources <- c(missing_sources, "soil")
          }
          if ("dendro" %in% sources && is.null(x$series)) {
            missing_sources <- c(missing_sources, "dendro")
          }
          if (length(missing_sources) > 0L) {
            notify(
              paste0(
                "Chosen source(s) unavailable in this analysis: ",
                paste(missing_sources, collapse = ", "),
                "."
              ),
              type = "warning"
            )
          }
        }
        w_start <- num_or_null(input$window_start)
        w_end <- num_or_null(input$window_end)
        if (is.null(w_start) || is.null(w_end)) {
          notify("Enter the start and end hours of the predawn window.", type = "error")
          return()
        }
        d <- settings()
        mode <- input$predawn_mode %||% d$predawn_mode
        window_changed <- !identical(mode, d$predawn_mode) ||
          !is.null(setting_arg(c(w_start, w_end), c(d$window_start, d$window_end)))
        args$sources <- sources
        args$predawn_mode <- changed("predawn_mode")
        args$predawn_window <- if (window_changed) c(w_start, w_end) else NULL
        args$min_n_points <- changed("min_n_points")
        args$min_segment_days <- changed("min_segment_days")
        args$max_anchors <- if (isTRUE(input$limit_anchors)) num_or_null(input$max_anchors) else NULL
      } else if (identical(approach, "changepoint")) {
        args$min_segment_days <- changed("min_segment_days")
        args$penalty <- changed("penalty")
      } else if (identical(approach, "manual")) {
        raw_dates <- text_or_null(input$dates)
        if (is.null(raw_dates)) {
          notify(
            "Enter at least one zero-flow date (YYYY-MM-DD).",
            type = "error"
          )
          return()
        }
        tokens <- unlist(strsplit(raw_dates, "[,\\s]+", perl = TRUE))
        tokens <- tokens[nzchar(tokens)]
        if (length(tokens) == 0L) {
          notify(
            "Enter at least one zero-flow date (YYYY-MM-DD).",
            type = "error"
          )
          return()
        }
        parsed <- as.Date(tokens, format = "%Y-%m-%d")
        bad <- is.na(parsed) | !grepl("^\\d{4}-\\d{2}-\\d{2}$", tokens)
        if (any(bad)) {
          notify(
            paste0(
              "Could not parse date(s) (expected YYYY-MM-DD): ",
              paste(tokens[bad], collapse = ", ")
            ),
            type = "error"
          )
          return()
        }
        args$dates <- parsed
      } else if (identical(approach, "cut_stem")) {
        cut_time <- text_or_null(input$cut_time)
        if (is.null(cut_time)) {
          notify(
            "Enter when the stem was cut (YYYY-MM-DD HH:MM).",
            type = "error"
          )
          return()
        }
        args$cut_time <- cut_time
        args$settle_hours <- changed("settle_hours")
      }

      run_step(project, "find_zero_flow", args, label = "Zero-flow detection")
    })

    output$zero_flow_plot <- shiny::renderPlot({
      x <- project()
      shiny::req(x)
      shiny::validate(
        shiny::need(
          !is.null(x$zero_flow),
          "Run zero-flow detection to see this plot."
        )
      )
      tryCatch(
        sapfluxr::plot_zero_flow(x),
        error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e)))
      )
    })

    output$breaks_text <- shiny::renderUI({
      x <- project()
      if (is.null(x) || is.null(x$zero_flow)) {
        return(NULL)
      }
      brks <- x$zero_flow$breaks
      if (is.null(brks) || length(brks) == 0L) {
        return(NULL)
      }
      shiny::p(
        shiny::strong("Segment breaks: "),
        paste(format(brks), collapse = ", ")
      )
    })

    output$anchors_table <- DT::renderDT({
      x <- project()
      shiny::req(x)
      zf <- x$zero_flow
      shiny::validate(
        shiny::need(
          !is.null(zf) && !is.null(zf$anchors) && nrow(zf$anchors) > 0L,
          "Run zero-flow detection to see anchors."
        )
      )
      cols <- intersect(
        c("approach", "date", "timestamp", "vh_value"),
        names(zf$anchors)
      )
      df <- as.data.frame(zf$anchors[, cols, drop = FALSE], stringsAsFactors = FALSE)
      names(df)[names(df) == "vh_value"] <- "Offset (cm/hr)"
      app_table(df)
    })

    output$nights_table <- DT::renderDT({
      x <- project()
      shiny::req(x)
      runs <- if (!is.null(x$zero_flow)) x$zero_flow$runs else NULL
      stable_run <- NULL
      if (!is.null(runs) && length(runs) > 0L) {
        for (i in rev(seq_along(runs))) {
          if (identical(runs[[i]]$approach, "stable")) {
            stable_run <- runs[[i]]
            break
          }
        }
      }
      shiny::validate(
        shiny::need(
          !is.null(stable_run) && !is.null(stable_run$daily) && nrow(stable_run$daily) > 0L,
          "Run stable-night zero-flow detection to see judged nights."
        )
      )
      app_table(as.data.frame(stable_run$daily, stringsAsFactors = FALSE))
    })
  })
}
