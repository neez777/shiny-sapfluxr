#' Zero-flow detection module UI
#'
#' The page finds candidate zero-flow days with the chosen approach, shows
#' them on an interactive plot and in a table, and the user chooses which to
#' use before they go into the analysis.
#'
#' @param id Module namespace identifier.
#'
#' @keywords internal
#' @noRd
mod_zero_flow_ui <- function(id) {
  ns <- shiny::NS(id)
  in_sources <- function(source) {
    sprintf("input.sources && input.sources.indexOf('%s') > -1", source)
  }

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
          label_help("Approach", paste(
            "Stable nights: days when every chosen source shows zero flow over",
            "the predawn window (low, steady sap flow; no evaporative demand; a",
            "stem on its overnight plateau; wet soil; still air).",
            "Changepoints: dates where the daily minimum velocity shifts, which",
            "mark where the probe alignment changed (segment breaks only).",
            "Dates I choose: zero-flow days you already know, for example from",
            "field notes or rain. Cut stem: the offset after the stem was cut",
            "below the sensor at the end of the deployment."
          )),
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
            label_help("Sources", paste(
              "A night is a zero-flow night only when every source ticked here",
              "passes its own test over the predawn window. Each source's",
              "thresholds appear below when it is ticked."
            )),
            choices = c(
              "Sap flow" = "velocity",
              "VPD" = "vpd",
              "Dendrometer" = "dendro",
              "Soil moisture" = "soil",
              "Wind" = "wind",
              "Air temperature" = "temperature"
            ),
            # Replaced by the sources with data once an analysis exists.
            selected = "velocity"
          ),
          shiny::conditionalPanel(
            condition = in_sources("velocity"),
            ns = ns,
            shiny::tags$h5("Sap flow"),
            shiny::fluidRow(
              shiny::column(6, setting_numeric(
                ns("crit_velocity_mean_max"), "Mean at most (cm/hr)",
                "The predawn mean heat velocity must be at or below this: low flow.",
                min = 0, step = 0.1
              )),
              shiny::column(6, setting_numeric(
                ns("crit_velocity_sd_max"), "SD at most (cm/hr)",
                "The predawn standard deviation of heat velocity must be at or below this: steady flow.",
                min = 0, step = 0.1
              ))
            )
          ),
          shiny::conditionalPanel(
            condition = in_sources("vpd"),
            ns = ns,
            shiny::tags$h5("VPD"),
            shiny::fluidRow(
              shiny::column(6, setting_numeric(
                ns("crit_vpd_mean_max"), "Mean at most (kPa)",
                "The predawn mean vapour pressure deficit must be at or below this: low evaporative demand.",
                min = 0, step = 0.05
              )),
              shiny::column(6, setting_numeric(
                ns("crit_vpd_sd_max"), "SD at most (kPa)",
                "The predawn standard deviation of VPD must be at or below this: steady, humid air.",
                min = 0, step = 0.05
              ))
            )
          ),
          shiny::conditionalPanel(
            condition = in_sources("dendro"),
            ns = ns,
            shiny::tags$h5("Dendrometer"),
            setting_numeric(
              ns("crit_dendro_rate_steps_max"), "Fastest hourly change at most (sensor steps)",
              paste(
                "The stem must hold steady: a stem whose size does not change is",
                "not taking water into storage. The dendrometer is smoothed over an",
                "hour and its change over each hour of the predawn window is taken;",
                "the fastest of those, in sensor steps, must be at most this. 1 means",
                "no change the sensor can show. The stem does not have to be full:",
                "in dry soil it settles below the previous day's size, and that",
                "still counts. With a checked record the test uses the",
                "jump-corrected values, and nights flagged as not responding or",
                "settling in are decided by the other sources."
              ),
              min = 0, step = 1
            )
          ),
          shiny::conditionalPanel(
            condition = in_sources("soil"),
            ns = ns,
            shiny::tags$h5("Soil moisture"),
            shiny::numericInput(
              ns("crit_soil_percentile"),
              label_help("Mean at or above percentile", setting_help(
                "The predawn mean soil moisture must be at or above this",
                "percentile of the whole record (90 = the wettest tenth): wet soil."
              )),
              value = NA, min = 0, max = 100, step = 5
            )
          ),
          shiny::conditionalPanel(
            condition = in_sources("wind"),
            ns = ns,
            shiny::tags$h5("Wind"),
            setting_numeric(
              ns("crit_wind_mean_max"), "Mean at most (m/s)",
              "The predawn mean wind speed must be at or below this: still air.",
              min = 0, step = 0.1
            )
          ),
          shiny::conditionalPanel(
            condition = in_sources("temperature"),
            ns = ns,
            shiny::tags$h5("Air temperature"),
            setting_numeric(
              ns("crit_temperature_range_max"), "Range at most (\u00b0C)",
              paste(
                "Air temperature may change by at most this over the predawn",
                "window. Cooling shrinks the stem and the dendrometer frame, which",
                "can hide slow swelling, so this guards the dendrometer test. No",
                "published threshold exists: 2 \u00b0C is a starting point."
              ),
              min = 0, step = 0.5
            )
          )
        ),
        shiny::conditionalPanel(
          condition = "input.approach == 'stable' || input.approach == 'manual'",
          ns = ns,
          shiny::radioButtons(
            ns("predawn_mode"),
            label_help("Predawn window", setting_help(
              "The hours judged each night (stable nights) and averaged for the",
              "offset on each zero-flow day. Fixed clock hours judges",
              "the same hours every night. Hours before dawn moves the window",
              "with the sunrise, which suits long records where dawn shifts",
              "with the season; dawn is found for each day at the site's",
              "latitude and longitude."
            )),
            choices = c("Fixed clock hours" = "static", "Hours before dawn" = "dynamic"),
            selected = "static",
            inline = TRUE
          ),
          shiny::conditionalPanel(
            condition = "input.predawn_mode == 'static'",
            ns = ns,
            shiny::sliderInput(
              ns("static_window"), NULL,
              min = zero_flow_slider_time(18), max = zero_flow_slider_time(12),
              value = zero_flow_slider_time(c(2, 6)),
              step = 3600, timeFormat = "%H:%M", timezone = "+0000"
            )
          ),
          shiny::conditionalPanel(
            condition = "input.predawn_mode == 'dynamic'",
            ns = ns,
            shiny::sliderInput(
              ns("dawn_window"), NULL,
              min = -12, max = 0, step = 0.5, value = c(-4, -1), post = " h"
            )
          ),
          shiny::uiOutput(ns("window_status"))
        ),
        shiny::conditionalPanel(
          condition = "input.approach == 'stable'",
          ns = ns,
          setting_numeric(
            ns("min_n_points"), "Fewest readings in the window",
            "A night is judged only if the predawn window holds at least this many readings. Hourly data give one reading per hour of window, so widen the window or lower this.",
            min = 1, step = 1
          )
        ),
        shiny::conditionalPanel(
          condition = "input.approach == 'stable' || input.approach == 'changepoint'",
          ns = ns,
          setting_numeric(
            ns("min_segment_days"), "Fewest days between zero-flow days",
            "Stable nights: the days chosen to start with are at least this far apart, keeping those with the lowest mean predawn velocity first; every night that passes is still listed. Changepoints: the shortest segment between breaks.",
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
        shiny::actionButton(
          ns("find"),
          "Find candidate days",
          icon = shiny::icon("magnifying-glass"),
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
        plot_controls(elements = plot_elements_input(ns("plot_elements"))),
        plotly::plotlyOutput(ns("zero_flow_plot"), height = "460px"),
        plot_download(ns("download_zero_flow"), ns("recreate_zero_flow")),
        help_text(
          "Drag to zoom and double-click to zoom out. Click Zero-flow day or",
          "Candidate in the legend to hide or show those points. Sources ticked on the left",
          "are drawn on the right-hand axes with their zeros level with the",
          "velocity's zero; while they are shown, zooming is in time only. Click",
          "a candidate day's point to use it or leave it out."
        ),
        shiny::conditionalPanel(
          condition = "input.sources && input.sources.indexOf('dendro') > -1",
          ns = ns,
          help_text(label_help(
            "The dendrometer line is not the raw measurement.",
            paste(
              "When the record was checked on the Dendrometer page, it is shown as tree water",
              "deficit: the largest stem size reached so far minus the current size, after",
              "sensor jumps were removed. 0 means the stem is as full as it has been; higher",
              "values are a growing deficit. Days flagged as not responding or settling in are",
              "left out (gaps in the line). The zero-flow test uses the same checked record but",
              "looks for a plateau (the stem has stopped changing before dawn), not for a",
              "deficit of 0: in dry soil the stem may never refill fully even when sap flow has",
              "stopped. An unchecked record is shown as its change from its median."
            )
          ))
        )
      ),
      shinydashboard::box(
        width = NULL,
        title = "Candidate days",
        status = "info",
        solidHeader = TRUE,
        shiny::uiOutput(ns("candidate_note")),
        DT::DTOutput(ns("candidates_table")),
        shiny::checkboxInput(
          ns("add"),
          "Add to the zero-flow days already in the analysis",
          value = FALSE
        ),
        shiny::actionButton(
          ns("use"),
          "Use the chosen days",
          icon = shiny::icon("check"),
          class = "btn-success"
        )
      ),
      shinydashboard::box(
        width = NULL,
        title = "Zero-flow days in the analysis",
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
        collapsible = TRUE,
        DT::DTOutput(ns("nights_table"))
      )
    )
  )
}

#' Zero-flow detection module server
#'
#' "Find candidate days" runs `sapfluxr::find_zero_flow()` on a copy of the
#' analysis, so nothing is recorded yet. "Use the chosen days" records one
#' step: the approach's own call when the chosen days are the ones it picks,
#' otherwise the chosen days as dates (`approach = "manual"`).
#'
#' @param id Module namespace identifier.
#' @param project A reactiveVal holding the sapflow object or NULL.
#' @param status A reactive returning pipeline_status(project()) or NULL.
#'
#' @keywords internal
#' @noRd
mod_zero_flow_server <- function(id, project, status) {
  shiny::moduleServer(id, function(input, output, session) {
    plot_source <- session$ns("zero_flow_plot")

    output$banner <- shiny::renderUI(
      step_banner(step_state(status(), "find_zero_flow"), "Zero-flow detection")
    )

    output$approach_help <- shiny::renderUI({
      desc <- switch(
        input$approach,
        stable = "Finds nights when every chosen source meets its zero-flow test over the predawn window.",
        changepoint = "Finds abrupt shifts in the daily minimum velocity, which become segment breaks.",
        manual = "Uses the dates you give as zero-flow days and segment breaks.",
        cut_stem = "Takes the end-of-deployment offset from the mean velocity after the stem was cut below the sensor.",
        ""
      )
      help_text(desc)
    })

    criteria_ids <- c(
      crit_velocity_mean_max = "zero_flow.criteria.velocity.mean_max",
      crit_velocity_sd_max = "zero_flow.criteria.velocity.sd_max",
      crit_vpd_mean_max = "zero_flow.criteria.vpd.mean_max",
      crit_vpd_sd_max = "zero_flow.criteria.vpd.sd_max",
      crit_wind_mean_max = "zero_flow.criteria.wind.mean_max",
      crit_dendro_rate_steps_max = "zero_flow.criteria.dendro.rate_steps_max",
      crit_temperature_range_max = "zero_flow.criteria.temperature.range_max"
    )
    settings <- follow_settings(
      session, project,
      numeric = c(
        min_segment_days = "zero_flow.min_segment_days",
        min_n_points = "zero_flow.min_n_points",
        settle_hours = "zero_flow.cut_stem_settle_hours",
        criteria_ids
      ),
      select = c(penalty = "zero_flow.changepoint_penalty")
    )
    changed <- function(id) setting_arg(input[[id]], settings()[[id]])

    # The soil threshold is a percentile written as "p90" in the settings.
    soil_default <- shiny::reactive({
      zero_flow_percentile(analysis_setting(project(), "zero_flow.criteria.soil.mean_min"))
    })
    shiny::observe({
      p <- soil_default()
      if (!is.na(p)) shiny::updateNumericInput(session, "crit_soil_percentile", value = p)
    })

    # The predawn window follows the settings until they change, like the
    # other settings inputs.
    predawn_default <- shiny::reactive({
      x <- project()
      list(mode = analysis_setting(x, "predawn.mode") %||% "static",
           window = as.numeric(unlist(analysis_setting(x, "predawn.window") %||% c(2, 6))))
    })
    predawn_shown <- NULL
    shiny::observe({
      d <- predawn_default()
      if (identical(d, predawn_shown)) return()
      predawn_shown <<- d
      shiny::updateRadioButtons(session, "predawn_mode", selected = d$mode)
      if (identical(d$mode, "dynamic")) {
        shiny::updateSliderInput(session, "dawn_window", value = -d$window)
      } else {
        # The time format is sent again: without it the update resets the
        # labels to full dates.
        shiny::updateSliderInput(session, "static_window",
                                 value = zero_flow_slider_time(d$window),
                                 timeFormat = "%H:%M", timezone = "+0000")
      }
    })
    # Tick the sources that have data. The ticks are reset only when the data
    # available changes, so the user's own choice survives later steps.
    sources_shown <- NULL
    shiny::observe({
      x <- project()
      if (is.null(x)) return()
      available <- zero_flow_available_sources(x)
      if (identical(available, sources_shown)) return()
      sources_shown <<- available
      shiny::updateCheckboxGroupInput(session, "sources", selected = available)
    })

    chosen_window <- shiny::reactive({
      if (identical(input$predawn_mode, "dynamic")) {
        v <- input$dawn_window %||% c(-4, -1)
        c(-v[[1]], -v[[2]])
      } else {
        zero_flow_slider_hours(input$static_window)
      }
    })

    output$window_status <- shiny::renderUI({
      w <- chosen_window()
      if (identical(input$predawn_mode, "dynamic")) {
        site <- project()$tree$site
        lat <- suppressWarnings(as.numeric(site$latitude %||% NA))
        lon <- suppressWarnings(as.numeric(site$longitude %||% NA))
        if (w[[1]] == w[[2]]) {
          return(zero_flow_status("The window is empty: move the ends apart.", warning = TRUE))
        }
        span <- sprintf("from %s h to %s h before dawn", format(w[[1]]), format(w[[2]]))
        if (length(lat) == 1L && length(lon) == 1L && is.finite(lat) && is.finite(lon)) {
          zero_flow_status(sprintf(
            "Dawn is found for each day at the site (latitude %.4f, longitude %.4f, from the Site page). The window runs %s.",
            lat, lon, span
          ))
        } else {
          zero_flow_status(paste(
            "The site has no latitude and longitude yet, so dawn cannot be found.",
            "Set them on the Site page."
          ), warning = TRUE)
        }
      } else {
        if (w[[1]] == w[[2]]) {
          return(zero_flow_status("The window is empty: move the ends apart.", warning = TRUE))
        }
        zero_flow_status(sprintf(
          "Judges readings from %02d:00 to %02d:59 each night, site standard time.",
          as.integer(w[[1]]), as.integer((w[[2]] - 1) %% 24)
        ))
      }
    })

    # Arguments for find_zero_flow() from the settings; NULL (after a
    # notification) when they are not complete.
    detection_args <- function() {
      approach <- input$approach
      args <- list(approach = approach)
      if (approach %in% c("stable", "manual")) {
        d <- predawn_default()
        mode <- input$predawn_mode %||% d$mode
        window <- chosen_window()
        if (identical(mode, "static") && window[[1]] == window[[2]]) {
          notify("The predawn window is empty: move the ends of the slider apart.", "error")
          return(NULL)
        }
        if (!identical(mode, d$mode)) args$predawn_mode <- mode
        if (!identical(mode, d$mode) || !is.null(setting_arg(window, d$window))) {
          args$predawn_window <- window
        }
      }
      if (identical(approach, "stable")) {
        sources <- input$sources
        if (length(sources) == 0L) {
          notify("Tick at least one source for stable nights.", "error")
          return(NULL)
        }
        args$sources <- sources
        args$criteria <- criteria_arg(sources)
        args$min_n_points <- changed("min_n_points")
        args$min_segment_days <- changed("min_segment_days")
      } else if (identical(approach, "changepoint")) {
        args$min_segment_days <- changed("min_segment_days")
        args$penalty <- changed("penalty")
      } else if (identical(approach, "manual")) {
        dates <- parse_zero_flow_dates(input$dates)
        if (is.null(dates)) return(NULL)
        args$dates <- dates
      } else if (identical(approach, "cut_stem")) {
        cut_time <- text_or_null(input$cut_time)
        if (is.null(cut_time)) {
          notify("Enter when the stem was cut (YYYY-MM-DD HH:MM).", "error")
          return(NULL)
        }
        args$cut_time <- cut_time
        args$settle_hours <- changed("settle_hours")
      }
      args
    }

    # Only thresholds changed from the settings are passed; find_zero_flow()
    # takes the rest from the settings.
    criteria_arg <- function(sources) {
      out <- list()
      for (id in names(criteria_ids)) {
        parts <- strsplit(criteria_ids[[id]], ".", fixed = TRUE)[[1]]
        source <- parts[[3]]
        if (!source %in% sources) next
        value <- changed(id)
        # A list, so find_zero_flow() merges it into the source's settings
        # (an atomic vector would replace them all).
        if (!is.null(value)) out[[source]] <- c(out[[source]], stats::setNames(list(value), parts[[4]]))
      }
      if ("soil" %in% sources) {
        p <- num_or_null(input$crit_soil_percentile)
        if (!is.null(p) && !isTRUE(all.equal(p, soil_default()))) {
          out$soil <- list(mean_min = paste0("p", format(p)))
        }
      }
      if (length(out) == 0L) NULL else out
    }

    # The inputs a search depends on, to tell when its results are out of date.
    search_ids <- c("approach", "sources", "predawn_mode", "static_window", "dawn_window",
                    "min_segment_days", "min_n_points",
                    "penalty", "dates", "cut_time", "settle_hours", "crit_soil_percentile",
                    names(criteria_ids))
    search_inputs <- shiny::reactive({
      lapply(stats::setNames(nm = search_ids), function(id) input[[id]])
    })

    # Candidate days from the last search, and which of them are chosen.
    candidates <- shiny::reactiveVal(NULL)
    chosen <- shiny::reactiveVal(logical())

    # A new velocity calculation makes the candidates stale.
    velocity_key <- shiny::reactive(zero_flow_velocity_key(project()))
    shiny::observeEvent(velocity_key(), {
      cd <- candidates()
      if (!is.null(cd) && !identical(cd$key, velocity_key())) {
        candidates(NULL)
        chosen(logical())
      }
    })

    shiny::observeEvent(input$find, {
      x <- project()
      if (is.null(x)) {
        notify("Load the heat pulse data and calculate velocities first.", "warning")
        return()
      }
      args <- detection_args()
      if (is.null(args)) return()
      result <- shiny::withProgress(
        message = "Finding candidate days", value = 0.5,
        capture_conditions(function() find_zero_flow_candidates(x, args))
      )
      if (!report_conditions(result)) return()
      cd <- result$value
      cd$key <- shiny::isolate(velocity_key())
      cd$inputs <- shiny::isolate(search_inputs())
      chosen(cd$table$chosen)
      candidates(cd)
      notify(sprintf("Found %d candidate day(s).", nrow(cd$table)), "message", duration = 4)
    })

    output$candidate_note <- shiny::renderUI({
      cd <- candidates()
      if (is.null(cd)) {
        return(help_text("Find candidate days with the settings on the left, then choose which to use."))
      }
      n <- nrow(cd$table)
      text <- switch(
        cd$approach,
        stable = paste0(
          sprintf("%d night(s) passed every test", n),
          zero_flow_source_counts(cd$daily),
          ". The values are each source's predawn statistics. Highlighted rows ",
          "are the ones the approach picks (spaced at least the fewest days ",
          "apart); click rows, or points on the plot, to choose. \"Nights ",
          "judged\" below shows every night, with the values that failed shaded."
        ),
        changepoint = sprintf(
          "%d changepoint(s) found. They are segment breaks, not zero-flow days, and are used as found.",
          n
        ),
        manual = "The dates you gave, with their predawn velocity. Untick any to leave out.",
        cut_stem = "The offset after the cut.",
        ""
      )
      found <- sprintf("Found at %s. ", format(cd$found_at %||% Sys.time(), "%H:%M:%S"))
      stale <- !is.null(cd$inputs) && !identical(cd$inputs, search_inputs())
      shiny::tagList(
        if (stale) zero_flow_status(paste(
          "The settings have changed since these were found: press",
          "\"Find candidate days\" again to update them."
        ), warning = TRUE),
        if (identical(cd$approach, "stable")) zero_flow_too_few_note(cd$daily, cd$min_n_points),
        help_text(paste0(found, text))
      )
    })

    output$candidates_table <- DT::renderDT({
      cd <- candidates()
      shiny::validate(shiny::need(!is.null(cd) && nrow(cd$table) > 0L,
                                  "No candidate days yet."))
      shown <- zero_flow_candidate_rows(cd)
      DT::datatable(
        shown, rownames = FALSE,
        selection = list(
          mode = if (identical(cd$approach, "changepoint")) "none" else "multiple",
          selected = which(shiny::isolate(chosen()))
        ),
        options = list(pageLength = 10, dom = "tip")
      )
    })
    table_proxy <- DT::dataTableProxy("candidates_table")

    shiny::observeEvent(input$candidates_table_rows_selected, {
      cd <- candidates()
      if (is.null(cd) || identical(cd$approach, "changepoint")) return()
      rows <- input$candidates_table_rows_selected
      if (any(rows > nrow(cd$table))) return()
      now <- seq_len(nrow(cd$table)) %in% rows
      if (!identical(now, chosen())) chosen(now)
    }, ignoreNULL = FALSE, ignoreInit = TRUE)

    # The plot registers its clicks once drawn, so clicks are read only after
    # it is drawn, as on the velocity page.
    plot_drawn <- shiny::reactiveVal(FALSE)
    plot_click <- shiny::reactive({
      shiny::req(plot_drawn())
      plotly_event("plotly_click", source = plot_source)
    })
    shiny::observeEvent(plot_click(), {
      cd <- candidates()
      if (is.null(cd) || identical(cd$approach, "changepoint")) return()
      ev <- plot_click()
      i <- zero_flow_clicked_candidate(ev, cd$table, shiny::isolate(project())$tree$site$tz)
      if (is.na(i)) return()
      now <- chosen()
      now[i] <- !now[i]
      chosen(now)
      DT::selectRows(table_proxy, which(now))
    })

    shiny::observeEvent(input$use, {
      cd <- candidates()
      if (is.null(cd)) {
        notify("Find candidate days first.", "warning")
        return()
      }
      now <- chosen()
      if (!any(now)) {
        notify("Choose at least one day to use.", "warning")
        return()
      }
      add <- isTRUE(input$add)
      args <- if (identical(now, cd$table$chosen)) {
        c(cd$args, list(add = add))
      } else {
        list(approach = "manual", dates = cd$table$date[now],
             predawn_window = cd$args$predawn_window,
             predawn_mode = cd$args$predawn_mode, add = add)
      }
      run_step(project, "find_zero_flow", args, label = "Zero-flow days")
    })

    time_zoom <- follow_time_zoom(session, plot_source)
    output$zero_flow_plot <- plotly::renderPlotly({
      x <- project()
      shiny::req(x)
      ref <- zero_flow_reference(x)
      shiny::validate(shiny::need(!is.null(ref), "Calculate velocities to see this plot."))
      cd <- candidates()
      points <- NULL
      breaks <- NULL
      if (!is.null(cd)) {
        now <- chosen()
        points <- cd$table
        points$chosen <- if (length(now) == nrow(points)) now else points$chosen
        breaks <- if (identical(cd$approach, "cut_stem")) NULL else points$date[points$chosen]
      } else if (!is.null(x$zero_flow)) {
        points <- x$zero_flow$anchors
        points$chosen <- rep(TRUE, nrow(points))
        breaks <- x$zero_flow$breaks
      }
      overlays <- if (identical(input$approach, "stable")) zero_flow_overlays(x, input$sources)
      plot_drawn(TRUE)
      p <- zero_flow_plotly(
        ref$series, points = points, breaks = breaks, overlays = overlays,
        subtitle = paste0(
          sprintf("%s %s velocity; zero-flow days (points) and segment breaks (dashed)",
                  ref$method, ref$sensor_position),
          if (length(overlays) > 0L) "; other sources on the right, zeros aligned"
        ),
        source = plot_source,
        filename = paste0(x$tree$tree_id %||% "tree", "_zero_flow")
      )
      p <- apply_plot_elements(p, input$plot_elements)
      apply_time_zoom(p, time_zoom$range())
    })

    # The velocity behind the plot, with the days shown on it.
    zero_flow_data <- shiny::reactive({
      x <- project()
      shiny::req(x)
      ref <- zero_flow_reference(x)
      shiny::validate(shiny::need(!is.null(ref), "Calculate velocities to see this plot."))
      d <- data.frame(datetime = ref$series$datetime, method = ref$method,
                      sensor_position = ref$sensor_position, vh_cm_hr = ref$series$value,
                      stringsAsFactors = FALSE)
      cd <- candidates()
      days <- if (!is.null(cd)) {
        now <- chosen()
        tab <- cd$table
        tab$chosen <- if (length(now) == nrow(tab)) now else tab$chosen
        tab
      } else if (!is.null(x$zero_flow) && !is.null(x$zero_flow$anchors)) {
        a <- x$zero_flow$anchors
        a$chosen <- rep(TRUE, nrow(a))
        a
      }
      d$point <- ""
      if (!is.null(days) && nrow(days) > 0L && "timestamp" %in% names(days)) {
        hit <- match(format(days$timestamp, "%Y-%m-%d %H:%M:%S"),
                     format(d$datetime, "%Y-%m-%d %H:%M:%S"))
        ok <- !is.na(hit)
        d$point[hit[ok]] <- ifelse(days$chosen[ok], "zero-flow day", "candidate, not used")
      }
      d
    })

    output$download_zero_flow <- shiny::downloadHandler(
      filename = function() paste0(project()$tree$tree_id %||% "tree", "_zero_flow.csv"),
      content = function(file) {
        d <- zero_flow_data()
        d$datetime <- format(d$datetime, "%Y-%m-%d %H:%M:%S")
        utils::write.csv(d, file, row.names = FALSE)
      }
    )

    shiny::observeEvent(input$recreate_zero_flow, {
      d <- recreate_data(session, zero_flow_data)
      if (is.null(d)) return()
      x <- project()
      if (is.null(x$zero_flow)) {
        notify(paste("plot_zero_flow() draws the zero-flow days in the analysis: use the",
                     "chosen days first."), "warning")
        return()
      }
      add_plot_command(session, "Zero flow (Zero flow detection page)", plot_command(
        "plot_zero_flow", elements = input$plot_elements,
        window = plot_window_code(session, d$datetime)
      ))
    })

    output$breaks_text <- shiny::renderUI({
      x <- project()
      brks <- if (!is.null(x) && !is.null(x$zero_flow)) x$zero_flow$breaks
      if (is.null(brks) || length(brks) == 0L) return(NULL)
      shiny::p(shiny::strong("Segment breaks: "), paste(format(brks), collapse = ", "))
    })

    output$anchors_table <- DT::renderDT({
      x <- project()
      shiny::req(x)
      zf <- x$zero_flow
      shiny::validate(shiny::need(
        !is.null(zf) && !is.null(zf$anchors) && nrow(zf$anchors) > 0L,
        "No zero-flow days in the analysis yet: find candidate days and use the ones you choose."
      ))
      cols <- intersect(c("approach", "date", "timestamp", "vh_value"), names(zf$anchors))
      df <- as.data.frame(zf$anchors[, cols, drop = FALSE], stringsAsFactors = FALSE)
      names(df)[names(df) == "vh_value"] <- "Offset (cm/hr)"
      app_table(df)
    })

    output$nights_table <- DT::renderDT({
      cd <- candidates()
      run <- if (!is.null(cd) && identical(cd$approach, "stable")) {
        list(daily = cd$daily, columns = cd$columns)
      } else {
        x <- project()
        runs <- if (!is.null(x) && !is.null(x$zero_flow)) x$zero_flow$runs else list()
        stable <- Filter(function(r) identical(r$approach, "stable"), runs)
        if (length(stable) > 0L) {
          last <- stable[[length(stable)]]
          list(daily = last$daily, columns = zero_flow_columns(last$parameters))
        }
      }
      shiny::validate(shiny::need(
        !is.null(run) && !is.null(run$daily) && nrow(run$daily) > 0L,
        "Find stable-night candidates to see how each night was judged."
      ))
      zero_flow_nights_datatable(run$daily, run$columns)
    })
  })
}

#' Find candidate zero-flow days without recording a step
#'
#' Runs `sapfluxr::find_zero_flow()` on a copy of the analysis. For stable
#' nights every night that passed is a candidate, with those the approach
#' picks (after the spacing and limit) chosen to start with.
#'
#' @param x A `sapflow` object.
#' @param args Arguments for `find_zero_flow()`, without `add`.
#' @return List with `approach`, `args`, `table` (tibble of `date`,
#'   `timestamp`, `vh_value` and `chosen`) and `daily` (per-night tests, for
#'   stable nights).
#' @keywords internal
#' @noRd
find_zero_flow_candidates <- function(x, args) {
  y <- do.call(sapfluxr::find_zero_flow, c(list(x), args), quote = TRUE)
  run <- y$zero_flow$runs[[length(y$zero_flow$runs)]]
  anchors <- y$zero_flow$anchors
  table <- switch(
    args$approach,
    stable = {
      daily <- run$daily
      passed <- daily$date[daily$pass_all %in% TRUE]
      if (length(passed) == 0L) {
        anchors[0, c("date", "timestamp", "vh_value")]
      } else {
        # The mean predawn velocity on every night that passed, found the
        # same way as for the nights the approach picks.
        all <- sapfluxr::find_zero_flow(
          x, approach = "manual", dates = passed,
          predawn_window = run$parameters$window, predawn_mode = run$parameters$mode
        )$zero_flow$anchors
        all[c("date", "timestamp", "vh_value")]
      }
    },
    changepoint = tibble::tibble(
      date = y$zero_flow$breaks,
      timestamp = as.POSIXct(rep(NA_real_, length(y$zero_flow$breaks)),
                             origin = "1970-01-01", tz = x$tree$site$tz),
      vh_value = rep(NA_real_, length(y$zero_flow$breaks))
    ),
    anchors[c("date", "timestamp", "vh_value")]
  )
  table$chosen <- if (identical(args$approach, "stable")) {
    table$date %in% run$daily$date[run$daily$selected %in% TRUE]
  } else {
    rep(TRUE, nrow(table))
  }
  daily <- NULL
  columns <- NULL
  if (identical(args$approach, "stable")) {
    daily <- run$daily
    columns <- zero_flow_columns(run$parameters)
  } else if (identical(args$approach, "manual") && nrow(table) > 0L) {
    # The predawn velocity statistics of the chosen dates, judged the same
    # way as stable nights but with no limits.
    daily <- zero_flow_velocity_stats(x, args)
    columns <- list(velocity = c("mean", "sd"))
  }
  list(approach = args$approach, args = args, table = table, daily = daily,
       columns = columns, min_n_points = run$parameters$min_n_points,
       found_at = Sys.time())
}

#' Which nights had too few readings to be judged
#'
#' A source's night with too few readings in the predawn window fails it;
#' nights the dendrometer cleaning left out pass unjudged and are not
#' counted.
#'
#' @param daily The per-night table of a stable-nights search.
#' @return Logical vector, one per night: `TRUE` when some source had too
#'   few readings that night.
#' @keywords internal
#' @noRd
zero_flow_too_few <- function(daily) {
  cols <- grep("_enough_points$", names(daily), value = TRUE)
  if (!is.data.frame(daily) || length(cols) == 0L) return(rep(FALSE, NROW(daily)))
  Reduce(`|`, lapply(cols, function(col) {
    pass <- daily[[sub("_enough_points$", "_pass", col)]]
    daily[[col]] %in% FALSE & !pass %in% TRUE
  }))
}

#' A warning about nights with too few readings
#'
#' @param daily The per-night table of a stable-nights search.
#' @param min_n_points Fewest readings for a night to be judged.
#' @return A status tag, or `NULL` when every night had enough readings.
#' @keywords internal
#' @noRd
zero_flow_too_few_note <- function(daily, min_n_points) {
  too_few <- zero_flow_too_few(daily)
  if (!any(too_few)) return(NULL)
  n_cols <- grep("_n_points$", names(daily), value = TRUE)
  most <- suppressWarnings(max(unlist(daily[too_few, n_cols, drop = FALSE]), na.rm = TRUE))
  zero_flow_status(sprintf(
    paste("%d of %d night(s) had fewer than %s readings in the predawn window",
          "(at most %d) and were not judged. Widen the predawn window or lower",
          "\"Fewest readings in the window\"."),
    sum(too_few), nrow(daily), format(min_n_points %||% "the fewest"),
    as.integer(if (is.finite(most)) most else 0L)
  ), warning = TRUE)
}

#' Every night judged, with the values that failed shaded
#'
#' @param daily A stable run's per-night table.
#' @param columns Named list from `zero_flow_columns()`.
#' @return A `DT` datatable: the statistics, readings in the window and
#'   whether the night passed; a source's values are shaded on nights it
#'   failed.
#' @keywords internal
#' @noRd
zero_flow_nights_datatable <- function(daily, columns) {
  shown <- zero_flow_stat_table(daily, columns)
  source_of <- attr(shown, "source")
  attr(shown, "source") <- NULL
  first <- names(columns)[1]
  n_col <- paste0(first, "_n_points")
  if (n_col %in% names(daily)) shown[["Readings in window"]] <- daily[[n_col]]
  too_few <- zero_flow_too_few(daily)
  shown$Passed <- ifelse(is.na(daily$pass_all), "Not judged",
                         ifelse(daily$pass_all, "Yes",
                                ifelse(too_few, "Too few readings", "No")))
  sources <- unique(source_of)
  for (source in sources) {
    pass <- daily[[paste0(source, "_pass")]]
    # A night with too few readings fails on its count, not its values.
    enough <- daily[[paste0(source, "_enough_points")]] %||% rep(TRUE, nrow(daily))
    shown[[paste0(".failed_", source)]] <- ifelse(pass %in% FALSE & !enough %in% FALSE, "yes", "no")
  }
  has_count <- "Readings in window" %in% names(shown)
  if (has_count) shown$.failed_readings <- ifelse(too_few, "yes", "no")
  hidden <- which(startsWith(names(shown), ".failed_")) - 1L
  dt <- DT::datatable(
    shown, rownames = FALSE, selection = "none",
    options = list(pageLength = 10, scrollX = TRUE, dom = "tip",
                   columnDefs = list(list(visible = FALSE, targets = hidden)))
  )
  for (source in sources) {
    dt <- DT::formatStyle(
      dt, names(source_of)[source_of == source],
      valueColumns = paste0(".failed_", source),
      backgroundColor = DT::styleEqual("yes", "#F8D7DA")
    )
  }
  if (has_count) {
    dt <- DT::formatStyle(dt, "Readings in window", valueColumns = ".failed_readings",
                          backgroundColor = DT::styleEqual("yes", "#F8D7DA"))
  }
  DT::formatStyle(dt, "Passed", fontWeight = DT::styleEqual("Yes", "bold"))
}

#' The candidate days as shown in the table
#'
#' Stable nights and manual dates show the predawn statistics the criteria
#' test; a cut-stem offset shows its value; changepoints show the date.
#'
#' @param cd Candidates from `find_zero_flow_candidates()`.
#' @return Data frame, one row per candidate.
#' @keywords internal
#' @noRd
zero_flow_candidate_rows <- function(cd) {
  tab <- cd$table
  if (!is.null(cd$daily) && length(cd$columns) > 0L) {
    out <- zero_flow_stat_table(cd$daily, cd$columns, tab$date)
    attr(out, "source") <- NULL
    return(out)
  }
  out <- data.frame(Date = format(tab$date, "%Y-%m-%d"), check.names = FALSE)
  if (identical(cd$approach, "cut_stem")) out[["Offset (cm/hr)"]] <- signif(tab$vh_value, 3)
  out
}

#' Predawn velocity statistics for every night, with no limits applied
#'
#' @param x A `sapflow` object.
#' @param args The `find_zero_flow()` arguments (only the predawn window,
#'   mode and fewest points are used).
#' @return The per-night table of a stable run, or `NULL` if it fails.
#' @keywords internal
#' @noRd
zero_flow_velocity_stats <- function(x, args) {
  keep <- c("predawn_window", "predawn_mode", "min_n_points")
  call_args <- c(
    list(x, approach = "stable", sources = "velocity", min_segment_days = 1,
         criteria = list(velocity = c(mean_max = Inf))),
    args[intersect(keep, names(args))]
  )
  y <- tryCatch(
    suppressWarnings(do.call(sapfluxr::find_zero_flow, call_args, quote = TRUE)),
    error = function(e) NULL
  )
  if (is.null(y)) return(NULL)
  y$zero_flow$runs[[length(y$zero_flow$runs)]]$daily
}

#' The statistics each source's criteria test
#'
#' @param parameters A stable run's `parameters` (`sources`, `criteria`).
#' @return Named list: source to the statistics its criteria use, for
#'   example `list(velocity = c("mean", "sd"))`.
#' @keywords internal
#' @noRd
zero_flow_columns <- function(parameters) {
  sources <- parameters$sources %||% names(parameters$criteria)
  out <- lapply(stats::setNames(nm = sources), function(source) {
    unique(sub("_(max|min)$", "", names(parameters$criteria[[source]])))
  })
  Filter(length, out)
}

#' Per-night statistics laid out for reading
#'
#' One column per statistic a source's criteria test, with plain headings
#' and units: for example "Sap flow mean (cm/hr)". Rates are shown as
#' sizes, and the dendrometer's relative rate as a percentage.
#'
#' @param daily A stable run's per-night table.
#' @param columns Named list from `zero_flow_columns()`.
#' @param dates Optional dates to show, in this order.
#' @return Data frame with `Date` and the statistics; attribute `source`
#'   names the source of each statistic column.
#' @keywords internal
#' @noRd
zero_flow_stat_table <- function(daily, columns, dates = NULL) {
  if (!is.null(dates)) daily <- daily[match(dates, daily$date), , drop = FALSE]
  out <- data.frame(Date = if (is.null(dates)) format(daily$date) else format(dates),
                    check.names = FALSE)
  source_of <- character()
  labels <- c(velocity = "Sap flow", vpd = "VPD", dendro = "Dendrometer",
              soil = "Soil moisture", wind = "Wind", temperature = "Air temperature")
  units <- c(velocity = "cm/hr", vpd = "kPa", wind = "m/s", temperature = "\u00b0C")
  stat_labels <- c(mean = "mean", sd = "SD", max = "highest", min = "lowest",
                   range = "range", slope = "slope", slope_rel = "slope",
                   rate = "fastest hourly change", rate_rel = "fastest hourly change",
                   rate_steps = "fastest hourly change")
  for (source in names(columns)) {
    for (stat in columns[[source]]) {
      col <- paste0(source, "_", stat)
      if (!col %in% names(daily)) next
      value <- daily[[col]]
      unit <- if (source %in% names(units)) units[[source]] else NA_character_
      if (stat %in% c("slope", "slope_rel")) value <- abs(value)
      if (identical(stat, "rate_steps")) {
        unit <- "sensor steps"
      } else if (identical(stat, "rate_rel")) {
        value <- value * 100
        unit <- "% of daily swing"
      } else if (identical(stat, "slope_rel")) {
        value <- value * 100
        unit <- "% of daily swing per hour"
      } else if (stat %in% c("slope", "rate") && !is.na(unit)) {
        unit <- paste0(unit, " per hour")
      }
      heading <- paste(labels[[source]] %||% source, stat_labels[[stat]] %||% stat)
      if (!is.na(unit)) heading <- paste0(heading, " (", unit, ")")
      out[[heading]] <- signif(value, 3)
      source_of[[heading]] <- source
    }
  }
  attr(out, "source") <- source_of
  out
}

#' The candidate a click on the zero-flow plot points at
#'
#' A candidate's point sits close to the velocity line, so plotly often reports
#' the click on the line instead of the point. A click on a point carries the
#' candidate's date; a click on the line counts when it is within two hours
#' of a candidate's anchor (the middle of its predawn window).
#'
#' @param ev Plotly click event data (a data frame with `x` and, for a
#'   point, `customdata`).
#' @param table The candidates table (`date`, `timestamp`).
#' @param tz Site time zone (the plot's x values are wall-clock times there).
#' @return Row number in `table`, or `NA`.
#' @keywords internal
#' @noRd
zero_flow_clicked_candidate <- function(ev, table, tz) {
  if (is.null(ev) || NROW(ev) == 0L || NROW(table) == 0L) return(NA_integer_)
  day <- ev$customdata
  if (!is.null(day) && length(day) > 0L && !is.na(day[[1]])) {
    return(match(as.Date(as.character(day[[1]])), table$date))
  }
  t <- as.POSIXct(as.character(ev$x[[1]]), tz = tz %||% "UTC")
  if (is.na(t)) return(NA_integer_)
  gap <- abs(as.numeric(difftime(table$timestamp, t, units = "hours")))
  if (all(is.na(gap)) || min(gap, na.rm = TRUE) > 2) return(NA_integer_)
  which.min(gap)
}

#' The reference velocity series zero flow is found on
#'
#' @param x A `sapflow` object or `NULL`.
#' @return List with `method`, `sensor_position` and `series` (data frame of
#'   `datetime` and `value`, the uncorrected velocity), or `NULL` when there
#'   are no such velocities.
#' @keywords internal
#' @noRd
zero_flow_reference <- function(x) {
  v <- if (is.null(x)) NULL else x$velocity
  if (!is.data.frame(v) || nrow(v) == 0L) return(NULL)
  ref <- if (!is.null(x$zero_flow)) x$zero_flow$reference
  method <- ref$method %||% analysis_setting(x, "zero_flow.reference_method") %||% "HRM"
  sensor <- ref$sensor_position %||% analysis_setting(x, "zero_flow.reference_sensor") %||% "outer"
  rows <- v$method == method & v$sensor_position == sensor
  if (!any(rows)) return(NULL)
  col <- if ("vh_raw_cm_hr" %in% names(v)) "vh_raw_cm_hr" else "vh_cm_hr"
  list(method = method, sensor_position = sensor,
       series = data.frame(datetime = v$datetime[rows], value = v[[col]][rows]))
}

#' The zero-flow sources an analysis has data for
#'
#' Sap flow always; VPD, wind and air temperature when the weather data has
#' readings for them; soil moisture and the dendrometer when a logger series
#' of that kind has readings. These are the sources `find_zero_flow()` can use.
#'
#' @param x A `sapflow` object.
#' @return Character vector of source names, in the order the page lists them.
#' @keywords internal
#' @noRd
zero_flow_available_sources <- function(x) {
  has_weather <- function(column) {
    w <- x$weather
    is.data.frame(w) && column %in% names(w) && any(is.finite(w[[column]]))
  }
  has_series <- function(variable) {
    s <- x$series
    is.data.frame(s) && all(c("variable", "value") %in% names(s)) &&
      any(is.finite(s$value[s$variable %in% variable]))
  }
  available <- c(
    velocity = TRUE,
    vpd = has_weather("vpd_kpa"),
    dendro = has_series("dendrometer"),
    soil = has_series("soil_moisture"),
    wind = has_weather("wind_speed_m_s"),
    temperature = has_weather("air_temp_c")
  )
  names(available)[available]
}

#' The chosen sources other than sap flow, as plot overlays
#'
#' VPD and wind come from the weather data; soil moisture and the
#' dendrometer from the first matching logger series (as `find_zero_flow()`
#' uses). A dendrometer cleaned by `sapfluxr::clean_dendro()` is drawn as
#' its tree water deficit (running maximum minus the jump-corrected record,
#' leaving out flagged days), whose zero is a fully refilled stem; an
#' uncleaned one as its change from its median, so its large, arbitrary
#' offset does not hide the daily swing. Sources with no data are left out.
#'
#' @param x A `sapflow` object.
#' @param sources Chosen source names.
#' @return List of overlays (`name`, `colour`, `data` with `datetime` and
#'   `value`), in the order of `sources`.
#' @keywords internal
#' @noRd
zero_flow_overlays <- function(x, sources) {
  weather <- function(column) {
    w <- x$weather
    if (!is.data.frame(w) || !column %in% names(w)) return(NULL)
    data.frame(datetime = w$datetime, value = w[[column]])
  }
  series <- function(variable) {
    s <- x$series
    if (!is.data.frame(s) || !"variable" %in% names(s)) return(NULL)
    s <- s[s$variable == variable, , drop = FALSE]
    if (nrow(s) == 0L) return(NULL)
    s <- s[s$series == unique(s$series)[1], , drop = FALSE]
    out <- data.frame(datetime = s$datetime, value = s$value)
    if ("twd" %in% names(s)) {
      out$value <- s$twd
      attr(out, "cleaned") <- TRUE
    }
    attr(out, "unit") <- if ("unit" %in% names(s)) unique(stats::na.omit(s$unit))[1]
    out
  }
  unit_label <- function(d, fallback) {
    u <- attr(d, "unit")
    if (is.null(u) || length(u) == 0L || is.na(u) || !nzchar(u)) fallback else u
  }
  out <- list()
  for (source in setdiff(sources, "velocity")) {
    item <- switch(
      source,
      vpd = list(name = "VPD (kPa)", colour = "#0072B2", data = weather("vpd_kpa")),
      wind = list(name = "Wind (m/s)", colour = "#CC79A7", data = weather("wind_speed_m_s")),
      temperature = list(name = "Air temperature (\u00b0C)", colour = "#D55E00",
                         data = weather("air_temp_c")),
      soil = {
        d <- series("soil_moisture")
        list(name = paste0("Soil moisture (", unit_label(d, "units"), ")"),
             colour = "#E69F00", data = d)
      },
      dendro = {
        d <- series("dendrometer")
        unit <- unit_label(d, "units")
        if (identical(unit, "um")) unit <- "\u00b5m"
        if (isTRUE(attr(d, "cleaned"))) {
          list(name = paste0("Dendrometer TWD, checked (", unit, ")"),
               colour = "#009E73", data = d)
        } else {
          if (!is.null(d)) d$value <- d$value - stats::median(d$value, na.rm = TRUE)
          list(name = paste0("Dendrometer, change from median (", unit, ")"),
               colour = "#009E73", data = d)
        }
      },
      NULL
    )
    if (!is.null(item) && !is.null(item$data) && any(is.finite(item$data$value))) {
      out[[length(out) + 1L]] <- item
    }
  }
  out
}

#' A short fingerprint of the calculated velocities
#'
#' @param x A `sapflow` object or `NULL`.
#' @return Character string, or `NULL`.
#' @keywords internal
#' @noRd
zero_flow_velocity_key <- function(x) {
  v <- if (is.null(x)) NULL else x$velocity
  if (!is.data.frame(v) || !"vh_raw_cm_hr" %in% names(v)) return(NULL)
  paste(nrow(v), format(sum(v$vh_raw_cm_hr, na.rm = TRUE), digits = 12))
}

#' Times on the fixed-clock predawn slider
#'
#' The slider runs from 18:00 to 12:00 the next day so a window can cross
#' midnight. Hours from 18 to 23 fall on the first day, the rest on the next.
#'
#' @param hours Clock hours (0 to 23).
#' @return POSIXct in UTC.
#' @keywords internal
#' @noRd
zero_flow_slider_time <- function(hours) {
  hours <- as.numeric(hours) %% 24
  as.POSIXct("2000-01-01 00:00:00", tz = "UTC") + ifelse(hours >= 18, hours, hours + 24) * 3600
}

#' Clock hours from the fixed-clock predawn slider
#'
#' @param value The slider's two times, or `NULL`.
#' @return Numeric `c(start, end)` clock hours.
#' @keywords internal
#' @noRd
zero_flow_slider_hours <- function(value) {
  if (is.null(value) || length(value) < 2L) return(c(2, 6))
  as.numeric(format(as.POSIXct(value, tz = "UTC"), "%H", tz = "UTC"))
}

#' A percentile threshold from the settings
#'
#' @param value A setting such as `"p90"`, or a number.
#' @return The percentile as a number, or `NA`.
#' @keywords internal
#' @noRd
zero_flow_percentile <- function(value) {
  if (is.null(value) || length(value) != 1L) return(NA_real_)
  suppressWarnings(as.numeric(sub("^p", "", as.character(value))))
}

#' Read the dates typed for the manual approach
#'
#' @param text The text box's value.
#' @return A `Date` vector, or `NULL` after a notification.
#' @keywords internal
#' @noRd
parse_zero_flow_dates <- function(text) {
  raw <- text_or_null(text)
  tokens <- if (is.null(raw)) character() else unlist(strsplit(raw, "[,\\s]+", perl = TRUE))
  tokens <- tokens[nzchar(tokens)]
  if (length(tokens) == 0L) {
    notify("Enter at least one zero-flow date (YYYY-MM-DD).", "error")
    return(NULL)
  }
  parsed <- as.Date(tokens, format = "%Y-%m-%d")
  bad <- is.na(parsed) | !grepl("^\\d{4}-\\d{2}-\\d{2}$", tokens)
  if (any(bad)) {
    notify(paste0("Could not read these as dates (expected YYYY-MM-DD): ",
                  paste(tokens[bad], collapse = ", ")), "error")
    return(NULL)
  }
  parsed
}

#' A status line under the predawn window
#'
#' @param text Status text.
#' @param warning Show as a warning.
#' @return A tag.
#' @keywords internal
#' @noRd
zero_flow_status <- function(text, warning = FALSE) {
  shiny::div(
    class = if (warning) "alert alert-warning" else "alert alert-info",
    style = "padding: 6px 10px; font-size: 0.9em; margin-top: -6px;",
    shiny::icon(if (warning) "triangle-exclamation" else "clock"), " ", text
  )
}

#' How many nights each source passed on its own
#'
#' @param daily The per-night table of a stable-nights search.
#' @return Text such as `" (sap flow passed 85 of 370 nights; VPD 191)"`, or
#'   `""` when there is only one source.
#' @keywords internal
#' @noRd
zero_flow_source_counts <- function(daily) {
  if (!is.data.frame(daily)) return("")
  pass_cols <- setdiff(grep("_pass$", names(daily), value = TRUE), "pass_all")
  if (length(pass_cols) < 2L) return("")
  labels <- c(velocity = "sap flow", vpd = "VPD", dendro = "dendrometer",
              soil = "soil moisture", wind = "wind", temperature = "air temperature")
  sources <- sub("_pass$", "", pass_cols)
  counts <- vapply(pass_cols, function(col) {
    judged <- paste0(sub("_pass$", "", col), "_judged")
    ok <- daily[[col]] %in% TRUE
    if (judged %in% names(daily)) ok <- ok & daily[[judged]] %in% TRUE
    sum(ok)
  }, numeric(1))
  name <- ifelse(sources %in% names(labels), labels[sources], sources)
  parts <- sprintf("%s %d", name, as.integer(counts))
  parts[1] <- sprintf("%s passed %d of %d nights", name[1], as.integer(counts[1]), nrow(daily))
  paste0(" (on its own, ", paste(parts, collapse = "; "), ")")
}
