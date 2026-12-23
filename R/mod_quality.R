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
          "Velocities larger than this in either direction are flagged ERROR.",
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
          paste("A change larger than this from one pulse to the next is flagged SUSPECT as a",
                "rapid change. Across missing or flagged pulses the change is spread over the",
                "pulses it spans, so a gap of one pulse allows twice this. Each pulse is",
                "compared with the last one not flagged, so the pulse after a spike is",
                "judged against the pulse before it."),
          min = 0
        ),
        shiny::checkboxInput(
          ns("flag_negative"),
          label_help("Mark negative velocities as SUSPECT",
                     "Reverse flow can be real, so negative velocities are marked for checking, not removed."),
          value = TRUE
        ),
        shiny::checkboxInput(
          ns("cross_sensor"),
          label_help("Compare sensors at each time",
                     "Flags a reading far from the mean of every sensor's and method's readings at the same time. A reading can only be 3 standard deviations from the mean when there are at least 11 readings, so with one tree it finds little unless the threshold is lowered."),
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
          label_help("Check sensor positions against the sapwood depth",
                     "Compares where the probe and tree settings place each sensor, in sapwood or heartwood, with whether its trace shows daily flow. The result is under Sensor position."),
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
          "Readings to replace",
          # Replaced by the reasons found in the analysis, with their counts.
          choices = stats::setNames(default_fill_reasons,
                                    gap_fill_labels[default_fill_reasons]),
          selected = default_fill_reasons
        ),
        shiny::uiOutput(ns("reasons_note")),
        shiny::uiOutput(ns("fill_rule")),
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
        ),
        shiny::uiOutput(ns("fill_summary"))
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
          "Each sensor's depth from the cambium (from the probe and tree settings) is compared with whether its trace shows a daily cycle. A mismatch suggests checking the sapwood depth, bark thickness at the probe or the probe spacer, or a failed sensor."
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
        cross_sensor_threshold = "quality_calculation.cross_sensor_threshold"
      )
    )
    changed <- function(id) setting_arg(input[[id]], settings()[[id]])

    # The reasons offered are the ones in the analysis, with their counts. A
    # reason seen for the first time is ticked if sapfluxr fills it by default;
    # the user's ticks are kept for the others.
    reasons_shown <- NULL
    shiny::observe({
      x <- project()
      if (is.null(x)) return()
      choices <- gap_fill_choices(x)
      if (identical(choices, reasons_shown)) return()
      current <- shiny::isolate(input$reasons)
      first_seen <- setdiff(choices, reasons_shown)
      selected <- union(intersect(current, choices),
                        intersect(first_seen, default_fill_reasons))
      reasons_shown <<- choices
      shiny::updateCheckboxGroupInput(session, "reasons", choices = choices,
                                      selected = selected)
    })

    output$reasons_note <- shiny::renderUI({
      x <- project()
      if (is.null(x) || is.null(x$velocity) || length(gap_fill_choices(x)) > 0L) return(NULL)
      help_text("No flagged or empty readings to replace.")
    })

    output$fill_rule <- shiny::renderUI({
      help_text(fill_rule_text(analysis_setting(project(), "gap_filling.max_gap_readings")))
    })

    output$fill_summary <- shiny::renderUI({
      x <- project()
      if (!identical(step_state(status(), "fill_gaps")$state, "done")) return(NULL)
      shiny::p(fill_summary_text(x$tree$filled_gaps, done = TRUE))
    })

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
        dry_run = TRUE
      )
      res <- capture_conditions(function() do.call(sapfluxr::fill_gaps, args))
      if (report_conditions(res)) {
        preview_data(res$value)
      }
    })

    shiny::observeEvent(input$run_fill, {
      args <- list(
        reasons = if (is.null(input$reasons)) character(0) else input$reasons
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

    # After gap filling, the filled values are shown over the raw velocities.
    plot_column <- shiny::reactive({
      x <- project()
      if (!is.null(x) && "vh_filled_cm_hr" %in% names(x$velocity)) {
        "vh_filled_cm_hr"
      } else {
        "vh_raw_cm_hr"
      }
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
        sapfluxr::plot_data(x, "velocity", column = plot_column(),
                            methods = input$plot_methods),
        error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e)))
      )
    })

    time_zoom <- follow_time_zoom(session, session$ns("flags_plot"))
    output$flags_plot <- render_plotly({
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
        names(d)[names(d) == "value"] <- plot_column()
        utils::write.csv(d, file, row.names = FALSE)
      }
    )

    shiny::observeEvent(input$recreate_flags, {
      d <- recreate_data(session, plotted)
      if (is.null(d)) return()
      add_plot_command(session, "Quality flags (Quality page)", plot_command(
        "plot_velocity",
        list(column = plot_column(), methods = input$plot_methods,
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
      shiny::p(fill_summary_text(df, done = FALSE))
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

#' Gap-filling reasons, with labels
#'
#' @keywords internal
#' @noRd
gap_fill_labels <- c(
  missing_value = "Empty readings",
  outlier = "Outliers",
  rapid_change = "Rapid changes",
  illogical_value = "Illogical values",
  negative_velocity = "Negative velocities",
  cross_sensor = "Cross-sensor outliers"
)

#' Reasons sapfluxr::fill_gaps() replaces by default
#'
#' @keywords internal
#' @noRd
default_fill_reasons <- c("missing_value", "outlier", "rapid_change", "illogical_value")

#' Reasons present in the analysis, labelled with their counts
#'
#' Empty readings are those with no uncorrected velocity; the others are the
#' flag reasons from sapfluxr::flag_quality(). Counts are readings, over all
#' methods and sensors.
#'
#' @param x A `sapflow` object.
#' @return Named character vector for `checkboxGroupInput()` choices: values
#'   are reasons, names are labels such as `"Rapid changes (3)"`.
#' @keywords internal
#' @noRd
gap_fill_choices <- function(x) {
  v <- x$velocity
  if (!is.data.frame(v) || nrow(v) == 0L) return(character(0))
  reasons <- strsplit(as.character(v$flag_reason), ";", fixed = TRUE)
  counts <- vapply(names(gap_fill_labels), function(r) {
    if (r == "missing_value") return(sum(is.na(v$vh_raw_cm_hr)))
    sum(vapply(reasons, function(rs) r %in% rs, logical(1)))
  }, numeric(1))
  present <- names(counts)[counts > 0]
  if (length(present) == 0L) return(character(0))
  stats::setNames(present, sprintf("%s (%s)", gap_fill_labels[present],
                                   format(counts[present], big.mark = ",", trim = TRUE)))
}

#' What gap filling fills
#'
#' @param max_readings The `gap_filling.max_gap_readings` setting.
#' @return Character string.
#' @keywords internal
#' @noRd
fill_rule_text <- function(max_readings) {
  if (length(max_readings) != 1L || !is.finite(max_readings)) max_readings <- 1
  if (max_readings == 1) {
    lead <- "A reading is filled only when it is the only one missing in a row"
    longer <- "Gaps of two or more readings"
  } else {
    lead <- sprintf("Readings are filled only when no more than %s are missing in a row",
                    format(max_readings))
    longer <- "Longer gaps"
  }
  paste0(lead, " and the readings either side are flagged OK, with a straight line ",
         "between them. ", longer, " stay empty, as do readings next to a flagged ",
         "one. Readings are counted, so this works the same at any reading interval.")
}

#' One-line summary of a gap-filling report
#'
#' @param report Gap table from `sapfluxr::fill_gaps()` (its dry run, or
#'   `x$tree$filled_gaps`).
#' @param done `TRUE` for a fill that has run, `FALSE` for a preview.
#' @return Character string.
#' @keywords internal
#' @noRd
fill_summary_text <- function(report, done) {
  if (is.null(report) || nrow(report) == 0L) {
    return(if (done) "There were no gaps to fill." else "No gaps found.")
  }
  readings <- function(n) sprintf("%s reading%s", format(n, big.mark = ","),
                                  if (n == 1) "" else "s")
  gaps <- function(n) sprintf("%s gap%s", format(n, big.mark = ","), if (n == 1) "" else "s")
  outcome <- report$outcome
  # Rows, so the counts match the reasons' counts.
  n <- report$n_rows %||% report$n_readings
  filled <- outcome == "filled"
  text <- sprintf("%s %s in %s.", if (done) "Filled" else "Would fill",
                  readings(sum(n[filled])), gaps(sum(filled)))
  why <- c(too_long = "too long to fill",
           flagged_neighbour = "next to a reading that is not OK",
           series_end = "at the start or end of a record, with no reading on one side")
  empty <- character(0)
  for (o in names(why)) {
    hit <- outcome == o
    if (any(hit)) {
      empty <- c(empty, sprintf("%s (%s) %s", gaps(sum(hit)), readings(sum(n[hit])), why[[o]]))
    }
  }
  if (length(empty) > 0L) {
    text <- paste0(text, " ", if (done) "Left" else "Would leave", " empty: ",
                   paste(empty, collapse = "; "), ".")
  }
  text
}
