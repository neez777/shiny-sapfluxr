#' Wound correction module UI
#'
#' @param id Module namespace identifier.
#' @keywords internal
#' @noRd
mod_wound_ui <- function(id) {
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
          ns("diameter_source"),
          label_help(
            "Wound diameter",
            "From the wood properties uses the drill bit diameter plus the wound addition on each side, growing over time if a final diameter and dates are set (listed below), and going back to the starting size at each reinstallation. A fixed diameter applies one value to the whole record; it starts at the wood properties' initial diameter."
          ),
          choices = c("From the wood properties" = "wood", "A fixed diameter" = "fixed"),
          selected = "wood"
        ),
        shiny::conditionalPanel(
          condition = "input.diameter_source == 'fixed'",
          ns = ns,
          shiny::numericInput(ns("wound_diameter"), "Fixed wound diameter (cm)",
                              value = NA, min = 0, step = 0.01)
        ),
        shiny::conditionalPanel(
          condition = "input.diameter_source == 'wood'",
          ns = ns,
          shiny::uiOutput(ns("wound_settings")),
          shiny::tags$h5(label_help(
            "Reinstallations",
            paste(
              "Times the probe was taken out and put in a fresh hole. The wound",
              "goes back to its starting size at each one. A wound diameter",
              "measured when the probe came out sets how fast that wound grew;",
              "leave it empty to use the growth rate of the last installation."
            )
          )),
          shiny::fluidRow(
            shiny::column(6, shiny::dateInput(ns("reinstall_date"), "Date")),
            shiny::column(6, shiny::textInput(ns("reinstall_time"), "Time (HH:MM)", value = "12:00"))
          ),
          shiny::fluidRow(
            shiny::column(
              6,
              shiny::numericInput(
                ns("reinstall_diameter"),
                label_help("Wound when removed (mm)", "Optional: the old wound's diameter measured when the probe came out."),
                value = NA, min = 0, step = 0.1
              )
            ),
            shiny::column(
              6,
              shiny::div(
                style = "margin-top: 25px;",
                shiny::actionButton(ns("add_reinstall"), "Add", icon = shiny::icon("plus"),
                                    class = "btn-sm"),
                shiny::actionButton(ns("remove_reinstall"), "Remove selected",
                                    icon = shiny::icon("trash"), class = "btn-sm")
              )
            )
          ),
          DT::DTOutput(ns("reinstalls"))
        ),
        shiny::radioButtons(
          ns("math"),
          "Equation",
          choices = c(
            "Linear (B Vh)" = "linear",
            "Polynomial (b Vh + c Vh\u00b2 + d Vh\u00b3)" = "polynomial"
          ),
          selected = "linear"
        ),
        shiny::selectInput(
          ns("coefficients"),
          label_help(
            "Coefficient table",
            "Wound coefficients by probe needle spacing. The 5 mm and 6 mm tables are published by Burgess et al. (2001). For 7.5 to 8 mm they come from a numerical wound model that reproduces the published tables, at the probe's needle diameter (1.0 to 2.0 mm). From the probe spacing uses the probe settings. For other probes, make a coefficient file in R with the sapfluxrwound package and load it here."
          ),
          choices = c(
            "From the probe spacing" = "",
            "5 mm spacing (Burgess et al. 2001)" = "5mm",
            "6 mm spacing (Burgess et al. 2001)" = "6mm",
            "7.5 mm spacing (modelled)" = "7.5mm",
            "8 mm spacing (modelled)" = "8mm",
            "A coefficient file" = "file"
          ),
          selected = ""
        ),
        shiny::uiOutput(ns("coverage")),
        shiny::fileInput(
          ns("coefficient_file"),
          label_help(
            "Load a coefficient file",
            "A .csv file saved by sapfluxrwound::save_wound_coefficients(). It is checked against the probe when the correction runs, and is included in the script download."
          ),
          accept = ".csv"
        ),
        shiny::actionButton(
          ns("run"),
          "Correct",
          icon = shiny::icon("play"),
          class = "btn-primary"
        )
      ),
      shinydashboard::box(
        width = NULL,
        title = "Wound diameter",
        status = "info",
        solidHeader = TRUE,
        shiny::plotOutput(ns("growth_plot"), height = "230px"),
        help_text("The wound diameter the correction will use, from the settings above.")
      )
    ),
    shiny::column(
      8,
      shiny::uiOutput(ns("banner")),
      corrections_box_ui(ns),
      shinydashboard::box(
        width = NULL,
        title = "Wound correction",
        status = "info",
        solidHeader = TRUE,
        help_text(
          "The Peclet number is calculated here, from the HRM velocity just before wound correction (after spacing correction), and later used by sDMA."
        ),
        DT::DTOutput(ns("summary")),
        shiny::uiOutput(ns("coefficients_used"))
      )
    )
  )
}

#' Wound correction module server
#'
#' @param id Module namespace identifier.
#' @param project Reactive value holding the sapflow object.
#' @param status Reactive returning pipeline status.
#' @keywords internal
#' @noRd
mod_wound_server <- function(id, project, status) {
  shiny::moduleServer(id, function(input, output, session) {
    output$banner <- shiny::renderUI({
      step_banner(step_state(status(), "correct_wound"), "Wound correction")
    })

    output$wound_settings <- shiny::renderUI({
      x <- project()
      wc <- if (!is.null(x) && !is.null(x$tree) && !is.null(x$tree$wood)) {
        x$tree$wood$wound_correction
      } else {
        NULL
      }
      if (is.null(wc) || length(wc) == 0) {
        return(help_text("No wound settings in the wood properties."))
      }
      fmt_val <- function(val, unit = "") {
        if (is.null(val) || length(val) == 0 || all(is.na(val))) {
          return("Not set")
        }
        txt <- as.character(val[1])
        if (nzchar(unit)) paste(txt, unit) else txt
      }
      shiny::tagList(
        shiny::tags$strong("Wood properties wound settings"),
        shiny::tags$ul(
          shiny::tags$li(paste("Drill bit diameter:", fmt_val(wc$drill_bit_diameter_mm, "mm"))),
          shiny::tags$li(paste("Wound addition:", fmt_val(wc$wound_addition_mm, "mm"))),
          shiny::tags$li(paste("Initial date:", fmt_val(wc$initial_date))),
          shiny::tags$li(paste("Final date:", fmt_val(wc$final_date))),
          shiny::tags$li(paste("Final diameter:", fmt_val(wc$final_diameter_mm, "mm")))
        )
      )
    })

    # The fixed diameter starts at the wood properties' initial wound diameter.
    # Updated only when the wood properties change, so a typed value survives
    # the other steps being run.
    initial_diameter <- shiny::reactive(wood_wound_diameter(project()))
    shown_diameter <- shiny::reactiveVal(-1)
    shiny::observe({
      d <- initial_diameter()
      if (identical(d, shiny::isolate(shown_diameter()))) return()
      shown_diameter(d)
      shiny::updateNumericInput(session, "wound_diameter", value = if (is.null(d)) NA else d)
      shiny::updateRadioButtons(session, "diameter_source",
                                selected = if (is.null(d)) "fixed" else "wood")
    })

    # Reinstallations start at the wood properties' own and follow them when
    # they change; the user adds and removes rows in between.
    wood_table <- shiny::reactive(wood_reinstalls(project()))
    reinstalls <- shiny::reactiveVal(empty_reinstalls())
    # Running a step changes the analysis but not the wood: only a change to
    # the wood's own reinstallations replaces the table.
    last_wood <- shiny::reactiveVal(NULL)
    shiny::observe({
      wt <- wood_table()
      if (identical(wt, shiny::isolate(last_wood()))) return()
      last_wood(wt)
      reinstalls(wt)
    })

    # The date picker opens on the record's first day.
    first_day <- shiny::reactive({
      x <- project()
      dt <- if (!is.null(x) && is.data.frame(x$velocity)) x$velocity$datetime else NULL
      dt <- dt[!is.na(dt)]
      if (length(dt) == 0L) return(NULL)
      as.Date(format(min(dt), "%Y-%m-%d"))
    })
    shown_day <- shiny::reactiveVal(NULL)
    shiny::observe({
      day <- first_day()
      if (is.null(day) || identical(day, shiny::isolate(shown_day()))) return()
      shown_day(day)
      shiny::updateDateInput(session, "reinstall_date", value = day)
    })

    shiny::observeEvent(input$add_reinstall, {
      day <- input$reinstall_date
      tm <- trimws(input$reinstall_time %||% "")
      if (length(day) == 0L || is.na(day)) {
        notify("Choose the date of the reinstallation.", "error")
        return()
      }
      if (!grepl("^[0-9]{1,2}:[0-9]{2}$", tm)) {
        notify("Enter the time as HH:MM, for example 09:30.", "error")
        return()
      }
      parts <- as.integer(strsplit(tm, ":", fixed = TRUE)[[1]])
      if (parts[1] > 23 || parts[2] > 59) {
        notify("Enter the time as HH:MM, for example 09:30.", "error")
        return()
      }
      when <- sprintf("%s %02d:%02d", format(as.Date(day)), parts[1], parts[2])
      tbl <- reinstalls()
      if (when %in% tbl$datetime) {
        notify("That reinstallation is already listed.", "warning")
        return()
      }
      diam <- num_or_null(input$reinstall_diameter)
      tbl <- rbind(tbl, data.frame(datetime = when,
                                   diameter_mm = if (is.null(diam)) NA_real_ else diam,
                                   stringsAsFactors = FALSE))
      reinstalls(tbl[order(tbl$datetime), , drop = FALSE])
      shiny::updateNumericInput(session, "reinstall_diameter", value = NA)
    })

    shiny::observeEvent(input$remove_reinstall, {
      rows <- input$reinstalls_rows_selected
      if (length(rows) == 0L) {
        notify("Click the reinstallations to remove in the table first.", "warning")
        return()
      }
      tbl <- reinstalls()
      reinstalls(tbl[-rows, , drop = FALSE])
    })

    output$reinstalls <- DT::renderDT({
      tbl <- reinstalls()
      shown <- data.frame(
        `Reinstalled` = tbl$datetime,
        `Wound when removed (mm)` = ifelse(is.na(tbl$diameter_mm), "", format(tbl$diameter_mm)),
        check.names = FALSE, stringsAsFactors = FALSE
      )
      DT::datatable(shown, rownames = FALSE, selection = "multiple",
                    options = list(dom = "t", paging = FALSE,
                                   language = list(emptyTable = "No reinstallations")))
    })

    # Arguments for correct_wound() and plot_data(x, "wound") from the
    # settings; reinstallations are passed only when they differ from the
    # wood properties' own.
    wound_args <- shiny::reactive({
      fixed <- identical(input$diameter_source, "fixed")
      args <- list(wound_diameter = if (fixed) num_or_null(input$wound_diameter) else NULL)
      tbl <- reinstalls()
      wood <- wood_table()
      same <- identical(tbl$datetime, wood$datetime) &&
        identical(tbl$diameter_mm, wood$diameter_mm)
      if (!fixed && !same) {
        args$reinstall_dates <- if (nrow(tbl) > 0L) tbl$datetime else character(0)
        if (any(!is.na(tbl$diameter_mm))) args$reinstall_diameters <- tbl$diameter_mm
      }
      args
    })

    output$growth_plot <- shiny::renderPlot({
      x <- project()
      shiny::validate(shiny::need(!is.null(x) && !is.null(x$velocity),
                                  "Calculate velocities to see the wound diameter."))
      args <- wound_args()
      fixed <- identical(input$diameter_source, "fixed")
      shiny::validate(shiny::need(!fixed || !is.null(args$wound_diameter),
                                  "Enter the wound diameter (cm)."))
      d <- tryCatch(
        do.call(sapfluxr::plot_data, c(list(x, "wound"), args)),
        error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e)))
      )
      wound_growth_ggplot(d, fixed = fixed)
    })

    # A coefficient file is kept in the session folder under its own name, so
    # the exported script can name it and the zip can carry it.
    coefficient_path <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$coefficient_file, {
      path <- tryCatch(keep_coefficient_file(input$coefficient_file, session_dir(session)),
                       error = function(e) {
                         notify(conditionMessage(e), "error")
                         NULL
                       })
      if (is.null(path)) return()
      coefficient_path(path)
      shiny::updateSelectInput(session, "coefficients", selected = "file")
    })

    output$coverage <- shiny::renderUI({
      if (identical(input$coefficients, "file")) {
        path <- coefficient_path()
        return(help_text(if (is.null(path)) {
          "Load the coefficient file below."
        } else {
          paste0("Using ", basename(path), ".")
        }))
      }
      if (!is.null(text_or_null(input$coefficients))) return(NULL)
      x <- project()
      if (is.null(x)) return(NULL)
      wound_coverage_note(tryCatch(sapfluxr::wound_coverage(x), error = function(e) NULL),
                          then = "Then load the file below.")
    })

    shiny::observeEvent(input$run, {
      args <- wound_args()
      if (identical(input$diameter_source, "fixed") && is.null(args$wound_diameter)) {
        notify("Enter the wound diameter (cm).", type = "error")
        return()
      }
      coefficients <- text_or_null(input$coefficients)
      if (identical(coefficients, "file")) {
        coefficients <- coefficient_path()
        if (is.null(coefficients)) {
          notify("Load the coefficient file first.", type = "error")
          return()
        }
      }
      args <- c(args, list(math = input$math, coefficients = coefficients))
      run_step(project, "correct_wound", args, label = "Wound correction")
    })

    corrections_box_server(
      input, output, session, project,
      column = "vh_wound_cm_hr", focus = "Wound corrected",
      waiting = "Run wound correction to see the corrections plot.",
      subtitle = "HRM heat velocity before and after wound correction",
      filename = "wound_correction"
    )

    output$summary <- DT::renderDT({
      x <- project()
      shiny::req(x)
      vel <- x$velocity
      shiny::validate(
        shiny::need(
          !is.null(vel) && all(c("wound_diameter_cm", "wound_b") %in% names(vel)),
          "Run wound correction to see the wound summary."
        )
      )
      hrm <- vel[vel$method == "HRM", , drop = FALSE]
      shiny::validate(
        shiny::need(nrow(hrm) > 0, "No HRM velocity rows are available.")
      )
      has_peclet <- "peclet" %in% names(hrm)
      sensors <- unique(hrm$sensor_position)
      rows <- lapply(sensors, function(s) {
        sub <- hrm[hrm$sensor_position == s, , drop = FALSE]
        wd <- sub$wound_diameter_cm[!is.na(sub$wound_diameter_cm)]
        wb <- sub$wound_b[!is.na(sub$wound_b)]
        df <- data.frame(
          sensor_position = s,
          min_wound_diameter_cm = if (length(wd) > 0) min(wd) else NA_real_,
          max_wound_diameter_cm = if (length(wd) > 0) max(wd) else NA_real_,
          min_wound_b = if (length(wb) > 0) min(wb) else NA_real_,
          max_wound_b = if (length(wb) > 0) max(wb) else NA_real_,
          stringsAsFactors = FALSE
        )
        if (has_peclet) {
          pe <- sub$peclet[!is.na(sub$peclet)]
          df$median_peclet <- if (length(pe) > 0) stats::median(pe) else NA_real_
        }
        df
      })
      tbl <- do.call(rbind, rows)
      rownames(tbl) <- NULL
      app_table(tbl)
    })

    output$coefficients_used <- shiny::renderUI({
      x <- project()
      shiny::req(x, x$tree$wound$coefficients_source)
      help_text(wound_coefficients_label(x$tree$wound))
    })
  })
}

#' Keep an uploaded coefficient file
#'
#' @param upload The value of a `fileInput()`: `name` and `datapath`.
#' @param dir The session folder.
#' @return Path of the copy. An error when it isn't a coefficient file.
#' @keywords internal
#' @noRd
keep_coefficient_file <- function(upload, dir = session_dir()) {
  name <- basename(upload$name[1])
  path <- file.path(dir, name)
  # Checked under its own name first, so a bad file never replaces a good one.
  check_dir <- tempfile("coefficients_")
  dir.create(check_dir)
  on.exit(unlink(check_dir, recursive = TRUE), add = TRUE)
  check <- file.path(check_dir, name)
  file.copy(upload$datapath[1], check)
  sapfluxr::read_wound_coefficients(check)
  if (!file.copy(check, path, overwrite = TRUE)) {
    stop("Could not keep the coefficient file.", call. = FALSE)
  }
  path
}

#' Say when sapfluxr has no wound coefficients for a probe
#'
#' @param coverage The list from `sapfluxr::wound_coverage()`, or `NULL`.
#' @param then What to do with the file, shown after the commands.
#' @return UI, or `NULL` when the probe is covered.
#' @keywords internal
#' @noRd
wound_coverage_note <- function(coverage, then = "Then load the file on the Wound page.") {
  if (is.null(coverage) || identical(coverage$status, "covered")) return(NULL)
  shiny::div(
    class = "wound-coverage-note",
    style = paste(
      "padding: 8px 12px; border-radius: 4px; margin: 10px 0;",
      "background: #fcf8e3; color: #6d5522;"
    ),
    shiny::icon("exclamation-triangle"),
    " ", coverage$message, " In R, run:",
    shiny::tags$pre(style = "margin: 8px 0; white-space: pre-wrap;",
                    paste(coverage$code, collapse = "\n")),
    then
  )
}

#' Describe the wound coefficients a correction used
#'
#' @param wound `x$tree$wound` from a corrected `sapflow` object.
#' @return Single sentence.
#' @keywords internal
#' @noRd
wound_coefficients_label <- function(wound) {
  at <- c(
    if (is.numeric(wound$spacing_mm) && !is.na(wound$spacing_mm))
      sprintf("%g mm spacing", round(wound$spacing_mm, 2)),
    if (is.numeric(wound$needle_diameter_mm) && !is.na(wound$needle_diameter_mm))
      sprintf("%g mm needles", round(wound$needle_diameter_mm, 2))
  )
  paste0("Coefficients: ", wound$coefficients_source,
         if (length(at)) paste0(", ", paste(at, collapse = ", ")), ".")
}

#' An empty reinstallation table
#'
#' @return Data frame with `datetime` (text, YYYY-MM-DD HH:MM) and
#'   `diameter_mm`.
#' @keywords internal
#' @noRd
empty_reinstalls <- function() {
  data.frame(datetime = character(0), diameter_mm = numeric(0), stringsAsFactors = FALSE)
}

#' Reinstallations in the wood properties
#'
#' @param x A `sapflow` object or `NULL`.
#' @return The reinstallation table (see `empty_reinstalls()`).
#' @keywords internal
#' @noRd
wood_reinstalls <- function(x) {
  wc <- if (!is.null(x) && !is.null(x$tree$wood)) x$tree$wood$wound_correction else NULL
  dates <- wc$reinstall_dates
  if (is.null(dates) || length(dates) == 0L) return(empty_reinstalls())
  tz <- x$tree$site$tz %||% ""
  when <- if (inherits(dates, "POSIXct")) {
    format(dates, "%Y-%m-%d %H:%M", tz = tz)
  } else {
    format(as.POSIXct(as.character(dates), tz = tz), "%Y-%m-%d %H:%M")
  }
  diam <- wc$reinstall_measured_diameters
  diam <- if (length(diam) == length(when)) as.numeric(diam) else rep(NA_real_, length(when))
  out <- data.frame(datetime = when, diameter_mm = diam, stringsAsFactors = FALSE)
  out[order(out$datetime), , drop = FALSE]
}

#' Plot of the wound diameter over time
#'
#' @param d Tibble from `sapfluxr::plot_data(x, "wound")`.
#' @param fixed Whether the diameter is a fixed value.
#' @return A ggplot.
#' @keywords internal
#' @noRd
wound_growth_ggplot <- function(d, fixed = FALSE) {
  d$wound_mm <- d$wound_diameter_cm * 10
  reinstall <- attr(d, "reinstall_dates")
  subtitle <- if (fixed) {
    "Fixed wound diameter for the whole record"
  } else if (length(reinstall) > 0L) {
    "From the wood properties; dashed lines mark reinstallations"
  } else {
    "From the wood properties"
  }
  p <- ggplot2::ggplot(d, ggplot2::aes(x = datetime, y = wound_mm)) +
    ggplot2::geom_line(colour = "#7B3294", linewidth = 0.8) +
    ggplot2::labs(x = NULL, y = "Wound diameter (mm)", title = "Wound diameter",
                  subtitle = subtitle) +
    ggplot2::expand_limits(y = 0) +
    ggplot2::theme_classic(base_size = 11) +
    ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5),
                   plot.subtitle = ggplot2::element_text(hjust = 0.5))
  if (length(reinstall) > 0L) {
    p <- p + ggplot2::geom_vline(xintercept = reinstall, linetype = "dashed",
                                 colour = "#4D4D4D")
  }
  p
}

#' Initial wound diameter from the wood properties
#'
#' @param x A `sapflow` object or `NULL`.
#' @return The fixed wound diameter (cm), else the drill bit diameter plus the
#'   wound addition on each side (cm), else `NULL`.
#' @keywords internal
#' @noRd
wood_wound_diameter <- function(x) {
  wc <- if (!is.null(x) && !is.null(x$tree$wood)) x$tree$wood$wound_correction else NULL
  if (is.null(wc)) return(NULL)
  if (is.numeric(wc$wound_diameter_cm) && length(wc$wound_diameter_cm) == 1L) {
    return(wc$wound_diameter_cm)
  }
  if (is.numeric(wc$drill_bit_diameter_mm) && length(wc$drill_bit_diameter_mm) == 1L) {
    addition <- if (is.numeric(wc$wound_addition_mm)) wc$wound_addition_mm[1] else 0.3
    return((wc$drill_bit_diameter_mm + 2 * addition) / 10)
  }
  NULL
}
