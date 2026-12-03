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
            "From the wood properties uses the drill bit diameter plus the wound addition on each side, growing over time if a final diameter and dates are set (listed below). A fixed diameter applies one value to the whole record; it starts at the wood properties' initial diameter."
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
        shiny::radioButtons(
          ns("math"),
          "Equation",
          choices = c(
            "Linear (B Vh)" = "linear",
            "Polynomial" = "polynomial"
          ),
          selected = "linear"
        ),
        shiny::selectInput(
          ns("coefficients"),
          label_help(
            "Coefficient table",
            "Burgess et al. (2001) wound coefficients for 5 mm or 6 mm probe spacing. From the probe spacing picks the table that matches the probe settings."
          ),
          choices = c(
            "From the probe spacing" = "",
            "5 mm spacing" = "5mm",
            "6 mm spacing" = "6mm"
          ),
          selected = ""
        ),
        shiny::uiOutput(ns("wound_settings")),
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
        title = "Wound correction",
        status = "info",
        solidHeader = TRUE,
        DT::DTOutput(ns("summary")),
        help_text(
          "The Peclet number is calculated here, before wound correction, and later used by sDMA."
        )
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

    shiny::observeEvent(input$run, {
      fixed <- identical(input$diameter_source, "fixed")
      if (fixed && is.null(num_or_null(input$wound_diameter))) {
        notify("Enter the wound diameter (cm).", type = "error")
        return()
      }
      args <- list(
        wound_diameter = if (fixed) num_or_null(input$wound_diameter) else NULL,
        math = input$math,
        coefficients = text_or_null(input$coefficients)
      )
      run_step(project, "correct_wound", args, label = "Wound correction")
    })

    time_zoom <- follow_time_zoom(session, session$ns("plot"))
    output$plot <- plotly::renderPlotly({
      x <- project()
      shiny::req(x)
      vel <- x$velocity
      shiny::validate(
        shiny::need(
          !is.null(vel) && "vh_wound_cm_hr" %in% names(vel),
          "Run wound correction to see the corrections plot."
        )
      )
      d <- tryCatch(
        sapfluxr::plot_data(x, "corrections", method = "HRM"),
        error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e)))
      )
      p <- corrections_plotly(
        d,
        focus = "Wound corrected",
        subtitle = "HRM heat velocity before and after wound correction",
        source = session$ns("plot"),
        filename = "wound_correction",
        uirevision = "wound"
      )
      apply_time_zoom(p, time_zoom$range())
    })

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
  })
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
