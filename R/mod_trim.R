#' Trim days page UI
#'
#' Shows which days each loaded source covers and keeps the whole days on
#' which every chosen source is complete enough.
#'
#' @param id Module id.
#' @return UI.
#' @keywords internal
#' @noRd
mod_trim_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::fluidRow(
    shiny::column(
      4,
      shinydashboard::box(
        width = NULL, title = "Days to keep", status = "primary", solidHeader = TRUE,
        help_text("Keep whole days (analysis time) on which every chosen source has enough",
                  "data. Every source is trimmed to the same days. This step is optional."),
        shiny::sliderInput(ns("min_completeness"), "Least completeness on a day (%)",
                           min = 0, max = 100, value = 90, step = 5),
        shiny::checkboxGroupInput(ns("required"), "Sources that must be complete", choices = character()),
        shiny::fluidRow(
          shiny::column(6, shiny::textInput(ns("from"), "From (YYYY-MM-DD, optional)")),
          shiny::column(6, shiny::textInput(ns("to"), "To (YYYY-MM-DD, optional)"))
        ),
        shiny::actionButton(ns("apply"), "Trim", icon = shiny::icon("cut"), class = "btn-primary"),
        shiny::actionButton(ns("clear"), "Keep everything", class = "btn-default"),
        shiny::uiOutput(ns("status"))
      )
    ),
    shiny::column(
      8,
      shinydashboard::box(width = NULL, title = "Data availability", status = "info",
                          solidHeader = TRUE,
                          shiny::plotOutput(ns("plot"), height = "360px"))
    )
  )
}

#' Trim days page server
#'
#' @param id Module id.
#' @param sources Reactive named list of prepared sources (entries may be
#'   `NULL`).
#' @param site Reactive: the site from `mod_site_server()`.
#' @return Reactive: the same named list, trimmed when days have been chosen,
#'   with attribute `days` (the `Date` vector, or `NULL` when untrimmed).
#' @keywords internal
#' @noRd
mod_trim_server <- function(id, sources, site) {
  shiny::moduleServer(id, function(input, output, session) {
    days <- shiny::reactiveVal(NULL)

    present <- shiny::reactive({
      s <- sources()
      s[!vapply(s, is.null, logical(1))]
    })

    availability <- shiny::reactive({
      s <- present()
      shiny::req(length(s) > 0)
      tz <- if (is.null(site())) NULL else site()$tz
      result <- capture_conditions(function() sapfluxr::summarise_data_availability(s, tz = tz))
      if (!is.null(result$error)) {
        notify(result$error, "error")
        return(NULL)
      }
      result$value
    })

    shiny::observe({
      av <- availability()
      shiny::req(av)
      choices <- unique(av$source)
      current <- shiny::isolate(input$required)
      selected <- if (length(current) > 0) intersect(current, choices) else choices
      shiny::updateCheckboxGroupInput(session, "required", choices = choices, selected = selected)
    })

    # New or realigned data: the chosen days may no longer fit.
    shiny::observeEvent(sources(), {
      if (!is.null(days())) {
        days(NULL)
        notify("The data changed, so the trimmed days were cleared. Trim again if needed.", "warning")
      }
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$apply, {
      av <- availability()
      shiny::req(av)
      result <- capture_conditions(function() {
        sapfluxr::select_common_days(av, min_completeness = input$min_completeness,
                                     sources = input$required)
      })
      if (!report_conditions(result)) return()
      chosen <- result$value
      bound <- function(text) {
        text <- text_or_null(text)
        if (is.null(text)) return(NA)
        as.Date(text, optional = TRUE)
      }
      from <- bound(input$from)
      to <- bound(input$to)
      if ((!is.null(text_or_null(input$from)) && is.na(from)) ||
          (!is.null(text_or_null(input$to)) && is.na(to))) {
        notify("Write the dates as YYYY-MM-DD.", "warning")
        return()
      }
      if (!is.na(from)) chosen <- chosen[chosen >= from]
      if (!is.na(to)) chosen <- chosen[chosen <= to]
      if (length(chosen) == 0) {
        notify("No days meet these settings. Lower the completeness or choose fewer sources.", "warning")
        return()
      }
      days(chosen)
    })
    shiny::observeEvent(input$clear, days(NULL))

    output$status <- shiny::renderUI({
      d <- days()
      if (is.null(d)) return(help_text("All data are kept."))
      shiny::p(class = "success-message", style = "margin-top: 10px;",
               sprintf("Keeping %d days, %s to %s.", length(d), format(min(d)), format(max(d))))
    })

    output$plot <- shiny::renderPlot({
      av <- availability()
      shiny::validate(shiny::need(!is.null(av), "Load data to see when each source has data."))
      availability_plot(av, days())
    })

    shiny::reactive({
      s <- sources()
      d <- days()
      if (is.null(d)) return(structure(s, days = NULL))
      tz <- if (is.null(site())) NULL else site()$tz
      out <- lapply(s, function(src) {
        if (is.null(src)) return(NULL)
        result <- capture_conditions(function() sapfluxr::trim_to_days(src, dates = d, tz = tz))
        if (!report_conditions(result)) return(src)
        result$value
      })
      structure(out, days = d)
    })
  })
}

#' Plot of daily completeness by source
#'
#' @param av Result of `sapfluxr::summarise_data_availability()`.
#' @param days Chosen days or `NULL`.
#' @return A ggplot.
#' @keywords internal
#' @noRd
availability_plot <- function(av, days) {
  av <- as.data.frame(av)
  p <- ggplot2::ggplot(av, ggplot2::aes(x = date, y = source, fill = completeness)) +
    ggplot2::geom_tile(colour = "white") +
    ggplot2::scale_fill_gradient(low = "#F2DEDE", high = "#1B9E77", limits = c(0, 100),
                                 name = "Complete (%)") +
    ggplot2::labs(x = NULL, y = NULL, title = "Data availability",
                  subtitle = if (is.null(days)) "Completeness of each day by source" else
                    "Completeness of each day by source; kept days marked below") +
    ggplot2::theme_classic()
  if (!is.null(days)) {
    kept <- data.frame(date = days, source = " Kept", completeness = 100)
    p <- p + ggplot2::geom_tile(data = kept, fill = "#7570B3", colour = "white")
  }
  p
}
