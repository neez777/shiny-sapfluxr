# Journal-style figures on the Explore page, drawn by sapfluxr::plot_figure()
# as static ggplot figures ready to save for a paper.

#' Figures offered on the Explore page
#' @keywords internal
#' @noRd
figure_choices <- c(
  "Mean diel course" = "diel",
  "Fingerprint heatmap" = "fingerprint",
  "Seasonal course" = "seasonal",
  "Night/day ratio" = "night_day",
  "Hysteresis loops" = "hysteresis",
  "Sap flow and dendrometer" = "dendro_flux",
  "Radial profile" = "radial_profile"
)

#' Figures drawn from whole-tree sap flow and its sapwood rings
#' @keywords internal
#' @noRd
ring_figures <- "radial_profile"

#' What each figure shows
#' @keywords internal
#' @noRd
figure_help <- c(
  diel = paste(
    "Mean and standard error of sap flow at each time of day, one line per",
    "month or season. Night, before sunrise and after sunset, is shaded."
  ),
  fingerprint = paste(
    "Sap flow by date (across) and time of day (up). Gaps in the record are",
    "white."
  ),
  seasonal = paste(
    "Daily sap flow under daily VPD, air temperature, soil moisture and tree",
    "water deficit, for whichever of these were imported. With whole-tree flow",
    "the sap flow panel is the daily totals from the Water use page."
  ),
  night_day = paste(
    "Sap flow from sunset to the next sunrise over sap flow from sunrise to",
    "sunset, for each day with at least 80% of both recorded. Sunrise and",
    "sunset come from the site's latitude and longitude (06:00 and 18:00",
    "without them)."
  ),
  hysteresis = paste(
    "Hourly sap flow against the driver through each day, morning and",
    "afternoon coloured apart. With no days chosen, the three days with the",
    "highest mean of the driver are shown."
  ),
  dendro_flux = paste(
    "Sap flow above stem radius change (from the first reading) and tree",
    "water deficit, over the time both were recorded. Tree water deficit",
    "needs the Sensor checks on the Dendrometer page."
  ),
  radial_profile = paste(
    "Sap flux density by depth from the cambium, as the Water use page",
    "integrated it: each ring's horizontal line is its level (its sensor's",
    "mean over the days chosen; for sapwood beyond the deepest sensor, half",
    "that value under linear decay). Each ring is labelled with its share of",
    "tree water use. The dashed curve is a simulated profile that rises from",
    "zero at the cambium and falls to zero at the heartwood, fitted so the",
    "area under it in each ring is close to the area under the ring's line.",
    "It is for comparison and is not used in the totals."
  )
)

#' Sap flow sources available in a project
#' @param x A `sapflow` object or `NULL`.
#' @return Named character vector, most processed first.
#' @keywords internal
#' @noRd
figure_sources <- function(x) {
  if (is.null(x)) return(character(0))
  has <- function(t) is.data.frame(t) && nrow(t) > 0L
  out <- c("Whole-tree sap flow" = "tree", "Sap flux density" = "density",
           "Heat velocity" = "velocity")
  keep <- c(has(x$flux$tree), has(x$flux$density), has(x$velocity))
  out[keep]
}

#' The table behind a sap flow source
#' @keywords internal
#' @noRd
figure_source_table <- function(x, source) {
  switch(source, tree = x$flux$tree, density = x$flux$density, velocity = x$velocity)
}

#' Figures box UI
#' @param id Module namespace identifier.
#' @keywords internal
#' @noRd
mod_figures_ui <- function(id) {
  ns <- shiny::NS(id)
  shinydashboard::box(
    width = 12,
    title = "Figures",
    status = "info",
    solidHeader = TRUE,
    shiny::fluidRow(
      shiny::column(3, shiny::selectInput(ns("figure"), "Figure", choices = figure_choices)),
      shiny::column(
        3,
        shiny::conditionalPanel(
          "input.figure != 'radial_profile'", ns = ns,
          shiny::selectInput(ns("source"), "Sap flow", choices = character(0))
        )
      ),
      shiny::column(4, shiny::checkboxGroupInput(ns("methods"), "Methods",
                                                 choices = character(0), inline = TRUE)),
      shiny::column(
        2,
        shiny::conditionalPanel(
          "input.source != 'tree' && input.figure != 'radial_profile'", ns = ns,
          shiny::checkboxGroupInput(ns("sensors"), "Sensors", choices = character(0),
                                    inline = TRUE)
        )
      )
    ),
    shiny::fluidRow(
      shiny::conditionalPanel(
        "input.figure == 'diel'", ns = ns,
        shiny::column(3, shiny::radioButtons(
          ns("group"), "One line per",
          choices = c("Month" = "month", "Season" = "season", "All days" = "none"),
          inline = TRUE
        ))
      ),
      shiny::conditionalPanel(
        "input.figure == 'hysteresis'", ns = ns,
        shiny::column(3, shiny::radioButtons(
          ns("driver"), "Driver",
          choices = c("VPD" = "vpd_kpa", "Air temperature" = "air_temp_c"), inline = TRUE
        )),
        shiny::column(5, shiny::selectizeInput(
          ns("dates"), "Days", choices = NULL, multiple = TRUE,
          options = list(maxItems = 6, placeholder = "The three with the highest mean")
        ))
      ),
      shiny::conditionalPanel(
        "input.figure == 'radial_profile'", ns = ns,
        shiny::column(4, shiny::dateRangeInput(ns("period"), "Days to average"))
      ),
      shiny::conditionalPanel(
        "input.figure == 'dendro_flux'", ns = ns,
        shiny::column(4, shiny::selectizeInput(
          ns("dendrometers"), "Dendrometers", choices = NULL, multiple = TRUE,
          options = list(placeholder = "All")
        ))
      )
    ),
    shiny::plotOutput(ns("plot"), height = "560px"),
    shiny::div(
      style = "text-align: right; margin-top: 4px;",
      plot_recreate_button(ns("recreate")),
      shiny::downloadButton(ns("download_png"), "PNG", class = "btn-sm"),
      shiny::downloadButton(ns("download_pdf"), "PDF", class = "btn-sm")
    ),
    shiny::uiOutput(ns("help"))
  )
}

#' Figures box server
#' @param id Module namespace identifier.
#' @param project ReactiveVal holding the current sapflow object or NULL.
#' @keywords internal
#' @noRd
mod_figures_server <- function(id, project) {
  shiny::moduleServer(id, function(input, output, session) {
    sources <- shiny::reactive(figure_sources(project()))
    shiny::observe({
      s <- sources()
      selected <- intersect(shiny::isolate(input$source), s)
      if (length(selected) == 0L) selected <- unname(s[1])
      shiny::updateSelectInput(session, "source", choices = s, selected = selected)
    })

    is_ring_figure <- shiny::reactive(isTRUE(input$figure %in% ring_figures))

    # The ring figures always use whole-tree sap flow.
    table <- shiny::reactive({
      x <- project()
      if (is_ring_figure()) {
        shiny::req(x)
        shiny::validate(shiny::need(
          is.data.frame(x$flux$tree) && nrow(x$flux$tree) > 0L,
          "Run the Water use page to see this figure: it needs whole-tree sap flow."
        ))
        return(x$flux$tree)
      }
      shiny::req(x, input$source %in% sources())
      figure_source_table(x, input$source)
    })

    # Methods: sDMA, when present, is the only one ticked to start with.
    offered <- shiny::reactiveVal(NULL)
    shiny::observe({
      m <- sort(unique(stats::na.omit(as.character(table()$method))))
      m <- c(intersect("sDMA", m), setdiff(m, "sDMA"))
      if (identical(m, shiny::isolate(offered()))) return()
      offered(m)
      selected <- intersect(shiny::isolate(input$methods), m)
      if (length(selected) == 0L) selected <- if ("sDMA" %in% m) "sDMA" else m
      shiny::updateCheckboxGroupInput(session, "methods", choices = m,
                                      selected = selected, inline = TRUE)
    })
    shiny::observe({
      t <- table()
      s <- if ("sensor_position" %in% names(t)) sort(unique(t$sensor_position)) else character(0)
      selected <- intersect(shiny::isolate(input$sensors), s)
      if (length(selected) == 0L) selected <- s
      shiny::updateCheckboxGroupInput(session, "sensors", choices = s,
                                      selected = selected, inline = TRUE)
    })
    shiny::observe({
      x <- project()
      t <- table()
      tz <- x$tree$site$tz %||% "UTC"
      days <- as.character(sort(unique(as.Date(t$datetime, tz = tz))))
      shiny::updateSelectizeInput(session, "dates", choices = days,
                                  selected = intersect(shiny::isolate(input$dates), days))
    })
    # Days to average for the radial profile: the whole record to start with.
    record_days <- shiny::reactiveVal(NULL)
    shiny::observe({
      shiny::req(is_ring_figure())
      x <- project()
      t <- table()
      days <- range(as.Date(t$datetime, tz = x$tree$site$tz %||% "UTC"))
      if (identical(days, shiny::isolate(record_days()))) return()
      record_days(days)
      shiny::updateDateRangeInput(session, "period", start = days[1], end = days[2],
                                  min = days[1], max = days[2])
    })
    shiny::observe({
      x <- project()
      s <- x$series
      ids <- if (is.data.frame(s)) unique(s$series[s$variable == "dendrometer"]) else character(0)
      shiny::updateSelectizeInput(session, "dendrometers", choices = ids,
                                  selected = intersect(shiny::isolate(input$dendrometers), ids))
    })

    # The plot_figure() arguments after x, as chosen above the figure.
    figure_args <- shiny::reactive({
      x <- project()
      shiny::validate(shiny::need(length(sources()) > 0L,
                                  "Calculate heat velocity first to see the figures."))
      shiny::req(x, input$figure)
      if (!is_ring_figure()) shiny::req(input$source %in% sources())
      shiny::validate(shiny::need(length(input$methods) > 0L,
                                  "Select at least one method to show."))
      if (is_ring_figure()) {
        args <- list(figure = input$figure, methods = input$methods)
        period <- input$period
        if (input$figure == "radial_profile" && length(period) == 2L &&
            !anyNA(period) && !identical(as.Date(period), record_days())) {
          args$dates <- as.Date(period)
        }
        return(args)
      }
      args <- list(figure = input$figure, source = input$source, methods = input$methods)
      if (input$source != "tree" && length(input$sensors) > 0L) args$sensors <- input$sensors
      if (input$figure == "diel") args$group <- input$group %||% "month"
      if (input$figure == "hysteresis") {
        args$driver <- input$driver %||% "vpd_kpa"
        if (length(input$dates) > 0L) args$dates <- input$dates
      }
      if (input$figure == "dendro_flux" && length(input$dendrometers) > 0L) {
        args$dendrometers <- input$dendrometers
      }
      args
    })

    figure_plot <- shiny::reactive({
      args <- c(list(x = project()), figure_args())
      tryCatch(
        do.call(sapfluxr::plot_figure, args),
        error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e)))
      )
    })

    shiny::observeEvent(input$recreate, {
      if (is.null(recreate_data(session, figure_plot))) return()
      args <- figure_args()
      label <- names(figure_choices)[match(args$figure, figure_choices)]
      if (length(label) != 1L || is.na(label)) label <- args$figure
      add_plot_command(session, paste0(label, " (Explore page)"),
                       plot_command("plot_figure", args))
    })

    output$plot <- shiny::renderPlot(figure_plot(), res = 96)

    output$help <- shiny::renderUI(help_text(figure_help[[input$figure %||% "diel"]]))

    file_stem <- function() {
      x <- project()
      paste0(x$tree$tree_id %||% "tree", "_", input$figure)
    }
    output$download_png <- shiny::downloadHandler(
      filename = function() paste0(file_stem(), ".png"),
      content = function(file) {
        ggplot2::ggsave(file, figure_plot(), width = 180, height = 120, units = "mm",
                        dpi = 300)
      }
    )
    output$download_pdf <- shiny::downloadHandler(
      filename = function() paste0(file_stem(), ".pdf"),
      content = function(file) {
        device <- if (capabilities("cairo")) grDevices::cairo_pdf else grDevices::pdf
        ggplot2::ggsave(file, figure_plot(), width = 180, height = 120, units = "mm",
                        device = device)
      }
    )
  })
}
