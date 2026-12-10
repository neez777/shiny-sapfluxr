# The "Corrections" box shared by the spacing and wound pages: velocity after
# each correction stage, with the same controls as the other plots (stages to
# show, sensors, elements, data download).

#' Corrections plot box
#'
#' @param ns Module namespace function.
#' @param help Help text shown under the plot.
#' @param collapsed Whether the box starts collapsed. It can always be
#'   collapsed; the div around it has the id `ns("corrections_box")`.
#' @return A box.
#' @keywords internal
#' @noRd
corrections_box_ui <- function(ns, help = NULL, collapsed = FALSE) {
  shiny::div(id = ns("corrections_box"), shinydashboard::box(
    width = NULL,
    title = "Corrections",
    status = "info",
    solidHeader = TRUE,
    collapsible = TRUE,
    collapsed = collapsed,
    plot_controls(
      left = shiny::checkboxGroupInput(ns("stages"), "Stages to show",
                                       choices = character(0), inline = TRUE),
      sensors = plot_sensors_input(ns("corr_layout")),
      elements = plot_elements_input(ns("corr_elements"))
    ),
    plotly::plotlyOutput(ns("plot"), height = "500px"),
    plot_download(ns("download_corr"), ns("recreate_corr")),
    help_text(
      "Drag to zoom and double-click to zoom out. The camera icon saves the plot",
      "as an image.", help
    )
  ))
}

#' Corrections plot box server
#'
#' @param input,output,session The module's.
#' @param project Reactive returning the `sapflow` object.
#' @param column Velocity column the page's step writes; the plot waits for it.
#' @param focus The page's stage, for example `"Spacing corrected"`. It and the
#'   stage before it are ticked to start with.
#' @param waiting Message shown before the step has run.
#' @param subtitle Subtitle text.
#' @param marks Optional reactive returning times to mark (dotted lines).
#' @param filename Base name for the PNG and CSV downloads.
#' @return Nothing; fills `output$plot` and `output$download_corr`, and adds
#'   the plot's command to the script when `input$recreate_corr` is pressed.
#' @keywords internal
#' @noRd
corrections_box_server <- function(input, output, session, project, column, focus,
                                   waiting, subtitle, marks = NULL, filename) {
  data <- shiny::reactive({
    x <- project()
    shiny::req(x)
    vel <- x$velocity
    shiny::validate(shiny::need(!is.null(vel) && column %in% names(vel), waiting))
    tryCatch(
      sapfluxr::plot_data(x, "corrections", method = "HRM"),
      error = function(e) shiny::validate(shiny::need(FALSE, conditionMessage(e)))
    )
  })

  # The stage choices follow the data; a choice the user made is kept while the
  # same stages are offered.
  offered <- shiny::reactiveVal(NULL)
  shiny::observe({
    d <- tryCatch(data(), error = function(e) NULL)
    if (!is.data.frame(d)) return()
    present <- unique(as.character(d$stage))
    stages <- if (is.factor(d$stage)) intersect(levels(d$stage), present) else present
    if (identical(stages, shiny::isolate(offered()))) return()
    offered(stages)
    i <- match(focus, stages)
    selected <- if (is.na(i)) stages else stages[max(1L, i - 1L):i]
    shiny::updateCheckboxGroupInput(session, "stages", choices = stages,
                                    selected = selected, inline = TRUE)
  })

  time_zoom <- follow_time_zoom(session, session$ns("plot"))
  output$plot <- plotly::renderPlotly({
    d <- data()
    stages <- input$stages
    shiny::validate(shiny::need(length(stages) > 0L, "Tick a stage to show."))
    m <- if (is.function(marks)) marks() else NULL
    p <- corrections_plotly(
      d, stages = stages, layout = input$corr_layout %||% "separate", marks = m,
      subtitle = paste0(subtitle,
                        if (length(m) > 0L) "; dotted lines mark the zero-flow days" else ""),
      source = session$ns("plot"),
      filename = filename,
      uirevision = filename
    )
    p <- apply_plot_elements(p, input$corr_elements)
    apply_time_zoom(p, time_zoom$range())
  })

  output$download_corr <- shiny::downloadHandler(
    filename = function() paste0(project()$tree$tree_id %||% "tree", "_", filename, ".csv"),
    content = function(file) {
      d <- data()
      d <- d[as.character(d$stage) %in% (input$stages %||% character(0)), , drop = FALSE]
      out <- data.frame(datetime = format(d$datetime, "%Y-%m-%d %H:%M:%S"),
                        sensor_position = d$sensor_position,
                        stage = as.character(d$stage), vh_cm_hr = d$value)
      utils::write.csv(out, file, row.names = FALSE)
    }
  )
  shiny::observeEvent(input$recreate_corr, {
    d <- recreate_data(session, data)
    if (is.null(d)) return()
    page <- sub(" corrected$", "", focus)
    add_plot_command(session, paste0("Corrections (", page, " page)"), plot_command(
      "plot_corrections",
      list(sensors = layout_sensors(input$corr_layout), stages = input$stages),
      elements = input$corr_elements,
      window = plot_window_code(session, d$datetime)
    ))
  })
  invisible(NULL)
}
