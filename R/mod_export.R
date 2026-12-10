#' Retrieve an exportable table from a sapflow object
#'
#' @param x A sapflow object.
#' @param name Table key selected in the export module.
#' @keywords internal
#' @noRd
export_get_table <- function(x, name) {
  if (is.null(x) || is.null(name) || !nzchar(name)) {
    return(NULL)
  }

  switch(
    name,
    velocity = tryCatch(sapfluxr::velocity(x), error = function(e) NULL),
    density = if (!is.null(x$flux)) x$flux$density else NULL,
    tree = if (!is.null(x$flux)) x$flux$tree else NULL,
    daily = if (!is.null(x$flux)) x$flux$daily else NULL,
    hourly = if (!is.null(x$flux)) x$flux$hourly else NULL,
    anchors = if (!is.null(x$zero_flow)) x$zero_flow$anchors else NULL,
    fits = if (!is.null(x$calibration)) x$calibration$fits else NULL,
    position = if (!is.null(x$checks)) x$checks$sensor_position else NULL,
    NULL
  )
}

#' Prepare a data frame for CSV export preserving site wall-clock times
#'
#' @param df A data frame or tibble.
#' @keywords internal
#' @noRd
export_format_csv_df <- function(df) {
  out <- as.data.frame(df, stringsAsFactors = FALSE)
  for (col in names(out)) {
    if (inherits(out[[col]], "POSIXt")) {
      out[[col]] <- format(out[[col]], "%Y-%m-%d %H:%M:%S")
    }
  }
  out
}

#' Export and review module UI
#'
#' @param id Module namespace identifier.
#' @keywords internal
#' @noRd
mod_export_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::fluidRow(
      shiny::column(
        6,
        shinydashboard::box(
          width = NULL,
          title = "Analysis",
          status = "info",
          solidHeader = TRUE,
          shiny::verbatimTextOutput(ns("summary"))
        )
      ),
      shiny::column(
        6,
        shinydashboard::box(
          width = NULL,
          title = "Data",
          status = "primary",
          solidHeader = TRUE,
          shiny::selectInput(
            ns("table"),
            "Table",
            choices = c(
              "Velocity" = "velocity",
              "Sap flux density" = "density",
              "Whole-tree flow" = "tree",
              "Daily totals" = "daily",
              "Hourly totals" = "hourly",
              "Zero-flow anchors" = "anchors",
              "Calibration fits" = "fits",
              "Sensor position check" = "position"
            ),
            selected = "velocity"
          ),
          shiny::uiOutput(ns("table_info")),
          shiny::downloadButton(ns("download_csv"), "Download CSV"),
          shiny::tags$hr(),
          help_text(
            "Save the full analysis object so it can be read back in R with readRDS() and continued with sapfluxr."
          ),
          shiny::downloadButton(
            ns("download_rds"),
            "Download the analysis object (.rds)"
          )
        )
      )
    ),
    shiny::fluidRow(
      shinydashboard::box(
        width = 12,
        title = "Steps applied",
        status = "info",
        solidHeader = TRUE,
        DT::DTOutput(ns("steps_table"))
      )
    ),
    shiny::fluidRow(
      shinydashboard::box(
        width = 12,
        title = "Reproducible script",
        status = "info",
        solidHeader = TRUE,
        help_text(
          "This script repeats the analysis from your data files. It is written from the analysis history, so it always matches what was run."
        ),
        shiny::selectizeInput(
          ns("plots"),
          label_help("Plots", paste(
            "Press Recreate in R under a plot to add the sapfluxr command that draws",
            "it to the end of the script. Remove a plot with its x. The commands draw",
            "the plots from the finished analysis as ggplot2 plots, with the",
            "methods, sensors, stages, time window and elements chosen when the",
            "button was pressed. The ggplot2 version is static: zoom it with the",
            "time window, and save it with ggplot2::ggsave()."
          )),
          choices = NULL, multiple = TRUE, width = "100%",
          options = list(
            plugins = list("remove_button"),
            placeholder = "None yet: press Recreate in R under a plot",
            create = FALSE
          )
        ),
        shiny::downloadButton(
          ns("download_script"),
          "Download script and settings (.zip)"
        ),
        shiny::tags$br(),
        shiny::tags$br(),
        shiny::verbatimTextOutput(ns("script_text"))
      )
    )
  )
}

#' Export and review module server
#'
#' @param id Module namespace identifier.
#' @param project ReactiveVal holding the current sapflow object or NULL.
#' @param status Reactive returning pipeline_status(x) or NULL.
#' @keywords internal
#' @noRd
mod_export_server <- function(id, project, status) {
  shiny::moduleServer(id, function(input, output, session) {
    output$summary <- shiny::renderText({
      x <- project()
      shiny::validate(
        shiny::need(!is.null(x), "Load the heat pulse data and choose the probe first.")
      )
      paste(utils::capture.output(print(x)), collapse = "\n")
    })

    output$steps_table <- DT::renderDT({
      x <- project()
      shiny::validate(
        shiny::need(!is.null(x), "Load the heat pulse data and choose the probe first.")
      )
      st <- sapfluxr::steps(x)
      # Settings written by the app live in the session folder; show their names.
      st$arguments <- gsub(paste0(session_dir(session), "/"), "", st$arguments, fixed = TRUE)
      app_table(st)
    })

    # Plot commands added with "Recreate in R": one item each, removed with
    # its x.
    plot_store <- plot_script_store(session)
    shiny::observe({
      commands <- plot_store()
      ids <- vapply(commands, function(e) as.character(e$id), character(1))
      labels <- vapply(commands, function(e) e$label, character(1))
      shiny::updateSelectizeInput(session, "plots", choices = stats::setNames(ids, labels),
                                  selected = ids)
    })
    shiny::observeEvent(input$plots, {
      commands <- plot_store()
      ids <- vapply(commands, function(e) as.character(e$id), character(1))
      keep <- ids %in% (input$plots %||% character(0))
      if (!all(keep)) plot_store(commands[keep])
    }, ignoreNULL = FALSE, ignoreInit = TRUE)
    plot_lines <- shiny::reactive(plot_script_lines(plot_store()))

    output$script_text <- shiny::renderText({
      x <- project()
      shiny::validate(
        shiny::need(!is.null(x), "Load the heat pulse data and choose the probe first.")
      )
      paste(app_script(x, plots = plot_lines()), collapse = "\n")
    })

    output$table_info <- shiny::renderUI({
      x <- project()
      shiny::validate(
        shiny::need(!is.null(x), "Load the heat pulse data and choose the probe first.")
      )
      tbl <- export_get_table(x, input$table)
      shiny::validate(
        shiny::need(is.data.frame(tbl), "This table is not available yet.")
      )
      n <- nrow(tbl)
      row_word <- if (n == 1L) "row" else "rows"
      help_text(paste0(format(n, big.mark = ","), " ", row_word, " available."))
    })

    output$download_script <- shiny::downloadHandler(
      filename = function() {
        x <- project()
        tree_id <- if (!is.null(x) && !is.null(x$tree)) x$tree$tree_id else NULL
        paste0(make_file_stem(tree_id), "_sapfluxr_script.zip")
      },
      content = function(file) {
        x <- project()
        shiny::req(x)
        write_script_zip(x, file, plots = plot_lines())
      }
    )

    output$download_csv <- shiny::downloadHandler(
      filename = function() {
        x <- project()
        tree_id <- if (!is.null(x) && !is.null(x$tree)) x$tree$tree_id else NULL
        paste0(make_file_stem(tree_id), "_", input$table, ".csv")
      },
      content = function(file) {
        x <- project()
        shiny::req(x)
        tbl <- export_get_table(x, input$table)
        shiny::req(is.data.frame(tbl))
        utils::write.csv(export_format_csv_df(tbl), file, row.names = FALSE)
      }
    )

    output$download_rds <- shiny::downloadHandler(
      filename = function() {
        x <- project()
        tree_id <- if (!is.null(x) && !is.null(x$tree)) x$tree$tree_id else NULL
        paste0(make_file_stem(tree_id), "_sapflow.rds")
      },
      content = function(file) {
        x <- project()
        shiny::req(x)
        saveRDS(x, file)
      }
    )
  })
}
