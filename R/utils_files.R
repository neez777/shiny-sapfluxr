# Files: uploaded data names, the session folder for YAML settings, and the
# script export.

#' Folder for files written during this session
#'
#' The wood and probe files loaded in the app are copied here, and settings
#' entered by hand are written here as YAML, so the exported script can read
#' them from files of the same name.
#'
#' @param session Shiny session.
#' @return Path with forward slashes; the folder exists.
#' @keywords internal
#' @noRd
session_dir <- function(session = shiny::getDefaultReactiveDomain()) {
  token <- if (is.null(session)) "test" else session$token
  path <- file.path(tempdir(), paste0("sapfluxr_app_", token))
  dir.create(path, showWarnings = FALSE, recursive = TRUE)
  normalizePath(path, winslash = "/", mustWork = TRUE)
}

#' Keep uploaded files under their own names
#'
#' Shiny saves uploads as `0.bin`, `1.bin`, ... Each upload is copied into a
#' folder of its own under its original name, so the readers see the real
#' names: the parts of a split file are recognised, and the file's name is
#' what the imported data record.
#'
#' @param files The value of a `fileInput()`: a data frame with `name` and
#'   `datapath`.
#' @param session Shiny session.
#' @return Paths of the copies, in the order of `files`.
#' @keywords internal
#' @noRd
stage_uploads <- function(files, session = shiny::getDefaultReactiveDomain()) {
  dir <- tempfile("upload_", tmpdir = session_dir(session))
  dir.create(dir)
  dest <- file.path(dir, basename(files$name))
  ok <- file.copy(files$datapath, dest, overwrite = TRUE)
  if (!all(ok)) stop("Could not prepare the uploaded file(s) for reading.", call. = FALSE)
  normalizePath(dest, winslash = "/", mustWork = TRUE)
}

#' Is a file name one part of a split file?
#'
#' Names such as `SFM1B70P_part2.bin`, as `sapfluxr::find_file_parts()`
#' recognises them.
#'
#' @param name File name(s).
#' @return Logical vector.
#' @keywords internal
#' @noRd
is_file_part <- function(name) {
  grepl("^.+[_ .-]part[_ -]?[0-9]+(\\.[A-Za-z0-9]+)*$", basename(name),
        ignore.case = TRUE, perl = TRUE)
}

#' Replace the file path in an imported table's recorded call
#'
#' Readers record the call that re-reads the file. For an upload, that path is
#' a temporary copy, so the original file name (or a `system.file()` call for
#' the example data) is put in its place.
#'
#' @param data Result of a sapfluxr reader: a table, a heat pulse data object,
#'   or a named list of tables (several units in one file).
#' @param file A file name, or a language object such as
#'   `quote(system.file("extdata", "x.txt", package = "sapfluxr"))`.
#' @return `data` with the `file` argument of its `sapfluxr_call` replaced.
#' @keywords internal
#' @noRd
set_source_name <- function(data, file) {
  if (is.null(data)) return(NULL)
  if (is.list(data) && !is.data.frame(data) && !inherits(data, "heat_pulse_data")) {
    out <- lapply(data, set_source_name, file = file)
    attributes(out) <- attributes(data)
    return(out)
  }
  call <- attr(data, "sapfluxr_call")
  if (!is.call(call)) return(data)
  call$file <- file
  attr(data, "sapfluxr_call") <- call
  data
}

#' Recorded name of an example file in sapfluxr
#'
#' @param name File name in `sapfluxr/inst/extdata`.
#' @return A `system.file()` call.
#' @keywords internal
#' @noRd
example_file_call <- function(name) {
  bquote(system.file("extdata", .(name), package = "sapfluxr"))
}

#' Path of an example file in sapfluxr
#'
#' @param name File name in `sapfluxr/inst/extdata`.
#' @return Path.
#' @keywords internal
#' @noRd
example_file_path <- function(name) {
  path <- system.file("extdata", name, package = "sapfluxr")
  if (!nzchar(path)) stop("The sapfluxr example file '", name, "' was not found.", call. = FALSE)
  path
}

#' Combine dendrometer and soil moisture tables into one series table
#'
#' The recorded calls are combined too, so the exported script rebuilds the
#' table: with `rbind()` when the tables share the standard series columns,
#' or with `dplyr::bind_rows()` when one carries more (a dendrometer record
#' cleaned by `sapfluxr::clean_dendro()`), which fills the others' missing
#' columns with `NA`.
#'
#' @param parts List of series tables, some possibly `NULL`.
#' @return One table, or `NULL` when there is none.
#' @keywords internal
#' @noRd
combine_series <- function(parts) {
  parts <- Filter(Negate(is.null), parts)
  if (length(parts) == 0) return(NULL)
  if (length(parts) == 1) return(parts[[1]])
  calls <- lapply(parts, attr, "sapfluxr_call")
  standard <- c("datetime", "series", "variable", "value", "unit")
  extra <- setdiff(unique(unlist(lapply(parts, names))), standard)
  columns <- c(standard, extra)
  tables <- lapply(parts, function(p) {
    p <- as.data.frame(p)
    for (col in setdiff(columns, names(p))) {
      has_col <- which(vapply(parts, function(q) col %in% names(q), logical(1)))[1]
      template <- parts[[has_col]][[col]]
      p[[col]] <- template[NA_integer_][rep(1L, nrow(p))]
    }
    p <- p[columns]
    attr(p, "sapfluxr_call") <- NULL
    p
  })
  out <- do.call(rbind, tables)
  if (all(vapply(calls, is.language, logical(1)))) {
    attr(out, "sapfluxr_call") <- if (length(extra) == 0L) {
      as.call(c(list(as.name("rbind")), lapply(calls, function(cl) call("[", cl, standard))))
    } else {
      as.call(c(list(quote(dplyr::bind_rows)), calls))
    }
  }
  out
}

#' The analysis script with session paths made relative
#'
#' The analysis settings the script reads are written to the session folder
#' (`script_settings_name()`), so the zip carries them with the script.
#'
#' @param x A `sapflow` object.
#' @param dir The session folder.
#' @param plots Lines of the Plots section (`plot_script_lines()`), added at
#'   the end.
#' @return Character vector of script lines.
#' @keywords internal
#' @noRd
app_script <- function(x, dir = session_dir(), plots = character(0)) {
  settings <- file.path(dir, script_settings_name(x))
  lines <- unclass(sapfluxr::write_script(x, settings_file = settings))
  lines <- gsub(paste0(dir, "/"), "", lines, fixed = TRUE)
  c(lines[1:2],
    "# Exported from the sapfluxr app. Put the data files and any settings files",
    "# from the download in the working directory before running it.",
    lines[-(1:2)],
    plots)
}

#' File name of the analysis settings written for the script
#'
#' @param x A `sapflow` object.
#' @return File name, from the tree name.
#' @keywords internal
#' @noRd
script_settings_name <- function(x) {
  paste0(make_file_stem(x$tree$tree_id), "_settings.yaml")
}

#' Settings files the script refers to
#'
#' @param x A `sapflow` object.
#' @param dir The session folder.
#' @return Paths of the files in the session folder named in the script: the
#'   probe and wood files, the analysis settings and any wound coefficient
#'   file. Uploaded data files are in folders of their own.
#' @keywords internal
#' @noRd
script_settings_files <- function(x, dir = session_dir()) {
  script <- paste(app_script(x, dir), collapse = "\n")
  files <- list.files(dir, pattern = "\\.(ya?ml|csv)$", full.names = TRUE,
                      ignore.case = TRUE)
  files[vapply(basename(files), function(f) grepl(f, script, fixed = TRUE), logical(1))]
}

#' Write the script and its settings files into a zip
#'
#' @param x A `sapflow` object.
#' @param zipfile Output path.
#' @param dir The session folder.
#' @param plots Lines of the Plots section, added to the script.
#' @return `zipfile`, invisibly.
#' @keywords internal
#' @noRd
write_script_zip <- function(x, zipfile, dir = session_dir(), plots = character(0)) {
  staging <- tempfile("sapfluxr_script_")
  dir.create(staging)
  on.exit(unlink(staging, recursive = TRUE), add = TRUE)

  script_name <- paste0(make_file_stem(x$tree$tree_id), "_analysis.R")
  writeLines(app_script(x, dir, plots), file.path(staging, script_name))
  settings <- script_settings_files(x, dir)
  if (length(settings) > 0) file.copy(settings, staging)

  data_files <- script_data_files(x)
  readme <- c(
    paste0("sapfluxr analysis of tree ", x$tree$tree_id),
    "",
    paste0("Run ", script_name, " in R with this folder as the working directory."),
    if (length(data_files) > 0) {
      c("It reads these data files, which must be placed here too:",
        paste0("  ", data_files))
    },
    if (length(settings) > 0) {
      c("Settings files included:", paste0("  ", basename(settings)))
    }
  )
  writeLines(readme, file.path(staging, "README.txt"))
  zip::zipr(zipfile, list.files(staging, full.names = TRUE))
  invisible(zipfile)
}

#' Data files read by the script (not the shipped examples)
#'
#' @param x A `sapflow` object.
#' @return Character vector of file names.
#' @keywords internal
#' @noRd
script_data_files <- function(x) {
  inputs <- x$history[[1]]$inputs %||% list()
  files <- unlist(lapply(inputs, function(call) {
    found <- character()
    walk <- function(e) {
      if (!is.call(e)) return()
      if (!is.null(names(e)) && "file" %in% names(e) && is.character(e$file)) {
        found <<- c(found, e$file)
      }
      for (part in as.list(e)[-1]) walk(part)
    }
    walk(call)
    found
  }))
  unique(basename(files))
}

#' A safe file name stem
#'
#' @param text Text such as a tree id.
#' @return Text with only letters, digits, `_` and `-`.
#' @keywords internal
#' @noRd
make_file_stem <- function(text) {
  stem <- gsub("[^A-Za-z0-9_-]+", "_", text %||% "tree")
  if (!nzchar(stem)) "tree" else stem
}
