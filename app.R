# Launch the sapfluxr app from this folder (for example with RStudio's
# Run App button, or shiny::runApp()). The app is an R package: this loads it
# from source, so nothing needs installing apart from its dependencies.
#
# The rebuilt app needs the rebuilt sapfluxr (0.9.3.9000 or later). If the
# installed sapfluxr is older and the sapfluxr source sits next to this
# folder, that source is loaded instead, leaving the installed copy alone.
options(shiny.autoload.r = FALSE)

local({
  needed <- "0.9.3.9000"
  have <- if (isNamespaceLoaded("sapfluxr")) {
    getNamespaceVersion("sapfluxr")
  } else {
    tryCatch(as.character(utils::packageVersion("sapfluxr")), error = function(e) "0")
  }
  if (utils::compareVersion(have, needed) < 0) {
    source_dir <- file.path("..", "sapfluxr")
    if (!dir.exists(source_dir)) {
      stop("This app needs sapfluxr ", needed, " or later; version ", have,
           " is installed.", call. = FALSE)
    }
    pkgload::load_all(source_dir, export_all = FALSE, helpers = FALSE, quiet = TRUE)
  }
})

pkgload::load_all(".", export_all = FALSE, helpers = FALSE, quiet = TRUE)
shinysapfluxr::run_app()

