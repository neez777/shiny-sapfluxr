# Build the app guide (vignettes/articles/app-guide.Rmd) into the copy that
# ships with the app, inst/app/www/guide.html, a single self-contained page
# opened from the app's "User guide" link. pkgdown builds the same article for
# the package website.
#
# Usage, from the shiny-sapfluxr folder, after tools/guide_screenshots.R:
#   Rscript tools/build_guide.R

out <- rmarkdown::render(
  file.path("vignettes", "articles", "app-guide.Rmd"),
  output_format = rmarkdown::html_document(toc = TRUE, toc_float = TRUE,
                                           self_contained = TRUE),
  output_file = "guide.html",
  output_dir = file.path("inst", "app", "www"),
  quiet = TRUE
)
unlink(file.path("vignettes", "articles", c("app-guide_files", "app-guide.knit.md")),
       recursive = TRUE)
message("Wrote ", out, " (", round(file.size(out) / 1024), " KB)")
