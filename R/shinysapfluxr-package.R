#' @keywords internal
"_PACKAGE"

# Column names used inside ggplot2::aes() in the app's own plots.
utils::globalVariables(c("primary", "secondary", "residual", "fitted", "x", "y",
                         "x_start", "x_end", "y_pos", "xmin", "xmax", "ymin", "ymax",
                         "sensor", "layer", "grp",
                         "hour", "value", "date", "source", "completeness", "datetime",
                         "wound_mm"))
