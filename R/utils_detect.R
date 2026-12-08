# Detect whether a heat pulse file holds raw temperature traces or velocities.

#' Detect whether a heat pulse file holds raw temperature traces or velocities
#'
#' Inspects a file's header bytes and, if needed, the time spacing between
#' timestamped rows to tell raw heat-pulse temperature traces (`"pulses"`)
#' from logger-calculated velocities (`"velocity"`).
#'
#' @param path Path to the file to inspect.
#' @return Named list with `kind` (`"pulses"`, `"velocity"`, or
#'   `NA_character_`), `reason` (a plain sentence explaining the decision), and
#'   `interval_s` (median step in seconds between consecutive timestamps, or
#'   `NA_real_` when not measured).
#' @keywords internal
#' @noRd
detect_heat_pulse_kind <- function(path) {
  fallback <- list(
    kind = NA_character_,
    reason = paste(
      "Could not tell from the file whether it holds raw temperature traces",
      "or logger velocities. Choose one below."
    ),
    interval_s = NA_real_
  )

  if (is.null(path) || !is.character(path) || length(path) != 1L ||
      is.na(path) || !file.exists(path)) {
    return(fallback)
  }

  tryCatch({
    # gzfile() reads compressed and plain files alike.
    con <- gzfile(path, "rb")
    raw_bytes <- tryCatch(readBin(con, what = "raw", n = 4000L), finally = close(con))

    # SFM binary files (Sap Flow Tool .bin) start with a fixed token.
    sfm_tokens <- list(as.raw(c(0xFF, 0xEF, 0xCD, 0xAB)), as.raw(c(0xFF, 0xAA, 0xFE, 0xCD)))
    if (length(raw_bytes) >= 4L &&
        any(vapply(sfm_tokens, function(tk) all(raw_bytes[1:4] == tk), logical(1)))) {
      return(list(
        kind = "pulses",
        reason = "ICT SFM binary file (Sap Flow Tool .bin) of raw temperature traces.",
        interval_s = NA_real_
      ))
    }

    raw_bytes <- raw_bytes[raw_bytes != as.raw(0L)]
    head_text <- rawToChar(raw_bytes)

    if (grepl("#SFM_R", head_text, fixed = TRUE, useBytes = TRUE)) {
      return(list(
        kind = "velocity",
        reason = "ICT SFM1 logger export: velocities calculated by the logger, one row per pulse.",
        interval_s = NA_real_
      ))
    }

    head_no_bom <- sub("^\xef\xbb\xbf", "", head_text, useBytes = TRUE)
    trimmed <- sub("^[ \t\r\n]+", "", head_no_bom, useBytes = TRUE)
    if (grepl("^(\\[|\\{)", trimmed, useBytes = TRUE) &&
        (grepl('"do"', trimmed, fixed = TRUE, useBytes = TRUE) ||
         grepl('"Rdg"', trimmed, fixed = TRUE, useBytes = TRUE))) {
      return(list(
        kind = "pulses",
        reason = "ICT logger file of raw temperature traces.",
        interval_s = NA_real_
      ))
    }

    head_ascii <- iconv(head_no_bom, from = "latin1", to = "ASCII", sub = "")
    first_lines <- if (!is.na(head_ascii) && nzchar(head_ascii)) {
      strsplit(head_ascii, "\r\n|\n|\r")[[1L]]
    } else {
      character()
    }
    first_five <- first_lines[seq_len(min(5L, length(first_lines)))]
    is_sft <- (length(first_five) >= 1L &&
                 grepl("Exported from Sap Flow Tool", first_five[1L], ignore.case = TRUE)) ||
      any(grepl("OuterDownstream", first_five, fixed = TRUE) &
            grepl("InnerUpstream", first_five, fixed = TRUE))
    if (is_sft) {
      return(list(
        kind = "pulses",
        reason = "Sap Flow Tool export of raw temperature traces.",
        interval_s = NA_real_
      ))
    }

    lines <- readLines(path, n = 3000L, warn = FALSE, encoding = "latin1")
    lines <- iconv(lines, from = "latin1", to = "ASCII", sub = "")
    lines <- lines[!is.na(lines)]
    clean_lines <- gsub('"', "", lines, fixed = TRUE)

    pattern <- paste0(
      "(?<!\\d)",
      "(?:\\d{4}([-/.])\\d{1,2}\\1\\d{1,2}|",
      "\\d{1,2}([-/.])\\d{1,2}\\2(?:\\d{4}|\\d{2}))",
      "[ \tT,]+",
      "\\d{1,2}:\\d{2}(?::\\d{2}(?:\\.\\d+)?)?",
      "(?!\\d)"
    )
    matches <- regexpr(pattern, clean_lines, perl = TRUE)
    matched <- regmatches(clean_lines, matches)
    if (length(matched) < 10L) {
      return(fallback)
    }

    norm <- sub("[ \tT,]+", " ", matched)
    parts <- strsplit(norm, " ", fixed = TRUE)
    dates <- gsub("[/.]", "-", vapply(parts, `[`, character(1L), 1L))
    times_str <- vapply(parts, `[`, character(1L), 2L)
    norm <- paste(dates, times_str)

    parsed <- parse_sample_times(norm)
    if (sum(!is.na(parsed)) < 10L) {
      return(fallback)
    }

    diffs <- diff(as.numeric(parsed))
    diffs <- diffs[is.finite(diffs) & diffs > 0]
    if (length(diffs) == 0L) {
      return(fallback)
    }

    med <- stats::median(diffs)
    if (med <= 10) {
      return(list(
        kind = "pulses",
        reason = sprintf(
          "Readings are %s apart, as in raw temperature traces (fast readings around each heat pulse).",
          format_interval(med)
        ),
        interval_s = med
      ))
    }
    if (med >= 120) {
      return(list(
        kind = "velocity",
        reason = sprintf(
          "Rows are %s apart, as in velocities calculated by a logger (one row per pulse).",
          format_interval(med)
        ),
        interval_s = med
      ))
    }

    list(
      kind = NA_character_,
      reason = sprintf(
        "Rows are %s apart, so it is unclear whether the file holds raw temperature traces or logger velocities. Choose one below.",
        format_interval(med)
      ),
      interval_s = med
    )
  }, error = function(e) {
    list(
      kind = NA_character_,
      reason = paste(
        "Could not read the file to tell whether it holds raw temperature traces",
        "or logger velocities. Choose one below."
      ),
      interval_s = NA_real_
    )
  })
}

#' Parse normalised sample timestamps using common logger formats
#'
#' Tries standard date-time formats in order and returns the first result that
#' parses at least 90% of `x` into plausible timestamps.
#'
#' @param x Character vector of normalised `"date time"` strings with `"-"`
#'   date separators and a single space before the time.
#' @return A `POSIXct` vector in UTC, or an empty `POSIXct` vector when no
#'   format succeeds.
#' @keywords internal
#' @noRd
parse_sample_times <- function(x) {
  empty <- as.POSIXct(character(), tz = "UTC")
  if (length(x) == 0L) return(empty)

  formats <- c(
    "%Y-%m-%d %H:%M:%OS",
    "%d-%m-%Y %H:%M:%OS",
    "%m-%d-%Y %H:%M:%OS",
    "%d-%m-%y %H:%M:%OS",
    "%Y-%m-%d %H:%M",
    "%d-%m-%Y %H:%M"
  )
  min_time <- as.POSIXct("1900-01-01 00:00:00", tz = "UTC")
  max_time <- as.POSIXct("2199-12-31 23:59:59", tz = "UTC")

  for (fmt in formats) {
    parsed <- suppressWarnings(as.POSIXct(x, format = fmt, tz = "UTC"))
    out_of_range <- !is.na(parsed) & (parsed < min_time | parsed > max_time)
    if (any(out_of_range)) {
      parsed[out_of_range] <- NA
    }
    if (mean(!is.na(parsed)) >= 0.9) {
      return(parsed)
    }
  }

  empty
}

#' Format a time interval in seconds for plain-language display
#'
#' Formats intervals below 1 s to two significant figures, below 60 s in
#' seconds, below 3600 s in minutes, and otherwise in hours.
#'
#' @param secs Numeric scalar interval in seconds.
#' @return Character scalar such as `"0.33 s"`, `"10 s"`, `"15 min"`, or
#'   `"1.5 h"`.
#' @keywords internal
#' @noRd
format_interval <- function(secs) {
  if (is.null(secs) || length(secs) == 0L || is.na(secs) || !is.finite(secs)) {
    return(NA_character_)
  }

  fmt_num <- function(val) {
    rounded <- round(val, 1L)
    if (abs(rounded - round(rounded)) < 1e-9) {
      sprintf("%.0f", rounded)
    } else {
      sprintf("%.1f", rounded)
    }
  }

  if (secs < 1) {
    return(paste0(format(signif(secs, 2L), trim = TRUE, scientific = FALSE), " s"))
  }
  if (secs < 60) {
    return(paste0(fmt_num(secs), " s"))
  }
  if (secs < 3600) {
    return(paste0(fmt_num(secs / 60), " min"))
  }
  paste0(fmt_num(secs / 3600), " h")
}
