# ---------------------------------------------------------------------------
# P10 - the development log (S4a-07).
#
# One line per event: ISO-8601 time, level, module, message and (for failures)
# an error class. The log goes to stderr, which is what a shinyapps.io log
# captures, so nothing is written into the app directory at run time.
#
# Policy: a log line never carries a cell value, a full column list, the user's
# matrix or the uploaded file name. log_frame_summary() reports dimensions plus
# at most three column names; log_file_summary() reports the extension and a
# byte count (P11). The uploaded matrix is the one thing S4a-07 forbids, so the
# summarisers are the only sanctioned way to describe a table in a log line, and
# the tests pin it.
# ---------------------------------------------------------------------------

app_log_levels <- c("info", "warn", "error")

# "2026-11-15T19:02:03+0800" - sortable, timezone-explicit, no locale month names.
log_stamp <- function(time = Sys.time()) {
  format(as.POSIXct(time), "%Y-%m-%dT%H:%M:%S%z")
}

# Writes one line and returns it invisibly so a test can assert the exact text.
app_log <- function(level = c("info", "warn", "error"), module, message,
                    error_class = NA_character_, time = Sys.time()) {
  level <- match.arg(level)
  module <- as.character(module)[1]
  line <- sprintf(
    "%s [%s] %s: %s%s",
    log_stamp(time), toupper(level), module, as.character(message)[1],
    if (is.null(error_class) || is.na(error_class) || !nzchar(as.character(error_class))) {
      ""
    } else {
      sprintf(" (error_class=%s)", as.character(error_class)[1])
    }
  )
  message(line)
  invisible(line)
}

# A safe description of a data frame: rows, columns, and three column names.
# Never a value, never the whole schema (a 20,531-column profile would flood the
# log). NULL is "no table"; anything else is described by its class only.
log_frame_summary <- function(df) {
  if (is.null(df)) return("no table")
  if (!is.data.frame(df)) return(paste0("a ", class(df)[1], " object"))
  cols <- names(df)
  sprintf(
    "%d row(s) x %d column(s)%s",
    nrow(df), length(cols),
    if (length(cols)) {
      sprintf(" (first columns: %s%s)", paste(utils::head(cols, 3), collapse = ", "),
              if (length(cols) > 3) ", ..." else "")
    } else {
      ""
    }
  )
}

# A safe description of an uploaded file: its extension and its size only.
# P11: the base name is deliberately NOT logged. An upload name is user input
# and can itself carry personal or patient-identifying text; the support value
# of a log line comes from the size and the extension, not from the name.
log_file_summary <- function(name, size = NA) {
  ext <- if (is.null(name) || !length(name) || is.na(name) || !nzchar(as.character(name)[1])) {
    ""
  } else {
    tools::file_ext(as.character(name)[1])
  }
  label <- if (nzchar(ext)) paste0("a .", tolower(ext), " upload") else "an unnamed upload"
  if (is.null(size) || !length(size) || is.na(size)) return(label)
  sprintf("%s (%s)", label, format_bytes(as.numeric(size)))
}
