# ---------------------------------------------------------------------------
# P10 - upload guard (S4a-02).
#
# Two layers, as the rubric asks: the browser's accept="text/csv,.csv" filters
# the picker (an extension is a hint, not a check), and the server then checks
# the byte size, reads the file and reports a plain-language reason when the
# read fails. The size limit is enforced here *and* transported through
# shiny.maxRequestSize, which is set higher so an over-limit file reaches this
# function and gets the app's own sentence instead of Shiny's generic error.
#
# Nothing here writes the uploaded file anywhere; it is read, summarised for the
# log and discarded with the session.
# ---------------------------------------------------------------------------

# The app's own limit (S4a-02). It is deliberately below shiny.maxRequestSize
# (64 MB), so a 33 MB upload is refused with the sentence below rather than by
# the transport layer with an unhelpful message.
upload_limit_bytes <- function() 32 * 1024^2

upload_limit_label <- function() format_bytes(upload_limit_bytes())

upload_transport_limit_bytes <- function() {
  as.numeric(getOption("shiny.maxRequestSize", 64 * 1024^2))
}

upload_allowed_extensions <- function() c("csv", "txt")

# Returns list(ok, type, message, fix, warning). `ok = FALSE` is a refusal the
# page shows instead of reading the file; `warning` is a note on an accepted
# file (a non-CSV extension is allowed when the content parses, because the
# content is what matters - the extension is only the first layer).
upload_file_check <- function(info) {
  if (is.null(info) || !length(info$datapath) || is.null(info$name)) {
    return(list(
      ok = FALSE, type = "no-file",
      message = "No file is selected.",
      fix = "Choose a CSV file, or press Load example to try a known-good file.",
      warning = NULL
    ))
  }
  name <- basename(as.character(info$name)[1])
  size <- suppressWarnings(as.numeric(info$size)[1])
  limit <- upload_limit_bytes()

  if (!is.na(size) && size > limit) {
    return(list(
      ok = FALSE, type = "too-large",
      message = sprintf(
        "%s is %s; this app accepts at most %s per upload.",
        name, format_bytes(size), upload_limit_label()
      ),
      fix = paste0(
        "Split the file into smaller batches (for example one class at a time), ",
        "or score the rows with a local copy of the model. The complete 801-row ",
        "matrix is already downloadable from the Downloads page."
      ),
      warning = NULL
    ))
  }
  if (!is.na(size) && size <= 0) {
    return(list(
      ok = FALSE, type = "empty-file",
      message = sprintf("%s is 0 bytes, so there is nothing to read.", name),
      fix = "Save the table again as comma-separated CSV and re-select it.",
      warning = NULL
    ))
  }

  ext <- tolower(tools::file_ext(name))
  warning <- NULL
  if (nzchar(ext) && !ext %in% upload_allowed_extensions()) {
    warning <- sprintf(
      "The extension .%s is not .csv; the content is parsed anyway (comma-separated text is what matters).",
      ext
    )
  }
  list(ok = TRUE, type = "ok", message = NULL, fix = NULL, warning = warning)
}

# Reads the uploaded file through the one CSV reader (fread first, read.csv as
# the fallback) and turns every failure into a located, actionable sentence.
# Returns list(ok, df, type, message, fix, warning).
read_upload_csv <- function(path, name = NULL, module = "upload") {
  name <- if (is.null(name) || !length(name) || is.na(name[1])) basename(path) else name
  label <- log_file_summary(name, file.size(path))
  if (!file.exists(path)) {
    problem <- list(
      ok = FALSE, type = "missing-file",
      message = "The temporary upload file disappeared before it could be read.",
      fix = "Select the file again."
    )
    app_log("error", module, sprintf("%s: %s", label, problem$message), error_class = problem$type)
    return(problem)
  }
  if (file.size(path) == 0) {
    problem <- list(
      ok = FALSE, type = "empty-file",
      message = "The file is 0 bytes.",
      fix = "Save the table again as comma-separated CSV and re-select it."
    )
    app_log("error", module, sprintf("%s: %s", label, problem$message), error_class = problem$type)
    return(problem)
  }

  df <- tryCatch(
    read_input_csv(path),
    error = function(e) e
  )
  if (inherits(df, "error")) {
    problem <- list(
      ok = FALSE, type = "unreadable",
      message = paste0("The file could not be read as comma-separated values: ", conditionMessage(df)),
      fix = paste(
        "Save it as CSV (comma delimiter, UTF-8), not as an Excel workbook,",
        "a semicolon-separated file or a zipped archive."
      )
    )
    app_log("error", module, sprintf("%s: %s", label, problem$message), error_class = problem$type)
    return(problem)
  }
  if (!is.data.frame(df) || ncol(df) == 0L) {
    problem <- list(
      ok = FALSE, type = "no-columns",
      message = "The file parsed but has no columns.",
      fix = "Check the header line; the first line must name the columns."
    )
    app_log("error", module, sprintf("%s: %s", label, problem$message), error_class = problem$type)
    return(problem)
  }
  if (ncol(df) == 1L && !nzchar(names(df)[1]) && nrow(df) > 0L) {
    problem <- list(
      ok = FALSE, type = "no-delimiter",
      message = "The file parses as one unnamed column, so the delimiter is probably not a comma.",
      fix = "Save the table as comma-separated CSV and re-select it."
    )
    app_log("error", module, sprintf("%s: %s", label, problem$message), error_class = problem$type)
    return(problem)
  }

  app_log("info", module, sprintf("%s: read %s", label, log_frame_summary(df)))
  list(
    ok = TRUE, df = df, type = "ok",
    message = NULL, fix = NULL,
    warning = if (nrow(df) == 0L) {
      "The file has a header but no data rows; the schema check will refuse it as empty."
    } else {
      NULL
    }
  )
}

# The one-line form shown in a status strip: what happened, then what to do.
upload_problem_text <- function(problem) {
  if (is.null(problem) || isTRUE(problem$ok)) return(NULL)
  paste0(problem$message, " ", problem$fix)
}
