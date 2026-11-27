# ---------------------------------------------------------------------------
# Input validation shared by the prediction routes.
#
# The file is the single place that decides whether input is acceptable. P9
# added the located `issues` table (severity, type, columns, rows, samples) and
# `rows_scored`/`rows_total`, which the result card and the validation report
# read. P10 extends the same validators to the remaining robustness scenarios;
# keep the wording and the locations together when editing a message.
# ---------------------------------------------------------------------------

# ---- located issues (P9) ---------------------------------------------------
# Every finding carries where it is: the columns and the row numbers (plus the
# sample ids when the file has a sample_id column). The result card's
# validation report (S3c-04) and the downloadable report (S3d-02) are built
# from this table, so "missing/extra/duplicate/non-numeric/NA/Inf/out-of-range"
# is never a sentence without a location.
new_issue <- function(severity, type, detail, columns = character(0),
                      rows = integer(0), samples = character(0)) {
  data.frame(
    severity = severity,
    type = type,
    columns = paste(columns, collapse = ", "),
    rows = paste(sort(unique(as.integer(rows))), collapse = ", "),
    samples = paste(unique(as.character(samples)), collapse = ", "),
    detail = detail,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

issues_frame <- function(...) {
  parts <- Filter(function(x) is.data.frame(x) && nrow(x) > 0L, list(...))
  if (!length(parts)) {
    return(data.frame(
      severity = character(0), type = character(0), columns = character(0),
      rows = character(0), samples = character(0), detail = character(0),
      stringsAsFactors = FALSE, check.names = FALSE
    ))
  }
  out <- do.call(rbind, parts)
  rownames(out) <- NULL
  out
}

# "columns gene_3, gene_7; rows 2, 5; samples sample_4, sample_6"
place_text <- function(columns = character(0), rows = integer(0),
                       samples = character(0), limit = 5L) {
  bits <- character(0)
  if (length(columns)) {
    bits <- c(bits, paste0(
      if (length(columns) == 1L) "column " else "columns ",
      paste(utils::head(columns, limit), collapse = ", "),
      if (length(columns) > limit) " ..." else ""
    ))
  }
  rows <- sort(unique(as.integer(rows)))
  if (length(rows)) {
    bits <- c(bits, paste0(
      if (length(rows) == 1L) "row " else "rows ",
      paste(utils::head(rows, limit), collapse = ", "),
      if (length(rows) > limit) " ..." else ""
    ))
  }
  samples <- unique(as.character(samples))
  if (length(samples)) {
    bits <- c(bits, paste0(
      "sample(s) ",
      paste(utils::head(samples, limit), collapse = ", "),
      if (length(samples) > limit) " ..." else ""
    ))
  }
  paste(bits, collapse = "; ")
}

# Row numbers plus sample ids for a missing/infinite mask over a numeric matrix.
mask_location <- function(mask, features, ids = NULL) {
  pos <- which(mask, arr.ind = TRUE)
  if (!nrow(pos)) {
    return(list(columns = character(0), rows = integer(0), samples = character(0), count = 0L))
  }
  cols <- features[pos[, "col", drop = TRUE]]
  rows <- pos[, "row", drop = TRUE]
  list(
    columns = unique(cols),
    rows = unique(rows),
    samples = if (is.null(ids)) character(0) else unique(ids[rows]),
    count = nrow(pos)
  )
}

# Returns list(ok, errors, warnings, used, ignored, out_of_range, issues,
# rows_scored, rows_total).
#   features: required feature names, in the contract order
#   df:       user input (data.frame), may carry sample_id and extra columns
#   ranges:   optional data.frame(feature, p01, p99) from the trained bundle.
#             Values outside the training P1-P99 interval are a WARNING, never
#             a block: a real sample can sit outside the reference band and the
#             contract says the app must not refuse it.
validate_panel_input <- function(df, features, allow_sample_id = TRUE, ranges = NULL) {
  errors <- character(0)
  warnings <- character(0)
  out_of_range <- character(0)
  metadata <- c("sample_id", "class")
  found <- list()
  rows_total <- if (is.data.frame(df)) nrow(df) else 0L

  if (!is.data.frame(df) || nrow(df) == 0) {
    detail <- "The input table is empty."
    return(list(
      ok = FALSE,
      errors = detail,
      warnings = character(0),
      used = character(0),
      ignored = character(0),
      out_of_range = character(0),
      issues = new_issue("error", "empty", detail),
      rows_scored = 0L,
      rows_total = 0L
    ))
  }

  names(df) <- trimws(names(df))
  ids <- if ("sample_id" %in% names(df)) as.character(df$sample_id) else NULL

  duplicated_cols <- unique(names(df)[duplicated(names(df))])
  if (length(duplicated_cols)) {
    msg <- paste0(
      "Duplicated column name(s): ",
      paste(utils::head(duplicated_cols, 5), collapse = ", "),
      "."
    )
    errors <- c(errors, msg)
    found$duplicated <- new_issue("error", "duplicate", msg, columns = duplicated_cols)
  }

  missing <- setdiff(features, names(df))
  if (length(missing)) {
    shown <- utils::head(missing, 5)
    msg <- paste0(
      "Missing ", length(missing), " required feature column(s): ",
      paste(shown, collapse = ", "),
      if (length(missing) > length(shown)) ", ..." else "",
      "."
    )
    errors <- c(errors, msg)
    found$missing <- new_issue("error", "missing", msg, columns = missing)
  }

  ignored <- setdiff(names(df), c(metadata, features))
  if (length(ignored)) {
    msg <- paste0(
      "Extra column(s) will be ignored: ",
      paste(utils::head(ignored, 5), collapse = ", "),
      if (length(ignored) > 5) ", ..." else "",
      "."
    )
    warnings <- c(warnings, msg)
    found$extra <- new_issue("warning", "extra", msg, columns = ignored)
  }

  # S4a-04 asks for missing, extra, duplicate AND out-of-order to be reported
  # separately. Order is not part of the contract - columns are matched by name
  # - so a reshuffle is a warning that names the first mismatch, not a refusal.
  present_required <- names(df)[names(df) %in% features]
  if (!length(missing) && !length(duplicated_cols) && length(features) > 1L &&
      length(present_required) == length(features) &&
      !identical(present_required, features)) {
    at <- which(present_required != features)[1]
    msg <- sprintf(
      "Required columns are present but out of order (position %d is %s, expected %s); columns are matched by name, so scoring is unaffected.",
      at, present_required[at], features[at]
    )
    warnings <- c(warnings, msg)
    found$order <- new_issue("warning", "order", msg, columns = present_required[at])
  }

  if (allow_sample_id && !"sample_id" %in% names(df)) {
    msg <- "No sample_id column; row numbers will be used as identifiers."
    warnings <- c(warnings, msg)
    found$no_id <- new_issue("warning", "sample_id", msg)
  }

  if (!length(missing) && !length(duplicated_cols)) {
    X <- df[, features, drop = FALSE]
    non_numeric <- features[!vapply(X, is.numeric, logical(1))]
    if (length(non_numeric)) {
      msg <- paste0(
        "Non-numeric feature column(s): ",
        paste(utils::head(non_numeric, 5), collapse = ", "),
        "."
      )
      errors <- c(errors, msg)
      found$non_numeric <- new_issue("error", "non-numeric", msg, columns = non_numeric)
    } else {
      values <- as.matrix(X)

      if (anyNA(values)) {
        loc <- mask_location(is.na(values), features, ids)
        msg <- paste0(
          loc$count, " missing value(s) in the feature columns - ",
          place_text(loc$columns, loc$rows, loc$samples), "."
        )
        errors <- c(errors, msg)
        found$na <- new_issue("error", "NA", msg,
                              columns = loc$columns, rows = loc$rows, samples = loc$samples)
      }
      if (any(is.infinite(values))) {
        loc <- mask_location(is.infinite(values), features, ids)
        msg <- paste0(
          loc$count, " infinite value(s) in the feature columns - ",
          place_text(loc$columns, loc$rows, loc$samples), "."
        )
        errors <- c(errors, msg)
        found$inf <- new_issue("error", "Inf", msg,
                               columns = loc$columns, rows = loc$rows, samples = loc$samples)
      }

      # Reference band: warn, never block. The band comes from the training
      # split; a value outside it is unusual, not impossible.
      if (!is.null(ranges) && !anyNA(values) && !any(is.infinite(values))) {
        band <- list()
        for (i in seq_along(features)) {
          f <- features[i]
          row <- ranges[ranges$feature == f, , drop = FALSE]
          if (nrow(row) != 1L) next
          outside <- values[, i] < row$p01 | values[, i] > row$p99
          if (any(outside)) {
            hit_rows <- which(outside)
            out_of_range <- c(out_of_range, sprintf(
              "%s: %d value(s) outside the training P1-P99 range (%.2f to %.2f) at %s - kept, not blocked.",
              f, sum(outside), row$p01, row$p99,
              place_text(rows = hit_rows, samples = if (is.null(ids)) character(0) else ids[hit_rows])
            ))
            band[[length(band) + 1L]] <- new_issue(
              "warning", "out-of-range",
              sprintf("%s: %d value(s) outside the training P1-P99 range (%.2f to %.2f) - kept, not blocked.",
                      f, sum(outside), row$p01, row$p99),
              columns = f, rows = hit_rows,
              samples = if (is.null(ids)) character(0) else ids[hit_rows]
            )
          }
        }
        if (length(out_of_range)) {
          shown <- utils::head(out_of_range, 5)
          warnings <- c(warnings, paste0(
            "Value(s) outside the reference band: ",
            paste(shown, collapse = " "),
            if (length(out_of_range) > length(shown)) " ..." else ""
          ))
          found$band <- if (length(band)) do.call(rbind, band) else NULL
        }
      }
    }
  }

  ok <- length(errors) == 0
  list(
    ok = ok,
    errors = errors,
    warnings = warnings,
    used = intersect(features, names(df)),
    ignored = ignored,
    out_of_range = out_of_range,
    issues = do.call(issues_frame, found),
    rows_scored = if (ok) rows_total else 0L,
    rows_total = rows_total
  )
}

# Renders a validation result as a compact, actionable block (no stack traces).
# The error branch is an ARIA alert with a short summary; when `ns_prefix` is
# supplied (a module server passes session$ns("")), each summary item links to
# the offending numeric field, or to the file input for a file-level problem.
validation_ui <- function(result, ns_prefix = NULL, anchor_input = NULL) {
  # A clean check is the default state, not a message: show only what the
  # reader has to act on (S4d-03 keeps the failure paths announced).
  if (isTRUE(result$ok) && !length(result$warnings)) {
    return(NULL)
  }

  issues <- result$issues
  has_issues <- is.data.frame(issues) && nrow(issues) > 0L

  anchor_for <- function(i) {
    if (is.null(ns_prefix)) return(NULL)
    # A file-level problem points at the file input; only the typed-fields route
    # has a per-feature control to jump to.
    if (!is.null(anchor_input)) return(paste0("#", ns_prefix, anchor_input))
    if (!has_issues) return(NULL)
    raw <- issues$columns[i]
    if (is.na(raw) || !nzchar(raw)) return(NULL)
    column <- strsplit(raw, "[,;[:space:]]+")[[1]][1]
    if (!nzchar(column)) return(NULL)
    paste0("#", ns_prefix, "f_", column)
  }

  summary_items <- if (has_issues) {
    lapply(seq_len(nrow(issues)), function(i) {
      label <- sprintf(
        "%s%s",
        issues$message[i],
        if (!is.na(issues$rows[i]) && nzchar(issues$rows[i])) sprintf(" (row %s)", issues$rows[i]) else ""
      )
      href <- anchor_for(i)
      if (is.null(href)) {
        tags$li(label)
      } else {
        tags$li(tags$a(href = href, label))
      }
    })
  } else {
    lapply(result$errors, tags$li)
  }

  tagList(
    if (length(result$errors)) {
      div(
        class = "validation validation--error",
        role = "alert",
        `aria-live` = "assertive",
        tabindex = "-1",
        id = if (is.null(ns_prefix)) NULL else paste0(ns_prefix, "validation_error"),
        tags$p(
          class = "validation__title",
          sprintf("This input cannot be scored: %d problem(s).", length(result$errors))
        ),
        tags$ul(class = "validation__summary", summary_items),
        tags$ul(class = "validation__list", lapply(result$errors, tags$li))
      )
    },
    if (length(result$warnings)) {
      div(
        class = "validation validation--warn",
        role = "status",
        tags$p(class = "validation__title", "Warnings:"),
        tags$ul(lapply(result$warnings, tags$li))
      )
    }
  )
}
