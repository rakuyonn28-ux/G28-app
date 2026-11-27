# ---------------------------------------------------------------------------
# main model (P6): the runtime side.
#
# The deployed object is teammate A's frozen `nnet::multinom` bundle, copied
# byte-for-byte by scripts/11_derive_handoff.R. This file never fits, tunes or
# refits anything: it reads the object once at start-up, proves it describes the
# data pack, and multiplies.
#
# The one subtlety is the class order. A's model stores
#   BRCA, COAD, KIRC, LUAD, PRAD
# while the app's single source of truth is
#   BRCA, KIRC, COAD, LUAD, PRAD
# (app/R/palette.R). Probabilities are therefore reordered BY NAME, never by
# position; check_main_bundle() + test-p6.R pin COAD/KIRC to the right columns.
#
# Failure policy (S3a-09): a missing file, a stale features.csv or a missing
# nnet package is a normal state. load_main_model() never stops; it returns
# available = FALSE with a file-level reason, R1 closes, and R2/R3/R4/R5 plus
# every other page keep working.
# ---------------------------------------------------------------------------

MAIN_CONTRACT <- "main_bundle_v1"

MAIN_BUNDLE_FILES <- c(
  model = "main_model_v01.rds",
  features = "features.csv",
  card = "main_model_card.md",
  expected = "main_expected_output.csv"
)

MAIN_OPTIONAL_FILES <- c(
  metrics = "main_metrics.json",
  manifest = "main_manifest.json"
)

# The delivered model is a 100-feature refit; a different count means the
# features.csv and the RDS no longer belong together.
MAIN_FEATURE_COUNT <- 100L

# Returns list(available, missing, bundle, features, card, expected, metrics,
# manifest, path, reason). Never stops.
load_main_model <- function(app_dir, data = NULL) {
  dir <- file.path(app_dir, "models")
  paths <- file.path(dir, MAIN_BUNDLE_FILES)
  names(paths) <- names(MAIN_BUNDLE_FILES)
  present <- file.exists(paths)

  if (!all(present)) {
    missing <- unname(MAIN_BUNDLE_FILES[!present])
    return(list(
      available = FALSE,
      missing = missing,
      bundle = NULL,
      features = NULL,
      card = NULL,
      expected = NULL,
      metrics = NULL,
      manifest = NULL,
      path = unname(paths[["model"]]),
      reason = paste0(
        "Main model not published (missing: ", paste(missing, collapse = ", "), ")."
      ),
      reason_ui = "The full-matrix model is not available in this session."
    ))
  }

  bundle <- tryCatch(readRDS(paths[["model"]]), error = function(e) e)
  if (inherits(bundle, "error")) {
    return(main_closed(paths, paste("Main model cannot be read:", conditionMessage(bundle))))
  }

  features <- tryCatch(
    utils::read.csv(paths[["features"]], check.names = FALSE, stringsAsFactors = FALSE),
    error = function(e) e
  )
  if (inherits(features, "error")) {
    return(main_closed(paths, paste("features.csv cannot be read:", conditionMessage(features))))
  }

  # nnet registers predict.multinom()/coef.multinom() through its namespace.
  # Without it, predict() reports "no applicable method", which would surface as
  # an R error in the page instead of a closed route.
  if (!requireNamespace("nnet", quietly = TRUE)) {
    return(main_closed(paths, paste(
      "R1 needs the nnet package (an R recommended package) and it is not",
      "installed in this R library."
    )))
  }

  problems <- check_main_bundle(bundle, features, data)
  if (length(problems)) {
    return(main_closed(paths, paste(
      "Main bundle does not match this app:", paste(problems, collapse = "; ")
    )))
  }

  cards <- tryCatch(readLines(paths[["card"]], warn = FALSE), error = function(e) character(0))
  expected <- tryCatch(
    utils::read.csv(paths[["expected"]], check.names = FALSE, stringsAsFactors = FALSE),
    error = function(e) NULL
  )
  metrics <- main_read_optional(paths, "metrics")
  manifest <- main_read_optional(paths, "manifest")

  list(
    available = TRUE,
    missing = character(0),
    bundle = bundle,
    features = features,
    card = cards,
    expected = expected,
    metrics = metrics,
    manifest = manifest,
    path = unname(paths[["model"]]),
    reason = NA_character_,
    reason_ui = NA_character_
  )
}

main_closed <- function(paths, reason) {
  list(
    available = FALSE,
    missing = character(0),
    bundle = NULL,
    features = NULL,
    card = NULL,
    expected = NULL,
    metrics = NULL,
    manifest = NULL,
    path = unname(paths[["model"]]),
    reason = reason,
    reason_ui = "The full-matrix model is not available in this session."
  )
}

main_read_optional <- function(paths, key) {
  path <- file.path(dirname(unname(paths[["model"]])), MAIN_OPTIONAL_FILES[[key]])
  if (!file.exists(path)) return(NULL)
  tryCatch(jsonlite::fromJSON(path, simplifyVector = FALSE), error = function(e) NULL)
}

# Structural contract shared by the loader and the tests. Empty vector = usable.
# It catches the two silent failures that matter: a features.csv that no longer
# matches the RDS (wrong centre/scale/order) and a class order that is not the
# app's five classes.
check_main_bundle <- function(bundle, features, data = NULL) {
  problems <- character(0)
  if (!is.list(bundle)) return("the bundle is not a list")

  need <- c("model", "preprocess", "classes", "n_training")
  absent <- setdiff(need, names(bundle))
  if (length(absent)) {
    return(paste0("missing field(s): ", paste(absent, collapse = ", ")))
  }
  if (!inherits(bundle$model, "multinom")) {
    problems <- c(problems, "the model object is not nnet::multinom")
  }
  if (!identical(as.character(bundle$classes), c("BRCA", "COAD", "KIRC", "LUAD", "PRAD"))) {
    problems <- c(problems, "the model class order is not BRCA, COAD, KIRC, LUAD, PRAD")
  }
  if (!setequal(as.character(bundle$classes), CLASS_LEVELS)) {
    problems <- c(problems, "the model classes do not match the five app classes")
  }
  if (!identical(as.integer(bundle$n_training), 801L)) {
    problems <- c(problems, "n_training is not 801")
  }

  prep <- bundle$preprocess
  if (!is.list(prep) || is.null(prep$genes) || is.null(prep$mean) || is.null(prep$sd)) {
    return(c(problems, "preprocess must carry genes, mean and sd"))
  }
  genes <- as.character(prep$genes)
  if (length(genes) != MAIN_FEATURE_COUNT) {
    problems <- c(problems, paste0("the model carries ", length(genes), " features, expected 100"))
  }
  if (anyDuplicated(genes)) problems <- c(problems, "duplicated model feature names")
  if (!identical(genes, as.character(features$feature_name))) {
    problems <- c(problems, "features.csv is not in the model's feature order")
  }

  if (!is.data.frame(features) || !all(c("feature_name", "center", "scale") %in% names(features))) {
    return(c(problems, "features.csv must carry feature_name, center and scale"))
  }
  if (nrow(features) != MAIN_FEATURE_COUNT) {
    problems <- c(problems, paste0("features.csv has ", nrow(features), " rows, expected 100"))
  }
  centre <- as.numeric(prep$mean)
  spread <- as.numeric(prep$sd)
  if (length(centre) != length(genes) || length(spread) != length(genes)) {
    problems <- c(problems, "model mean/sd do not match the feature count")
  } else {
    if (any(!is.finite(centre)) || any(!is.finite(spread)) || any(spread <= 0)) {
      problems <- c(problems, "model mean/sd are non-finite or have a non-positive scale")
    }
    # One tolerance for every pair: a drifted features.csv must close R1, not
    # quietly score with the wrong weights.
    gap <- max(abs(as.numeric(features$center) - centre),
               abs(as.numeric(features$scale) - spread))
    if (!is.finite(gap) || gap > 1e-12) {
      problems <- c(problems, paste0(
        "features.csv centre/scale drift from the model by ", format(gap, scientific = TRUE)
      ))
    }
  }

  ref <- features[, intersect(c("p01", "p50", "p99"), names(features)), drop = FALSE]
  if (ncol(ref) == 3L) {
    if (any(!is.finite(as.matrix(ref)))) {
      problems <- c(problems, "features.csv reference band is not finite")
    } else if (any(ref$p01 > ref$p50) || any(ref$p50 > ref$p99)) {
      problems <- c(problems, "features.csv P1/P50/P99 are not ordered")
    }
  }

  if (inherits(bundle$model, "multinom")) {
    cf <- tryCatch(stats::coef(bundle$model), error = function(e) NULL)
    if (is.null(cf) || !is.matrix(cf)) {
      problems <- c(problems, "the model coefficients cannot be read")
    } else {
      if (ncol(cf) != length(genes) + 1L) {
        problems <- c(problems, "the coefficient matrix does not cover the 100 features + intercept")
      }
      if (any(!is.finite(cf))) problems <- c(problems, "the coefficients contain non-finite values")
      ref_class <- setdiff(as.character(bundle$classes), rownames(cf))
      if (length(ref_class) != 1L || !ref_class %in% CLASS_LEVELS) {
        problems <- c(problems, "the coefficient matrix does not have exactly one reference class")
      }
    }
  }

  if (!is.null(data) && is.character(genes)) {
    unknown <- setdiff(genes, data$feature_names)
    if (length(unknown)) {
      problems <- c(problems, paste0(
        length(unknown), " model feature(s) are not columns of the loaded matrix, e.g. ",
        paste(utils::head(unknown, 3), collapse = ", ")
      ))
    }
  }

  problems
}

# Input check for R1. `gene_names` is the complete matrix axis (20,531 names):
# R1 is the "full matrix" route, so a 100-column panel CSV is refused with a
# pointer to R3 instead of being silently scored.
validate_main_input <- function(df, features, gene_names = NULL, ranges = NULL) {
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
      rows_total = 0L,
      gene_columns = 0L,
      full_axis = FALSE
    ))
  }

  names(df) <- trimws(names(df))
  ids <- if ("sample_id" %in% names(df)) as.character(df$sample_id) else NULL

  duplicated_cols <- unique(names(df)[duplicated(names(df))])
  if (length(duplicated_cols)) {
    msg <- paste0(
      "Duplicated column name(s): ",
      paste(utils::head(duplicated_cols, 5), collapse = ", "), "."
    )
    errors <- c(errors, msg)
    found$duplicated <- new_issue("error", "duplicate", msg, columns = duplicated_cols)
  }

  if (!"sample_id" %in% names(df)) {
    msg <- "No sample_id column; row numbers will be used as identifiers."
    warnings <- c(warnings, msg)
    found$no_id <- new_issue("warning", "sample_id", msg)
  }

  gene_cols <- if (is.null(gene_names)) features else as.character(gene_names)
  present_genes <- intersect(gene_cols, names(df))
  full_axis <- !length(setdiff(gene_cols, names(df)))

  if (!is.null(gene_names)) {
    missing_axis <- setdiff(gene_cols, names(df))
    if (length(missing_axis)) {
      msg <- paste0(
        "The full-matrix route expects the complete matrix axis: ",
        length(missing_axis), " of ",
        length(gene_cols), " gene column(s) are absent (e.g. ",
        paste(utils::head(missing_axis, 5), collapse = ", "),
        "). Upload the whole 20,531-column matrix, or use the panel route ",
        "for the 100 selected features."
      )
      errors <- c(errors, msg)
      found$axis <- new_issue("error", "axis", msg, columns = missing_axis)
    }
    # S4a-04: out-of-order is reported separately from missing/extra. A full
    # matrix whose gene columns are shuffled is still valid (matched by name),
    # so this is a warning naming the first mismatch.
    file_genes <- names(df)[names(df) %in% gene_cols]
    if (!length(missing_axis) && !length(duplicated_cols) &&
        length(file_genes) == length(gene_cols) &&
        !identical(file_genes, gene_cols)) {
      at <- which(file_genes != gene_cols)[1]
      msg <- sprintf(
        "The 20,531 gene columns are present but out of order (position %d is %s, expected %s); columns are matched by name, so scoring is unaffected.",
        at, file_genes[at], gene_cols[at]
      )
      warnings <- c(warnings, msg)
      found$order <- new_issue("warning", "order", msg, columns = file_genes[at])
    }
  }

  missing <- setdiff(features, names(df))
  if (length(missing)) {
    msg <- paste0(
      "Missing ", length(missing), " required model feature(s): ",
      paste(utils::head(missing, 5), collapse = ", "),
      if (length(missing) > 5) ", ..." else "", "."
    )
    errors <- c(errors, msg)
    found$missing <- new_issue("error", "missing", msg, columns = missing)
  }

  ignored <- setdiff(names(df), c(metadata, gene_cols))
  if (length(ignored)) {
    msg <- paste0(
      "Extra column(s) will be ignored: ",
      paste(utils::head(ignored, 5), collapse = ", "),
      if (length(ignored) > 5) ", ..." else "", "."
    )
    warnings <- c(warnings, msg)
    found$extra <- new_issue("warning", "extra", msg, columns = ignored)
  }

  if (!length(missing) && !length(duplicated_cols)) {
    non_numeric <- present_genes[!vapply(df[, present_genes, drop = FALSE], is.numeric, logical(1))]
    if (length(non_numeric)) {
      msg <- paste0(
        "Non-numeric gene column(s): ",
        paste(utils::head(non_numeric, 5), collapse = ", "), "."
      )
      errors <- c(errors, msg)
      found$non_numeric <- new_issue("error", "non-numeric", msg, columns = non_numeric)
    } else {
      values <- as.matrix(df[, features, drop = FALSE])
      if (anyNA(values)) {
        loc <- mask_location(is.na(values), features, ids)
        msg <- paste0(
          loc$count, " missing value(s) in the 100 model features - ",
          place_text(loc$columns, loc$rows, loc$samples), "."
        )
        errors <- c(errors, msg)
        found$na <- new_issue("error", "NA", msg,
                              columns = loc$columns, rows = loc$rows, samples = loc$samples)
      }
      if (any(is.infinite(values))) {
        loc <- mask_location(is.infinite(values), features, ids)
        msg <- paste0(
          loc$count, " infinite value(s) in the 100 model features - ",
          place_text(loc$columns, loc$rows, loc$samples), "."
        )
        errors <- c(errors, msg)
        found$inf <- new_issue("error", "Inf", msg,
                               columns = loc$columns, rows = loc$rows, samples = loc$samples)
      }

      # A full matrix can carry gaps outside the 100 columns main model reads. They do
      # not change the score, so they warn instead of blocking, but the report
      # still says where they are.
      others <- setdiff(present_genes, features)
      if (length(others)) {
        # Fast probe first: a full 20k-column matrix is only built when the
        # probe actually finds a non-finite value, because mask_location() needs
        # the matrix dimensions.
        other_values <- unlist(df[others], use.names = FALSE)
        if (any(!is.finite(other_values))) {
          other_matrix <- as.matrix(df[, others, drop = FALSE])
          loc <- mask_location(!is.finite(other_matrix), others, ids)
          msg <- paste0(
            loc$count, " non-finite value(s) outside the 100 model features (ignored by main model) - ",
            place_text(loc$columns, loc$rows, loc$samples), "."
          )
          warnings <- c(warnings, msg)
          found$outside <- new_issue("warning", "non-finite", msg,
                                     columns = loc$columns, rows = loc$rows, samples = loc$samples)
        }
      }

      if (!is.null(ranges) && !anyNA(values) && !any(is.infinite(values))) {
        band <- list()
        # Index the ranges once; a duplicated feature row keeps the old
        # "skip, do not guess" behaviour instead of taking the first match.
        range_index <- match(features, ranges$feature_name)
        range_count <- table(factor(ranges$feature_name, levels = features))
        for (i in seq_along(features)) {
          if (is.na(range_index[i]) || range_count[i] != 1L) next
          row <- ranges[range_index[i], , drop = FALSE]
          if (!all(c("p01", "p99") %in% names(row))) next
          f <- features[i]
          outside <- values[, i] < row$p01 | values[, i] > row$p99
          if (any(outside)) {
            hit_rows <- which(outside)
            out_of_range <- c(out_of_range, sprintf(
              "%s: %d value(s) outside the fitted P1-P99 band (%.2f to %.2f) at %s - kept, not blocked.",
              f, sum(outside), row$p01, row$p99,
              place_text(rows = hit_rows, samples = if (is.null(ids)) character(0) else ids[hit_rows])
            ))
            band[[length(band) + 1L]] <- new_issue(
              "warning", "out-of-range",
              sprintf("%s: %d value(s) outside the fitted P1-P99 band (%.2f to %.2f) - kept, not blocked.",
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
    rows_total = rows_total,
    gene_columns = length(present_genes),
    full_axis = full_axis
  )
}

main_input_check <- function(df, main, gene_names = NULL) {
  validate_main_input(
    df,
    features = main$features$feature_name,
    gene_names = gene_names,
    ranges = main$features
  )
}

# The fixed eight-column result, one row per input row, input order preserved.
# Probabilities are reordered by name to CLASS_LEVELS before they leave here.
predict_main <- function(df, main, gene_names = NULL, check = NULL) {
  if (!isTRUE(main$available)) {
    stop("Main model unavailable; see the start-up log.", call. = FALSE)
  }
  if (is.null(check)) check <- main_input_check(df, main, gene_names)
  if (!isTRUE(check$ok)) {
    stop(paste(check$errors, collapse = "\n"), call. = FALSE)
  }

  features <- main$features$feature_name
  z <- prepare_features(df, features, main$features$center, main$features$scale)
  p <- predict(main$bundle$model, newdata = as.data.frame(z), type = "prob")
  # nnet drops the matrix dimension for a single row; restore the class names so
  # one-row and batch results follow the same contract.
  if (is.null(dim(p))) {
    class_names <- names(p)
    p <- matrix(as.numeric(p), nrow = 1L, dimnames = list(NULL, class_names))
  }
  if (!all(CLASS_LEVELS %in% colnames(p))) {
    stop("The model did not return all five class probabilities.", call. = FALSE)
  }
  p <- p[, match(CLASS_LEVELS, colnames(p)), drop = FALSE]

  ids <- if ("sample_id" %in% names(df)) as.character(df$sample_id) else
    sprintf("row_%02d", seq_len(nrow(df)))

  out <- data.frame(
    sample_id = ids,
    pred_class = CLASS_LEVELS[max.col(p, ties.method = "first")],
    check.names = FALSE
  )
  out <- cbind(out, as.data.frame(p, check.names = FALSE))
  names(out)[3:7] <- paste0("p_", CLASS_LEVELS)
  out$status <- "scored"
  attr(out, "warnings") <- check$warnings
  attr(out, "model") <- list(
    model_id = "main_v01",
    bundle_version = as.character(main$bundle$version)
  )
  out
}

# Models Info: numbers that exist, and an explicit "no independent test".
# The provenance of the 100 genes is part of the reason, so its wording is
# shared with the main model card on the Models Info table instead of restated.
main_metric_rows <- function(main) {
  b <- main$bundle
  status <- "Not performed - a full-801 refit, with the 100 genes chosen on the training split (641 rows)"
  data.frame(
    metric = c(
      "Model",
      "Engine",
      "Input features",
      "Training rows",
      "Convergence",
      "Independent test",
      "Input scale"
    ),
    value = c(
      "main_v01",
      sprintf("nnet multinomial (softmax), decay = %s", format(b$config$decay)),
      sprintf(
        "%d of 20,531 gene_XX (fixed; chosen on the training split, 641 rows)",
        length(b$preprocess$genes)
      ),
      sprintf("%d (full-data refit)", b$n_training),
      as.character(b$model$convergence),
      status,
      if (is.null(b$input_scale)) "Original supplied scale; do not standardise" else b$input_scale
    ),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

# 100-row table for the Models page: dummy key, fitted centre/scale and band.
main_feature_table <- function(main) {
  f <- main$features
  data.frame(
    feature = f$feature_name,
    center = sprintf("%.3f", f$center),
    scale = sprintf("%.3f", f$scale),
    p01 = sprintf("%.3f", f$p01),
    p50 = sprintf("%.3f", f$p50),
    p99 = sprintf("%.3f", f$p99),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

# Example rows shipped with the app: real samples + their true class.
read_main_example <- function(app_dir) {
  path <- file.path(app_dir, "examples", "example_full_matrix.csv")
  if (!file.exists(path)) return(NULL)
  df <- data.table::fread(path, check.names = FALSE)
  as.data.frame(df, check.names = FALSE)
}

main_template_header <- function(gene_names) {
  c("sample_id", as.character(gene_names))
}
