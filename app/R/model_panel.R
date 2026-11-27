# ---------------------------------------------------------------------------
# panel model (P7): the runtime side.
#
# scripts/20_train_panel.R freezes everything the app needs into one bundle:
# the ordered K features, the training centre/scale, the coefficient matrix,
# the reference range and the metrics. Nothing here trains, tunes or refits;
# a Shiny session only reads the bundle and multiplies.
#
# Why the coefficients and not the glmnet object: the deployed package then
# does not need glmnet at runtime, and the score is a plain matrix product the
# tests can recompute by hand. The training script proves the frozen
# coefficients reproduce glmnet's own response (< 1e-10) before writing them.
#
# Failure policy (S3a-09): a missing or inconsistent bundle is a normal state.
# load_panel_bundle() never stops; it returns available = FALSE plus the list
# of missing files or the contract problem, and the Prediction page closes R2
# and R3 with that message while every other page keeps working.
# ---------------------------------------------------------------------------

PANEL_CONTRACT <- "panel_bundle_v1"

PANEL_BUNDLE_FILES <- c(
  bundle = "panel_bundle_v01.rds",
  card = "panel_model_card.md"
)

# Returns list(available, missing, bundle, card, reason, path).
#   app_dir: the app root (app/models/ lives below it)
#   data:    the loaded data pack, used to prove the bundle describes this matrix
load_panel_bundle <- function(app_dir, data = NULL) {
  dir <- file.path(app_dir, "models")
  paths <- file.path(dir, PANEL_BUNDLE_FILES)
  names(paths) <- names(PANEL_BUNDLE_FILES)
  present <- file.exists(paths)

  if (!all(present)) {
    missing <- unname(PANEL_BUNDLE_FILES[!present])
    return(list(
      available = FALSE,
      missing = missing,
      bundle = NULL,
      card = NULL,
      path = unname(paths[["bundle"]]),
      reason = paste0(
        "Panel bundle not built (missing: ", paste(missing, collapse = ", "), ")."
      ),
      reason_ui = "The panel model is not available in this session."
    ))
  }

  bundle <- tryCatch(readRDS(paths[["bundle"]]), error = function(e) e)
  if (inherits(bundle, "error")) {
    return(list(
      available = FALSE,
      missing = character(0),
      bundle = NULL,
      card = NULL,
      path = unname(paths[["bundle"]]),
      reason = paste("Panel bundle cannot be read:", conditionMessage(bundle)),
      reason_ui = "The panel model is not available in this session."
    ))
  }

  problems <- check_panel_bundle(bundle, data)
  if (length(problems)) {
    return(list(
      available = FALSE,
      missing = character(0),
      bundle = NULL,
      card = NULL,
      path = unname(paths[["bundle"]]),
      reason = paste(
        "Panel bundle does not match this app:", paste(problems, collapse = "; ")
      ),
      reason_ui = "The panel model is not available in this session."
    ))
  }

  list(
    available = TRUE,
    missing = character(0),
    bundle = bundle,
    card = readLines(paths[["card"]], warn = FALSE),
    path = unname(paths[["bundle"]]),
    reason = NA_character_,
    reason_ui = NA_character_
  )
}

# Structural contract shared by the loader and the tests. Returns a character
# vector of problems (empty means usable).
check_panel_bundle <- function(bundle, data = NULL) {
  problems <- character(0)
  need <- c(
    "contract", "model_id", "bundle_version", "feature_names", "classes",
    "center", "scale", "coefficients", "reference_range", "metrics",
    "selection", "split", "training"
  )
  if (!is.list(bundle)) return("the bundle is not a list")
  absent <- setdiff(need, names(bundle))
  if (length(absent)) return(paste0("missing field(s): ", paste(absent, collapse = ", ")))

  if (!identical(bundle$contract, PANEL_CONTRACT)) {
    problems <- c(problems, paste0(
      "contract is ", bundle$contract, ", expected ", PANEL_CONTRACT
    ))
  }

  feats <- bundle$feature_names
  if (!is.character(feats) || !length(feats) || anyDuplicated(feats)) {
    problems <- c(problems, "feature_names must be distinct strings")
  }
  if (length(feats) > 20L) {
    problems <- c(problems, paste0("K = ", length(feats), " exceeds the 20-feature panel cap"))
  }
  if (!identical(as.character(bundle$classes), CLASS_LEVELS)) {
    problems <- c(problems, "classes are not the fixed order BRCA, KIRC, COAD, LUAD, PRAD")
  }

  coef <- bundle$coefficients
  if (!is.matrix(coef) || !is.numeric(coef)) {
    problems <- c(problems, "coefficients must be a numeric matrix")
  } else {
    if (!identical(rownames(coef), c("(Intercept)", feats))) {
      problems <- c(problems, "coefficient rows are not (Intercept) + feature_names in order")
    }
    if (!identical(colnames(coef), CLASS_LEVELS)) {
      problems <- c(problems, "coefficient columns are not the five classes in order")
    }
    if (any(!is.finite(coef))) problems <- c(problems, "coefficients contain non-finite values")
  }

  centre <- bundle$center
  spread <- bundle$scale
  if (!is.numeric(centre) || !identical(names(centre), feats)) {
    problems <- c(problems, "center must be named by feature_names in order")
  }
  if (!is.numeric(spread) || !identical(names(spread), feats)) {
    problems <- c(problems, "scale must be named by feature_names in order")
  }
  if (is.numeric(spread) && any(!is.finite(spread) | spread <= 0)) {
    problems <- c(problems, "scale must be finite and positive")
  }

  ref <- bundle$reference_range
  if (!is.data.frame(ref) || !identical(ref$feature, feats)) {
    problems <- c(problems, "reference_range must carry one row per feature, in order")
  } else if (!all(c("p01", "p50", "p99") %in% names(ref)) ||
             any(!is.finite(as.matrix(ref[, c("p01", "p50", "p99")])))) {
    problems <- c(problems, "reference_range percentiles are missing or non-finite")
  }

  if (!is.null(data) && is.character(feats)) {
    unknown <- setdiff(feats, data$feature_names)
    if (length(unknown)) {
      problems <- c(problems, paste0(
        length(unknown), " feature(s) are not columns of the loaded matrix, e.g. ",
        paste(utils::head(unknown, 3), collapse = ", ")
      ))
    }
  }

  problems
}

# Raw class probabilities for the rows of df (n x 5, columns in CLASS_LEVELS
# order). Assumes the caller validated the input.
score_panel <- function(df, bundle) {
  feats <- bundle$feature_names
  X <- as.matrix(df[, feats, drop = FALSE])
  storage.mode(X) <- "double"
  Xs <- sweep(sweep(X, 2L, as.numeric(bundle$center[feats]), "-"),
              2L, as.numeric(bundle$scale[feats]), "/")
  coef <- bundle$coefficients
  eta <- Xs %*% coef[feats, , drop = FALSE]
  eta <- sweep(eta, 2L, coef["(Intercept)", ], "+")
  eta <- eta - apply(eta, 1L, max)
  p <- exp(eta)
  p <- p / rowSums(p)
  colnames(p) <- CLASS_LEVELS
  p
}

# Input check for the panel routes: same validator as the rest of the app, plus
# the training reference range (warnings only, never a block).
panel_input_check <- function(df, bundle) {
  validate_panel_input(
    df,
    features = bundle$feature_names,
    ranges = bundle$reference_range
  )
}

# The fixed eight-column result, one row per input row, input order preserved.
predict_panel <- function(df, bundle) {
  if (!is.list(bundle) || is.null(bundle$feature_names)) {
    stop("Panel bundle unavailable.", call. = FALSE)
  }
  check <- panel_input_check(df, bundle)
  if (!isTRUE(check$ok)) {
    stop(paste(check$errors, collapse = "\n"), call. = FALSE)
  }

  p <- score_panel(df, bundle)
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
    model_id = bundle$model_id,
    bundle_version = bundle$bundle_version
  )
  out
}

# One table for the manual panel: the dummy key, the candidate symbol and
# Entrez id from the verified map, the biotype state, the training scale and the
# reference range. This is the S3b-05 annotation, not decoration.
panel_contract_rows <- function(bundle, mapping = NULL) {
  ref <- bundle$reference_range
  ann <- if (is.null(mapping)) {
    data.frame(feature = ref$feature, stringsAsFactors = FALSE)
  } else {
    feature_annotation(mapping, ref$feature)
  }
  out <- data.frame(
    feature = ref$feature,
    symbol = if ("symbol" %in% names(ann)) ann$symbol else "n/a",
    entrez = if ("entrez" %in% names(ann)) ann$entrez else "n/a",
    biotype = "not annotated",
    center = sprintf("%.2f", ref$center),
    scale = sprintf("%.2f", ref$scale),
    p01 = sprintf("%.2f", ref$p01),
    p50 = sprintf("%.2f", ref$p50),
    p99 = sprintf("%.2f", ref$p99),
    selected = sprintf("%.0f%%", 100 * ref$stability_freq),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  out
}

# Example rows shipped with the app (S3b-02/S3b-03): real samples, their true
# class kept beside the values so a reader can compare prediction with truth.
read_panel_example <- function(app_dir, bundle, file = "example_panel.csv") {
  path <- file.path(app_dir, "examples", file)
  if (!file.exists(path)) return(NULL)
  df <- utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE)
  keep <- intersect(c("sample_id", "class", bundle$feature_names), names(df))
  df[, keep, drop = FALSE]
}

# Header-only template: exactly sample_id plus the bundle's features, in order.
panel_template_frame <- function(bundle) {
  template <- data.frame(sample_id = character(0), check.names = FALSE)
  for (f in bundle$feature_names) template[[f]] <- numeric(0)
  template
}

# Models Info: the numbers shown on the panel model card come from the bundle, so
# the page cannot quote a metric the run did not produce.
panel_metric_rows <- function(bundle) {
  m <- bundle$metrics
  data.frame(
    metric = c(
      "Panel size (K)",
      "5-fold CV balanced accuracy",
      "Holdout balanced accuracy",
      "Holdout accuracy",
      "Holdout samples",
      "Engine"
    ),
    value = c(
      as.character(bundle$selection$k),
      sprintf("%.3f (sd %.3f)", m$cv_balanced_accuracy, m$cv_balanced_accuracy_sd),
      sprintf("%.3f", m$holdout_balanced_accuracy),
      sprintf("%.3f", m$holdout_accuracy),
      as.character(m$holdout_n),
      paste(bundle$engine, "multinomial, alpha =", bundle$alpha)
    ),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

panel_confusion_frame <- function(bundle) {
  conf <- bundle$metrics$confusion
  out <- data.frame(truth = rownames(conf), conf, check.names = FALSE,
                    stringsAsFactors = FALSE)
  rownames(out) <- NULL
  names(out)[-1] <- paste0("pred_", names(conf))
  out
}

panel_top_features <- function(bundle, n = 8L) {
  ref <- utils::head(bundle$reference_range, n)
  data.frame(
    rank = seq_len(nrow(ref)),
    feature = ref$feature,
    stability = sprintf("%.0f%%", 100 * ref$stability_freq),
    p01 = sprintf("%.2f", ref$p01),
    p99 = sprintf("%.2f", ref$p99),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

# Human-readable split provenance for the panel model card and the Models page.
panel_split_note <- function(bundle) {
  s <- bundle$split
  paste0(
    s$n_train, " training / ", s$n_test, " test samples. ", s$source, ". ",
    "Teammate A's split was not delivered, so a comparison with main model is indicative only."
  )
}
