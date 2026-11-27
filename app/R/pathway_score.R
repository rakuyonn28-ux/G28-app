# ---------------------------------------------------------------------------
# pathway model (P8): the runtime side.
#
# scripts/30_train_pathway.R freezes the classifier (50 Hallmark ssGSEA scores
# -> 5 classes) and records the GMT release, its SHA-256 and the mapping
# coverage. Nothing here trains or tunes.
#
# Two routes, two dependency sets (brief section 7):
#   R4  full expression profile -> gene-to-Entrez map -> ssGSEA (GSVA,
#       normalize = FALSE) -> classifier. Needs the bundle, the locked GMT, the
#       verified feature map and the GSVA package.
#   R5  a CSV of the 50 already-computed scores -> classifier. Needs ONLY the
#       bundle: no runtime mapping, no GMT parsing, no GSVA.
# So a missing map or a missing GSVA closes R4 and leaves R5 usable, and a
# missing bundle closes both. `load_pathway_bundle()` never stops; it returns
# `available` (R5) and `r4_ready` (R4) with the sentence to show.
#
# Why ssGSEA with normalize = FALSE: with normalize = TRUE GSVA rescales each
# sample's scores against the batch, so the same sample scored alone and inside
# a batch would differ. The training script proves batch and single-sample
# scores agree (< 1e-6) before the bundle is written, and test-p8.R repeats it.
# ---------------------------------------------------------------------------

PATHWAY_CONTRACT <- "pathway_bundle_v1"

PATHWAY_BUNDLE_FILES <- c(
  bundle = "pathway_bundle_v01.rds",
  gmt = "hallmark_h.all.entrez.gmt",
  card = "pathway_model_card.md"
)

# ssGSEA parameters frozen at training time; the app reuses these exact values
# so a score computed here means the same thing as a score in the training run.
PATHWAY_SSGSEA <- list(min_size = 10L, max_size = 500L, alpha = 0.25, normalize = FALSE)

# Presence check without loading the namespace at start-up: GSVA pulls in
# SummarizedExperiment and friends, and only R4 ever pays for that.
gsva_installed <- function() length(find.package("GSVA", quiet = TRUE)) > 0L

# ---- GMT -------------------------------------------------------------------

# Parses a GMT file into list(sets, description, n_sets, sizes). Entrez ids stay
# character: they are identifiers, not numbers.
read_hallmark_gmt <- function(path) {
  lines <- readLines(path, warn = FALSE)
  lines <- lines[nzchar(lines)]
  fields <- strsplit(lines, "\t", fixed = TRUE)
  bad <- vapply(fields, length, integer(1)) < 3L
  if (any(bad)) stop("GMT malformed: ", sum(bad), " line(s) without genes", call. = FALSE)
  names_ <- vapply(fields, `[[`, character(1), 1L)
  descr <- vapply(fields, `[[`, character(1), 2L)
  sets <- lapply(fields, function(x) unique(x[-(1:2)]))
  names(sets) <- names_
  list(
    sets = sets,
    description = stats::setNames(descr, names_),
    n_sets = length(sets),
    sizes = vapply(sets, length, integer(1))
  )
}

# The locked GMT shipped beside the bundle. Verified against bundle$gmt$sha256
# by the loader, so scoring never silently uses a different release.
pathway_gmt_path <- function(app_dir) {
  file.path(app_dir, "models", PATHWAY_BUNDLE_FILES[["gmt"]])
}

load_gmt_sets <- function(app_dir, bundle) {
  path <- pathway_gmt_path(app_dir)
  if (!file.exists(path)) stop("The locked Hallmark GMT is missing: ", path, call. = FALSE)
  read_hallmark_gmt(path)$sets[bundle$pathway_names]
}

# ---- loader ----------------------------------------------------------------

# Returns list(available, r4_ready, missing, bundle, gene_sets, gmt, card,
#              reason, r4_reason, path).
#   available: R5 may run (bundle readable and consistent with this matrix)
#   r4_ready:  R4 may run (available + GMT + GSVA + verified map)
load_pathway_bundle <- function(app_dir, data = NULL, mapping = NULL) {
  dir <- file.path(app_dir, "models")
  paths <- stats::setNames(file.path(dir, PATHWAY_BUNDLE_FILES), names(PATHWAY_BUNDLE_FILES))
  # file.exists() drops names, exactly as in model_panel.R: re-apply them or
  # present[["bundle"]] is "subscript out of bounds".
  present <- stats::setNames(file.exists(paths), names(paths))

  closed <- function(reason, missing = character(0), bundle = NULL, sets = NULL,
                     gmt = NULL, card = NULL, r4_reason = reason) {
    list(
      available = FALSE, r4_ready = FALSE, missing = missing, bundle = bundle,
      gene_sets = sets, gmt = gmt, card = card,
      path = unname(paths[["bundle"]]), reason = reason, r4_reason = r4_reason,
      reason_ui = "The pathway model is not available in this session.",
      r4_reason_ui = "The full-profile route is not available in this session."
    )
  }

  if (!present[["bundle"]]) {
    return(closed(paste0(
      "Pathway bundle not built (missing: ", PATHWAY_BUNDLE_FILES[["bundle"]],
      "). Run scripts/30_train_pathway.R."
    ), missing = PATHWAY_BUNDLE_FILES[["bundle"]]))
  }

  bundle <- tryCatch(readRDS(paths[["bundle"]]), error = function(e) e)
  if (inherits(bundle, "error")) {
    return(closed(paste("Pathway bundle cannot be read:", conditionMessage(bundle))))
  }

  problems <- check_pathway_bundle(bundle, data)
  if (length(problems)) {
    return(closed(paste(
      "Pathway bundle does not match this app:", paste(problems, collapse = "; ")
    )))
  }

  card <- if (present[["card"]]) readLines(paths[["card"]], warn = FALSE) else character(0)

  # ---- R4 assets: GMT, GSVA, verified map ---------------------------------
  r4_problems <- character(0)
  sets <- NULL
  gmt <- NULL
  if (!present[["gmt"]]) {
    r4_problems <- c(r4_problems, paste0(
      "the locked Hallmark GMT is missing (", PATHWAY_BUNDLE_FILES[["gmt"]], ")"
    ))
  } else {
    gmt <- tryCatch(read_hallmark_gmt(paths[["gmt"]]), error = function(e) e)
    if (inherits(gmt, "error")) {
      r4_problems <- c(r4_problems, paste("the GMT cannot be parsed:", conditionMessage(gmt)))
    } else {
      sha <- unname(digest::digest(file = paths[["gmt"]], algo = "sha256"))
      if (!identical(sha, bundle$gmt$sha256)) {
        r4_problems <- c(r4_problems, paste0(
          "the GMT file does not match the hash frozen with the bundle (",
          substr(sha, 1, 12), " vs ", substr(bundle$gmt$sha256, 1, 12), ")"
        ))
      }
      if (!identical(names(gmt$sets), bundle$pathway_names)) {
        r4_problems <- c(r4_problems, paste0(
          "the GMT carries ", length(gmt$sets),
          " gene set(s) in a different order than the bundle's ",
          length(bundle$pathway_names), " pathways"
        ))
      } else {
        sets <- gmt$sets
      }
    }
  }
  if (is.null(mapping) || !isTRUE(mapping$available)) {
    r4_problems <- c(r4_problems, "the verified gene-to-Entrez map is not available")
  }

  list(
    available = TRUE,
    r4_ready = length(r4_problems) == 0L,
    missing = character(0),
    bundle = bundle,
    gene_sets = sets,
    gmt = gmt,
    card = card,
    path = unname(paths[["bundle"]]),
    reason = NA_character_,
    reason_ui = NA_character_,
    r4_reason = if (length(r4_problems)) {
      paste("R4 is closed:", paste(r4_problems, collapse = "; "), ".")
    } else {
      NA_character_
    },
    r4_reason_ui = if (length(r4_problems)) {
      "The full-profile route is not available in this session."
    } else {
      NA_character_
    }
  )
}

# Structural contract shared by the loader and the tests. Returns a character
# vector of problems (empty means usable).
check_pathway_bundle <- function(bundle, data = NULL) {
  problems <- character(0)
  need <- c(
    "contract", "model_id", "bundle_version", "pathway_names", "classes",
    "coefficients", "score_center", "score_scale", "reference_range",
    "gmt", "mapping", "metrics", "split", "training", "ssgsea"
  )
  if (!is.list(bundle)) return("the bundle is not a list")
  absent <- setdiff(need, names(bundle))
  if (length(absent)) return(paste0("missing field(s): ", paste(absent, collapse = ", ")))

  if (!identical(bundle$contract, PATHWAY_CONTRACT)) {
    problems <- c(problems, paste0(
      "contract is ", bundle$contract, ", expected ", PATHWAY_CONTRACT
    ))
  }

  paths <- bundle$pathway_names
  if (!is.character(paths) || !length(paths) || anyDuplicated(paths)) {
    problems <- c(problems, "pathway_names must be distinct strings")
  }
  if (length(paths) != 50L) {
    problems <- c(problems, paste0("expected all 50 Hallmark sets, found ", length(paths)))
  }
  if (is.character(paths) && any(!grepl("^HALLMARK_", paths))) {
    problems <- c(problems, "pathway_names must all start with HALLMARK_")
  }
  if (!identical(as.character(bundle$classes), CLASS_LEVELS)) {
    problems <- c(problems, "classes are not the fixed order BRCA, KIRC, COAD, LUAD, PRAD")
  }

  coef <- bundle$coefficients
  if (!is.matrix(coef) || !is.numeric(coef)) {
    problems <- c(problems, "coefficients must be a numeric matrix")
  } else {
    if (!identical(rownames(coef), c("(Intercept)", paths))) {
      problems <- c(problems, "coefficient rows are not (Intercept) + pathway_names in order")
    }
    if (!identical(colnames(coef), CLASS_LEVELS)) {
      problems <- c(problems, "coefficient columns are not the five classes in order")
    }
    if (any(!is.finite(coef))) problems <- c(problems, "coefficients contain non-finite values")
  }

  centre <- bundle$score_center
  spread <- bundle$score_scale
  if (!is.numeric(centre) || !identical(names(centre), paths)) {
    problems <- c(problems, "score_center must be named by pathway_names in order")
  }
  if (!is.numeric(spread) || !identical(names(spread), paths)) {
    problems <- c(problems, "score_scale must be named by pathway_names in order")
  }
  if (is.numeric(spread) && any(!is.finite(spread) | spread <= 0)) {
    problems <- c(problems, "score_scale must be finite and positive")
  }

  ref <- bundle$reference_range
  if (!is.data.frame(ref) || !identical(ref$pathway, paths)) {
    problems <- c(problems, "reference_range must carry one row per pathway, in order")
  } else if (!all(c("p01", "p50", "p99") %in% names(ref)) ||
             any(!is.finite(as.matrix(ref[, c("p01", "p50", "p99")])))) {
    problems <- c(problems, "reference_range percentiles are missing or non-finite")
  }

  gmt <- bundle$gmt
  if (!is.list(gmt) || !all(c("release", "url", "sha256", "downloaded_at") %in% names(gmt))) {
    problems <- c(problems, "gmt must record release, url, sha256 and downloaded_at")
  } else if (nchar(gmt$sha256) != 64L) {
    problems <- c(problems, "gmt$sha256 is not a SHA-256 hex string")
  }

  mp <- bundle$mapping
  if (!is.list(mp) || !all(c("mapping_id", "n_mapped", "n_features") %in% names(mp))) {
    problems <- c(problems, "mapping must record mapping_id, n_mapped and n_features")
  }

  ss <- bundle$ssgsea
  if (!is.list(ss) || !identical(as.logical(ss$normalize), FALSE)) {
    problems <- c(
      problems,
      "ssgsea$normalize must be FALSE (single-sample scores must not depend on the batch)"
    )
  }

  if (!is.null(data) && !is.null(bundle$mapping$n_features) &&
      !identical(as.integer(bundle$mapping$n_features), as.integer(data$n_features))) {
    problems <- c(problems, paste0(
      "bundle was trained on ", bundle$mapping$n_features,
      " features, this pack has ", data$n_features
    ))
  }

  problems
}

# ---- R4: profile -> gene matrix -> ssGSEA ----------------------------------

# The R4 feature axis: the verified map's gene_XX columns. It is not stored in
# the bundle - 20k string keys belong to the map, not to the model - so the
# bundle records only how many there were, and the map is refused unless it
# still describes the loaded matrix.
profile_features <- function(bundle, mapping) {
  if (is.null(mapping) || !isTRUE(mapping$available)) {
    stop("The verified gene-to-Entrez map is not available.", call. = FALSE)
  }
  as.character(mapping$table$feature)
}

# genes x samples numeric matrix with Entrez rownames, from a data.frame that
# carries the gene_XX columns (input order preserved).
profile_gene_matrix <- function(df, features, mapping) {
  X <- as.matrix(df[, features, drop = FALSE])
  storage.mode(X) <- "double"
  entrez <- as.character(mapping$table$entrez[match(features, mapping$table$feature)])
  if (anyNA(entrez)) stop("Some gene_XX columns have no Entrez id in the map.", call. = FALSE)
  mat <- t(X)
  rownames(mat) <- entrez
  mat
}

# The 50 ssGSEA scores of one profile (genes x 1 matrix, Entrez rownames).
# normalize = FALSE is the whole point: see the file header.
score_pathways_one <- function(profile, gene_sets, min_overlap = 10L, max_size = 500L,
                               alpha = 0.25) {
  if (!is.matrix(profile) || ncol(profile) != 1L) {
    stop("score_pathways_one() expects a genes x 1 matrix.", call. = FALSE)
  }
  scores <- ssgsea_scores(
    profile, gene_sets, alpha = alpha,
    min_size = as.integer(min_overlap), max_size = as.integer(max_size)
  )
  out <- as.numeric(scores[, 1])
  names(out) <- rownames(scores)
  out
}

# Base-R ssGSEA (Barbie et al. 2009), matching GSVA's ssgsea(normalize = FALSE)
# exactly: ranks are average ranks truncated to integers, genes are ordered by
# decreasing rank, and each set's score is the difference between the weighted
# hit CDF and the uniform miss CDF, summed over the ranked list.
#
# Why not GSVA: loading it pulls in SummarizedExperiment and its dependency
# stack, about 580 MB of resident R heap. On the 1 GB shinyapps.io instance the
# scoring process was killed (exit 137) even when isolated in a child process.
# This implementation needs no package and matched GSVA to 0.000e+00 on the
# shipped example (50 sets x 3 samples). test-p8 pins that result.
ssgsea_scores <- function(mat, gene_sets, alpha = 0.25, min_size = 10L,
                          max_size = 500L) {
  n <- nrow(mat)
  ids <- rownames(mat)
  idx <- lapply(gene_sets, function(g) which(ids %in% g))
  keep <- lengths(idx) >= min_size & lengths(idx) <= max_size
  idx <- idx[keep]
  if (!length(idx)) {
    return(matrix(numeric(0), nrow = 0, ncol = ncol(mat)))
  }
  ranks <- apply(mat, 2, rank, ties.method = "average")
  ranks <- floor(ranks)
  out <- matrix(NA_real_, nrow = length(idx), ncol = ncol(mat),
                dimnames = list(names(idx), colnames(mat)))
  for (j in seq_len(ncol(mat))) {
    r <- ranks[, j]
    ord <- order(r, decreasing = TRUE)
    pos <- integer(n)
    pos[ord] <- seq_len(n)
    ra <- r^alpha
    for (s in seq_along(idx)) {
      gi <- idx[[s]]
      p <- pos[gi]
      w <- ra[gi]
      out[s, j] <- sum(w * (n - p + 1)) / sum(w) -
        (n * (n + 1) / 2 - sum(n - p + 1)) / (n - length(gi))
    }
  }
  out
}

# Batch scoring for R4: one GSVA call over all rows, then the bundle's pathway
# order. Because normalize = FALSE each column equals the single-sample score
# (asserted by the training script and by test-p8.R).
score_profile <- function(df, bundle, mapping, app_dir, progress = NULL) {
  tick <- function(value, detail) {
    if (is.function(progress)) progress(value, detail)
  }
  tick(0.05, "Loading the locked gene sets")
  sets <- load_gmt_sets(app_dir, bundle)
  tick(0.20, "Mapping genes to Entrez ids")
  mat <- profile_gene_matrix(df, profile_features(bundle, mapping), mapping)
  tick(0.35, "Scoring 50 pathways")
  scores <- ssgsea_scores(
    mat, sets,
    alpha = bundle$ssgsea$alpha,
    min_size = as.integer(bundle$ssgsea$min_size),
    max_size = as.integer(bundle$ssgsea$max_size)
  )
  tick(0.90, "Checking pathway coverage")
  missing_sets <- setdiff(bundle$pathway_names, rownames(scores))
  if (length(missing_sets)) {
    stop(
      "This profile has too few mapped genes for ", length(missing_sets),
      " pathway(s): ", paste(utils::head(missing_sets, 5), collapse = ", "),
      ". R4 needs at least ", bundle$ssgsea$min_size, " mapped genes per set.",
      call. = FALSE
    )
  }
  out <- as.data.frame(t(scores[bundle$pathway_names, , drop = FALSE]), check.names = FALSE)
  ids <- if ("sample_id" %in% names(df)) as.character(df$sample_id) else
    sprintf("row_%02d", seq_len(nrow(df)))
  out <- cbind(data.frame(sample_id = ids, check.names = FALSE), out)
  rownames(out) <- NULL
  attr(out, "pathway_names") <- bundle$pathway_names
  attr(out, "coverage") <- profile_coverage_rows(df, bundle, mapping, sets)
  tick(1, "Done")
  out
}

# ---- validation ------------------------------------------------------------

# Input check for R4. The route is a FULL profile, so the complete feature axis
# is required - a 15-gene panel scored here would produce meaningless ssGSEA
# ranks. Structural problems block; nothing is ever filled in silently.
validate_profile <- function(df, bundle, mapping, gene_sets) {
  base <- validate_panel_input(
    df,
    features = profile_features(bundle, mapping),
    ranges = NULL
  )
  if (!isTRUE(base$ok)) {
    base$coverage <- NULL
    return(base)
  }
  feats <- profile_features(bundle, mapping)
  entrez <- as.character(mapping$table$entrez[match(feats, mapping$table$feature)])
  universe <- unique(unlist(gene_sets, use.names = FALSE))
  present <- vapply(gene_sets, function(s) length(intersect(s, entrez)), integer(1))
  base$coverage <- data.frame(
    item = c(
      "gene_XX columns in the file",
      "mapped to an Entrez id",
      "Hallmark genes in the locked GMT",
      "Hallmark genes covered by this file",
      "pathways with enough genes to score",
      "minimum genes required per pathway"
    ),
    value = c(
      ncol(as.matrix(df[, feats, drop = FALSE])),
      sum(!is.na(entrez)),
      length(universe),
      length(intersect(universe, entrez)),
      sum(present >= bundle$ssgsea$min_size),
      bundle$ssgsea$min_size
    ),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  if (any(present < bundle$ssgsea$min_size)) {
    thin <- names(present)[present < bundle$ssgsea$min_size]
    msg <- paste0(
      sum(present < bundle$ssgsea$min_size),
      " pathway(s) would have fewer than ", bundle$ssgsea$min_size,
      " mapped genes: ", paste(utils::head(thin, 5), collapse = ", "), "."
    )
    base$errors <- c(base$errors, msg)
    base$issues <- issues_frame(
      base$issues,
      new_issue("error", "coverage", msg, columns = thin)
    )
    base$ok <- FALSE
    base$rows_scored <- 0L
  }
  base
}

# Per-pathway coverage for the displayed report: set size, genes present in the
# uploaded profile, and whether GSVA can score it at all.
profile_coverage_rows <- function(df, bundle, mapping, gene_sets) {
  feats <- intersect(profile_features(bundle, mapping), names(df))
  entrez <- as.character(mapping$table$entrez[match(feats, mapping$table$feature)])
  entrez <- entrez[!is.na(entrez)]
  sets <- gene_sets[bundle$pathway_names]
  sizes <- vapply(sets, length, integer(1))
  present <- vapply(sets, function(s) length(intersect(s, entrez)), integer(1))
  data.frame(
    pathway = bundle$pathway_names,
    set_size = sizes,
    genes_present = present,
    share = present / sizes,
    scorable = present >= bundle$ssgsea$min_size,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

# ---- R5: 50 scores -> 8 columns -------------------------------------------

# Validate a score table against the bundle: exact names, numeric, no NA/Inf,
# plus the training reference band (warnings only, never a block).
pathway_input_check <- function(df, bundle) {
  ranges <- data.frame(
    feature = bundle$reference_range$pathway,
    p01 = bundle$reference_range$p01,
    p99 = bundle$reference_range$p99,
    stringsAsFactors = FALSE
  )
  validate_panel_input(df, features = bundle$pathway_names, ranges = ranges)
}

score_matrix <- function(df, bundle) {
  paths <- bundle$pathway_names
  X <- as.matrix(df[, paths, drop = FALSE])
  storage.mode(X) <- "double"
  centre <- as.numeric(bundle$score_center[paths])
  spread <- as.numeric(bundle$score_scale[paths])
  sweep(sweep(X, 2L, centre, "-"), 2L, spread, "/")
}

# Raw class probabilities from 50 pathway scores (n x 5, CLASS_LEVELS order).
score_pathway_classifier <- function(df, bundle) {
  coef <- bundle$coefficients
  paths <- bundle$pathway_names
  Xs <- score_matrix(df, bundle)
  eta <- Xs %*% coef[paths, , drop = FALSE]
  eta <- sweep(eta, 2L, coef["(Intercept)", ], "+")
  eta <- eta - apply(eta, 1L, max)
  p <- exp(eta)
  p / rowSums(p)
}

# The fixed eight-column result, one row per input row, input order preserved.
predict_pathway <- function(scores, bundle) {
  if (!is.list(bundle) || is.null(bundle$pathway_names)) {
    stop("Pathway bundle unavailable.", call. = FALSE)
  }
  check <- pathway_input_check(scores, bundle)
  if (!isTRUE(check$ok)) {
    stop(paste(check$errors, collapse = "\n"), call. = FALSE)
  }
  p <- score_pathway_classifier(scores, bundle)
  ids <- if ("sample_id" %in% names(scores)) as.character(scores$sample_id) else
    sprintf("row_%02d", seq_len(nrow(scores)))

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

# ---- page support ----------------------------------------------------------

# The R5 contract table: the 50 names in bundle order with the training
# reference band, so a supplied score can be compared with the training set.
pathway_contract_rows <- function(bundle) {
  ref <- bundle$reference_range
  data.frame(
    rank = seq_len(nrow(ref)),
    pathway = ref$pathway,
    set_size = as.integer(ref$set_size),
    train_mean = sprintf("%.3f", ref$center),
    train_sd = sprintf("%.3f", ref$scale),
    p01 = sprintf("%.3f", ref$p01),
    p50 = sprintf("%.3f", ref$p50),
    p99 = sprintf("%.3f", ref$p99),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

read_pathway_profile_example <- function(app_dir) {
  path <- file.path(app_dir, "examples", "example_profile.csv")
  if (!file.exists(path)) return(NULL)
  read_input_csv(path)
}

read_pathway_score_example <- function(app_dir, bundle) {
  path <- file.path(app_dir, "examples", "example_pathway_scores.csv")
  if (!file.exists(path)) return(NULL)
  df <- read_input_csv(path)
  keep <- intersect(c("sample_id", "class", bundle$pathway_names), names(df))
  df[, keep, drop = FALSE]
}

# Header-only template: exactly sample_id plus the 50 pathway columns, in order.
pathway_score_template_frame <- function(bundle) {
  template <- data.frame(sample_id = character(0), check.names = FALSE)
  for (p in bundle$pathway_names) template[[p]] <- numeric(0)
  template
}

pathway_metric_rows <- function(bundle) {
  m <- bundle$metrics
  data.frame(
    metric = c(
      "Pathway inputs",
      "5-fold CV balanced accuracy",
      "Holdout balanced accuracy",
      "Holdout accuracy",
      "Holdout samples",
      "Engine",
      "ssGSEA normalization"
    ),
    value = c(
      as.character(length(bundle$pathway_names)),
      sprintf("%.3f (sd %.3f)", m$cv_balanced_accuracy, m$cv_balanced_accuracy_sd),
      sprintf("%.3f", m$holdout_balanced_accuracy),
      sprintf("%.3f", m$holdout_accuracy),
      as.character(m$holdout_n),
      paste(bundle$engine, "multinomial, alpha =", bundle$alpha),
      "none (normalize = FALSE)"
    ),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

pathway_confusion_frame <- function(bundle) {
  conf <- bundle$metrics$confusion
  out <- data.frame(truth = rownames(conf), conf, check.names = FALSE,
                    stringsAsFactors = FALSE)
  rownames(out) <- NULL
  names(out)[-1] <- paste0("pred_", names(conf))
  out
}

# The strongest positive and negative loadings per class: the interpretable
# part of a linear pathway classifier, and honest about being one.
pathway_loadings <- function(bundle, n = 4L) {
  coef <- bundle$coefficients[bundle$pathway_names, , drop = FALSE]
  out <- do.call(rbind, lapply(CLASS_LEVELS, function(cl) {
    b <- coef[, cl]
    up <- utils::head(order(b, decreasing = TRUE), n)
    down <- utils::head(order(b, decreasing = FALSE), n)
    data.frame(
      class = cl,
      direction = c(rep("higher", n), rep("lower", n)),
      pathway = c(names(b)[up], names(b)[down]),
      coefficient = c(as.numeric(b[up]), as.numeric(b[down])),
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  }))
  rownames(out) <- NULL
  out
}

pathway_split_note <- function(bundle) {
  s <- bundle$split
  paste0(
    s$n_train, " training / ", s$n_test, " test samples. ", s$source, ". ",
    "Teammate A's split was not delivered, so a comparison with main model is indicative only."
  )
}
