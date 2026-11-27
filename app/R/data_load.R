# ---------------------------------------------------------------------------
# Data access layer.
#
# global.R calls load_data_pack() once at startup. That function reads the four
# runtime files built by scripts/00_build_app_data.R, proves the invariants the
# rest of the app relies on (dimensions, feature names, class order, label
# alignment, NA/Inf counts, dictionary and PCA shape) and returns one list.
# Every module talks only to that list, so a bad pack fails at start-up with a
# precise message instead of surfacing as a wrong number in a table.
#
# A missing pack (fresh clone, not built yet) falls back to a small synthetic
# matrix so the interface still opens; a present but invalid pack stops.
# ---------------------------------------------------------------------------

# A function, not a top-level constant: Shiny sources R/*.R in alphabetical
# order before global.R, so data_load.R may be evaluated before palette.R has
# defined CLASS_LEVELS.
expected_data <- function() {
  list(
    n_samples = 801L,
    n_features = 20531L,
    classes = CLASS_LEVELS,
    class_counts = c(BRCA = 300L, KIRC = 146L, COAD = 78L, LUAD = 141L, PRAD = 136L),
    pca_rank = 10L
  )
}

DATA_PACK_FILES <- c(
  matrix = "expr_matrix.rds",
  labels = "labels.rds",
  feature_dict = "feature_dict.rds",
  pca = "pca.rds"
)

pack_fail <- function(...) stop(..., call. = FALSE)

# Proves every invariant the modules rely on. Kept separate from the file I/O so
# the rules can be exercised directly (tests build a three-row pack and break one
# rule at a time); it returns the values the caller needs for its log line.
check_data_pack <- function(mat, labels, dict, pca, expected = expected_data()) {
  # global.R passes a partial `expected` (shape and class order from the app
  # facts); the audited counts and PCA rank stay defined in one place here.
  if (is.null(expected$class_counts)) expected$class_counts <- expected_data()$class_counts
  if (is.null(expected$pca_rank)) expected$pca_rank <- expected_data()$pca_rank
  if (!identical(names(expected$class_counts), expected$classes)) {
    pack_fail("Internal contract error: class counts are not keyed in CLASS_LEVELS order.")
  }

  # ---- matrix --------------------------------------------------------------
  if (!is.matrix(mat) || !is.numeric(mat)) {
    pack_fail("expr_matrix.rds is not a numeric matrix.")
  }
  if (!identical(dim(mat), c(expected$n_samples, expected$n_features))) {
    pack_fail(
      "expr_matrix.rds is ", nrow(mat), " x ", ncol(mat),
      "; expected ", expected$n_samples, " x ", expected$n_features, "."
    )
  }
  expected_features <- sprintf("gene_%d", 0:(expected$n_features - 1L))
  if (!identical(colnames(mat), expected_features)) {
    pack_fail("expr_matrix.rds column names are not gene_0 ... gene_20530.")
  }
  if (!identical(rownames(mat), sprintf("sample_%d", 0:(expected$n_samples - 1L)))) {
    pack_fail("expr_matrix.rds row names are not sample_0 ... sample_800.")
  }
  n_na <- sum(is.na(mat))
  if (n_na != 0L) pack_fail("expr_matrix.rds contains ", n_na, " NA value(s).")
  if (any(!is.finite(mat))) pack_fail("expr_matrix.rds contains non-finite values.")

  # ---- labels --------------------------------------------------------------
  if (!is.factor(labels)) pack_fail("labels.rds is not a factor.")
  if (length(labels) != nrow(mat)) {
    pack_fail("labels.rds has ", length(labels), " entries for ", nrow(mat), " rows.")
  }
  if (!identical(levels(labels), expected$classes)) {
    pack_fail(
      "labels.rds class order is ", paste(levels(labels), collapse = ", "),
      "; expected ", paste(expected$classes, collapse = ", "), "."
    )
  }
  if (anyNA(labels)) pack_fail("labels.rds contains NA class labels.")
  if (!identical(names(labels), rownames(mat))) {
    pack_fail("labels.rds is not aligned to the matrix row order.")
  }
  class_counts <- table(labels)
  if (any(class_counts == 0L)) {
    pack_fail(
      "labels.rds has an empty class: ",
      paste(names(class_counts)[class_counts == 0L], collapse = ", "), "."
    )
  }
  observed_counts <- as.integer(class_counts[expected$classes])
  wanted_counts <- as.integer(expected$class_counts[expected$classes])
  if (!identical(observed_counts, wanted_counts)) {
    pack_fail(
      "labels.rds class counts are ",
      paste(sprintf("%s %d", expected$classes, observed_counts), collapse = ", "),
      "; expected ",
      paste(sprintf("%s %d", expected$classes, wanted_counts), collapse = ", "), "."
    )
  }

  # ---- feature dictionary --------------------------------------------------
  dict_columns <- c(
    "feature", "index", "type", "min", "p01", "median", "p99", "max",
    "mean", "sd", "n_zero", "n_na", "is_constant"
  )
  if (!is.data.frame(dict) || !identical(names(dict), dict_columns)) {
    pack_fail("feature_dict.rds does not have the expected columns.")
  }
  if (nrow(dict) != ncol(mat) || !identical(dict$feature, colnames(mat))) {
    pack_fail("feature_dict.rds rows do not match the matrix columns.")
  }
  if (sum(dict$n_na) != 0L) pack_fail("feature_dict.rds reports missing values.")
  stat_columns <- c("min", "p01", "median", "p99", "max", "mean", "sd")
  if (!all(vapply(dict[stat_columns], is.numeric, logical(1)))) {
    pack_fail("feature_dict.rds statistics are not numeric.")
  }
  if (any(!is.finite(as.matrix(dict[stat_columns])))) {
    pack_fail("feature_dict.rds contains non-finite range or moment statistics.")
  }
  if (any(dict$n_zero < 0L) || any(dict$n_zero > expected$n_samples)) {
    pack_fail("feature_dict.rds n_zero falls outside 0 ... ", expected$n_samples, ".")
  }

  # ---- PCA -----------------------------------------------------------------
  if (!is.list(pca) || is.null(pca$scores) || is.null(pca$rank)) {
    pack_fail("pca.rds is not a PCA bundle.")
  }
  if (!identical(as.integer(pca$rank), as.integer(expected$pca_rank))) {
    pack_fail("pca.rds rank is ", pca$rank, "; expected ", expected$pca_rank, ".")
  }
  if (!is.data.frame(pca$scores) ||
      !identical(pca$scores$sample_id, rownames(mat)) ||
      !identical(as.character(pca$scores$class), as.character(labels))) {
    pack_fail("pca.rds scores are not aligned to samples and classes.")
  }
  pc_columns <- grep("^PC[0-9]+$", names(pca$scores), value = TRUE)
  if (length(pc_columns) != expected$pca_rank ||
      ncol(pca$scores) != 2L + expected$pca_rank) {
    pack_fail(
      "pca.rds scores carry ", length(pc_columns), " PC columns in ", ncol(pca$scores),
      " total; expected ", expected$pca_rank, " PCs after sample_id and class."
    )
  }
  if (any(!is.finite(as.matrix(pca$scores[pc_columns])))) {
    pack_fail("pca.rds scores contain non-finite coordinates.")
  }
  if (length(pca$var_explained) != expected$pca_rank) {
    pack_fail("pca.rds var_explained length does not match its rank.")
  }
  if (any(!is.finite(pca$var_explained)) ||
      any(pca$var_explained < 0) || any(pca$var_explained > 1)) {
    pack_fail("pca.rds var_explained is not a finite vector of proportions.")
  }

  list(n_na = n_na, class_counts = class_counts, pca_rank = as.integer(pca$rank))
}

# Loads and checks app/data/*.rds. Returns
#   list(ok, missing, data, checks, elapsed_sec)
# `ok = FALSE` means a file is absent (the caller may fall back to demo data);
# a present file that cannot be read or breaks an invariant calls stop().
load_data_pack <- function(app_dir, expected = expected_data()) {
  data_dir <- file.path(app_dir, "data")
  paths <- file.path(data_dir, DATA_PACK_FILES)
  names(paths) <- names(DATA_PACK_FILES)
  present <- file.exists(paths)

  if (!all(present)) {
    return(list(
      ok = FALSE,
      missing = unname(DATA_PACK_FILES[!present]),
      data = NULL,
      checks = character(0),
      elapsed_sec = 0
    ))
  }

  t0 <- Sys.time()
  read_one <- function(key) {
    tryCatch(
      readRDS(paths[[key]]),
      error = function(e) {
        pack_fail(
          "Data pack file cannot be read: ", paths[[key]], "\n  ",
          conditionMessage(e), "\n  Rebuild it with scripts/00_build_app_data.R."
        )
      }
    )
  }

  mat <- read_one("matrix")
  labels <- read_one("labels")
  dict <- read_one("feature_dict")
  pca <- read_one("pca")

  info <- check_data_pack(mat, labels, dict, pca, expected)
  n_na <- info$n_na
  class_counts <- info$class_counts

  checks <- c(
    sprintf("matrix %d x %d", nrow(mat), ncol(mat)),
    sprintf("features %s ... %s", colnames(mat)[1], colnames(mat)[ncol(mat)]),
    sprintf("NA = %d", n_na),
    sprintf("classes %d (%s)", length(levels(labels)),
            paste(sprintf("%s %d", levels(labels), as.integer(class_counts)), collapse = ", ")),
    "labels aligned",
    sprintf("feature_dict %d rows", nrow(dict)),
    sprintf("PCA %d PCs (%.1f%% variance)", pca$rank, 100 * sum(pca$var_explained))
  )

  # P24: the browsing matrix lives in a cache environment so the app can
  # release it before a heavy prediction and reload it from the same file on
  # the next browse. `matrix` stays NULL on real packs; demo and
  # test packs still carry one and are returned as-is.
  cache <- new.env(parent = emptyenv())
  cache$matrix <- mat

  list(
    ok = TRUE,
    missing = character(0),
    data = list(
      matrix = NULL,
      matrix_path = paths[["matrix"]],
      matrix_cache = cache,
      na_count = n_na,
      sample_id = rownames(mat),
      labels = labels,
      feature_names = colnames(mat),
      n_samples = nrow(mat),
      n_features = ncol(mat),
      feature_dict = dict,
      pca = pca,
      is_demo = FALSE,
      note = paste(
        "Real UCI Gene Expression Cancer RNA-Seq matrix; anonymized gene_XX keys;",
        "expression units undocumented."
      )
    ),
    checks = checks,
    elapsed_sec = as.numeric(difftime(Sys.time(), t0, units = "secs"))
  )
}

# ---------------------------------------------------------------------------
# Demo fallback: only used when the pack is absent. The interface keeps every
# view alive, but the tile numbers still describe the target dataset, and each
# view that shows this matrix is badged.
# ---------------------------------------------------------------------------

DEMO_FEATURES <- sprintf("gene_%d", 0:11)

DEMO_NOTE <- paste(
  "Synthetic placeholder values generated for the layout skeleton.",
  "They are random numbers, not expression measurements, and must not be",
  "read as biology. Build app/data/ with scripts/00_build_app_data.R to replace them."
)

# Deterministic demo matrix: n_per_class samples per cancer class, 12 features,
# a class-specific shift so that plots and filters show visible structure.
demo_dataset <- function(n_per_class = 18L, seed = 20261107L) {
  feature_names <- DEMO_FEATURES
  sample_id <- unlist(
    lapply(CLASS_LEVELS, function(cl) {
      sprintf("demo_%s_%02d", tolower(cl), seq_len(n_per_class))
    }),
    use.names = FALSE
  )
  labels <- factor(rep(CLASS_LEVELS, each = n_per_class), levels = CLASS_LEVELS)
  n <- length(sample_id)

  set.seed(seed)
  mat <- matrix(
    stats::rnorm(n * length(feature_names), mean = 6, sd = 1.1),
    nrow = n,
    dimnames = list(sample_id, feature_names)
  )

  class_shift <- c(BRCA = 0.6, KIRC = -0.5, COAD = 0.1, LUAD = -0.9, PRAD = 1.1)
  feature_weight <- seq(0.4, 1.6, length.out = length(feature_names))
  mat <- mat + outer(class_shift[as.character(labels)], feature_weight)
  mat <- round(mat, 3)

  list(
    matrix = mat,
    sample_id = sample_id,
    labels = labels,
    feature_names = feature_names,
    n_samples = n,
    n_features = length(feature_names),
    feature_dict = NULL,
    pca = NULL,
    is_demo = TRUE,
    note = DEMO_NOTE
  )
}

# Rows of the loaded matrix as a data.frame: sample_id, class, then features.
# The browsing matrix, loaded from app/data/expr_matrix.rds on demand. Demo and
# test packs carry `matrix` directly and are returned unchanged. A released
# cache is refilled here, so a page after an R4 score pays one read (~1.1 s),
# not a broken table.
ensure_matrix <- function(data = app_data) {
  if (is.null(data)) return(NULL)
  if (!is.null(data$matrix)) return(data$matrix)
  cache <- data$matrix_cache
  if (is.null(cache)) return(NULL)
  if (!is.null(cache$matrix)) return(cache$matrix)
  mat <- readRDS(data$matrix_path)
  cache$matrix <- mat
  mat
}

# Drop the resident matrix (about 131 MB) and return the memory to the OS. The
# next ensure_matrix() reloads it. Kept for callers that want the resident
# matrix back before a memory-heavy step.
release_browsing_matrix <- function(data = app_data) {
  if (is.null(data) || !is.null(data$matrix)) return(invisible(FALSE))
  cache <- data$matrix_cache
  if (is.null(cache) || is.null(cache$matrix)) return(invisible(FALSE))
  rm(list = "matrix", envir = cache)
  invisible(gc())
  invisible(TRUE)
}

panel_frame <- function(data = app_data, rows = seq_len(data$n_samples)) {
  df <- data.frame(
    sample_id = data$sample_id[rows],
    class = as.character(data$labels[rows]),
    check.names = FALSE
  )
  mat <- ensure_matrix(data)
  cbind(df, as.data.frame(mat[rows, , drop = FALSE], check.names = FALSE))
}

# Two-row example for the manual / panel routes (R2, R3): one real row from
# each of the first two classes, so the placeholder scorer shows a visibly
# different profile per row.
panel_example <- function(data = app_data, rows = NULL) {
  if (is.null(rows)) {
    rows <- vapply(
      CLASS_LEVELS[1:2],
      function(cl) which(data$labels == cl)[1],
      integer(1)
    )
  }
  rows <- intersect(as.integer(rows), seq_len(data$n_samples))
  panel_frame(data, rows)
}

# Placeholder panel features until panel model freezes its K in P7. These are real
# columns of the loaded matrix (first 12), not synthetic names.
panel_features <- function(data = app_data) {
  utils::head(data$feature_names, 12L)
}

# CSV uploads can be 20,531 columns wide. utils::read.csv() re-scans a file once
# per column and took 100.6 s on the 3 x 20,533 profile example; data.table::fread
# reads the same frame in 0.5 s and the values are identical. Every prediction
# route reads through this one function, with read.csv as the fallback for a file
# fread refuses.
read_input_csv <- function(path) {
  df <- tryCatch(
    data.table::fread(path, check.names = FALSE, showProgress = FALSE,
                      data.table = FALSE),
    error = function(e) NULL,
    warning = function(w) NULL
  )
  if (!is.null(df) && is.data.frame(df) && ncol(df) > 0L) {
    return(coerce_blank_numeric(df))
  }
  coerce_blank_numeric(
    utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE)
  )
}

# fread keeps a numeric column as character when one cell is empty, so an NA row
# would surface as "non-numeric column" instead of a located missing value. A
# character column whose every non-blank cell parses as a number is therefore
# converted, with the blanks becoming NA; a column that holds real text keeps
# its type and is still refused as non-numeric. This never fills a value in.
# A column of blanks arrives as logical NA from fread; it has no type of its own,
# so it is represented as a numeric NA column too.
coerce_blank_numeric <- function(df) {
  convertible <- vapply(
    df, function(x) is.character(x) || is.logical(x), logical(1)
  )
  if (!any(convertible)) return(df)
  for (j in which(convertible)) {
    v <- df[[j]]
    if (is.logical(v)) {
      if (all(is.na(v))) df[[j]] <- rep(NA_real_, length(v))
      next
    }
    blank <- is.na(v) | !nzchar(trimws(v))
    if (all(blank)) {
      df[[j]] <- rep(NA_real_, length(v))
      next
    }
    if (!any(blank)) next
    num <- suppressWarnings(as.numeric(v[!blank]))
    if (anyNA(num)) next
    out <- rep(NA_real_, length(v))
    out[!blank] <- num
    df[[j]] <- out
  }
  df
}

# Default choice for the Feature Explorer: the highest-variance columns, so the
# first view shows structure instead of near-constant genes. Falls back to the
# first columns for a demo pack without a dictionary.
default_features <- function(data = app_data, k = 6L) {
  k <- min(as.integer(k), data$n_features)
  dict <- data$feature_dict
  if (is.null(dict)) return(utils::head(data$feature_names, k))
  ord <- order(dict$sd, decreasing = TRUE)
  dict$feature[ord[seq_len(k)]]
}

# Parse a literal sample query. Accepted tokens:
#   sample_12 | 12 | SAMPLE_12     -> one exact key
#   demo_brca_01                   -> any literal id (demo fallback)
#   1-100 | 1~100 | sample_1-sample_100 -> inclusive numeric range
# Tokens are separated by comma, semicolon or newline; spaces are allowed
# around the -/~ of a range. This is not a substring search: sample_1 never
# matches sample_10.
parse_sample_query <- function(query, sample_ids) {
  q <- trimws(if (is.null(query)) "" else as.character(query))
  empty <- list(
    ids = sample_ids, empty = TRUE,
    unknown = character(0), invalid = character(0)
  )
  if (!nzchar(q)) return(empty)
  terms <- trimws(unlist(strsplit(q, "[,;\n]+"), use.names = FALSE))
  terms <- terms[nzchar(terms)]
  if (!length(terms)) return(empty)

  map <- stats::setNames(sample_ids, sub("^sample_", "", tolower(sample_ids)))
  ids <- character(0)
  unknown <- character(0)
  invalid <- character(0)

  for (term in terms) {
    # 1. Any literal id wins: covers demo_brca_01 and the shipped sample_* ids.
    literal <- match(tolower(term), tolower(sample_ids))
    if (!is.na(literal)) {
      ids <- c(ids, sample_ids[literal])
      next
    }

    # 2. sample_010 must not silently become sample_10.
    if (grepl("^sample[_-][0-9]+$", term, ignore.case = TRUE)) {
      unknown <- c(unknown, term)
      next
    }

    m <- regmatches(term, regexec(
      "^(?:sample[_-]?)?([0-9]+)(?:\\s*[-~]\\s*(?:sample[_-]?)?([0-9]+))?$",
      term, ignore.case = TRUE
    ))[[1]]
    if (!length(m)) {
      invalid <- c(invalid, term)
      next
    }
    a <- as.integer(m[2])
    b <- if (length(m) >= 3L && nzchar(m[3])) as.integer(m[3]) else a
    if (is.na(a) || is.na(b) || b < a) {
      invalid <- c(invalid, term)
      next
    }
    # A malformed range such as 1-999999999 must not build a giant vector.
    if ((as.numeric(b) - a + 1) > length(sample_ids)) {
      invalid <- c(invalid, term)
      next
    }
    seq <- a:b
    hit <- unname(map[as.character(seq)])
    ids <- c(ids, hit[!is.na(hit)])
    miss <- seq[is.na(hit)]
    if (length(miss)) unknown <- c(unknown, paste0("sample_", miss))
  }
  list(
    ids = unique(ids), empty = FALSE,
    unknown = unique(unknown), invalid = unique(invalid)
  )
}

# The one predicate behind the Dataset Explorer's table, caption and filtered
# download, so the three cannot disagree. A full ID is a token, not a
# substring: sample_1 matches only sample_1.
filter_sample_rows <- function(data, classes, query = "") {
  classes <- if (is.null(classes)) CLASS_LEVELS else as.character(classes)
  keep <- as.character(data$labels) %in% classes
  parsed <- parse_sample_query(query, data$sample_id)
  if (!isTRUE(parsed$empty)) keep <- keep & data$sample_id %in% parsed$ids
  which(keep)
}

# Render guard shared by the Dataset Explorer table and (from P4) the heatmap:
# a selection may be filtered but never unbounded. With the shipped 801 x 20,531
# pack the row cap cannot trigger today; it exists so a larger pack, or a table
# that stops being server-side, is refused with a message instead of being sent
# to the browser. The feature cap is the same 20 the selector enforces, so a
# hand-made request cannot exceed it either.
check_selection_limits <- function(n_rows, n_features, limits = dataset_limits()) {
  problems <- character(0)
  if (n_rows > limits$max_rows) {
    problems <- c(problems, sprintf(
      "%s samples are selected; at most %s can be rendered at once. Narrow the filters.",
      format(n_rows, big.mark = ","), format(limits$max_rows, big.mark = ",")
    ))
  }
  if (n_features > limits$max_features) {
    problems <- c(problems, sprintf(
      "%d features are selected; at most %d can be shown. Remove %d in the feature selector.",
      n_features, limits$max_features, n_features - limits$max_features
    ))
  }
  list(
    ok = length(problems) == 0L,
    problems = problems,
    message = paste(problems, collapse = " ")
  )
}

# P1/P50/P99 reference range. The dictionary is precomputed at build time; fall
# back to the matrix only for a demo pack without one.
feature_reference_range <- function(data, feature) {
  dict <- data$feature_dict
  if (!is.null(dict)) {
    row <- dict[dict$feature == feature, , drop = FALSE]
    if (nrow(row) == 1L) return(c(row$p01, row$median, row$p99))
  }
  v <- ensure_matrix(data)[, feature]
  stats::quantile(v, probs = c(0.01, 0.5, 0.99), names = FALSE, na.rm = TRUE)
}

# ---------------------------------------------------------------------------
# UI-only placeholder scorer.
#
# This exists so the P0/P1 interface can exercise the preview -> validate ->
# predict -> export flow end to end. It is NOT a model: probabilities are a
# deterministic transform of the row values, the output is badged as a
# placeholder, and P7 replaces it with the trained panel model bundle.
# ---------------------------------------------------------------------------
placeholder_predict <- function(df, features = panel_features(), classes = CLASS_LEVELS) {
  stopifnot(all(features %in% names(df)))
  X <- as.matrix(df[, features, drop = FALSE])
  w <- seq(-1, 1, length.out = length(features))
  raw <- as.numeric(X %*% w)
  spread <- stats::sd(raw)
  if (!is.finite(spread) || spread == 0) spread <- 1
  z <- (raw - mean(raw)) / spread

  logits <- outer(z, c(-0.9, -0.25, 0.3, 0, 0.7))
  p <- exp(logits - apply(logits, 1, max))
  p <- p / rowSums(p)
  colnames(p) <- paste0("p_", classes)

  out <- data.frame(
    sample_id = if ("sample_id" %in% names(df)) as.character(df$sample_id) else
      sprintf("row_%02d", seq_len(nrow(df))),
    pred_class = classes[max.col(p, ties.method = "first")],
    check.names = FALSE
  )
  out <- cbind(out, as.data.frame(p, check.names = FALSE))
  out$status <- "scored"
  attr(out, "placeholder") <- TRUE
  out
}
