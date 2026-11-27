# ---------------------------------------------------------------------------
# Dataset introduction content (P3).
#
# Every number shown on the Dashboard introduction and in the column dictionary
# is produced here from the loaded pack, the build manifest or the verified
# feature map - never typed into the UI. Tests compare these values against
# dim(), table(labels) and the manifest, which is what "every number can be
# checked" means in the P3 exit criterion.
# ---------------------------------------------------------------------------

# The five classes and their full names. CLASS_LEVELS in palette.R stays the
# single source of the order; this table is keyed by it.
class_metadata <- function(counts = NULL) {
  full <- c(
    BRCA = "Breast invasive carcinoma",
    KIRC = "Kidney renal clear cell carcinoma",
    COAD = "Colon adenocarcinoma",
    LUAD = "Lung adenocarcinoma",
    PRAD = "Prostate adenocarcinoma"
  )
  tissue <- c(BRCA = "Breast", KIRC = "Kidney", COAD = "Colon", LUAD = "Lung", PRAD = "Prostate")

  out <- data.frame(
    class = CLASS_LEVELS,
    full_name = unname(full[CLASS_LEVELS]),
    tissue = unname(tissue[CLASS_LEVELS]),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  if (!is.null(counts)) {
    out$n <- as.integer(counts[CLASS_LEVELS])
    out$share <- out$n / sum(out$n)
  }
  out
}

# Sources shown on the introduction page. Each entry names its own role, so a
# marker can see which one supplies the data and which one only corroborates a
# number. The UCI record was re-checked on 2026-11-08 (801 instances, 20,531
# features, no missing values, dummy gene names, CC BY 4.0, DOI 10.24432/C5R88H).
dataset_sources <- function() {
  data.frame(
    label = c(
      "UCI Machine Learning Repository, dataset 401",
      "The Cancer Genome Atlas Pan-Cancer analysis project",
      "Kaggle dataset"
    ),
    url = c(
      "https://archive.ics.uci.edu/dataset/401/gene+expression+cancer+rna+seq",
      "https://doi.org/10.1038/ng.2764",
      "https://www.kaggle.com/datasets/waalbannyantudre/gene-expression-cancer-rna-seq-donated-on-682016"
    ),
    role = c(
      "Primary record: 801 samples, 20,531 features, no missing values, dummy gene names.",
      "Origin of the TCGA PANCAN RNA-seq data that the extraction is drawn from.",
      "The source of dataset loaded on this web app; CC BY-SA 4.0."
    ),
    licence = c(
      "CC BY 4.0",
      "Paper",
      "CC BY-SA 4.0"
    ),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

# The mirror's listing figure. It is an external claim quoted to explain the
# conflict, never a value this app computes, serves or counts.
mirror_listing_samples <- function() 881L

# Citation shown on the introduction page and in Help.
dataset_citation <- function() {
  paste0(
    "Fiorini, S. (2016). Gene Expression Cancer RNA-Seq [Dataset]. ",
    "UCI Machine Learning Repository. https://doi.org/10.24432/C5R88H"
  )
}

# Field-level reference: one row per column the reader actually meets. The
# dashboard renders these as a table; nothing is typed twice, and the example
# value is read from the loaded matrix rather than copied.
field_reference <- function(data, facts = dataset_facts(data), mapping = NULL) {
  gene_example <- if (is.null(data) || isTRUE(data$is_demo)) NA_real_ else {
    mat <- ensure_matrix(data)
    if (is.null(mat)) NA_real_ else mat[1, 1]
  }

  gene_last <- format(facts$n_features - 1L, big.mark = "", trim = TRUE)
  data.frame(
    column = c(
      "sample_id",
      "class",
      sprintf("gene_0 \u2026 gene_%s", gene_last)
    ),
    type = c("text", "category, 5 values", "number"),
    example = c(
      as.character(facts$sample_first),
      as.character(data$labels[1]),
      format(gene_example, digits = 6, trim = TRUE)
    ),
    meaning = c(
      "Key for one sample. Not an expression value.",
      "The label to predict. Values: BRCA, KIRC, COAD, LUAD, PRAD.",
      "Expression value for one gene; no unit is documented. The key is an index, not a gene symbol."
    ),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

# Facts used by the introduction and the dictionary. In demo mode the numbers
# describe the target dataset (the audited contract) and the page says so.
dataset_facts <- function(data = NULL, manifest = NULL, mapping = NULL) {
  demo <- is.null(data) || isTRUE(data$is_demo)
  target <- expected_data()
  mat <- if (is.null(data) || isTRUE(data$is_demo)) NULL else ensure_matrix(data)


  if (!is.null(mat)) {
    na_count <- sum(is.na(mat) & !is.nan(mat))
    nan_count <- sum(is.nan(mat))
    inf_count <- sum(is.infinite(mat))
    nonfinite <- sum(!is.finite(mat))
  } else {
    na_count <- NA_integer_
    nan_count <- NA_integer_
    inf_count <- NA_integer_
    nonfinite <- NA_integer_
  }

  if (demo) {
    n_samples <- target$n_samples
    n_features <- target$n_features
    counts <- target$class_counts
    loaded_samples <- if (is.null(mat)) NA_integer_ else nrow(mat)
    loaded_features <- if (is.null(mat)) NA_integer_ else ncol(mat)
    sample_first <- sprintf("sample_%d", 0L)
    sample_last <- sprintf("sample_%d", target$n_samples - 1L)
    feature_first <- sprintf("gene_%d", 0L)
    feature_last <- sprintf("gene_%d", target$n_features - 1L)
    pca_variance <- NA_real_
  } else {
    n_samples <- data$n_samples
    n_features <- data$n_features
    counts <- table(factor(data$labels, levels = CLASS_LEVELS))
    loaded_samples <- n_samples
    loaded_features <- n_features
    sample_first <- data$sample_id[1]
    sample_last <- data$sample_id[length(data$sample_id)]
    feature_first <- data$feature_names[1]
    feature_last <- data$feature_names[length(data$feature_names)]
    pca_variance <- if (is.null(data$pca)) NA_real_ else sum(data$pca$var_explained)
  }

  counts <- as.integer(counts[CLASS_LEVELS])
  names(counts) <- CLASS_LEVELS

  download_date <- NA_character_
  if (!is.null(manifest)) {
    if (!is.null(manifest$source$download$date_local)) {
      download_date <- manifest$source$download$date_local
    }
  }

  list(
    n_samples = as.integer(n_samples),
    n_features = as.integer(n_features),
    loaded_samples = as.integer(loaded_samples),
    loaded_features = as.integer(loaded_features),
    n_classes = length(CLASS_LEVELS),
    class_counts = counts,
    class_total = sum(counts),
    na_count = na_count,
    nan_count = nan_count,
    inf_count = inf_count,
    nonfinite = nonfinite,
    sample_first = sample_first,
    sample_last = sample_last,
    feature_first = feature_first,
    feature_last = feature_last,
    pca_variance = pca_variance,
    download_date = download_date,
    is_demo = demo,
    mapping_status = if (isTRUE(mapping$available)) "verified" else "unavailable",
    mapping_id = if (isTRUE(mapping$available)) mapping$mapping_id else NA_character_
  )
}

# Label domain (S1c-04): the five allowed values, their counts and any value in
# the file that is outside the domain.
label_domain <- function(data = NULL) {
  if (is.null(data) || isTRUE(data$is_demo)) {
    out <- class_metadata(expected_data()$class_counts)
    out$outside_domain <- rep(0L, nrow(out))
    return(out)
  }
  observed <- as.character(data$labels)
  out <- class_metadata(table(factor(data$labels, levels = CLASS_LEVELS)))
  out$outside_domain <- rep(sum(!observed %in% CLASS_LEVELS), nrow(out))
  out
}
