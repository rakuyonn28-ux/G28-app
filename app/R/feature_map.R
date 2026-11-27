# ---------------------------------------------------------------------------
# Feature map (P3): gene_XX -> source gene_id / candidate symbol / Entrez id.
#
# scripts/05_build_mapping.R writes app/data/feature_map.rds only after two
# checks pass (801-sample crosswalk on order-free statistics, then a cell-level
# comparison of all 16,445,331 values). This file re-checks the artifact at
# start-up: a map that does not describe the loaded matrix, or whose table
# fingerprint drifted, is refused and the dictionary falls back to dummy keys.
#
# Nothing here reads the 1.6 GiB reference file; that is build-time only.
# ---------------------------------------------------------------------------

FEATURE_MAP_FILE <- "feature_map.rds"

# The "no map" state. Modules default to this object, so a page rendered without
# a build (or in a test) shows dummy keys instead of failing on a NULL.
empty_feature_map <- function(reason = "No feature map is loaded.") {
  list(
    available = FALSE,
    status = "unavailable",
    reason = reason,
    reason_ui = "The gene mapping is not available in this session.",
    table = NULL,
    coverage = NULL,
    source = NULL,
    verification = NULL,
    mapping_id = NA_character_,
    table_hash = NA_character_,
    artifact = NULL
  )
}

# Stable fingerprint of the per-feature columns. Hashing a canonical text form
# instead of the R object keeps the value identical across R versions and
# platforms; the build script sources this file and uses the same function.
feature_map_fingerprint <- function(table) {
  digest::digest(
    paste(table$feature, table$entrez, table$symbol, sep = "|"),
    algo = "xxhash64",
    serialize = FALSE
  )
}

feature_map_columns <- function() {
  c("feature", "index", "synapse_row", "gene_id_full", "symbol", "entrez",
    "symbol_status", "mapping_status")
}

# Returns a list that always has $available and $status; callers never need to
# tryCatch. `available = FALSE` carries a sentence the UI can show verbatim.
load_feature_map <- function(app_dir, data, sub = "data") {
  empty <- empty_feature_map

  if (is.null(data)) return(empty("No data pack is loaded, so a feature map cannot be aligned."))
  if (isTRUE(data$is_demo)) {
    return(empty("Demo data is in use, so the feature map is not applied."))
  }

  path <- file.path(app_dir, sub, FEATURE_MAP_FILE)
  if (!file.exists(path)) {
    return(empty(paste0(
      "No feature map has been built. Run scripts/05_build_mapping.R; until then",
      " every column is shown by its dummy key only."
    )))
  }

  map <- tryCatch(readRDS(path), error = function(e) e)
  if (inherits(map, "error")) {
    return(empty(paste("feature_map.rds cannot be read:", conditionMessage(map))))
  }

  if (!is.list(map) || is.null(map$table) || !is.data.frame(map$table)) {
    return(empty("feature_map.rds does not contain a mapping table."))
  }
  if (!identical(names(map$table), feature_map_columns())) {
    return(empty("feature_map.rds table does not have the expected columns."))
  }
  if (!identical(map$status, "verified")) {
    verdict <- if (!is.null(map$verification$verdict)) map$verification$verdict else
      "the build marked it unverified"
    return(empty(paste("The mapping is not verified:", verdict)))
  }

  table <- map$table
  if (nrow(table) != data$n_features ||
      !identical(table$feature, data$feature_names)) {
    return(empty("feature_map.rds does not describe this matrix: its rows are not gene_0 ... gene_20530 in order."))
  }
  if (!is.character(table$entrez) || anyNA(table$entrez) ||
      any(!grepl("^[0-9]+$", table$entrez))) {
    return(empty("feature_map.rds has missing or non-numeric Entrez ids."))
  }
  if (anyDuplicated(table$entrez)) {
    return(empty("feature_map.rds has duplicated Entrez ids; the map cannot be used as a one-to-one key."))
  }

  coverage <- map$coverage
  if (is.null(coverage) || !identical(as.integer(coverage$features), nrow(table)) ||
      as.integer(coverage$mapped) + as.integer(coverage$unmapped) != nrow(table)) {
    return(empty("feature_map.rds coverage counters do not add up to the number of features."))
  }

  fingerprint <- feature_map_fingerprint(table)
  if (!identical(fingerprint, map$table_hash)) {
    return(empty("feature_map.rds table fingerprint does not match its recorded hash."))
  }

  list(
    available = TRUE,
    status = "verified",
    reason = NA_character_,
    table = table,
    coverage = coverage,
    source = map$source,
    verification = map$verification,
    rules = map$rules,
    mapping_id = map$mapping_id,
    table_hash = map$table_hash,
    artifact = list(
      path = paste0("data/", FEATURE_MAP_FILE),
      bytes = unname(file.size(path)),
      sha256 = digest::digest(file = path, algo = "sha256", serialize = FALSE)
    )
  )
}

# Annotation for the selected feature columns. With no verified map the frame
# carries the dummy key only, which is the documented behaviour.
feature_annotation <- function(map, features) {
  if (!isTRUE(map$available)) {
    return(data.frame(
      feature = features,
      mapping_status = rep("not applied", length(features)),
      stringsAsFactors = FALSE,
      check.names = FALSE
    ))
  }
  idx <- match(features, map$table$feature)
  out <- data.frame(
    feature = features,
    symbol = ifelse(is.na(map$table$symbol[idx]), "n/a", map$table$symbol[idx]),
    entrez = map$table$entrez[idx],
    symbol_status = map$table$symbol_status[idx],
    mapping_status = map$table$mapping_status[idx],
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  out
}

pathway_mapping_available <- function(map) isTRUE(map$available)
