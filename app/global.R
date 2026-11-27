# ---------------------------------------------------------------------------
# BIO215 Cancer RNA-seq Shiny app - global setup
#
# The real data pack is loaded once at start-up and checked before any module
# sees it (P1). The derived feature map is checked against that pack (P3) and
# published only when it still describes it. Nothing in this file reads
# data/data.csv, handoff/, models/ or the 1.6 GiB reference TSV. The main model
# (P6) and the self-trained bundles (P7/P8) are loaded once here; APP_READY
# records what is available so the interface can show an honest state instead
# of failing.
# ---------------------------------------------------------------------------

# This host runs a zh-CN locale; force English diagnostics so a log line is
# readable and greppable. LANGUAGE affects gettext only; it does not change
# collation, encoding or numeric formatting.
Sys.setenv(LANGUAGE = "en")

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(DT)
  library(ggplot2)
  library(dplyr)
})

# runApp("app") sets the working directory to app/, so "." is the app root.
APP_DIR <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)

# The transport limit is deliberately above the app's own 32 MB upload limit
# (app/R/upload_guard.R). A 33 MB file therefore reaches the server-side check
# and gets the app's sentence instead of Shiny's generic transport error.
options(shiny.maxRequestSize = 64 * 1024^2)

# The Sass theme cache lives under the user profile. In a sandboxed or read-only
# session it cannot be written, and every render then prints a "Permission
# denied" warning that reads like an app error. Probe once and switch the disk
# cache off only when it is not usable, so a normal machine keeps the cache.
local({
  cache_dir <- tryCatch(sass::sass_cache_context_dir(), error = function(e) NULL)
  usable <- FALSE
  if (!is.null(cache_dir)) {
    usable <- tryCatch(
      {
        if (!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)
        dir.exists(cache_dir) && file.access(cache_dir, 2L) == 0L
      },
      error = function(e) FALSE
    )
  }
  if (!isTRUE(usable)) options(sass.cache = FALSE)
})

# Source order matters: palette defines CLASS_LEVELS used by the rest.
# sys.source(envir = environment()) keeps every definition in the environment
# global.R itself is evaluated in, so the app works both under runApp() (which
# auto-sources R/*.R first) and under a plain source("app.R").
APP_SOURCE_ENV <- environment()
local({
  files <- c(
    "palette.R",
    "theme.R",
    "viz.R",
    "data_load.R",
    "feature_map.R",
    "feature_query.R",
    "dataset_intro.R",
    "validate.R",
    "download.R",
    "export.R",
    "app_log.R",
    "upload_guard.R",
    "feedback.R",
    "main_preprocess.R",
    "model_main.R",
    "model_panel.R",
    "pathway_score.R",
    "preflight.R",
    "result_contract.R",
    "performance.R",
    "url_state.R",
    "mod_help.R",
    "mod_dashboard.R",
    "mod_dataset.R",
    "mod_feature.R",
    "mod_downloads.R",
    "mod_prediction.R",
    "mod_models.R"
  )
  for (f in files) {
    sys.source(file.path(APP_DIR, "R", f), envir = APP_SOURCE_ENV, keep.source = FALSE)
  }
})

# Download artifacts produced by scripts/00_build_app_data.R. The manifest is
# the single source of truth for sizes and SHA-256 shown on the Downloads page.
#
# The file is called pack_manifest.json, not manifest.json, on purpose. rsconnect
# drops any file named exactly "manifest.json" from the deployment bundle
# (rsconnect:::ignoreBundleFiles lists that basename), so a manifest under the
# old name never reaches shinyapps.io and the Downloads page silently loses
# every size and SHA-256. The legacy name is still read second so an older
# checkout or a stale build keeps working locally.
APP_MANIFEST_FILES <- c("pack_manifest.json", "manifest.json")
app_manifest <- local({
  for (name in APP_MANIFEST_FILES) {
    path <- file.path(APP_DIR, "data", name)
    if (file.exists(path)) {
      return(jsonlite::fromJSON(path, simplifyVector = FALSE))
    }
  }
  NULL
})

# Dataset facts. Taken from the manifest when it exists (the pack and the
# manifest are written by the same build); the literals are the audited
# fallback for a clone where only data/ exists. data.csv: 801 rows x 20,532
# fields (one sample key + 20,531 gene_ columns); class counts 300/146/78/141/136.
APP_DATASET_FACTS <- local({
  facts <- list(
    n_samples = 801L,
    n_features = 20531L,
    class_counts = c(BRCA = 300L, KIRC = 146L, COAD = 78L, LUAD = 141L, PRAD = 136L)
  )
  d <- app_manifest$dataset
  if (!is.null(d)) {
    facts$n_samples <- as.integer(d$n_samples)
    facts$n_features <- as.integer(d$n_features)
    counts <- unlist(d$class_counts, use.names = TRUE)
    if (length(counts) == length(CLASS_LEVELS)) {
      facts$class_counts <- as.integer(counts[CLASS_LEVELS])
      names(facts$class_counts) <- CLASS_LEVELS
    }
  }
  facts
})

# What is actually available at runtime. Flipped to TRUE by the phase that adds
# the asset; the UI reads these flags rather than guessing from file presence.
APP_READY <- list(
  data_pack = FALSE,     # P1: app/data/expr_matrix.rds etc.
  mapping = FALSE,       # P3: app/data/feature_map.rds (verified)
  downloads = !is.null(app_manifest),  # P5: app/data/full_dataset.csv.gz + manifest
  main_model = FALSE,    # P6: handoff-derived main_model_v01.rds
  panel_model = FALSE,   # P7: models/deploy/panel_bundle_v01.rds
  pathway_model = FALSE  # P8: models/deploy/pathway_bundle_v01.rds
)

# ---- startup preflight (P10) -----------------------------------------------
# One check of every runtime file before any loader reads it (S4a-01). A missing
# file is reported with its group and rebuild command; it does not stop the app.
APP_PREFLIGHT <- preflight_report(APP_DIR)
for (line in preflight_log_lines(APP_PREFLIGHT)) message(line)

# ---- data pack -------------------------------------------------------------
# A missing pack falls back to the synthetic matrix (and says so). A present but
# invalid pack is refused by safe_startup_data_pack(): the loader still stops on
# the broken invariant, the app catches that stop, records the reason and serves
# the badged demo matrix. A wrong pack therefore never reaches a table AND the
# app does not crash on a damaged file (S4a-01).
startup_pack <- safe_startup_data_pack(APP_DIR, expected = list(
  n_samples = APP_DATASET_FACTS$n_samples,
  n_features = APP_DATASET_FACTS$n_features,
  classes = CLASS_LEVELS
))
data_pack <- startup_pack$data_pack

APP_HEALTH <- list(
  preflight = APP_PREFLIGHT,
  preflight_ok = preflight_ok(APP_PREFLIGHT),
  missing = preflight_missing(APP_PREFLIGHT),
  data_pack_rejected = startup_pack$rejected,
  status = if (isTRUE(startup_pack$ok)) {
    "ok"
  } else if (!is.null(startup_pack$rejected)) {
    "data pack refused"
  } else {
    "demo data"
  }
)

if (data_pack$ok) {
  app_data <- data_pack$data
  APP_READY$data_pack <- TRUE
} else {
  if (!is.null(startup_pack$rejected)) {
    message("  data pack REFUSED: ", startup_pack$rejected)
    app_log("error", "startup", startup_pack$rejected, error_class = "data-pack-rejected")
  }
  warning(
    "Data pack incomplete (missing: ", paste(data_pack$missing, collapse = ", "),
    "). Running on synthetic demo data; build app/data/ with ",
    "scripts/00_build_app_data.R.",
    call. = FALSE
  )
  app_data <- demo_dataset()
}

# Counts are computed from the loaded labels, not copied from a literal, so the
# dashboard, the class plot and the Downloads cards cannot drift from the data.
app_class_counts <- table(factor(app_data$labels, levels = CLASS_LEVELS))

# ---- feature map (P3) ------------------------------------------------------
# Built by scripts/05_build_mapping.R and refused if it does not describe the
# matrix that is actually loaded. Unavailable is a normal state: the dictionary
# then shows dummy keys only, and R4 stays closed without guessing.
app_mapping <- load_feature_map(APP_DIR, app_data)
APP_READY$mapping <- isTRUE(app_mapping$available)

# ---- main model main model (P6) ----------------------------------------------------
# Teammate A's full-801 refit, published by scripts/11_derive_handoff.R. The
# loader proves features.csv still matches the RDS (same order, same centre and
# scale) and that the five classes are the app's; otherwise R1 closes alone.
# It never stops: a missing object is a normal state, not a startup failure.
app_main <- load_main_model(APP_DIR, app_data)
APP_READY$main_model <- isTRUE(app_main$available)

# ---- panel model panel bundle (P7) --------------------------------------------------
# Built by scripts/20_train_panel.R and read once here. Unavailable is a normal
# state: R2/R3 then close with the file-level reason (the demo pack keeps the
# badged placeholder so the shell is still browsable). The loader proves the
# bundle describes this matrix before any page can score with it.
app_panel <- load_panel_bundle(APP_DIR, app_data)
APP_READY$panel_model <- isTRUE(app_panel$available)

# ---- pathway model pathway bundle (P8) ------------------------------------------------
# Built by scripts/30_train_pathway.R. `available` keeps the bundle usable; `r4_ready`
# additionally needs the locked GMT, GSVA and the verified map, so a missing
# map closes R4 alone (brief section 7). The loader never stops.
app_pathway <- load_pathway_bundle(APP_DIR, app_data, app_mapping)
APP_READY$pathway_model <- isTRUE(app_pathway$available)

# P18 B4: a `later` GSVA pre-warm was measured at 10.8 s on this single worker
# and collided with the first interactive/prediction timing window in p10; it
# was removed rather than shipped as a blocking background task. R4 keeps the
# on-demand load (the page states the 10-30 s first-profile cost).

# ---- measured performance (P10) --------------------------------------------
# Written by scripts/p10_perf.R. Absent is a normal state: the Models page then
# says "not measured" instead of quoting a guessed number.
app_performance <- load_performance(APP_DIR)

APP_META <- list(
  app_version = "0.28.2",
  phase = "P27 probability label headroom",
  updated = "2026-11-25",
  dataset_name = "UCI Gene Expression Cancer RNA-Seq",
  dataset_source = paste(
    "UCI Machine Learning Repository dataset 401;",
    "a TCGA PANCAN RNA-seq subset measured on Illumina HiSeq"
  ),
  n_samples = app_data$n_samples,
  n_features = app_data$n_features,
  classes = CLASS_LEVELS,
  class_counts = stats::setNames(as.integer(app_class_counts), CLASS_LEVELS),
  sample_key = "sample_0 ... sample_800",
  feature_pattern = "gene_0 ... gene_20530",
  na_count = app_data$na_count,
  is_demo = isTRUE(app_data$is_demo),
  data_pack_built_at = if (!is.null(app_manifest)) app_manifest$generated_at else NA_character_,
  mapping_version = app_mapping$mapping_id,
  mapping_status = app_mapping$status
)

# Startup self-check. The acceptance line is intentionally literal: 801 /
# 20531 / 5 and NA = 0, so a log can be grepped for it.
message("BIO215 app ", APP_META$app_version, " (", APP_META$phase, ")")
message(
  "  preflight: ", nrow(APP_PREFLIGHT), " runtime file(s), ",
  sum(APP_PREFLIGHT$status[APP_PREFLIGHT$required] != "present"), " required missing (",
  sum(APP_PREFLIGHT$status != "present"), " total), ",
  sum(APP_PREFLIGHT$status == "empty"), " empty; health = ", APP_HEALTH$status
)
app_log("info", "startup", sprintf(
  "v%s (%s) started; preflight %d file(s), %d required missing; health %s",
  APP_META$app_version, APP_META$phase, nrow(APP_PREFLIGHT),
  sum(APP_PREFLIGHT$status[APP_PREFLIGHT$required] != "present"), APP_HEALTH$status
))
if (APP_READY$data_pack) {
  message(
    "  self-check OK: ", APP_META$n_samples, " samples / ",
    APP_META$n_features, " features / ", length(APP_META$classes),
    " classes; NA = ", APP_META$na_count, "; labels aligned; ",
    "feature_dict ", nrow(app_data$feature_dict), " rows; PCA ",
    app_data$pca$rank, " PCs (",
    round(100 * sum(app_data$pca$var_explained), 1), "% variance)"
  )
  message(
    "  data pack loaded in ", round(data_pack$elapsed_sec, 2), " s: ",
    paste(data_pack$checks, collapse = " | ")
  )
} else {
  message(
    "  demo matrix in use: ", app_data$n_samples, " x ", app_data$n_features,
    "; target dataset ", APP_META$n_samples, " x ", APP_META$n_features,
    " x ", length(APP_META$classes), " classes."
  )
}

# Mapping line kept separate so the self-check line above stays greppable.
if (APP_READY$mapping) {
  message(
    "  feature map: verified ", format(nrow(app_mapping$table), big.mark = ","),
    " features; ", app_mapping$coverage$unknown_symbol, " with an unknown symbol; ",
    "source sha256 ", substr(app_mapping$source$sha256, 1, 12), "; ",
    app_mapping$mapping_id
  )
} else {
  message("  feature map: not applied - ", app_mapping$reason)
}

# Main model line. "no independent test" is part of the line on purpose: the
# delivered refit used all 801 samples, so no accuracy exists to report.
if (APP_READY$main_model) {
  message(
    "  main model: main_v01 (", length(app_main$features$feature_name),
    " features, ", app_main$bundle$n_training, " training rows, nnet::multinom, ",
    "no independent test)"
  )
} else {
  message("  main model: closed - ", app_main$reason)
}

# Panel model line, also separate: the self-check line above stays greppable.
if (APP_READY$panel_model) {
  message(
    "  panel model: ", app_panel$bundle$model_id, " (bundle ",
    app_panel$bundle$bundle_version, ", K = ",
    length(app_panel$bundle$feature_names), ", ",
    app_panel$bundle$engine, "); holdout balanced accuracy ",
    sprintf("%.3f", app_panel$bundle$metrics$holdout_balanced_accuracy)
  )
} else {
  message("  panel model: closed - ", app_panel$reason)
}

# Pathway model line: `available` is the bundle, `r4_ready` is R4. Both are reported so
# a log shows which route a deployment can actually serve.
if (APP_READY$pathway_model) {
  message(
    "  pathway model: ", app_pathway$bundle$model_id, " (bundle ",
    app_pathway$bundle$bundle_version, ", ",
    length(app_pathway$bundle$pathway_names), " Hallmark sets, GMT ",
    app_pathway$bundle$gmt$release, "); holdout balanced accuracy ",
    sprintf("%.3f", app_pathway$bundle$metrics$holdout_balanced_accuracy),
    "; R4 ", if (isTRUE(app_pathway$r4_ready)) "ready" else "closed"
  )
  if (!isTRUE(app_pathway$r4_ready)) message("    ", app_pathway$r4_reason)
} else {
  message("  pathway model: closed - ", app_pathway$reason)
}
