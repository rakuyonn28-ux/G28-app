# ---------------------------------------------------------------------------
# Download contract: file names, selection metadata and the 300-dpi chart export.
#
# P5 defines the data-bundle names and the chart exports; P9 adds the three
# prediction exports (result CSV, probability PNG, validation report TXT), which
# share one route + model + sample-count + date stem. P20 removed the bundle
# README and field-schema generators.
#
# Everything a download shows in its file name is built here, so
# the name, the metadata and the test can be checked without a browser. No
# top-level value is evaluated: Shiny sources R/*.R alphabetically before
# global.R, so this file defines functions only.
# ---------------------------------------------------------------------------

# 300 dpi is the S2d-03 minimum; it is declared once and read by every export.
export_dpi <- function() 300L

# A short, file-safe phrase for the classes in view:
#   all five -> "all5classes", one -> "BRCA", two -> "BRCA-KIRC".
class_token <- function(classes) {
  classes <- as.character(classes)
  if (!length(classes)) return("noclass")
  if (length(classes) == length(CLASS_LEVELS) && all(CLASS_LEVELS %in% classes)) {
    return("all5classes")
  }
  paste(gsub("[^A-Za-z0-9]+", "-", classes), collapse = "-")
}

download_date <- function(when = Sys.Date()) format(as.Date(when), "%Y%m%d")

# Keep user-facing details (a feature key, a count phrase) inside a file name.
name_token <- function(x) {
  x <- gsub("[^A-Za-z0-9_.-]+", "-", as.character(x))
  gsub("^-+|-+$", "", x)
}

# ---- file names -----------------------------------------------------------
# Every name carries the content type, the filter range and the date (S2d-04).

filtered_csv_name <- function(classes, n_samples, n_features, when = Sys.Date()) {
  sprintf(
    "bio215_rnaseq_selection_%s_%d_samples_%d_features_%s.csv",
    class_token(classes), as.integer(n_samples), as.integer(n_features),
    download_date(when)
  )
}

complete_csv_name <- function(n_samples, n_features, when = Sys.Date()) {
  sprintf(
    "bio215_rnaseq_complete_%dx%d_%s.csv.gz",
    as.integer(n_samples), as.integer(n_features), download_date(when)
  )
}

labels_csv_name <- function(n_samples, when = Sys.Date()) {
  sprintf("bio215_rnaseq_labels_%d_%s.csv", as.integer(n_samples), download_date(when))
}

subset_csv_name <- function(class, n_samples, n_features, when = Sys.Date()) {
  sprintf(
    "bio215_rnaseq_%s_subset_%dx%d_%s.csv.gz",
    name_token(class), as.integer(n_samples), as.integer(n_features), download_date(when)
  )
}

chart_png_name <- function(kind, classes, n_samples, detail = NULL, when = Sys.Date()) {
  bits <- c(
    "bio215_rnaseq",
    name_token(kind),
    if (!is.null(detail) && nzchar(detail)) name_token(detail),
    class_token(classes),
    sprintf("%dsamples", as.integer(n_samples)),
    download_date(when)
  )
  paste0(paste(bits[nzchar(bits)], collapse = "_"), ".png")
}

# ---- small formatting helpers --------------------------------------------

format_bytes <- function(bytes) {
  bytes <- as.numeric(bytes)
  if (!is.finite(bytes)) return("unknown size")
  if (bytes >= 1024^3) return(sprintf("%.2f GB", bytes / 1024^3))
  if (bytes >= 1024^2) return(sprintf("%.1f MB", bytes / 1024^2))
  if (bytes >= 1024) return(sprintf("%.1f KB", bytes / 1024))
  sprintf("%d B", as.integer(bytes))
}

utc_stamp <- function(when = Sys.time()) {
  format(as.POSIXct(when, tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}

# ---- prediction exports (P9) ---------------------------------------------
# One stem per result: route, model and sample count, then the date. The CSV,
# the probability PNG and the validation report differ only in suffix, so a
# reader can tell they belong to the same run (the same rule as the P5 names).

prediction_file_stem <- function(route, n_samples, model_id, when = Sys.Date()) {
  sprintf(
    "bio215_prediction_%s_%s_%dsamples_%s",
    name_token(route), name_token(model_id), as.integer(n_samples),
    download_date(when)
  )
}

prediction_csv_name <- function(route, n_samples, model_id, when = Sys.Date()) {
  paste0(prediction_file_stem(route, n_samples, model_id, when), ".csv")
}

prediction_png_name <- function(route, n_samples, model_id, when = Sys.Date()) {
  paste0(prediction_file_stem(route, n_samples, model_id, when), "_probabilities.png")
}

prediction_report_name <- function(route, n_samples, model_id, when = Sys.Date()) {
  paste0(
    prediction_file_stem(route, n_samples, model_id, when),
    "_validation_report.txt"
  )
}

# ---- 300-dpi chart export -------------------------------------------------
# ggsave writes the same plot object the screen renders. The physical size is
# fixed, so the pixel size is width * 300 by height * 300; the plot's own
# margins keep its title, axes and legend inside that canvas (S2d-03).
write_chart_png <- function(plot, file, width = 10, height = 6,
                            dpi = export_dpi()) {
  ggplot2::ggsave(
    filename = file,
    plot = plot,
    width = width,
    height = height,
    units = "in",
    dpi = dpi,
    bg = SURFACE,
    limitsize = FALSE
  )
  if (!file.exists(file) || file.size(file) < 2000) {
    stop("The chart PNG was not written: ", file, call. = FALSE)
  }
  invisible(file)
}
