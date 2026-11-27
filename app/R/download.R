# ---------------------------------------------------------------------------
# Download helpers. P5 expands this into filtered CSV, full dataset, PNG and
# metadata exports; P0 only needs one correctly written CSV.
# ---------------------------------------------------------------------------

# A spreadsheet reads a leading =, +, @ or - as the start of a formula. Prefix
# such a character cell with one apostrophe so it stays text; numeric columns
# are returned untouched and the column names and order never change.
csv_safe_cell <- function(x) {
  if (!is.character(x)) return(x)
  risky <- !is.na(x) & grepl("^[=+@-]", x)
  x[risky] <- paste0("'", x[risky])
  x
}

csv_writer <- function(df, file) {
  safe <- df
  for (name in names(safe)) safe[[name]] <- csv_safe_cell(safe[[name]])
  utils::write.csv(safe, file, row.names = FALSE, na = "")
}

# File name with a UTC timestamp, so repeated downloads do not collide.
timestamped_name <- function(stem, ext = "csv") {
  paste0(stem, "_", format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC"), ".", ext)
}
