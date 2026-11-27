# ---------------------------------------------------------------------------
# P10 - startup preflight (S4a-01).
#
# Before any module reads a file, one function lists every runtime file the app
# advertises, says whether it is present and how big it is, and groups the
# misses by the script that rebuilds them. A missing file is a normal state:
# the app still opens (demo data, a closed route, a disabled download card) and
# names the file in a banner, on Models Info and in the start-up log.
#
# The list is not typed twice: the four loaders' own file constants are reused,
# so a renamed bundle cannot leave the preflight describing the old name.
# ---------------------------------------------------------------------------

# Files that are not covered by a loader constant (pages, examples, config).
PREFLIGHT_STATIC_FILES <- c(
  "data/pack_manifest.json" = "Download pack manifest",
  "data/full_dataset.csv.gz" = "Complete dataset download",
  "data/labels.csv" = "Label download",
  "data/class_BRCA.csv.gz" = "BRCA subset download",
  "data/class_KIRC.csv.gz" = "KIRC subset download",
  "data/class_COAD.csv.gz" = "COAD subset download",
  "data/class_LUAD.csv.gz" = "LUAD subset download",
  "data/class_PRAD.csv.gz" = "PRAD subset download",
  "data/feature_map.rds" = "Verified feature map",
  "data/mapping.json" = "Mapping record",
  "examples/example_panel.csv" = "R2/R3 example",
  "examples/example_full_matrix.csv" = "R1 example",
  "examples/example_profile.csv" = "R4 example",
  "examples/templates/panel_template.csv" = "R3 template",
  "examples/templates/full_matrix_header.csv" = "R1 template",
  "www/theme.css" = "App stylesheet"
)

# The group -> rebuild instruction. One sentence per group, so the banner and the
# Models page tell a reader what to run instead of only what is absent.
preflight_groups <- function() {
  c(
    "Data pack" = "scripts/00_build_app_data.R",
    "Downloads" = "scripts/00_build_app_data.R",
    "Feature map" = "scripts/05_build_mapping.R",
    "Main model" = "scripts/11_derive_handoff.R",
    "Panel model" = "scripts/20_train_panel.R",
    "Pathway model" = "scripts/28_fetch_hallmark.R then scripts/30_train_pathway.R",
    "Examples and templates" = "the script that ships the route's example (11/20/30_*.R)",
    "Interface assets" = "restore app/www/ from the repository",
    "Performance record" = "scripts/p10_perf.R"
  )
}

# One data.frame row per advertised runtime file. `required` marks the files a
# normally built checkout must have; the optional ones are loader-tolerated
# (main metrics/manifest, the performance record).
preflight_files <- function() {
  rows <- list()
  add <- function(group, files, dir = "", required = TRUE) {
    if (!length(files)) return(invisible(NULL))
    rows[[length(rows) + 1L]] <<- data.frame(
      group = group,
      file = paste0(dir, unname(files)),
      label = names(files),
      required = required,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  }

  add("Data pack", DATA_PACK_FILES, dir = "data/")
  add("Main model", MAIN_BUNDLE_FILES, dir = "models/")
  add("Main model", MAIN_OPTIONAL_FILES, dir = "models/", required = FALSE)
  add("Panel model", PANEL_BUNDLE_FILES, dir = "models/")
  add("Pathway model", PATHWAY_BUNDLE_FILES[c("bundle", "gmt", "card")], dir = "models/")

  static <- PREFLIGHT_STATIC_FILES
  group <- rep("Examples and templates", length(static))
  group[grepl("^data/(manifest|pack_manifest|full_dataset|labels|class_)", names(static))] <- "Downloads"
  group[grepl("^data/(pack_manifest|manifest)\\.json$", names(static))] <- "Data pack"
  group[grepl("^data/(feature_map|mapping)", names(static))] <- "Feature map"
  group[grepl("^www/", names(static))] <- "Interface assets"
  rows[[length(rows) + 1L]] <- data.frame(
    group = unname(group),
    file = names(static),
    label = unname(static),
    required = TRUE,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  # The performance record is optional: the Models page says "not measured".
  rows[[length(rows) + 1L]] <- data.frame(
    group = "Performance record",
    file = "models/performance.json",
    label = "Measured performance targets",
    required = FALSE,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

# Present / missing / zero-byte, with a byte size for the table.
preflight_report <- function(app_dir) {
  files <- preflight_files()
  path <- file.path(app_dir, files$file)
  present <- file.exists(path) & !dir.exists(path)
  bytes <- ifelse(present, file.size(path), NA_real_)
  status <- ifelse(!present, "MISSING", ifelse(is.na(bytes) | bytes <= 0, "empty", "present"))
  files$bytes <- as.numeric(bytes)
  files$status <- status
  files$path <- path
  files
}

preflight_ok <- function(report) {
  all(report$status[report$required] == "present")
}

preflight_missing <- function(report, required_only = TRUE) {
  rows <- report[report$status != "present", , drop = FALSE]
  if (isTRUE(required_only)) rows <- rows[rows$required, , drop = FALSE]
  rows
}

# A short, greppable pair of log lines: one count, then one line per group with
# the missing names and the rebuild command.
preflight_log_lines <- function(report) {
  missing <- preflight_missing(report, required_only = FALSE)
  head <- sprintf(
    "preflight: %d file(s) checked, %d missing (%d required), %d empty",
    nrow(report), sum(report$status != "present"),
    sum(report$status[report$required] != "present"),
    sum(report$status == "empty")
  )
  if (!nrow(missing)) return(head)
  groups <- unique(missing$group)
  c(head, vapply(groups, function(g) {
    rows <- missing[missing$group == g, , drop = FALSE]
    sprintf(
      "  %s: %s%s",
      g, paste(rows$file, collapse = ", "),
      if (g %in% names(preflight_groups())) paste0(" - rebuild with ", preflight_groups()[[g]]) else ""
    )
  }, character(1)))
}

# Banner shown at the top of every page only when a required file is absent.
# Normal state returns NULL, so a healthy checkout adds no DOM.
startup_banner <- function(report = APP_PREFLIGHT) {
  missing <- preflight_missing(report)
  if (!nrow(missing)) return(NULL)
  div(
    class = "startup-banner",
    role = "alert",
    tags$p(
      class = "startup-banner__title",
      "Some features are unavailable in this session; the rest of the app keeps working."
    ),
    tags$p(
      class = "startup-banner__note",
      paste(
        "The start-up log records which files are missing. Maintainers can find",
        "rebuild commands in the README, section 'Rebuilding the runtime files'."
      )
    )
  )
}

# The full checklist on Models Info. It is static UI (built from the
# start-up report), so it always describes the session that is running.
runtime_files_card <- function(report = APP_PREFLIGHT, compact = FALSE) {
  missing <- preflight_missing(report, required_only = FALSE)
  state <- if (!nrow(missing)) {
    sprintf("all %d file(s) present", nrow(report))
  } else {
    sprintf("%d missing", nrow(missing))
  }
  body <- tagList(
    tags$p(
      class = "card-note",
      paste0(
        "Checked once at start-up: ", nrow(report), " files across ",
        length(unique(report$group)), " groups; ", state,
        ". A missing file closes only its own feature - the data pack falls back to",
        " the badged demo matrix, a missing model closes its route and a missing",
        " download file disables its card. The app never substitutes a value for a",
        " missing file."
      )
    ),
    if (nrow(missing)) {
      tags$p(
        class = "card-note startup-missing",
        paste0(
          "Missing: ",
          paste(sprintf("%s (%s)", missing$file, missing$group), collapse = "; "),
          "."
        )
      )
    },
    div(
      class = "table-scroll",
      tags$table(
        class = "help-table runtime-files",
        tags$thead(tags$tr(
          tags$th("Group", scope = "col"), tags$th("File", scope = "col"),
          tags$th("Size", scope = "col"), tags$th("State", scope = "col")
        )),
        tags$tbody(lapply(seq_len(nrow(report)), function(i) {
          tags$tr(
            class = if (identical(report$status[i], "present")) "" else "runtime-files__missing",
            tags$td(report$group[i]),
            tags$td(tags$code(report$file[i])),
            tags$td(class = "num", if (is.na(report$bytes[i])) "-" else format_bytes(report$bytes[i])),
            tags$td(report$status[i])
          )
        }))
      )
    ),
    tags$p(
      class = "card-note",
      paste0(
        "Rebuild commands: ",
        paste(sprintf("%s - %s", names(preflight_groups()), unname(preflight_groups())),
              collapse = "; "),
        "."
      )
    )
  )
  if (isTRUE(compact)) return(body)
  bslib::card(
    bslib::card_header(
      "Runtime files (startup preflight)",
      if (!nrow(missing)) soft_badge("complete") else demo_badge(sprintf("%d missing", nrow(missing)))
    ),
    body
  )
}

# Startup wrapper: a pack that is present but breaks an invariant is refused,
# never shown. The loader still stops (its contract); this wrapper catches that
# stop and falls back to the badged demo matrix with the reason recorded, so a
# damaged pack cannot take the whole app down (S4a-01 "the app does not crash").
safe_startup_data_pack <- function(app_dir, expected = expected_data()) {
  result <- tryCatch(
    load_data_pack(app_dir, expected = expected),
    error = function(e) e
  )
  if (inherits(result, "error")) {
    list(
      ok = FALSE,
      rejected = conditionMessage(result),
      data_pack = list(
        ok = FALSE, missing = character(0), data = NULL,
        checks = character(0), elapsed_sec = 0
      )
    )
  } else {
    list(ok = isTRUE(result$ok), rejected = NULL, data_pack = result)
  }
}
