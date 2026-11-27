# ---------------------------------------------------------------------------
# Page 6 - Downloads
# Two cards in the top row: the complete matrix and labels.csv; then one card
# per class for the five subset downloads. The bundle-notes and field-schema
# cards were removed in P20.
# Every data file is built once by scripts/00_build_app_data.R, so a download is
# a file copy: no recomputation, no memory spike, no blocked worker. Chart PNG
# exports live on the charts themselves (P5); this page documents them.
#
# File names come from R/export.R, so a name cannot drift between the card,
# the download and the test.
# ---------------------------------------------------------------------------

download_path <- function(name) file.path(APP_DIR, "data", name)

manifest_entry <- function(manifest, name) {
  if (is.null(manifest) || is.null(manifest$files)) return(NULL)
  hit <- Filter(function(f) identical(f$path, paste0("data/", name)), manifest$files)
  if (length(hit) == 0) NULL else hit[[1]]
}

format_mb <- function(bytes) sprintf("%.1f MB", as.numeric(bytes) / 1024^2)

format_download_size <- function(bytes) {
  bytes <- as.numeric(bytes)
  if (bytes < 1024^2) sprintf("%.1f KB", bytes / 1024) else format_mb(bytes)
}

download_card <- function(key, title, meta, note = NULL, accent, button, class = NULL) {
  div(
    class = paste(c("download-card", class), collapse = " "),
    style = sprintf("--card-accent:%s", accent),
    tags$h3(class = "download-card__title", title),
    tags$p(class = "download-card__meta", meta),
    if (!is.null(note)) tags$p(class = "download-card__note", note),
    div(class = "download-card__foot", button)
  )
}

mod_downloads_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    page_head(
      "Downloads",
      paste(
        "The complete 801 \u00d7 20,531 dataset, labels.csv, and one subset per class."
      )
    ),
    shiny::uiOutput(ns("page_status")),
    shiny::uiOutput(ns("cards"))
  )
}

mod_downloads_server <- function(id, manifest = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    complete_file <- "full_dataset.csv.gz"
    complete_ready <- file.exists(download_path(complete_file))
    complete_entry <- manifest_entry(manifest, complete_file)

    labels_file <- "labels.csv"
    labels_ready <- file.exists(download_path(labels_file))
    labels_entry <- manifest_entry(manifest, labels_file)

    output$page_status <- shiny::renderUI({
      if (!complete_ready) {
        return(status_strip(
          "The download pack is not available in this session.",
          tone = "warn"
        ))
      }
      status_strip(
        paste(
          "Files come from the Kaggle dataset. The Kaggle listing reports 881 samples,",
          "but the file holds 801, the same counts as the UCI source. Class files are",
          "subsets of the complete dataset; labels.csv holds the sample-to-class mapping."
        ),
        tone = "info"
      )
    })

    output$cards <- shiny::renderUI({
      complete_size <- if (is.null(complete_entry)) "-" else format_mb(complete_entry$bytes)
      labels_size <- if (is.null(labels_entry)) "-" else format_download_size(labels_entry$bytes)

      class_card <- function(cl) {
        fname <- paste0("class_", cl, ".csv.gz")
        entry <- manifest_entry(manifest, fname)
        size <- if (is.null(entry)) "-" else format_mb(entry$bytes)
        n <- as.integer(APP_META$class_counts[[cl]])
        download_card(
          key = paste0("class-", cl),
          title = sprintf("%s subset", cl),
          meta = sprintf(
            "%s samples \u00b7 CSV.gz \u00b7 %s",
            format(n, big.mark = ","), size
          ),
          accent = MUTED,
          class = "download-card--class",
          button = if (file.exists(download_path(fname))) {
            shiny::downloadButton(
              session$ns(paste0("dl_", cl)),
              "Download CSV.gz",
              class = "btn-outline-secondary btn-sm"
            )
          } else {
            tags$button(
              class = "btn btn-outline-secondary btn-sm",
              disabled = "disabled",
              title = sprintf("class_%s.csv.gz is not built", cl),
              "Not built"
            )
          }
        )
      }

      tagList(
        div(
          class = "download-grid",
          download_card(
            key = "complete",
            title = "Complete dataset",
            meta = sprintf("%s samples \u00b7 %s features \u00b7 CSV.gz \u00b7 %s",
                           format(APP_META$n_samples, big.mark = ","),
                           format(APP_META$n_features, big.mark = ","),
                           complete_size),
            note = "All five classes in one file: sample_id plus every gene_XX column.",
            accent = ACCENT,
            button = if (complete_ready) {
              shiny::downloadButton(
                session$ns("dl_complete"),
                "Download CSV.gz",
                class = "btn-primary btn-sm"
              )
            } else {
              tags$button(class = "btn btn-primary btn-sm", disabled = "disabled", "Not built")
            }
          ),
          download_card(
            key = "labels",
            title = "labels.csv",
            meta = sprintf("%s samples \u00b7 2 columns \u00b7 CSV \u00b7 %s",
                           format(APP_META$n_samples, big.mark = ","),
                           labels_size),
            note = "Sample-to-class mapping used by the complete dataset and subset files.",
            accent = MUTED,
            button = if (labels_ready) {
              shiny::downloadButton(
                session$ns("dl_labels"),
                "Download CSV",
                class = "btn-outline-secondary btn-sm"
              )
            } else {
              tags$button(class = "btn btn-outline-secondary btn-sm", disabled = "disabled", "Not built")
            }
          )
        ),

        div(class = "section-head", tags$h2("Per-class subsets")),
        tags$p(
          class = "section-head__note",
          paste(
            "Each file is a row subset of the complete matrix: same 20,531",
            "columns, unchanged values."
          )
        ),
        div(
          class = "download-grid download-grid--class",
          lapply(CLASS_LEVELS, class_card)
        )
      )
    })

    output$dl_complete <- shiny::downloadHandler(
      filename = function() {
        complete_csv_name(APP_META$n_samples, APP_META$n_features)
      },
      content = function(file) {
        src <- download_path(complete_file)
        if (!file.exists(src)) stop("Complete dataset file is missing.")
        file.copy(src, file, overwrite = TRUE)
      }
    )

    output$dl_labels <- shiny::downloadHandler(
      filename = function() labels_csv_name(APP_META$n_samples),
      content = function(file) {
        src <- download_path(labels_file)
        if (!file.exists(src)) stop("Labels file is missing.")
        file.copy(src, file, overwrite = TRUE)
      }
    )

    for (cl in CLASS_LEVELS) {
      local({
        cls <- cl
        output[[paste0("dl_", cls)]] <- shiny::downloadHandler(
          filename = function() {
            subset_csv_name(
              cls,
              as.integer(APP_META$class_counts[[cls]]),
              APP_META$n_features
            )
          },
          content = function(file) {
            src <- download_path(paste0("class_", cls, ".csv.gz"))
            if (!file.exists(src)) stop("Subset file is missing: ", cls)
            file.copy(src, file, overwrite = TRUE)
          }
        )
      })
    }
  })
}
