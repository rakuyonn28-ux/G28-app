# ---------------------------------------------------------------------------
# Help - top-level page.
#
# Static content only: getting started, templates, error guide, citation and
# privacy. Download links are wired to the Prediction page (P5/P7/P9).
#
# P17 moved Help out of Models Info and gave it its own page head.
# P22 removed the mapping coverage card and its evidence block; the mapping
# itself still loads at start-up and still serves Feature Explorer and R4.
#
# P11 (v0.14.0) rewrote two blocks:
#   - Privacy now describes what actually happens (a session-scoped temporary
#     file) instead of promising that nothing is ever written or forwarded;
#   - Data and citation carries the licence deed links and the modification
#     statement the CC licences require, and keeps the app boundary separate
#     from the data licence.
#   - Glossary defines the panel, scoring and licence terms in plain language.
# ---------------------------------------------------------------------------

mod_help_ui <- function(id) {
  shiny::tagList(
    page_head(
      "Help",
      "Errors, citation, glossary and privacy information for your reference."
    ),

    bslib::layout_columns(
    gap = "16px", col_widths = c(6, 6),

    bslib::card(
      bslib::card_header("Common errors"),
      bslib::card_body(
        tags$table(
          class = "help-table",
          tags$thead(
            tags$tr(tags$th("Error Message", scope = "col"), tags$th("Suggestion", scope = "col"))
          ),
          tags$tbody(
            tags$tr(
              tags$td("Missing feature column"),
              tags$td("Download and use the template and keep the header exactly as supplied.")
            ),
            tags$tr(
              tags$td("Non-numeric value"),
              tags$td("Remove text, commas used as thousands separators, and empty cells.")
            ),
            tags$tr(
              tags$td("File larger than 32 MB"),
              tags$td(paste(
                "The app accepts at most 32 MB per upload. Split the file into",
                "smaller batches."
              ))
            ),
            tags$tr(
              tags$td("The file could not be read as CSV"),
              tags$td(paste(
                "Use comma-separated CSV (UTF-8)."
              ))
            )
          )
        )
      )
    ),

    bslib::card(
      bslib::card_header("Data and citation"),
      bslib::card_body(
        tags$table(
          class = "help-table",
          tags$thead(tags$tr(tags$th("Record", scope = "col"), tags$th("Role / license", scope = "col"))),
          tags$tbody(
            tags$tr(
              tags$td(tags$a(
                href = "https://doi.org/10.24432/C5R88H",
                target = "_blank", rel = "noopener noreferrer",
                "Fiorini (2016), UCI dataset 401"
              )),
              tags$td(
                "Primary record, CC BY 4.0 (attribution). ",
                licence_link(cc_by_url(), "license deed")
              )
            ),
            tags$tr(
              tags$td("Kaggle mirror (dataset 7531250)"),
              tags$td(
                "The source of dataset downloaded and used to make this app. CC BY-SA 4.0. ",
                licence_link(cc_by_sa_url(), "license deed")
              )
            ),
            tags$tr(
              tags$td("Weinstein et al. (2013), Nature Genetics"),
              tags$td(tags$a(
                href = "https://doi.org/10.1038/ng.2764",
                target = "_blank", rel = "noopener noreferrer",
                "The Cancer Genome Atlas Pan-Cancer analysis project"
              ))
            )
          )
        ),
        tags$h3(class = "subhead", "Changes"),
        tags$ul(
          class = "plain-list",
          tags$li("The unnamed first column of data.csv was renamed sample_id."),
          tags$li("The matrix was split into row subsets by cancer class; the values are unchanged.")
        ),
        tags$p(
          class = "card-note",
          tags$strong("Cite as: "),
          dataset_citation()
        )
      )
    ),

    bslib::card(
      bslib::card_header("Glossary"),
      bslib::card_body(
        app_details(
          summary = "Terms used in this app",
        tags$table(
          class = "help-table",
          tags$thead(tags$tr(
            tags$th("Term", scope = "col"),
            tags$th("Meaning", scope = "col")
          )),
          tags$tbody(
            tags$tr(
              tags$td("Dummy key (gene_XX)"),
              tags$td(paste(
                "The dataset's own column name for a gene; each dummy key",
                "(gene_0 ... gene_20530) is an index."
              ))
            ),
            tags$tr(
              tags$td("Entrez id"),
              tags$td(paste(
                "The numeric NCBI Gene identifier"
              ))
            ),
            tags$tr(
              tags$td("Hallmark gene set / GMT"),
              tags$td(paste(
                "A curated gene set representing a shared biological process;",
                "each set is one line of the GMT: name, description, member",
                "Entrez ids."
              ))
            ),
            tags$tr(
              tags$td("ssGSEA"),
              tags$td(paste(
                "Single-sample gene set enrichment analysis. It ranks one",
                "sample's genes and summarizes where each set's members fall,",
                "giving one score per pathway."
              ))
            ),
            tags$tr(
              tags$td("P1 / P50 / P99"),
              tags$td(paste(
                "The 1st, 50th (median) and 99th percentiles of a feature over the",
                "training rows, which form the band a new value is compared with."
              ))
            ),
            tags$tr(
              tags$td("Balanced accuracy"),
              tags$td(paste(
                "The mean of the per-class recall, so every class contributes equally"
              ))
            )
          )
        ),
        tags$p(
          class = "card-note",
          paste(
            "Model probability is the classifier's estimated probability for each",
            "of the five classes; the five values sum to 1 and are not calibrated."
          )
        )
        )
      )
    ),

    bslib::card(
      bslib::card_header("Privacy"),
      bslib::card_body(
        tags$h3(class = "subhead", "Upload handling"),
        tags$ul(
          class = "plain-list",
          tags$li("Uploaded files are read on the server to produce a prediction."),
          tags$li("Shiny writes the upload to a session-scoped temporary file; the app reads it and the file is removed when the session ends."),
          tags$li("The app does not copy the uploaded data into its data directory."),
          tags$li("A result export contains the result table, a probability PNG and the validation report. It will not include the uploaded file.")
        )
      )
    )

    )
  )
}
