# ---------------------------------------------------------------------------
# P10 - performance targets (S4b-08).
#
# Three project targets, stated as project targets and never as an official
# Shiny/R standard: first interactive < 3 s locally, a dataset filter < 1 s and
# one prediction < 2 s. scripts/p10_perf.R measures them (browser timings come
# from scripts/p10_p10_drive.js via docs/P10_browser_timing.json) and writes
# app/models/performance.json; the Models page renders that record beside the
# targets, including the machine and the date, so a reader can see how the
# numbers were produced.
# ---------------------------------------------------------------------------

performance_targets <- function() {
  data.frame(
    key = c("first_interactive_s", "filter_s", "prediction_s"),
    metric = c(
      "First interactive (local)",
      "Dataset filter change",
      "One prediction (R2 manual panel)"
    ),
    target_s = c(3, 1, 2),
    method = c(
      "Browser: timed reload after an unmeasured first load (assets cached, server idle); navigation start to DOMContentLoaded",
      "Browser: change the class filter; time until the table and its caption show the new rows",
      "Browser: press Predict; time until the result card is on screen"
    ),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

# The record is an optional runtime file: absent means "not measured", never a
# guessed number. Returns NULL or the parsed list.
load_performance <- function(app_dir = APP_DIR) {
  path <- file.path(app_dir, "models", "performance.json")
  if (!file.exists(path) || dir.exists(path)) return(NULL)
  tryCatch(
    jsonlite::fromJSON(path, simplifyVector = FALSE),
    error = function(e) NULL
  )
}

performance_value <- function(perf, key) {
  if (is.null(perf) || is.null(perf[[key]])) return(NA_real_)
  suppressWarnings(as.numeric(perf[[key]])[1])
}

# One row per target: target, measured, verdict. A verdict is "not measured"
# when the record or the field is absent, so the page cannot imply a pass.
performance_rows <- function(perf = app_performance, targets = performance_targets()) {
  measured <- vapply(targets$key, function(k) performance_value(perf, k), numeric(1))
  verdict <- ifelse(
    is.na(measured), "not measured",
    ifelse(measured < targets$target_s, "pass", "over target")
  )
  data.frame(
    metric = targets$metric,
    target = sprintf("< %.1f s", targets$target_s),
    measured = ifelse(is.na(measured), "-", sprintf("%.2f s", measured)),
    verdict = verdict,
    method = targets$method,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

performance_card <- function(perf = app_performance, compact = FALSE) {
  rows <- performance_rows(perf)
  measured <- if (is.null(perf)) "not measured" else {
    sprintf("%d of %d measured", sum(rows$verdict != "not measured"), nrow(rows))
  }
  body <- tagList(
    tags$p(
      class = "card-note",
      paste(
        "These are project targets for this coursework app, not an official",
        "Shiny or R standard. They were measured on the owner's laptop",
        "with the frozen data pack and models; another machine or a deployed",
        "shinyapps.io instance will differ."
      )
    ),
    if (!is.null(perf)) {
      tags$p(
        class = "card-note",
        sprintf(
          "Measured %s on %s. Method: see the third column.",
          if (is.null(perf$date)) "date not recorded" else perf$date,
          if (is.null(perf$machine)) "machine not recorded" else perf$machine
        )
      )
    },
    div(
      class = "table-scroll",
      tags$table(
        class = "help-table performance-targets",
        tags$thead(tags$tr(
          tags$th("Measure", scope = "col"), tags$th("Target", scope = "col"),
          tags$th("Measured", scope = "col"),
          tags$th("Verdict", scope = "col"), tags$th("Method", scope = "col")
        )),
        tags$tbody(lapply(seq_len(nrow(rows)), function(i) {
          tags$tr(
            tags$td(rows$metric[i]),
            tags$td(class = "num", rows$target[i]),
            tags$td(class = "num", rows$measured[i]),
            tags$td(rows$verdict[i]),
            tags$td(rows$method[i])
          )
        }))
      )
    ),
    tags$p(
      class = "card-note",
      paste(
        "The browser timings are measured by the browser timing check;",
        "the R-side repetitions (filter function, one score per model) are in",
        "docs/P10_evidence.md. A slow machine does not change the contract: the",
        "app still shows progress and a result instead of appearing frozen."
      )
    )
  )
  if (isTRUE(compact)) return(body)
  bslib::card(
    bslib::card_header(
      "Performance targets",
      if (is.null(perf)) demo_badge("not measured") else soft_badge(measured)
    ),
    body
  )
}
