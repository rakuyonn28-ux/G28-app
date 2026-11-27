# ---------------------------------------------------------------------------
# Page 5 - Models Info.
#
# v0.25.0 (P22) removed the Methods tab and the page's tab container. The page
# now shows only the three model cards. The result contract is still visible on
# the result table note and in the exported validation report; it is not
# repeated here. v0.26.0 (P23) gives the page lede the site's note spacing so it
# no longer sits on the card grid.
#
# P7/P8: the panel/pathway models cards and evaluation blocks read the frozen bundles, so every
# number on this page comes from a training run. P6: main model is shown as what it is -
# a full-801 refit with no held-out split, so it has no accuracy to quote. The
# page never estimates a metric or borrows one from another model.
# ---------------------------------------------------------------------------

# The Advantage row answers "why keep this model": what it can take or produce
# that the other two cannot. Reads says what goes in; Advantage says what that
# buys the reader.
model_card_ui <- function(title, reads, quality, advantage) {
  items <- list(Reads = reads, Quality = quality, Advantage = advantage)
  items <- items[!vapply(items, is.null, logical(1))]
  bslib::card(
    bslib::card_header(title),
    bslib::card_body(kv_list(items))
  )
}

# Quality numbers are derived from the frozen confusion matrix, so the card
# never quotes a rounded field that disagrees with the test-split counts.
model_quality <- function(bundle) {
  m <- as.matrix(bundle$metrics$confusion)
  list(
    accuracy = sum(diag(m)) / sum(m),
    balanced = mean(diag(m) / rowSums(m)),
    n = sum(m)
  )
}

quality_line <- function(bundle) {
  q <- model_quality(bundle)
  sprintf(
    "Holdout accuracy %.4f (%d of %d test rows); balanced accuracy %.4f. The test split was scored once.",
    q$accuracy, round(q$accuracy * q$n), q$n, q$balanced
  )
}

mod_models_ui <- function(id, panel = NULL, pathway = NULL, main = NULL) {
  if (is.null(panel)) panel <- app_panel
  if (is.null(pathway)) pathway <- app_pathway
  if (is.null(main)) main <- app_main
  has_panel <- isTRUE(panel$available)
  has_pathway <- isTRUE(pathway$available)
  has_main <- isTRUE(main$available)

  model_names <- c("main model", "panel model", "pathway model")
  missing_models <- model_names[!c(has_main, has_panel, has_pathway)]
  # The success state is not announced: the three cards below already show what
  # is loaded. Only a missing model needs a strip, because it changes what the
  # page and the routes can do. The specific file and reason stay in the
  # start-up log; the strip names the model and the closed routes.
  model_status <- if (!length(missing_models)) {
    NULL
  } else {
    sprintf(
      "%s %s not available in this session; the routes that need %s are closed.",
      paste(missing_models, collapse = " and "),
      if (length(missing_models) == 1L) "is" else "are",
      if (length(missing_models) == 1L) "it" else "them"
    )
  }
  model_status_tone <- if (!length(missing_models)) "ok" else "warn"

  div(
    id = id,
    class = "models-page",
    page_head(
      "Models Info",
      "Principle, performance quality and their usage.",
      aside = NULL
    ),

    if (!is.null(model_status)) status_strip(model_status, tone = model_status_tone),
    tags$p(
      class = "page-lede",
      paste(
        "All three models return the same five class probabilities; they",
        "differ in what they read and how well that is supported."
      )
    ),
    bslib::layout_columns(
      gap = "16px", col_widths = c(4, 4, 4),
      model_card_ui(
        "Main model",
        "The complete 20,531-column matrix; 100 fixed gene_XX columns are used.",
        if (has_main) {
          "No independent test. The model is a full-801 refit and the 100 genes were chosen on the training split (641 rows)."
        } else {
          NULL
        },
        "Reads the complete 20,531-column CSV."
      ),
      model_card_ui(
        "Panel model",
        "15 panel features, typed or uploaded as a CSV.",
        if (has_panel) quality_line(panel$bundle) else NULL,
        "Type in your own values, or read an uploaded CSV file."
      ),
      model_card_ui(
        "Pathway model",
        "A full expression profile scored into 50 Hallmark pathways.",
        if (has_pathway) quality_line(pathway$bundle) else NULL,
        "Transforms the massive genes into pathway scores, so the model can infer pathway signal."
      )
    )
  )
}
