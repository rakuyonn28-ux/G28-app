# ---------------------------------------------------------------------------
# Text-key parsing shared by every feature picker.
#
# A key is a matrix column name (gene_1234); a bare number is accepted as
# shorthand for gene_<n>. Matching is exact and case-insensitive; unknown keys
# are reported, never silently dropped. A parsed key is always a model key
# (gene_XX), never a symbol or Entrez id: those belong to Find a feature.
#
# This file also holds the two small UI helpers that make every input look the
# same: a bullet list (input_hints) and the applied-key chips (feature_chips).
# ---------------------------------------------------------------------------

feature_query_terms <- function(text) {
  q <- trimws(if (is.null(text)) "" else as.character(text))
  if (!nzchar(q)) return(character(0))
  terms <- unlist(strsplit(q, "[,;[:space:]]+"), use.names = FALSE)
  # Keep duplicates here; parse_feature_query() counts them after normalising.
  terms[nzchar(terms)]
}

normalise_feature_key <- function(term, feature_names) {
  term <- trimws(term)
  if (!nzchar(term)) return(NA_character_)
  key <- if (grepl("^[0-9]+$", term)) paste0("gene_", term) else term
  hit <- match(tolower(key), tolower(feature_names))
  if (is.na(hit)) NA_character_ else feature_names[hit]
}

parse_feature_query <- function(text, feature_names, max) {
  terms <- feature_query_terms(text)
  keys <- vapply(
    terms, normalise_feature_key, character(1),
    feature_names = feature_names, USE.NAMES = FALSE
  )
  unknown <- terms[is.na(keys)]
  keys <- keys[!is.na(keys)]
  duplicates <- sum(duplicated(keys))
  keys <- unique(keys)
  list(
    features = keys,
    unknown = unknown,
    duplicates = duplicates,
    overflow = length(keys) > as.integer(max)
  )
}

feature_query_text <- function(features) paste(features, collapse = ", ")

# Suggestions for a gene_XX text input. This is deliberately a small curated
# list (current selection, defaults, panel genes, 50 evenly spaced keys), not
# all 20,531 columns: a full datalist would add tens of thousands of DOM nodes.
gene_key_candidates <- function(data, selected = character(), panel = NULL,
                                anchors = 50L) {
  n <- as.integer(data$n_features)
  spaced <- if (is.finite(n) && n > 0L) {
    sprintf("gene_%d", unique(round(seq(0, n - 1, length.out = anchors))))
  } else {
    character()
  }
  panel_keys <- if (!is.null(panel) && !is.null(panel$bundle)) {
    panel$bundle$feature_names
  } else {
    character()
  }
  unique(c(
    selected,
    default_features(data, k = 6L),
    panel_keys,
    spaced,
    if (is.finite(n) && n > 1024L) "gene_1024" else character()
  ))
}

# A normal Shiny textInput plus a native <datalist>. `find()` returns a NEW
# query object, so it must be assigned before addAttrs(); otherwise `list=`
# lands on the outer form-group div and the browser never shows suggestions.
gene_key_input <- function(input_id, label, value, placeholder, candidates) {
  list_id <- paste0(input_id, "-keys")
  input <- shiny::textInput(input_id, label, value = value, placeholder = placeholder)
  q <- htmltools::tagQuery(input)
  q <- q$find("input")
  q$addAttrs(list = list_id)
  htmltools::tagList(
    q$allTags(),
    htmltools::tags$datalist(
      id = list_id,
      lapply(candidates, function(k) htmltools::tags$option(value = k))
    )
  )
}

# A bullet list under an input. The id is the target of aria-describedby on the
# matching textInput.
input_hints <- function(id, ...) {
  tags$ul(id = id, class = "input-hints", lapply(c(...), tags$li))
}

# The same bullet list for a card note, on the Prediction page's routing rules.
# It sits where a <p class="card-note"> used to sit: the note's muted size
# travels to the list through `card-note`, and the marker column is padded so
# the text starts on one left edge.
card_notes <- function(...) {
  tags$ul(class = "card-note card-notes", lapply(c(...), tags$li))
}

# The applied selection, shown below the input so the user sees what the parser
# actually accepted. Read-only: edit the text and press Apply to change it.
feature_chips <- function(features) {
  div(
    class = "feature-chips",
    `aria-live` = "polite",
    lapply(features, function(f) tags$span(class = "feature-chip", f))
  )
}
