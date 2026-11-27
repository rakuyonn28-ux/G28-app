# ---------------------------------------------------------------------------
# P18 B2 - shareable read-only view state.
#
# A view link carries only what a reader can browse: the page, the Dataset
# Explorer filters and the Feature Explorer selection. Uploads, results and
# action buttons are never in the URL. The parser is deliberately forgiving: an
# unknown page falls back to the Dashboard, an unknown class is dropped, and a
# malformed query string returns the defaults.
# ---------------------------------------------------------------------------

view_pages <- function() {
  c("dashboard", "dataset", "feature", "downloads", "prediction", "models", "help")
}

view_state_value <- function(query, key) {
  value <- query[[key]]
  if (is.null(value) || !nzchar(value)) NULL else value
}

view_state_keys <- function(query, key, limit = 50L) {
  value <- view_state_value(query, key)
  if (is.null(value)) return(NULL)
  keys <- strsplit(value, ",", fixed = TRUE)[[1]]
  keys <- keys[nzchar(keys)]
  if (!length(keys)) NULL else utils::head(keys, limit)
}

parse_view_state <- function(query_string) {
  state <- list(
    page = NULL,
    dataset = list(classes = NULL, query = NULL, features = NULL),
    feature = list(classes = NULL, features = NULL, single = NULL, cor = NULL)
  )
  if (is.null(query_string) || !nzchar(query_string)) return(state)
  query <- try(shiny::parseQueryString(query_string), silent = TRUE)
  if (inherits(query, "try-error") || !is.list(query)) return(state)

  page <- view_state_value(query, "page")
  if (!is.null(page) && page %in% view_pages()) state$page <- page

  state$dataset$classes <- view_state_keys(query, "ds_classes")
  state$dataset$query <- view_state_value(query, "ds_query")
  state$dataset$features <- view_state_keys(query, "ds_features", limit = 20L)

  state$feature$classes <- view_state_keys(query, "ft_classes")
  state$feature$features <- view_state_keys(query, "ft_features", limit = 20L)
  state$feature$single <- view_state_value(query, "ft_single")
  state$feature$cor <- view_state_keys(query, "ft_cor", limit = 10L)
  state
}

view_query_string <- function(page = "dashboard",
                              ds_classes = NULL, ds_query = NULL, ds_features = NULL,
                              ft_classes = NULL, ft_features = NULL,
                              ft_single = NULL, ft_cor = NULL) {
  encode <- function(x) utils::URLencode(as.character(x), reserved = TRUE)
  parts <- c(
    page = if (!is.null(page) && page %in% view_pages()) page else "dashboard",
    ds_classes = if (length(ds_classes)) paste(ds_classes, collapse = ",") else NULL,
    ds_query = if (!is.null(ds_query) && nzchar(ds_query)) ds_query else NULL,
    ds_features = if (length(ds_features)) paste(ds_features, collapse = ",") else NULL,
    ft_classes = if (length(ft_classes)) paste(ft_classes, collapse = ",") else NULL,
    ft_features = if (length(ft_features)) paste(ft_features, collapse = ",") else NULL,
    ft_single = if (!is.null(ft_single) && nzchar(ft_single)) ft_single else NULL,
    ft_cor = if (length(ft_cor)) paste(ft_cor, collapse = ",") else NULL
  )
  parts <- parts[!vapply(parts, is.null, logical(1))]
  paste0("?", paste(sprintf("%s=%s", names(parts), vapply(parts, encode, character(1))),
                    collapse = "&"))
}
