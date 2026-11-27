# ---------------------------------------------------------------------------
# P4 visualisation helpers.
#
# Every chart on the Dashboard and the Feature Explorer reads its numbers from
# these functions, so a title, a caption and a plot cannot disagree about which
# classes, which samples or which feature they describe (S2b-08, S2c-07).
#
# No top-level value is evaluated here: Shiny sources R/*.R in alphabetical
# order before global.R, so this file defines functions only.
# ---------------------------------------------------------------------------

# Limits in one place: the controls, the charts and the guards read this list.
viz_limits <- function() {
  list(
    max_heatmap_features = 20L, # S2b-04: column cap
    max_heatmap_samples = 50L,  # S2b-04: row cap
    min_correlation = 2L,
    max_correlation = 10L,      # S2b-05: a small matrix stays readable
    key_limit = 50L             # S2c-02: multi-key search result cap
  )
}

# One predicate behind the Feature Explorer's charts, table and captions: a
# sample belongs to the selection when its class is checked (S2c-01).
viz_sample_index <- function(data, classes) {
  classes <- if (is.null(classes)) character(0) else as.character(classes)
  which(as.character(data$labels) %in% classes)
}

# Human sentence for a chart subtitle and the page status line.
#   all 5 classes - 801 of 801 samples - feature gene_1024
viz_context <- function(classes, n_samples, total_samples, feature = NULL) {
  classes <- as.character(classes)
  cls <- if (length(classes) == 0L) {
    "no class selected"
  } else if (length(classes) == 1L) {
    paste0("class ", classes)
  } else if (length(classes) == length(CLASS_LEVELS) && all(CLASS_LEVELS %in% classes)) {
    sprintf("all %d classes", length(CLASS_LEVELS))
  } else {
    sprintf("%d classes: %s", length(classes), paste(classes, collapse = ", "))
  }
  parts <- c(
    cls,
    sprintf("%s of %s samples", format(n_samples, big.mark = ","), format(total_samples, big.mark = ","))
  )
  if (!is.null(feature) && nzchar(feature)) parts <- c(feature, parts)
  paste(parts, collapse = " \u00b7 ")
}

# Axis label for a principal component, with its share of the variance.
pca_axis_label <- function(pca, i) {
  sprintf("PC%d (%.1f%% variance)", i, 100 * pca$var_explained[i])
}

# Dashboard class distribution. One builder shared by the live plot and the
# build-time static preview (scripts/34_build_dashboard_static.R), so the two
# cannot disagree about the bars. `counts` is a named integer vector in
# CLASS_LEVELS order.
class_distribution_ggplot <- function(counts) {
  df <- data.frame(
    class = factor(names(counts), levels = CLASS_LEVELS),
    n = as.integer(counts)
  )
  # Horizontal bars keep the five class labels readable at 320 px.
  ggplot2::ggplot(df, ggplot2::aes(y = class, x = n, fill = class)) +
    ggplot2::geom_col(width = 0.6) +
    ggplot2::geom_text(
      ggplot2::aes(label = n),
      hjust = -0.3, size = mm_from_pt(CHART_TEXT$annotation), colour = INK
    ) +
    class_fill() +
    ggplot2::scale_y_discrete(limits = rev(CLASS_LEVELS)) +
    ggplot2::scale_x_continuous(
      expand = ggplot2::expansion(mult = c(0, 0.18)),
      limits = c(0, max(df$n) * 1.18)
    ) +
    ggplot2::labs(
      x = sprintf("Samples (n = %s)", format(sum(df$n), big.mark = ",")),
      y = NULL,
      title = "Samples per cancer class",
      subtitle = "Counted from the dataset labels; one bar per class"
    ) +
    theme_app() +
    ggplot2::theme(legend.position = "none")
}

# The P13 search accepts several keys in one query: dummy keys, Entrez ids and
# symbols may be mixed, separated by commas, semicolons, spaces or new lines.
# A token is never treated as a pattern, only as a literal key.
key_terms <- function(query) {
  q <- trimws(if (is.null(query)) "" else as.character(query))
  if (!nzchar(q)) return(character(0))
  terms <- unlist(strsplit(q, "[,;[:space:]]+"))
  unique(terms[nzchar(terms)])
}

# Deterministic stratified thinning: every class that is represented keeps
# samples, and the same filter always yields the same rows (no render-time RNG).
stratified_sample_rows <- function(labels, rows, cap) {
  rows <- sort(unique(as.integer(rows)))
  cap <- as.integer(cap)
  if (!length(rows) || cap <= 0L) return(integer(0))
  if (length(rows) <= cap) return(rows)

  cls <- as.character(labels[rows])
  by_class <- split(rows, factor(cls, levels = intersect(CLASS_LEVELS, unique(cls))))
  ns <- vapply(by_class, length, integer(1))
  quota <- pmin(ns, floor(cap * ns / sum(ns)))

  # Hand out the remainder one sample at a time, to the class with the most
  # unallocated samples. Ties go to the earlier class, so the result is stable.
  while (sum(quota) < cap && any(quota < ns)) {
    spare <- ns - quota
    quota[which.max(spare)] <- quota[which.max(spare)] + 1L
  }

  picked <- lapply(names(by_class), function(cl) {
    r <- by_class[[cl]]
    k <- as.integer(quota[[cl]])
    if (k <= 0L) return(integer(0))
    # Evenly spaced positions across the class, never duplicated.
    r[unique(round(seq(1, length(r), length.out = k)))]
  })
  sort(as.integer(unlist(picked, use.names = FALSE)))
}

# The heatmap's data frame: one row per sample x feature cell, z-scored within
# the displayed selection. Returns the frame plus the facts the subtitle needs,
# so the caption can say "50 of 801" instead of implying all samples are shown.
heatmap_frame <- function(data, features, rows, limits = viz_limits()) {
  features <- unique(as.character(features))
  if (length(features) > limits$max_heatmap_features) {
    stop(sprintf(
      "%d features were requested for the heatmap; at most %d can be shown.",
      length(features), limits$max_heatmap_features
    ), call. = FALSE)
  }
  rows <- sort(unique(as.integer(rows)))
  shown <- stratified_sample_rows(data$labels, rows, limits$max_heatmap_samples)
  if (!length(shown) || !length(features)) {
    return(list(frame = NULL, shown = 0L, total = length(rows),
                features = features, capped = FALSE))
  }

  mat <- ensure_matrix(data)[shown, features, drop = FALSE]
  z <- scale(mat)
  z[!is.finite(z)] <- 0

  ord <- order(factor(as.character(data$labels[shown]), levels = CLASS_LEVELS), shown)
  sample_id <- data$sample_id[shown][ord]
  class <- factor(as.character(data$labels[shown])[ord], levels = CLASS_LEVELS)

  frame <- data.frame(
    sample_id = rep(sample_id, times = length(features)),
    class = factor(rep(as.character(class), times = length(features)), levels = CLASS_LEVELS),
    feature = factor(rep(features, each = length(shown)), levels = rev(features)),
    value = as.vector(z[ord, , drop = FALSE]),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  frame$sample_id <- factor(frame$sample_id, levels = sample_id)

  list(
    frame = frame,
    shown = length(shown),
    total = length(rows),
    features = features,
    capped = length(shown) < length(rows),
    class = class
  )
}

# Pearson correlation over the current sample selection, never over the whole
# matrix unless that is what the filter says (S2b-05).
feature_correlation <- function(data, features, rows) {
  features <- unique(as.character(features))
  if (length(features) < 2L) {
    stop("Choose at least two features to compute a correlation.", call. = FALSE)
  }
  rows <- sort(unique(as.integer(rows)))
  if (length(rows) < 3L) {
    stop("At least three samples are needed for a correlation.", call. = FALSE)
  }
  mat <- ensure_matrix(data)[rows, features, drop = FALSE]
  # A constant feature has an undefined r; cor() warns, but the NA is expected
  # and is reported by the caller instead of being shown as a number.
  r <- suppressWarnings(stats::cor(mat, method = "pearson"))
  list(
    r = r,
    n = length(rows),
    features = features,
    method = "Pearson",
    constant = features[apply(mat, 2, stats::sd) == 0]
  )
}

# Long form for ggplot: one tile per feature pair.
correlation_frame <- function(cor) {
  r <- cor$r
  data.frame(
    feature_x = factor(rep(colnames(r), each = nrow(r)), levels = cor$features),
    feature_y = factor(rep(rownames(r), times = ncol(r)), levels = rev(cor$features)),
    r = as.vector(r),
    label = ifelse(is.na(as.vector(r)), "n/a", sprintf("%.2f", as.vector(r))),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

# Resolve a typed key to matrix columns (S2c-02). Three keys are accepted:
#   gene_1234   the dummy key used by the matrix and every model
#   7157        an Entrez id, via the verified map
#   TP53        a source symbol, via the verified map (case-insensitive)
# The symbol is a way to FIND a column, never a model key: the result is always
# the gene_XX column, and the model contract keeps using gene_XX.
resolve_feature_key <- function(query, data, map, limit = viz_limits()$key_limit) {
  empty <- data.frame(
    feature = character(0), matched_by = character(0), symbol = character(0),
    entrez = character(0), source = character(0), status = character(0),
    stringsAsFactors = FALSE, check.names = FALSE
  )
  q <- trimws(if (is.null(query)) "" else as.character(query))
  if (!nzchar(q)) return(empty)

  map_ok <- isTRUE(map$available) && !is.null(map$table)
  hit_idx <- list()
  matched <- character(0)

  add <- function(idx, how) {
    if (!length(idx)) return(invisible(NULL))
    hit_idx[[length(hit_idx) + 1L]] <<- as.integer(idx)
    matched[[length(matched) + 1L]] <<- how
    invisible(NULL)
  }

  # 1. the dummy key itself
  i <- match(q, data$feature_names)
  if (!is.na(i)) add(i, "dummy key")

  if (map_ok) {
    # 2. Entrez id: exact, digits only
    if (grepl("^[0-9]+$", q)) {
      add(which(map$table$entrez == q), "Entrez id")
    }
    # 3. symbol: exact first, then a literal substring, both case-insensitive
    sym <- map$table$symbol
    has <- !is.na(sym) & nzchar(sym)
    exact <- which(has & toupper(sym) == toupper(q))
    if (length(exact)) {
      add(exact, "symbol")
    } else {
      add(which(has & grepl(toupper(q), toupper(sym), fixed = TRUE)), "symbol (partial)")
    }
  }

  if (!length(hit_idx)) return(empty)

  idx <- unlist(hit_idx, use.names = FALSE)
  how <- rep(matched, times = vapply(hit_idx, length, integer(1)))
  keep <- !duplicated(idx)
  idx <- idx[keep]
  how <- how[keep]

  out <- data.frame(
    feature = data$feature_names[idx],
    matched_by = how,
    symbol = if (map_ok) ifelse(is.na(map$table$symbol[idx]), "n/a", map$table$symbol[idx]) else "n/a",
    entrez = if (map_ok) map$table$entrez[idx] else "n/a",
    source = if (map_ok) map$table$gene_id_full[idx] else "dummy key only",
    status = if (map_ok) map$table$mapping_status[idx] else "not applied",
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  utils::head(out, limit)
}

# P13: several keys in one query. Each term is resolved on its own (so a broad
# symbol match cannot crowd out a later exact key), hits are de-duplicated,
# ordered by match strength, and the terms with no hit are returned so the page
# can name them instead of silently dropping input.
resolve_feature_keys <- function(query, data, map, limit = viz_limits()$key_limit,
                                 per_term = 10L) {
  terms <- key_terms(query)
  empty <- resolve_feature_key("", data, map, limit)
  if (!length(terms)) return(list(hits = empty, unmatched = character(0)))

  parts <- lapply(terms, function(term) resolve_feature_key(term, data, map, per_term))
  unmatched <- terms[vapply(parts, function(p) !nrow(p), logical(1))]
  hits <- do.call(rbind, parts)
  if (is.null(hits) || !nrow(hits)) return(list(hits = empty, unmatched = unmatched))

  hits <- hits[!duplicated(hits$feature), , drop = FALSE]
  strength <- match(
    hits$matched_by,
    c("dummy key", "Entrez id", "symbol", "symbol (partial)")
  )
  hits <- hits[order(strength, hits$feature), , drop = FALSE]
  list(hits = utils::head(hits, limit), unmatched = unmatched)
}

# ---------------------------------------------------------------------------
# Plotly figures (S2c-04, S2c-05). The original plan asks for Plotly; these two
# builders keep the interactive layer testable without a browser: both return a
# plotly object that plotly_build() can inspect server-side.
# ---------------------------------------------------------------------------

# One Plotly layout for every interactive chart: the same family, size and
# colour as theme_app(). Plotly's font has no weight, so the title is wrapped
# in <b> to match the site's semibold headings.
plotly_app <- function(p, title = NULL, subtitle = NULL) {
  title_text <- if (is.null(title)) {
    NULL
  } else if (is.null(subtitle)) {
    sprintf("<b>%s</b>", title)
  } else {
    sprintf("<b>%s</b><br><sup>%s</sup>", title, subtitle)
  }
  plotly::layout(
    p,
    font = list(
      family = CHART_FONT_FAMILY, size = CHART_TEXT$axis_text, color = MUTED
    ),
    title = list(
      text = title_text, x = 0.01, xanchor = "left",
      font = list(
        family = CHART_FONT_FAMILY, size = CHART_TEXT$title, color = INK
      )
    ),
    xaxis = list(
      tickfont = list(size = CHART_TEXT$axis_text, color = "#3C4A57")
    ),
    yaxis = list(
      tickfont = list(size = CHART_TEXT$axis_text, color = "#3C4A57")
    ),
    legend = list(
      font = list(size = CHART_TEXT$legend, color = "#3C4A57"),
      title = list(font = list(size = CHART_TEXT$legend, color = MUTED))
    ),
    hoverlabel = list(
      font = list(family = CHART_FONT_FAMILY, size = CHART_TEXT$legend)
    ),
    margin = list(l = 64, r = 16, t = 56, b = 48)
  )
}

# PCA scatter: frozen coordinates, colour AND symbol per class, one merged
# legend, hover with sample id, class and both coordinates. The modebar keeps
# zoom, pan and Reset axes.
pca_plotly <- function(df, pca) {
  plotly::plot_ly(
    df,
    x = ~PC1,
    y = ~PC2,
    color = ~class,
    colors = unname(CLASS_COLORS[CLASS_LEVELS]),
    symbol = ~class,
    symbols = unname(CLASS_SYMBOLS[CLASS_LEVELS]),
    type = "scatter",
    mode = "markers",
    marker = list(size = 7, opacity = 0.85),
    text = ~paste0(sample_id, "<br>", class),
    hovertemplate = "%{text}<br>PC1 %{x:.1f} \u00b7 PC2 %{y:.1f}<extra></extra>"
  ) |>
    plotly::layout(
      xaxis = list(title = pca_axis_label(pca, 1), zeroline = FALSE),
      yaxis = list(title = pca_axis_label(pca, 2), zeroline = FALSE),
      legend = list(title = list(text = "Cancer class"))
    ) |>
    plotly_app(
      title = sprintf("PCA of the %s samples", format(nrow(df), big.mark = ",")),
      subtitle = "Centered, not scaled; each point is one sample"
    ) |>
    plotly::config(
      displaylogo = FALSE,
      responsive = TRUE,
      modeBarButtonsToRemove = c(
        "lasso2d", "select2d", "autoScale2d", "toggleSpikelines",
        "hoverClosestCartesian", "hoverCompareCartesian"
      )
    )
}

# Distribution by class as a Plotly box plot with every sample shown, hover on
# each point (sample id, class, value), and an optional ring around the samples
# selected in the table. No modebar: zooming a box plot is not the S2c-05 job.
distribution_plotly <- function(df, highlight_ids = character(0),
                                title = NULL, subtitle = NULL) {
  p <- plotly::plot_ly(
    df,
    x = ~class,
    y = ~value,
    color = ~class,
    colors = unname(CLASS_COLORS[CLASS_LEVELS]),
    type = "box",
    boxpoints = "all",
    jitter = 0.35,
    pointpos = 0,
    marker = list(size = 3, opacity = 0.45),
    line = list(width = 1.2),
    text = ~paste0(sample_id, "<br>", class),
    hovertemplate = "%{text}<br>Expression %{y:.2f} (unit not documented)<extra></extra>"
  )

  hl <- df[df$sample_id %in% highlight_ids, , drop = FALSE]
  if (nrow(hl)) {
    p <- p |> plotly::add_markers(
      data = hl,
      x = ~class,
      y = ~value,
      marker = list(symbol = "circle-open", size = 15,
                    line = list(width = 2, color = INK)),
      showlegend = FALSE,
      hoverinfo = "skip",
      inherit = FALSE
    )
  }

  p |>
    plotly::layout(
      xaxis = list(title = "Cancer class"),
      yaxis = list(title = "Expression value (unit not documented)"),
      showlegend = FALSE
    ) |>
    plotly_app(title = title, subtitle = subtitle) |>
    plotly::config(displayModeBar = FALSE)
}

# ---------------------------------------------------------------------------
# Static ggplot versions of the charts (P5). The screen and the 300-dpi PNG
# export share these builders, so an exported image cannot show a different
# selection, title or scale from the chart the reader saw (S2d-03).
# ---------------------------------------------------------------------------

# PCA scatter: the static twin of pca_plotly(), same title and axis labels.
pca_ggplot <- function(df, pca) {
  ggplot2::ggplot(df, ggplot2::aes(x = PC1, y = PC2, colour = class, shape = class)) +
    ggplot2::geom_point(size = 1.6, alpha = 0.85) +
    class_colour_shape() +
    ggplot2::labs(
      title = sprintf("PCA of the %s samples", format(nrow(df), big.mark = ",")),
      subtitle = "Centered, not scaled; each point is one sample",
      x = pca_axis_label(pca, 1),
      y = pca_axis_label(pca, 2)
    ) +
    theme_app()
}

# Distribution: a box per class with every sample shown, plus an optional ring
# around the highlighted samples.
distribution_ggplot <- function(df, highlight_ids = character(0),
                                title = NULL, subtitle = NULL) {
  p <- ggplot2::ggplot(df, ggplot2::aes(x = class, y = value, fill = class)) +
    ggplot2::geom_boxplot(width = 0.6, outlier.shape = NA, alpha = 0.85) +
    ggplot2::geom_point(
      position = ggplot2::position_jitter(width = 0.3, height = 0, seed = 20261109),
      size = 0.7, alpha = 0.35, colour = INK
    ) +
    class_fill()

  hl <- df[df$sample_id %in% highlight_ids, , drop = FALSE]
  if (nrow(hl)) {
    p <- p + ggplot2::geom_point(
      data = hl,
      ggplot2::aes(x = class, y = value),
      inherit.aes = FALSE,
      shape = 1, size = 3.2, stroke = 1, colour = INK
    )
  }

  p +
    ggplot2::labs(
      x = "Cancer class",
      y = "Expression value (unit not documented)",
      title = title,
      subtitle = subtitle
    ) +
    theme_app() +
    ggplot2::theme(legend.position = "none")
}

# How many facets a side-by-side comparison can hold at a given plot width.
# Three columns need room for five class labels each; below 700 px the three
# panels would collide, so the comparison stacks them instead (P11, S1a-05).
compare_plot_ncol <- function(width) {
  if (is.null(width) || !is.finite(width) || width <= 0) return(3L)
  if (width < 700) 1L else 3L
}

# Side-by-side comparison of every selected feature, each on its own y-axis.
# The class labels are rotated so they cannot run together at a narrow width,
# and the facet count follows compare_plot_ncol().
compare_ggplot <- function(df, subtitle, ncol = 3L, zscore = FALSE) {
  if (isTRUE(zscore)) {
    df$value <- stats::ave(
      df$value, df$feature,
      FUN = function(v) as.numeric(scale(v))
    )
  }
  ggplot2::ggplot(df, ggplot2::aes(x = class, y = value, fill = class)) +
    ggplot2::geom_boxplot(width = 0.6, outlier.shape = NA, alpha = 0.85) +
    class_fill() +
    ggplot2::facet_wrap(
      ~feature, ncol = ncol,
      scales = if (isTRUE(zscore)) "fixed" else "free_y"
    ) +
    ggplot2::labs(
      x = "Cancer class",
      y = if (isTRUE(zscore)) {
        "z-score (SD from the feature mean)"
      } else {
        "Expression value (unit not documented)"
      },
      title = "Selected features side by side",
      subtitle = subtitle
    ) +
    theme_app() +
    ggplot2::theme(
      legend.position = "none",
      axis.text.x = ggplot2::element_text(angle = 35, hjust = 1)
    )
}

# Heatmap: rows are features, columns are samples ordered by class, colour is
# the z-score within each feature.
heatmap_ggplot <- function(h) {
  ggplot2::ggplot(h$frame, ggplot2::aes(x = sample_id, y = feature, fill = value)) +
    ggplot2::geom_tile() +
    ggplot2::facet_grid(~class, scales = "free_x", space = "free_x") +
    ggplot2::scale_fill_gradientn(
      colours = PLASMA,
      limits = c(-2.5, 2.5),
      oob = scales::squish,
      name = "z-score\n(sd from feature mean)"
    ) +
    ggplot2::labs(
      x = "Samples (ordered by class)",
      y = NULL,
      title = sprintf("%d features across %d samples", length(h$features), h$shown)
    ) +
    theme_app() +
    ggplot2::theme(
      axis.text.x = ggplot2::element_blank(),
      axis.ticks.x = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(
        size = CHART_TEXT$strip, colour = INK, face = "bold"
      )
    )
}

# Pearson correlation matrix with the signed r printed in each cell.
correlation_ggplot <- function(cor) {
  df <- correlation_frame(cor)
  df$text_colour <- ifelse(is.na(df$r), MUTED, ifelse(abs(df$r) > 0.55, "#FFFFFF", INK))
  n <- length(cor$features)
  label_size <- if (n > 8) {
    mm_from_pt(CHART_TEXT$dense_axis)
  } else {
    mm_from_pt(CHART_TEXT$annotation)
  }
  label_angle <- if (n > 8) 45 else 35

  ggplot2::ggplot(df, ggplot2::aes(x = feature_x, y = feature_y, fill = r)) +
    ggplot2::geom_tile(colour = SURFACE, linewidth = 0.6) +
    ggplot2::geom_text(ggplot2::aes(label = label, colour = text_colour), size = label_size) +
    ggplot2::scale_colour_identity() +
    corr_fill() +
    ggplot2::labs(
      x = NULL, y = NULL,
      title = "Pearson correlation between selected features",
      subtitle = sprintf("%d features \u00b7 %d samples", n, cor$n)
    ) +
    theme_app() +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = label_angle, hjust = 1),
      panel.grid = ggplot2::element_blank()
    )
}

# Sentence under the Feature Explorer's table: what a row selection highlights.

highlight_note <- function(ids) {
  if (!length(ids)) return("No sample highlighted. Select a row in the sample table to ring it in the distribution plot.")
  sprintf(
    "Highlighted %d sample%s: %s. The same points are ringed in the distribution plot; Clear highlight removes them.",
    length(ids), if (length(ids) == 1L) "" else "s",
    paste(utils::head(ids, 5), collapse = ", ")
  )
}
