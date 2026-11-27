# ---------------------------------------------------------------------------
# P9 - the result contract shared by all five prediction routes.
#
# One place decides what a result card shows, how the five probabilities are
# ordered, when a prediction counts as "low separation", what the CSV/PNG/TXT
# exports contain, and what the validation report says. The page renders these
# functions; it never re-implements the contract.
#
# Rubric this file answers: S3c-01 (sample + class first), S3c-02 (table +
# sorted chart, rows sum to 1), S3c-03 (batch counts), S3c-04 (validation
# report located by column/row), S3c-05 (top-1/top-2/gap + flag), S3c-06
# (model_id, bundle_version, generation date in the export and TXT report;
# the screen names only the model family), S3c-07
# (persistent non-clinical statement), S3c-08 (model probability, not risk),
# S3d-01 (CSV fields incl. model version, page order), S3d-02 (validation
# report file), S3d-03 (probability PNG with sample ID, model version and
# legend), S3d-04 (generation metadata).
#
# Functions only: Shiny sources app/R before global.R, so nothing here may
# evaluate CLASS_LEVELS at load time.
# ---------------------------------------------------------------------------

# The result schema travels with every export (S3d-04). Bump it when the
# export columns change shape; the number is printed, never inferred.
result_schema_version <- function() "1.1"

# gap/separation are derived from the five probabilities for the screen and the
# export; they are NOT part of the model return (S3a-03 keeps result_columns()
# at eight columns).
result_certainty_columns <- function() c("gap", "separation")

# The 8-column inference contract (brief section 7) plus the 4 metadata columns
# every export carries; the schema version travels in the TXT report and the
# export metadata, not in the CSV (owner decision, 2026-11-18). The screen shows
# only the model family, so the bundle and generation stamp stay off the card.
result_metadata_columns <- function() {
  c("model_id", "bundle_version", "generated_at", "input_file")
}

result_export_columns <- function() {
  c(
    "sample_id", "pred_class", paste0("p_", CLASS_LEVELS),
    result_certainty_columns(),
    "status",
    result_metadata_columns()
  )
}

# S3c-05: "low separation" is a declared rule, not a guess. A gap below this
# threshold is flagged as a hint to the reader; the value is printed beside the
# judgement and repeated in Models Info, so the page never hides it.
low_separation_threshold <- function() 0.25

# ---- metadata attached to a scored result ---------------------------------

# The model facts and the generation stamp travel with the data frame as an
# attribute, so a download handler can write them without another lookup.
result_attach_meta <- function(result, model_id, bundle_version, trained_at,
                               route, input_file, generated_at = Sys.time(),
                               model_note = NULL) {
  # An upload's file name is user input: a line break in it would forge a row
  # in the CSV or the TXT report, so it is flattened before it travels with
  # the result (P11).
  clean_input <- gsub("[\r\n\t]+", " ", as.character(input_file)[1])
  attr(result, "result_meta") <- list(
    model_id = as.character(model_id),
    bundle_version = as.character(bundle_version),
    trained_at = as.character(trained_at),
    route = as.character(route),
    input_file = trimws(clean_input),
    generated_at = utc_stamp(generated_at),
    schema_version = result_schema_version(),
    model_note = if (is.null(model_note)) "" else as.character(model_note)
  )
  result
}

result_meta_get <- function(result) {
  meta <- attr(result, "result_meta")
  if (!is.list(meta)) {
    meta <- list(
      model_id = "not recorded",
      bundle_version = "not recorded",
      trained_at = "not recorded",
      route = "unknown",
      input_file = "not recorded",
      generated_at = utc_stamp(),
      schema_version = result_schema_version(),
      model_note = ""
    )
  }
  if (is.null(meta$model_note)) meta$model_note <- ""
  meta
}

# "panel_v01 · bundle 0.9.0" - the short form used beside a chart title and in
# the export subtitle. The screen card uses the family name only (P23).
result_model_label <- function(meta) {
  sprintf("%s \u00b7 bundle %s", meta$model_id, meta$bundle_version)
}

# The screen names the model family, not the bundle: main, panel or pathway.
# The exact model_id and bundle stay in the CSV, the TXT report and the PNG.
result_model_display_name <- function(meta) {
  id <- as.character(meta$model_id)[1]
  if (length(id) == 0L || is.na(id)) return("not recorded")
  if (identical(id, "ui_placeholder")) return("placeholder")
  if (grepl("^main", id)) return("main")
  if (grepl("^panel", id)) return("panel")
  if (grepl("^pathway", id)) return("pathway")
  id
}

# ---- probabilities --------------------------------------------------------

# Long form: one row per sample x class. `class` stays a factor on the app's
# single class order so colours cannot disagree with the model.
prob_long <- function(result) {
  probs <- result[, paste0("p_", CLASS_LEVELS), drop = FALSE]
  data.frame(
    sample_id = rep(result$sample_id, times = length(CLASS_LEVELS)),
    class = factor(rep(CLASS_LEVELS, each = nrow(result)), levels = CLASS_LEVELS),
    probability = as.numeric(as.matrix(probs)),
    check.names = FALSE
  )
}

# S3c-02: the table is ordered by probability, highest first, ties broken by
# the fixed class order so two renders of one result are identical.
result_probability_rows <- function(result, row = 1L) {
  probs <- as.numeric(result[row, paste0("p_", CLASS_LEVELS), drop = TRUE])
  ord <- order(-probs, seq_along(probs))
  data.frame(
    rank = seq_along(probs),
    class = CLASS_LEVELS[ord],
    probability = probs[ord],
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

# A row must sum to 1 within 1e-8 (S3c-02). The value is reported, not repaired:
# silently renormalising would hide a model bug.
result_probability_sum <- function(result, row = 1L) {
  sum(as.numeric(result[row, paste0("p_", CLASS_LEVELS), drop = TRUE]))
}

# S3c-05: top-1, top-2, their gap, and whether the gap is below the declared
# threshold. The threshold is printed with the verdict.
result_uncertainty <- function(result, row = 1L,
                               threshold = low_separation_threshold()) {
  rows <- result_probability_rows(result, row)
  gap <- rows$probability[1] - rows$probability[2]
  list(
    top1 = rows$class[1], p1 = rows$probability[1],
    top2 = rows$class[2], p2 = rows$probability[2],
    gap = gap, threshold = threshold,
    low = is.finite(gap) && gap < threshold
  )
}

result_uncertainty_text <- function(result, row = 1L,
                                    threshold = low_separation_threshold()) {
  u <- result_uncertainty(result, row, threshold)
  sprintf(
    paste0(
      "Top-1 %s %.3f, top-2 %s %.3f, gap %.3f; %s ",
      "(a gap below %.2f flags low separation)."
    ),
    u$top1, u$p1, u$top2, u$p2, u$gap,
    if (u$low) "low separation" else "clearly separated",
    u$threshold
  )
}

# gap/separation for every row, derived from the five probabilities. Used by the
# batch table and the export, so both show the same numbers (schema 1.1).
result_certainty_frame <- function(result) {
  n <- nrow(result)
  gap <- numeric(n)
  separation <- character(n)
  for (i in seq_len(n)) {
    u <- result_uncertainty(result, i)
    gap[i] <- u$gap
    separation[i] <- if (u$low) "low separation" else "clearly separated"
  }
  data.frame(
    gap = gap,
    separation = separation,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

# ---- batch summary --------------------------------------------------------

# S3c-03: success/failure counts and per-class prediction counts. A failed row
# is counted and named, never dropped.
batch_summary_frame <- function(result) {
  status <- if ("status" %in% names(result)) as.character(result$status) else rep("scored", nrow(result))
  per <- table(factor(result$pred_class, levels = CLASS_LEVELS))
  data.frame(
    item = c(
      "Rows", "Scored", "Failed",
      paste0("Predicted ", CLASS_LEVELS)
    ),
    value = c(
      nrow(result), sum(status == "scored", na.rm = TRUE),
      sum(status != "scored", na.rm = TRUE),
      as.integer(per)
    ),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

batch_summary_line <- function(result) {
  per <- table(factor(result$pred_class, levels = CLASS_LEVELS))
  scored <- if ("status" %in% names(result)) {
    sum(as.character(result$status) == "scored", na.rm = TRUE)
  } else {
    nrow(result)
  }
  sprintf(
    "%d row(s): %d scored, %d failed. Predicted %s.",
    nrow(result), scored, nrow(result) - scored,
    paste(sprintf("%s %d", CLASS_LEVELS, as.integer(per)), collapse = ", ")
  )
}

# The refused state: nothing was scored, and every row is accounted for.
scoring_outcome_text <- function(check, n_rows = NULL) {
  if (is.null(check)) return(NULL)
  total <- if (!is.null(check$rows_total)) check$rows_total else n_rows
  if (is.null(total)) total <- 0L
  scored <- if (!is.null(check$rows_scored)) check$rows_scored else if (isTRUE(check$ok)) total else 0L
  if (isTRUE(check$ok)) {
    return(sprintf("%d of %d row(s) scored; %d failed.", scored, total, total - scored))
  }
  sprintf(
    "0 of %d row(s) scored; %d failed. The reasons are in the validation report below.",
    total, total
  )
}

scoring_outcome_ui <- function(check, n_rows = NULL) {
  text <- scoring_outcome_text(check, n_rows)
  if (is.null(text)) return(NULL)
  tags$p(
    class = paste0("card-note scoring-outcome ",
                   if (isTRUE(check$ok)) "scoring-outcome--ok" else "scoring-outcome--error"),
    text
  )
}

# ---- plots ----------------------------------------------------------------

# S3c-02 / S3d-03: vertical bars sorted by probability, highest first. The rank
# is part of the x key so the order survives faceting; the axis label strips
# it back to the class name.
probability_frame <- function(result) {
  df <- prob_long(result)
  df$rank <- 0L
  for (id in unique(df$sample_id)) {
    idx <- which(df$sample_id == id)
    df$rank[idx] <- rank(-df$probability[idx], ties.method = "first")
  }
  key <- sprintf("%d. %s", df$rank, as.character(df$class))
  df$slot <- factor(key, levels = sort(unique(key)))
  df
}

# A probability label that stays readable when a class is essentially zero:
# a bar chart with five "0.00" labels hides which classes are actually nil.
probability_label <- function(p) {
  ifelse(
    is.na(p), "NA",
    ifelse(p <= 0, "0", ifelse(p < 0.005, "<0.01", sprintf("%.2f", p)))
  )
}

# A batch can hold hundreds of rows; drawing one facet per sample stops being a
# chart. Above this many rows the plot keeps every sample as one horizontal
# strip, and the export carries all sample IDs on the y axis.
prob_plot_cap <- function(result, max_bars = 20L) {
  if (nrow(result) <= max_bars) return(list(result = result, note = NULL))
  keep <- stratified_sample_rows(result$pred_class, seq_len(nrow(result)), max_bars)
  list(
    result = result[sort(keep), , drop = FALSE],
    note = sprintf(
      "Showing %d of %d samples; every row is in the table and the CSV.",
      length(keep), nrow(result)
    )
  )
}

# One horizontal strip per sample, five segments ordered by probability within
# the row (highest first), so every point stays comparable and every sample ID
# is on the axis. S3c-02's "highest first" and S3d-03's "sample IDs" both hold.
plot_probabilities_rows <- function(result, caption = NULL) {
  df <- prob_long(result)
  df$sample_id <- factor(
    as.character(df$sample_id),
    levels = rev(unique(as.character(result$sample_id)))
  )
  df <- df[order(df$sample_id, -df$probability), , drop = FALSE]
  df$ymax <- ave(df$probability, df$sample_id, FUN = cumsum)
  df$ymin <- df$ymax - df$probability
  df$y <- as.numeric(df$sample_id)

  ggplot2::ggplot(df) +
    ggplot2::geom_rect(
      ggplot2::aes(
        xmin = ymin, xmax = ymax,
        ymin = y - 0.42, ymax = y + 0.42,
        fill = class
      ),
      colour = SURFACE, linewidth = 0.2
    ) +
    class_fill() +
    ggplot2::scale_x_continuous(
      limits = c(0, 1), breaks = c(0, 0.5, 1), expand = c(0, 0)
    ) +
    ggplot2::scale_y_continuous(
      breaks = seq_along(levels(df$sample_id)),
      labels = levels(df$sample_id),
      expand = ggplot2::expansion(add = 0.35)
    ) +
    ggplot2::labs(x = "Model probability", y = NULL, caption = caption) +
    theme_app() +
    ggplot2::theme(
      legend.position = "right",
      axis.text.y = ggplot2::element_text(size = CHART_TEXT$dense_axis),
      panel.grid.major.y = ggplot2::element_blank()
    )
}

# Up to four rows keep the faceted per-sample chart. A fifth row would add a
# third facet row to the 260-px card, which measured about 4 mm per panel: too
# short for a readable bar, let alone its value label. Those results take the
# strip branch instead, as do larger batches.
prob_facet_max <- 4L

# The card's plot is 260 px tall. Measured there, a one-row facet panel is about
# 57 mm and a two-row panel about 15 mm. A 2.8 mm label sits 1.45 text heights
# above its bar, so a full bar needs a top limit near 1.03 (one row) or 1.30
# (two rows). The old fixed 1.08 clipped the "1.00" label of the three-sample
# chart at the panel edge. One row keeps 1.08 so short bars stay tall; two rows
# get 1.32. The 300-dpi export inherits the limit and is unaffected.
probability_top_limit <- function(n) {
  if (n > 2L) 1.32 else 1.08
}

# The note follows the branch: a strip chart is horizontal and has no value
# labels, a faceted chart is vertical and does.
probability_form_note <- function(n, rows_ok = TRUE) {
  if (!isTRUE(rows_ok)) {
    return(paste(
      "Some rows do not sum to 1.",
      "They are shown as reported, not rescaled."
    ))
  }
  if (n > prob_facet_max) {
    return(paste(
      "Each strip is one sample: the five segments are the model probabilities,",
      "highest first from the left, and they always total 100%.",
      "The numbers are in the table above."
    ))
  }
  "One chart per sample; the bars are ordered by probability, highest first."
}

# The screen chart carries no caption: a ggplot caption is drawn inside the
# 260-px panel, so a long sentence is clipped by the card and centred rather
# than read left to right. The card shows these notes as left-aligned text
# under the plot instead; the 300-dpi export keeps them in the image (S3d-03).
probability_chart_notes <- function(result, rows_ok = TRUE) {
  cap <- prob_plot_cap(result)
  n <- nrow(result)
  c(cap$note, probability_form_note(n, rows_ok))
}

# A caption is drawn as one line at the device width. The 273-character note of
# an 8-sample export ran past both edges of a 3000-px image (measured right
# margin 0 px), so it is wrapped before it reaches the device. Both chart
# branches call this, so the note cannot survive on one branch only.
export_caption <- function(notes, width = 100) {
  paste(strwrap(paste(notes, collapse = " "), width = width), collapse = "\n")
}

plot_probabilities <- function(result, legend = FALSE) {
  cap <- prob_plot_cap(result)
  result <- cap$result
  n <- nrow(result)
  probs <- as.matrix(result[, paste0("p_", CLASS_LEVELS), drop = FALSE])
  bad <- which(abs(rowSums(probs) - 1) > 1e-8)
  if (n > prob_facet_max && !length(bad)) {
    # The card prints the branch note below the plot, so the screen chart keeps
    # no caption; the 300-dpi export sets its own caption after this returns.
    return(plot_probabilities_rows(result))
  }

  df <- probability_frame(result)
  multi <- n > 1L
  p <- ggplot2::ggplot(df, ggplot2::aes(x = slot, y = probability, fill = class)) +
    ggplot2::geom_col(width = 0.68) +
    ggplot2::geom_text(
      ggplot2::aes(label = probability_label(probability)),
      vjust = -0.45, size = if (multi) 2.8 else 3.1, colour = INK
    ) +
    class_fill() +
    ggplot2::scale_x_discrete(
      labels = function(x) sub("^[0-9]+\\. ", "", x)
    ) +
    ggplot2::scale_y_continuous(
      limits = c(0, probability_top_limit(n)),
      breaks = if (multi) c(0, 0.5, 1) else c(0, 0.25, 0.5, 0.75, 1)
    ) +
    ggplot2::labs(x = NULL, y = "Model probability") +
    theme_app() +
    ggplot2::theme(
      legend.position = if (isTRUE(legend)) "right" else "none",
      strip.text = ggplot2::element_text(
        size = CHART_TEXT$strip, colour = MUTED, face = "bold"
      ),
      axis.text.x = ggplot2::element_text(
        angle = if (multi) 30 else 0,
        hjust = if (multi) 1 else 0.5,
        size = if (multi) CHART_TEXT$dense_axis else CHART_TEXT$axis_text,
        colour = "#3C4A57"
      )
    )
  if (multi) {
    p <- p + ggplot2::facet_wrap(~sample_id, ncol = 2, scales = "free_x")
  }
  p
}

# S3d-03: the 300-dpi export names the sample(s), the predicted class, the
# model and its bundle version, and carries a class legend and the boundary.
plot_probability_export <- function(result, meta = result_meta_get(result)) {
  cap <- prob_plot_cap(result)
  shown <- cap$result
  title <- if (nrow(result) == 1L) {
    sprintf("%s - predicted %s", result$sample_id[1], result$pred_class[1])
  } else {
    sprintf("%d samples - model probabilities", nrow(result))
  }
  subtitle <- sprintf(
    "%s \u00b7 trained %s \u00b7 generated %s",
    result_model_label(meta), meta$trained_at, meta$generated_at
  )
  boundary <- paste(
    "Model probability (uncalibrated). Not a diagnosis, not a disease risk,",
    "not calibrated clinical probability."
  )
  shown_probs <- as.matrix(shown[, paste0("p_", CLASS_LEVELS), drop = FALSE])
  rows_ok <- !length(which(abs(rowSums(shown_probs) - 1) > 1e-8))
  notes <- c(
    cap$note,
    probability_form_note(nrow(shown), rows_ok),
    boundary
  )
  # plot_probabilities() draws the screen chart without a caption. The export
  # adds its own title, subtitle and boundary, so the wrapped note travels here.
  # `notes` already ends with the boundary; adding it again printed the
  # disclaimer twice in the 300-dpi image.
  plot_probabilities(shown, legend = TRUE) +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      caption = export_caption(notes)
    ) +
    ggplot2::theme(plot.title = ggplot2::element_text(
      size = CHART_TEXT$title, colour = INK, face = "bold"
    ))
}

# ---- result card ----------------------------------------------------------

result_head_ui <- function(result) {
  top <- result[1, , drop = FALSE]
  rows <- result_probability_rows(result, 1L)
  div(
    class = "result-head",
    tags$span(class = "result-head__label", "Predicted class"),
    tags$span(class = "result-head__sample", as.character(top$sample_id)),
    tags$span(class = "result-head__value", as.character(top$pred_class)),
    tags$span(class = "result-head__prob", sprintf("p = %.3f", rows$probability[1]))
  )
}

result_prob_table_ui <- function(result) {
  rows <- result_probability_rows(result, 1L)
  tags$table(
    class = "prob-table",
    tags$caption(class = "visually-hidden", "Probability per class, highest first"),
    tags$thead(tags$tr(
      tags$th("#", scope = "col"), tags$th("Class", scope = "col"),
      tags$th("Probability", scope = "col")
    )),
    tags$tbody(
      lapply(seq_len(nrow(rows)), function(i) {
        tags$tr(
          tags$td(class = "rank", rows$rank[i]),
          tags$td(
            tags$span(
              class = "class-dot",
              style = sprintf("background:%s", unname(CLASS_COLORS[rows$class[i]]))
            ),
            rows$class[i]
          ),
          tags$td(class = "num", sprintf("%.4f", rows$probability[i]))
        )
      })
    )
  )
}

# Every row of a batch, in input order (S3a-07); the CSV carries the same order.
# gap/separation are shown here rather than in a second table (owner request,
# 2026-11-18); they deliberately do not carry class="num" so the probability
# readers in the browser drives keep seeing exactly five numbers per row.
batch_result_table <- function(result) {
  probs <- result[, paste0("p_", CLASS_LEVELS), drop = FALSE]
  cert <- result_certainty_frame(result)
  tags$div(
    class = "table-scroll",
    tags$table(
      class = "help-table batch-result",
      tags$caption(
        class = "table-caption",
        sprintf(
          "Every scored row, in input order. gap is top-1 minus top-2; below %.2f it is flagged as low separation.",
          low_separation_threshold()
        )
      ),
      tags$thead(tags$tr(
        tags$th("Sample", scope = "col"), tags$th("Predicted", scope = "col"),
        lapply(CLASS_LEVELS, tags$th, scope = "col"),
        tags$th("gap", scope = "col"), tags$th("Separation", scope = "col")
      )),
      tags$tbody(
        lapply(seq_len(nrow(result)), function(i) {
          tags$tr(
            tags$td(tags$code(result$sample_id[i])),
            tags$td(result$pred_class[i]),
            lapply(seq_along(CLASS_LEVELS), function(j) {
              tags$td(class = "num", sprintf("%.4f", probs[i, j]))
            }),
            tags$td(sprintf("%.4f", cert$gap[i])),
            tags$td(
              class = if (identical(cert$separation[i], "low separation")) "flag-low" else NULL,
              cert$separation[i]
            )
          )
        })
      )
    )
  )
}

# v0.14.0 (P11): the batch composition as five labelled bars. It fills the
# space the removed single-row card left and answers "what did this batch
# predict?" without a second model or a new plot output.
batch_composition_ui <- function(result) {
  counts <- table(factor(result$pred_class, levels = CLASS_LEVELS))
  total <- max(1L, nrow(result))
  rows <- lapply(CLASS_LEVELS, function(cl) {
    n <- as.integer(counts[[cl]])
    tags$div(
      class = "composition-row",
      tags$span(class = "composition-label", cl),
      tags$div(
        class = "composition-track",
        tags$div(
          class = "composition-fill",
          style = sprintf(
            "width:%.1f%%;background:%s",
            100 * n / total, unname(CLASS_COLORS[[cl]])
          )
        )
      ),
      tags$span(class = "composition-count", as.character(n))
    )
  })
  div(
    class = "batch-composition",
    tags$p(class = "card-note", "Predicted classes in this batch"),
    rows
  )
}

# The one card every route renders (S3c-01...08). One row keeps the original
# single-sample card; several rows switch to a batch block, because repeating
# row 1's large card made a three-sample result look like a one-sample result.
result_summary_ui <- function(result) {
  meta <- result_meta_get(result)
  multi <- nrow(result) > 1L
  div(
    class = "result-summary",
    `aria-live` = "polite",
    if (!multi) {
      tagList(
        result_head_ui(result),
        result_prob_table_ui(result),
        tags$p(class = "result-uncertainty", result_uncertainty_text(result))
      )
    },
    if (multi) {
      tagList(
        tags$p(class = "result-batch-title", sprintf("Batch result \u00b7 %d rows", nrow(result))),
        tags$p(class = "result-batch-summary", batch_summary_line(result)),
        batch_result_table(result),
        batch_composition_ui(result)
      )
    },
    tags$p(
      class = "result-disclaimer",
      if (identical(meta$model_id, "ui_placeholder")) {
        paste(
          "Placeholder output from the demo pack: this is not a trained model",
          "and it is not a prediction for this dataset."
        )
      } else {
        paste0(
          "Probability is model output, uncalibrated, ",
          "and is not a diagnosis, a prognosis or a clinical risk score."
        )
      }
    )
  )
}

# S3c-06 / S3d-04: the screen names the model family only. The exact model_id,
# bundle, schema, generation time and input file stay in the CSV, the TXT report
# and the PNG subtitle, which are the audit trail (P23 owner decision).
result_meta_ui <- function(result) {
  meta <- result_meta_get(result)
  tags$p(
    class = "result-meta",
    paste0("Model: ", result_model_display_name(meta))
  )
}

# ---- exports --------------------------------------------------------------

result_export_ui <- function(ns, prefix) {
  div(
    class = "btn-row result-exports",
    shiny::downloadButton(
      ns(paste0(prefix, "_download")), "Download result CSV",
      class = "btn-outline-secondary btn-sm"
    ),
    shiny::downloadButton(
      ns(paste0(prefix, "_png")), "Download probability chart (PNG)",
      class = "btn-outline-secondary btn-sm"
    ),
    shiny::downloadButton(
      ns(paste0(prefix, "_report")),
      "Download scoring report (TXT)",
      class = "btn-outline-secondary btn-sm"
    ),
    tags$p(
      class = "card-note result-exports__note",
      paste(
        "The TXT report records the schema version and this run's schema check;",
        "keep it with the result CSV. It is not a model-accuracy report."
      )
    )
  )
}

# S3d-01/S3d-04: the 8 contract columns, then the two derived certainty columns,
# then model_id, bundle_version, generated_at and input_file. The schema version
# travels in the TXT report, not the CSV; the screen shows only the model family.
result_export_frame <- function(result, meta = result_meta_get(result)) {
  out <- as.data.frame(result, check.names = FALSE)
  cert <- result_certainty_frame(out)
  core <- out[, c("sample_id", "pred_class", paste0("p_", CLASS_LEVELS)), drop = FALSE]
  core$gap <- cert$gap
  core$separation <- cert$separation
  core$status <- out$status
  out <- core
  out$model_id <- meta$model_id
  out$bundle_version <- meta$bundle_version
  out$generated_at <- meta$generated_at
  out$input_file <- meta$input_file
  out[, result_export_columns(), drop = FALSE]
}

# ---- validation report (S3c-04 / S3d-02) ----------------------------------

# Actionable advice per issue type, so a refused file can be fixed item by item.
report_fix_hints <- function(types) {
  hints <- character(0)
  if ("empty" %in% types) hints <- c(hints, "The file has no data rows.")
  if ("axis" %in% types) hints <- c(hints, "Use the full 20,531-column matrix for R1/R4, or the panel route (R3) for the selected features.")
  if ("missing" %in% types) hints <- c(hints, "Download the template for this route and keep its header unchanged.")
  if ("duplicate" %in% types) hints <- c(hints, "Remove the duplicated column(s); one name may appear once.")
  if ("non-numeric" %in% types) hints <- c(hints, "Remove text, thousands separators and units from the numeric columns.")
  if ("NA" %in% types) hints <- c(hints, "Fill or remove the empty cells listed above.")
  if ("Inf" %in% types) hints <- c(hints, "Replace -Inf/Inf with a finite value or remove that row.")
  if ("out-of-range" %in% types) hints <- c(hints, "Values outside the training band are kept and scored; check for a unit or log-scale mistake.")
  if ("order" %in% types) hints <- c(hints, "Column order is not part of the contract; columns are matched by name, so no action is needed.")
  if ("extra" %in% types) hints <- c(hints, "Extra columns are ignored; remove them if they were meant to be features.")
  if ("coverage" %in% types) hints <- c(hints, "The profile must carry the complete gene axis so every Hallmark set can be scored.")
  if ("sample_id" %in% types) hints <- c(hints, "Add a sample_id column so rows are named in the result.")
  hints
}

# Plain-text report: status, row outcome, every issue with its location, then
# the fix hints. Both the screen block and the TXT download use this text.
prediction_report_text <- function(check, meta, n_rows = NULL,
                                   summary = NULL, generated = Sys.time()) {
  issues <- if (is.null(check)) NULL else check$issues
  if (is.null(issues)) issues <- issues_frame()
  kinds <- if (nrow(issues)) unique(issues$type) else character(0)
  status <- if (is.null(check)) {
    "NOT RUN - no validation was performed"
  } else if (isTRUE(check$ok)) {
    "ACCEPTED - the file passed the schema check"
  } else {
    "REFUSED - nothing was scored"
  }
  outcome <- scoring_outcome_text(check, n_rows)
  lines <- c(
    "BIO215 Cancer RNA-seq - prediction validation report",
    "====================================================",
    "",
    paste("Generated:", utc_stamp(generated)),
    paste("Schema version:", meta$schema_version),
    paste("Route:", meta$route),
    paste("Model:", meta$model_id),
    paste("Bundle version:", meta$bundle_version),
    paste("Model trained:", meta$trained_at),
    paste("Input file:", meta$input_file),
    "",
    paste("Status:", status),
    if (!is.null(outcome)) paste("Row outcome:", outcome),
    if (!is.null(summary)) paste("Scored:", summary),
    "Separation rule: a top-1 minus top-2 gap below 0.25 is flagged as low separation.",
    "CSV columns: gap = top-1 probability minus top-2 probability; separation = that flag as text.",
    "",
    "ISSUES"
  )

  if (nrow(issues)) {
    for (i in seq_len(nrow(issues))) {
      row <- issues[i, , drop = FALSE]
      lines <- c(
        lines,
        sprintf("  %d. [%s] %s", i, toupper(row$severity), row$type),
        paste("     detail :", row$detail),
        if (nzchar(row$columns)) paste("     columns:", row$columns),
        if (nzchar(row$rows)) paste("     rows   :", row$rows),
        if (nzchar(row$samples)) paste("     samples:", row$samples)
      )
    }
  } else {
    lines <- c(lines, "  none.")
  }

  lines <- c(
    lines,
    "",
    "ERRORS",
    if (!is.null(check) && length(check$errors)) paste0("  - ", check$errors) else "  none.",
    "",
    "WARNINGS",
    if (!is.null(check) && length(check$warnings)) paste0("  - ", check$warnings) else "  none.",
    "",
    "HOW TO FIX",
    if (length(report_fix_hints(kinds))) paste0("  - ", report_fix_hints(kinds)) else "  Nothing to do: the file was accepted.",
    "",
    "BOUNDARY",
    paste(
      "  Probabilities are uncalibrated model output. They are not a diagnosis,",
      "  a prognosis or a clinical risk score, and the app stores no uploaded",
      "  matrix after the session ends."
    ),
    ""
  )
  lines
}

# On-screen version of the same report: the issues table plus the status line,
# so a reader sees the location without downloading anything.
validation_report_ui <- function(check, meta, n_rows = NULL) {
  if (is.null(check)) return(NULL)
  # A clean single-row check is not a message: the result card already says
  # what was scored. Show the block only when a reader has something to act on.
  if (isTRUE(check$ok) && !length(check$warnings)) return(NULL)
  issues <- if (is.null(check$issues)) issues_frame() else check$issues
  tagList(
    tags$p(
      class = paste0("card-note validation-report__status ",
                     if (isTRUE(check$ok)) "is-ok" else "is-error"),
      sprintf(
        "%s \u00b7 %d error(s), %d warning(s) \u00b7 schema %s",
        if (isTRUE(check$ok)) "ACCEPTED" else "REFUSED",
        length(check$errors), length(check$warnings), meta$schema_version
      )
    ),
    if (nrow(issues)) {
      div(
        class = "table-scroll",
        tags$table(
          class = "help-table validation-report",
          tags$thead(tags$tr(
            tags$th("Severity", scope = "col"), tags$th("Type", scope = "col"),
            tags$th("Columns", scope = "col"),
            tags$th("Rows", scope = "col"), tags$th("Samples", scope = "col")
          )),
          tags$tbody(
            lapply(seq_len(nrow(issues)), function(i) {
              tags$tr(
                tags$td(issues$severity[i]),
                tags$td(issues$type[i]),
                tags$td(tags$code(issues$columns[i])),
                tags$td(issues$rows[i]),
                tags$td(if (nzchar(issues$samples[i])) tags$code(issues$samples[i]) else "")
              )
            })
          )
        )
      )
    } else {
      tags$p(class = "card-note", "No issues: every required column is present and finite.")
    },
    scoring_outcome_ui(check, n_rows)
  )
}
