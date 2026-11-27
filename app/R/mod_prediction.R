# ---------------------------------------------------------------------------
# Page 4 - Prediction
# Three sub-pages, one per model family:
#   R2 manual panel entry      -> panel model
#   R1 full matrix / R3 panel  -> main/panel models
#   R4 profile                 -> pathway model
# The file type is always asked for explicitly; column count is never used to
# guess what the user uploaded.
#
# P9 gives every route one result contract (app/R/result_contract.R): the same
# card, ranked probabilities, uncertainty hint, batch counts, located validation
# report, meta line and three exports (CSV, 300-dpi PNG, TXT report). A route
# names its model through prediction_model_info() and attaches the facts with
# with_result_meta(); it never re-implements a result field.
# ---------------------------------------------------------------------------

# Fixed result contract, section 7 of the brief. A function, not a top-level
# constant: Shiny sources R/*.R before global.R, so no file may depend on
# another file's constant at load time.
result_columns <- function() {
  c("sample_id", "pred_class", paste0("p_", CLASS_LEVELS), "status")
}

# One preview table for both the upload and pathway routes. DataTables 1.13.6
# (DT 0.34) keeps the info/pager outside the fixed-height scroll body, so the
# pager stays in place whether 1 row or All 801 rows are shown.
prediction_table <- function(df, caption = NULL, page_length = 10L) {
  DT::datatable(
    df,
    caption = caption,
    rownames = FALSE,
    class = "compact stripe",
    options = list(
      pageLength = page_length,
      lengthMenu = list(c(5, 10, 25, 50, -1), c("5", "10", "25", "50", "All")),
      lengthChange = TRUE,
      scrollX = TRUE,
      scrollY = "320px",
      scrollCollapse = FALSE,
      searching = FALSE,
      autoWidth = FALSE,
      dom = "ltip",
      language = list(emptyTable = "No rows loaded.")
    )
  )
}

# ---- P9 wiring -------------------------------------------------------------
# Every route names the model behind it here, so the card, the CSV, the PNG and
# the validation report cannot disagree about which object produced a score.

prediction_route_label <- function(route) {
  switch(
    route,
    r1 = "R1 full matrix (main model)",
    r2 = "R2 manual panel (panel model)",
    r3 = "R3 panel CSV (panel model)",
    r4 = "R4 full profile (pathway model)",
    route
  )
}

# `placeholder = TRUE` is the demo pack: the shell is browsable but no trained
# model exists, and the result says so instead of borrowing a model name.
prediction_model_info <- function(route, main = NULL, panel = NULL, pathway = NULL,
                                  placeholder = FALSE) {
  if (isTRUE(placeholder)) {
    return(list(
      route = prediction_route_label(route),
      model_id = "ui_placeholder",
      bundle_version = "not a model",
      trained_at = "not trained"
    ))
  }
  if (identical(route, "r1")) {
    return(list(
      route = prediction_route_label(route),
      model_id = "main_v01",
      bundle_version = as.character(main$bundle$version),
      trained_at = as.character(main$bundle$fitted_client_date),
      model_note = "teammate A full-801 refit; no independent test"
    ))
  }
  if (route %in% c("r2", "r3")) {
    return(list(
      route = prediction_route_label(route),
      model_id = as.character(panel$bundle$model_id),
      bundle_version = as.character(panel$bundle$bundle_version),
      trained_at = as.character(panel$bundle$training$created_at)
    ))
  }
  list(
    route = prediction_route_label(route),
    model_id = as.character(pathway$bundle$model_id),
    bundle_version = as.character(pathway$bundle$bundle_version),
    trained_at = as.character(pathway$bundle$training$created_at)
  )
}

# The model facts and the input file name travel with the result.
with_result_meta <- function(result, info, input_file) {
  result_attach_meta(
    result,
    model_id = info$model_id,
    bundle_version = info$bundle_version,
    trained_at = info$trained_at,
    route = info$route,
    input_file = input_file,
    model_note = if (is.null(info$model_note)) NULL else info$model_note
  )
}

# Which scorer this session may use:
#   "m1"          the frozen bundle (the normal state)
#   "placeholder" a demo pack without a bundle, so the shell stays browsable
#   "closed"      real data but no bundle: R2/R3 are disabled with the reason
panel_mode <- function(panel, data) {
  if (isTRUE(panel$available)) return("m1")
  if (isTRUE(data$is_demo)) return("placeholder")
  "closed"
}

# R2 fields come from the bundle only. Never one field per matrix column.
panel_fields <- function(ns, bundle) {
  ref <- bundle$reference_range
  defaults <- stats::setNames(signif(ref$p50, 4), ref$feature)
  div(
    class = "field-grid",
    lapply(seq_len(nrow(ref)), function(i) {
      f <- ref$feature[i]
      shiny::numericInput(
        ns(paste0("f_", f)),
        f,
        value = defaults[[f]],
        step = 0.1
      )
    })
  )
}

# The S3b-05 annotation: dummy key, candidate symbol, Entrez, biotype state,
# training centre/scale and the P1-P99 band, beside the stability frequency.
panel_contract_table <- function(bundle, mapping) {
  rows <- panel_contract_rows(bundle, mapping)
  # The Biotype column is only rendered when it carries information; today every
  # feature is "not annotated", so the header and the cells are dropped together
  # and the note in panel_band_card() still records that fact.
  show_biotype <- any(!is.na(rows$biotype) & rows$biotype != "not annotated")
  tags$table(
    class = "help-table panel-contract",
    tags$thead(tags$tr(
      tags$th("Dummy key"), tags$th("Candidate symbol"), tags$th("Entrez"),
      if (show_biotype) tags$th("Biotype"),
      tags$th("Train mean"), tags$th("Train sd"),
      tags$th("P1"), tags$th("P50"), tags$th("P99"), tags$th("Selected")
    )),
    tags$tbody(
      lapply(seq_len(nrow(rows)), function(i) {
        tags$tr(
          tags$td(tags$code(rows$feature[i])),
          tags$td(rows$symbol[i]),
          tags$td(rows$entrez[i]),
          if (show_biotype) tags$td(rows$biotype[i]),
          tags$td(class = "num", rows$center[i]),
          tags$td(class = "num", rows$scale[i]),
          tags$td(class = "num", rows$p01[i]),
          tags$td(class = "num", rows$p50[i]),
          tags$td(class = "num", rows$p99[i]),
          tags$td(class = "num", rows$selected[i])
        )
      })
    )
  )
}

# The S3b-05 band card. v0.14.0 (P11): it belongs to the panel model, so it is
# rendered inside the two panel routes only - the "Enter values" tab and, when
# the uploaded file is a panel CSV, the "Upload a file" tab. It used to sit
# outside the tab set, which made it appear on the pathway routes that do not
# use these features at all (a placement bug, not a design intent).
panel_band_card <- function(bundle, mapping) {
  bslib::card(
    class = "panel-band",
    bslib::card_header(
      "Panel features and their training band",
      soft_badge(sprintf("%d-gene panel", length(bundle$feature_names)))
    ),
    tags$p(
      class = "card-note",
      paste(
        "To manually type 20,531 values is impossible. To solve this, a panel with",
        length(bundle$feature_names), "genes (chosen during training) is provided.",
        "The chosen genes are listed as below. Train mean, Train sd and P1/P50/P99 come from the training split;",
        "\"Selected\" is the share of stability repeats that kept the gene."
      )
    ),
    app_details(
      summary = sprintf("The %d features and their training band", length(bundle$feature_names)),
      div(class = "table-scroll", panel_contract_table(bundle, mapping))
    )
  )
}

# The closed/unavailable state used by both panel routes (S3a-09): one
# actionable sentence, the missing-file checklist, a disabled Predict and no
# stack trace. Every other page keeps working.
panel_closed_ui <- function(reason_ui) {
  div(
    class = "empty-state",
    tags$p(class = "empty-state__title", "Panel routes are closed in this session"),
    tags$p(reason_ui),
    tags$p(class = "card-note", "Other routes still work."),
    div(
      class = "btn-row",
      tags$button(
        class = "btn btn-primary",
        disabled = "disabled",
        `aria-disabled` = "true",
        "Predict (routes closed)"
      )
    )
  )
}

# ---- Pathway tab (R4) ------------------------------------------------------
# Both routes share one panel: the user says which file it is (never guessed
# from the column count), the preview and the validation report follow, and
# Predict is bound to the button. R4 additionally shows the mapping/coverage
# report and the 50 computed scores; R5 shows the score contract, which works
# without the map, the GMT or GSVA.
pathway_tab_ui <- function(ns, pathway, mapping) {
  r5 <- isTRUE(pathway$available)
  r4 <- isTRUE(pathway$r4_ready)
  bundle <- if (r5) pathway$bundle else NULL

  file_card <- bslib::card(
    bslib::card_header(
      "Pathway file",
      if (r5) soft_badge(sprintf("%d Hallmark pathway scores", length(bundle$pathway_names))) else demo_badge("pathway model not installed")
    ),
    shiny::fileInput(ns("pathway_file"), "CSV file", accept = c("text/csv", ".csv")),
    shiny::uiOutput(ns("pathway_contract")),
    div(
      class = "btn-row",
      shiny::actionButton(ns("pathway_example"), "Load example", class = "btn-outline-secondary btn-sm"),
      shiny::downloadButton(ns("pathway_template"), "Download template", class = "btn-outline-secondary btn-sm"),
      shiny::actionButton(ns("pathway_clear"), "Clear", class = "btn-outline-secondary btn-sm")
    ),
    if (r4) {
      tags$p(
        class = "card-note",
        paste(
          "The first profile scored after start-up loads the scoring library:",
          "10 to 30 seconds. Later profiles take about half a second."
        )
      )
    },
    shiny::uiOutput(ns("pathway_action"))
  )

  result_card <- bslib::card(
    class = "prediction-result-card",
    bslib::card_header("Preview, coverage and result"),
    shiny::uiOutput(ns("pathway_status")),
    div(class = "prediction-table", DT::DTOutput(ns("pathway_preview"))),
    shiny::uiOutput(ns("pathway_coverage")),
    shiny::uiOutput(ns("pathway_summary")),
    shiny::uiOutput(ns("pathway_scores")),
    shiny::plotOutput(ns("pathway_plot"), height = "260px"),
    shiny::uiOutput(ns("pathway_plot_notes")),
    shiny::uiOutput(ns("pathway_meta")),
    shiny::uiOutput(ns("pathway_validation")),
    shiny::uiOutput(ns("pathway_exports"))
  )

  contract <- if (!r5) {
    bslib::card(
      bslib::card_header("Pathway route closed"),
      tags$p(class = "card-note", pathway$reason_ui),
      tags$p(
        class = "card-note",
        "The pathway route needs the frozen pathway bundle."
      )
    )
  } else {
    NULL
  }

  tagList(
    bslib::layout_columns(
      gap = "16px", col_widths = c(5, 7), class = "prediction-split",
      file_card, result_card
    ),
    contract
  )
}

# The probability chart's explanation, below the plot on all three result
# cards. It is left-aligned body text rather than a ggplot caption so it wraps
# inside the card instead of being clipped, and it reads in the same order for
# every route. A row that does not sum to 1 is disclosed here (S3c-02).
probability_chart_notes_ui <- function(result) {
  probs <- as.matrix(result[, paste0("p_", CLASS_LEVELS), drop = FALSE])
  rows_ok <- !length(which(abs(rowSums(probs) - 1) > 1e-8))
  notes <- probability_chart_notes(result, rows_ok)
  if (!length(notes)) return(NULL)
  tags$ul(class = "plot-notes", lapply(notes, tags$li))
}

mod_prediction_ui <- function(id, panel = NULL, mapping = NULL, pathway = NULL,
                              data = NULL, main = NULL) {
  ns <- shiny::NS(id)
  if (is.null(data)) data <- app_data
  if (is.null(panel)) panel <- app_panel
  if (is.null(mapping)) mapping <- app_mapping
  if (is.null(pathway)) pathway <- app_pathway
  if (is.null(main)) main <- app_main
  mode <- panel_mode(panel, data)
  main_ready <- isTRUE(main$available)
  panel_ready <- !identical(mode, "closed")
  default_kind <- if (panel_ready) "panel" else if (main_ready) "full" else "panel"

  manual_panel <- if (identical(mode, "m1")) {
    bundle <- panel$bundle
    tagList(
      bslib::layout_columns(
        gap = "16px", col_widths = c(5, 7),
        class = "prediction-split",
        bslib::card(
          bslib::card_header(
            "Enter values",
            soft_badge(sprintf("%d-gene panel", length(bundle$feature_names)))
          ),
          tags$p(
            class = "card-note",
            paste0(
              "One value per feature. Defaults are the training medians; ",
              "a value outside the training P1-P99 band is flagged but still scored."
            )
          ),
          panel_fields(ns, bundle),
          div(
            class = "btn-row",
            shiny::actionButton(ns("manual_predict"), "Predict", class = "btn-primary"),
            shiny::actionButton(ns("manual_example"), "Load example", class = "btn-outline-secondary btn-sm"),
            shiny::actionButton(ns("manual_medians"), "Restore medians", class = "btn-outline-secondary btn-sm")
          ),
          shiny::uiOutput(ns("manual_check"))
        ),
        bslib::card(
          bslib::card_header("Result", soft_badge("panel model")),
          shiny::uiOutput(ns("manual_summary")),
          shiny::plotOutput(ns("manual_plot"), height = "260px"),
          shiny::uiOutput(ns("manual_plot_notes")),
          shiny::uiOutput(ns("manual_meta")),
          shiny::uiOutput(ns("manual_validation")),
          shiny::uiOutput(ns("manual_exports"))
        )
      ),
      panel_band_card(bundle, mapping)
    )
  } else if (identical(mode, "placeholder")) {
    bslib::layout_columns(
      gap = "16px", col_widths = c(5, 7),
      class = "prediction-split",
      bslib::card(
        bslib::card_header("Panel values", demo_badge("UI-only placeholder")),
        tags$p(
          class = "card-note",
          "Demo pack in use: the values are synthetic and the scorer is a placeholder, not panel model."
        ),
        panel_fields(ns, list(
          feature_names = panel_features(data),
          reference_range = data.frame(
            feature = panel_features(data),
            p01 = vapply(panel_features(data), function(f) feature_reference_range(data, f)[1], numeric(1)),
            p50 = vapply(panel_features(data), function(f) feature_reference_range(data, f)[2], numeric(1)),
            p99 = vapply(panel_features(data), function(f) feature_reference_range(data, f)[3], numeric(1)),
            center = 0, scale = 1, stability_freq = NA_real_,
            stringsAsFactors = FALSE, check.names = FALSE
          )
        )),
        div(
          class = "btn-row",
          shiny::actionButton(ns("manual_predict"), "Predict", class = "btn-primary"),
          shiny::actionButton(ns("manual_example"), "Load example", class = "btn-outline-secondary btn-sm")
        ),
        shiny::uiOutput(ns("manual_check"))
      ),
      bslib::card(
        bslib::card_header("Result", demo_badge("UI-only placeholder")),
        shiny::uiOutput(ns("manual_summary")),
        shiny::plotOutput(ns("manual_plot"), height = "260px"),
        shiny::uiOutput(ns("manual_plot_notes")),
        shiny::uiOutput(ns("manual_meta")),
        shiny::uiOutput(ns("manual_validation")),
        shiny::uiOutput(ns("manual_exports"))
      )
    )
  } else {
    bslib::card(bslib::card_header("Panel values"), panel_closed_ui(panel$reason_ui))
  }

  upload_panel <- tagList(
    bslib::layout_columns(
    gap = "16px", col_widths = c(5, 7),
    class = "prediction-split",
    bslib::card(
      bslib::card_header(
        "Your file",
        if (main_ready) {
          soft_badge(sprintf("full-matrix model \u00b7 %d features", length(main$features$feature_name)))
        } else {
          NULL
        }
      ),
      shiny::radioButtons(
        ns("file_kind"),
        "File type",
        choices = c(
          "Panel CSV (the 15 panel genes)" = "panel",
          "Full expression matrix (20,531 genes)" = "full"
        ),
        selected = default_kind
      ),
      shiny::fileInput(ns("upload_file"), "CSV file", accept = c("text/csv", ".csv")),
      shiny::uiOutput(ns("upload_contract")),
      div(
        class = "btn-row",
        shiny::actionButton(ns("upload_example"), "Load example", class = "btn-outline-secondary btn-sm"),
        shiny::downloadButton(ns("upload_template"), "Download template", class = "btn-outline-secondary btn-sm"),
        shiny::actionButton(ns("upload_clear"), "Clear", class = "btn-outline-secondary btn-sm")
      ),
      shiny::uiOutput(ns("upload_action"))
    ),
    bslib::card(
      class = "prediction-result-card",
      bslib::card_header("Preview and result"),
      shiny::uiOutput(ns("upload_status")),
      div(class = "prediction-table", DT::DTOutput(ns("upload_preview"))),
      shiny::uiOutput(ns("upload_summary")),
      shiny::uiOutput(ns("upload_reference")),
      shiny::plotOutput(ns("upload_plot"), height = "260px"),
      shiny::uiOutput(ns("upload_plot_notes")),
      shiny::uiOutput(ns("upload_meta")),
      shiny::uiOutput(ns("upload_validation")),
      shiny::uiOutput(ns("upload_download_ui"))
    )
  ),
  # The panel band follows the file kind: a panel CSV (R3) uses these features,
  # a full matrix (R1) does not. The band is the same block as on "Enter values".
  if (identical(mode, "m1")) {
    shiny::conditionalPanel(
      condition = sprintf("input['%s'] == 'panel'", ns("file_kind")),
      panel_band_card(panel$bundle, mapping)
    )
  }
  )

  pathway_panel <- pathway_tab_ui(ns, pathway, mapping)

  div(
    id = id,
    class = "prediction-page",
    page_head(
      "Prediction",
      "Predict samples with a pre-trained probability classifier.",
      aside = if (identical(mode, "placeholder")) demo_badge() else NULL
    ),
    bslib::navset_card_pill(
      id = ns("route"),
      bslib::nav_panel("Enter values", value = "manual", manual_panel),
      bslib::nav_panel("Upload a file", value = "upload", upload_panel),
      bslib::nav_panel("Pathway scores", value = "pathway", pathway_panel)
    )
  )
}

mod_prediction_server <- function(id, app_data, panel = NULL, mapping = NULL,
                                  pathway = NULL, main = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    if (is.null(pathway)) pathway <- app_pathway
    if (is.null(main)) main <- app_main
    mode <- panel_mode(panel, app_data)
    bundle <- if (identical(mode, "m1")) panel$bundle else NULL
    placeholder_features <- panel_features(app_data)
    features <- if (is.null(bundle)) placeholder_features else bundle$feature_names

    # ---- Manual panel (R2) -------------------------------------------------
    manual_result <- shiny::reactiveVal(NULL)
    manual_check <- shiny::reactiveVal(NULL)
    manual_example_row <- shiny::reactiveVal(NULL)
    manual_input_label <- shiny::reactiveVal("manual entry (K fields)")

    shiny::observeEvent(input$manual_example, {
      if (identical(mode, "closed")) return()
      if (identical(mode, "m1")) {
        ex <- read_panel_example(APP_DIR, bundle)
        if (is.null(ex) || !nrow(ex)) {
          manual_check(list(
            ok = FALSE,
            errors = "No example file was shipped with this build (app/examples/example_panel.csv).",
            warnings = character(0), ignored = character(0), out_of_range = character(0)
          ))
          return()
        }
        row <- ex[1, , drop = FALSE]
        manual_example_row(row)
        manual_input_label("example_panel.csv")
        for (f in features) {
          value <- as.numeric(row[[f]])
          shiny::updateNumericInput(session, paste0("f_", f), value = signif(value, 6))
        }
        manual_result(NULL)
        manual_check(NULL)
      } else {
        row <- panel_example(app_data, rows = which(app_data$labels == CLASS_LEVELS[1])[1])
        manual_example_row(row)
        manual_input_label("demo panel example")
        for (f in features) {
          shiny::updateNumericInput(session, paste0("f_", f), value = row[[f]])
        }
        manual_result(NULL)
        manual_check(NULL)
      }
    })

    shiny::observeEvent(input$manual_medians, {
      if (identical(mode, "closed")) return()
      if (identical(mode, "m1")) {
        ref <- bundle$reference_range
        for (f in features) {
          shiny::updateNumericInput(
            session, paste0("f_", f),
            value = signif(ref$p50[ref$feature == f], 6)
          )
        }
      } else {
        for (f in features) {
          shiny::updateNumericInput(
            session, paste0("f_", f),
            value = feature_reference_range(app_data, f)[2]
          )
        }
      }
      manual_example_row(NULL)
      manual_input_label("manual entry (training medians)")
      manual_result(NULL)
      manual_check(NULL)
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$manual_predict, {
      if (identical(mode, "closed")) return()
      row <- data.frame(sample_id = "manual_input", check.names = FALSE)
      for (f in features) {
        row[[f]] <- as.numeric(input[[paste0("f_", f)]])
      }
      if (identical(mode, "m1")) {
        check <- panel_input_check(row, bundle)
        manual_check(check)
        if (!isTRUE(check$ok)) {
          manual_result(NULL)
          notify_refusal(check, "prediction.r2")
          return()
        }
        info <- prediction_model_info("r2", panel = panel)
        res <- scoring_feedback(
          "R2 manual panel", "prediction.r2", predict_panel(row, bundle)
        )
        if (inherits(res, "error")) {
          manual_result(NULL)
          return()
        }
        manual_result(with_result_meta(res, info, manual_input_label()))
      } else {
        info <- prediction_model_info("r2", placeholder = TRUE)
        res <- scoring_feedback(
          "R2 manual panel (placeholder)", "prediction.r2",
          placeholder_predict(row, features = features)
        )
        if (inherits(res, "error")) {
          manual_result(NULL)
          return()
        }
        manual_result(with_result_meta(res, info, manual_input_label()))
      }
    })

    output$manual_check <- shiny::renderUI({
      if (identical(mode, "closed")) return(NULL)
      check <- manual_check()
      if (is.null(check)) {
        return(tags$p(
          class = "card-note",
          "Press Predict to score these values."
        ))
      }
      validation_ui(check, ns_prefix = session$ns(""))
    })

    output$manual_summary <- shiny::renderUI({
      if (identical(mode, "closed")) return(NULL)
      res <- manual_result()
      if (is.null(res)) {
        return(div(
          class = "empty-state",
          tags$p(class = "empty-state__title", "No prediction yet"),
          tags$p("Set the panel values and press Predict.")
        ))
      }
      tagList(
        result_summary_ui(res),
        if (!is.null(manual_example_row())) {
          tags$p(
            class = "card-note result-reference",
            sprintf(
              "Example sample %s carries the true class %s; the predicted class is %s.",
              manual_example_row()$sample_id,
              if ("class" %in% names(manual_example_row())) manual_example_row()$class else "not annotated",
              res$pred_class[1]
            )
          )
        }
      )
    })

    output$manual_plot <- shiny::renderPlot({
      res <- manual_result()
      shiny::validate(shiny::need(!is.null(res), "Probability profile appears after Predict."))
      plot_probabilities(res)
    }, res = 96)

    output$manual_plot_notes <- shiny::renderUI({
      res <- manual_result()
      if (is.null(res)) return(NULL)
      probability_chart_notes_ui(res)
    })

    output$manual_meta <- shiny::renderUI({
      if (identical(mode, "closed")) return(NULL)
      res <- manual_result()
      if (is.null(res)) return(NULL)
      result_meta_ui(res)
    })

    # S3c-04: the validation report sits with the result it belongs to.
    output$manual_validation <- shiny::renderUI({
      if (identical(mode, "closed")) return(NULL)
      res <- manual_result()
      check <- manual_check()
      if (is.null(res) || is.null(check)) return(NULL)
      validation_report_ui(check, result_meta_get(res), n_rows = nrow(res))
    })

    output$manual_exports <- shiny::renderUI({
      if (is.null(manual_result())) return(NULL)
      result_export_ui(session$ns, "manual")
    })

    output$manual_download <- shiny::downloadHandler(
      filename = function() {
        res <- shiny::req(manual_result())
        meta <- result_meta_get(res)
        prediction_csv_name(meta$route, nrow(res), meta$model_id)
      },
      content = function(file) {
        res <- shiny::req(manual_result())
        csv_writer(result_export_frame(res), file)
      }
    )

    output$manual_png <- shiny::downloadHandler(
      filename = function() {
        res <- shiny::req(manual_result())
        meta <- result_meta_get(res)
        prediction_png_name(meta$route, nrow(res), meta$model_id)
      },
      content = function(file) {
        res <- shiny::req(manual_result())
        write_chart_png(plot_probability_export(res), file, width = 10, height = 6)
      }
    )

    output$manual_report <- shiny::downloadHandler(
      filename = function() {
        res <- shiny::req(manual_result())
        meta <- result_meta_get(res)
        prediction_report_name(meta$route, nrow(res), meta$model_id)
      },
      content = function(file) {
        res <- shiny::req(manual_result())
        writeLines(
          prediction_report_text(
            manual_check(), result_meta_get(res),
            n_rows = nrow(res), summary = batch_summary_line(res)
          ),
          file
        )
      }
    )

    # ---- Upload (R1 / R3) --------------------------------------------------
    uploaded <- shiny::reactiveVal(NULL)
    uploaded_check <- shiny::reactiveVal(NULL)
    uploaded_result <- shiny::reactiveVal(NULL)
    uploaded_note <- shiny::reactiveVal(NULL)
    uploaded_name <- shiny::reactiveVal(NULL)

    main_ready <- isTRUE(main$available)
    panel_ready <- !identical(mode, "closed")
    upload_closed <- !panel_ready && !main_ready
    default_kind <- if (panel_ready) "panel" else if (main_ready) "full" else "panel"

    # The file kind is explicit. R1 and R3 are gated independently: a missing main model
    # closes R1, a missing panel model closes R3, and neither touches the other.
    kind <- function() {
      k <- input$file_kind
      if (is.null(k) || !k %in% c("panel", "full")) default_kind else k
    }
    kind_ready <- function(k = kind()) {
      if (identical(k, "full")) main_ready else panel_ready
    }
    kind_reason <- function(k = kind()) {
      if (identical(k, "full")) main$reason_ui else panel$reason_ui
    }
    check_for <- function(df, k = kind()) {
      if (identical(k, "full")) {
        main_input_check(df, main, app_data$feature_names)
      } else if (identical(mode, "m1")) {
        panel_input_check(df, bundle)
      } else {
        validate_panel_input(df, placeholder_features)
      }
    }

    upload_ready <- shiny::reactive({
      !upload_closed &&
        !is.null(uploaded()) &&
        !is.null(uploaded_check()) &&
        isTRUE(uploaded_check()$ok) &&
        kind_ready()
    })

    clear_upload <- function() {
      uploaded(NULL)
      uploaded_check(NULL)
      uploaded_result(NULL)
      uploaded_note(NULL)
      uploaded_name(NULL)
    }

    shiny::observeEvent(input$file_kind, clear_upload())
    shiny::observeEvent(input$upload_clear, clear_upload())

    shiny::observeEvent(input$upload_file, {
      shiny::req(input$upload_file)
      info <- input$upload_file
      clear_upload()
      uploaded_name(info$name)

      # S4a-02: the server re-checks size and readability; the browser's
      # accept= attribute only filtered the picker.
      guard <- upload_file_check(info)
      if (!isTRUE(guard$ok)) {
        uploaded_note(upload_problem_text(guard))
        app_log("warn", "prediction.r1r3", sprintf(
          "upload refused (%s): %s", guard$type, log_file_summary(info$name, info$size)
        ), error_class = guard$type)
        shiny::showNotification(upload_problem_text(guard), type = "error", duration = 10)
        return()
      }
      read <- read_upload_csv(info$datapath, info$name, module = "prediction.r1r3")
      if (!isTRUE(read$ok)) {
        uploaded_note(upload_problem_text(read))
        shiny::showNotification(upload_problem_text(read), type = "error", duration = 10)
        return()
      }
      df <- read$df
      uploaded(df)
      uploaded_result(NULL)
      k <- kind()
      if (!kind_ready(k)) {
        uploaded_check(NULL)
        uploaded_note(kind_reason(k))
        return()
      }
      check <- check_for(df, k)
      if (!is.null(read$warning)) check$warnings <- c(read$warning, check$warnings)
      uploaded_check(check)
      if (!isTRUE(check$ok)) notify_refusal(check, "prediction.r1r3")
      uploaded_note(NULL)
    })

    shiny::observeEvent(input$upload_example, {
      k <- kind()
      if (!kind_ready(k)) {
        uploaded_note(kind_reason(k))
        return()
      }
      if (identical(k, "full")) {
        example <- read_main_example(APP_DIR)
        if (is.null(example) || !nrow(example)) {
          uploaded_note("No full-matrix example was shipped with this build.")
          return()
        }
        uploaded(example)
        uploaded_name("example_full_matrix.csv")
        uploaded_check(check_for(example, k))
        uploaded_result(NULL)
        uploaded_note(NULL)
      } else if (identical(mode, "m1")) {
        example <- read_panel_example(APP_DIR, bundle)
        if (is.null(example) || !nrow(example)) {
          uploaded_note("No example file was shipped with this build.")
          return()
        }
        uploaded(example)
        uploaded_name("example_panel.csv")
        uploaded_check(panel_input_check(example, bundle))
        uploaded_result(NULL)
        uploaded_note(NULL)
      } else {
        example <- panel_example(app_data)
        example <- example[, c("sample_id", placeholder_features), drop = FALSE]
        uploaded(example)
        uploaded_name("panel example from the demo matrix")
        uploaded_check(validate_panel_input(example, placeholder_features))
        uploaded_result(NULL)
        uploaded_note(sprintf(
          "Loaded a two-row panel example from the demo matrix (one %s and one %s sample).",
          CLASS_LEVELS[1], CLASS_LEVELS[2]
        ))
      }
    })

    shiny::observeEvent(input$upload_predict, {
      shiny::req(upload_ready())
      k <- kind()
      label <- if (identical(k, "full")) {
        "Full expression matrix"
      } else if (identical(mode, "m1")) {
        "Panel CSV"
      } else {
        "Panel CSV (demo)"
      }
      res <- scoring_feedback(label, "prediction.r1r3", {
        if (identical(k, "full")) {
          predict_main(uploaded(), main, app_data$feature_names,
                       check = uploaded_check())
        } else if (identical(mode, "m1")) {
          predict_panel(uploaded(), bundle)
        } else {
          placeholder_predict(uploaded(), features = placeholder_features)
        }
      })
      if (inherits(res, "error")) {
        uploaded_result(NULL)
        uploaded_note(conditionMessage(res))
      } else {
        route <- if (identical(k, "full")) "r1" else "r3"
        info <- prediction_model_info(
          route,
          main = main,
          panel = panel,
          # The demo placeholder is a panel-route state only; R1 with a real
          # main model must never borrow it when panel model is closed.
          placeholder = identical(route, "r3") && !identical(mode, "m1")
        )
        label <- if (is.null(uploaded_name())) "uploaded CSV" else uploaded_name()
        uploaded_result(with_result_meta(res, info, label))
        uploaded_note(NULL)
      }
    })

    output$upload_contract <- shiny::renderUI({
      k <- kind()
      if (identical(k, "full")) {
        if (!main_ready) return(tags$p(class = "card-note", main$reason_ui))
        return(card_notes(
          paste0(
            "Columns: a sample_id column plus all 20,531 gene_XX columns ",
            "(gene_0 ... gene_20530)."
          ),
          paste0(
            "The model reads 100 of those genes, frozen in the 100 selected ",
            "features during training. The rest are checked so the gene axis ",
            "is complete, but they are not used."
          ),
          paste0(
            "A `class` column is accepted as reference metadata. It is never ",
            "used as a feature: scoring ignores it, and the result compares ",
            "it with the predicted class."
          ),
          "A panel file belongs on the panel route."
        ))
      }
      if (!panel_ready) {
        return(tags$p(class = "card-note", panel$reason_ui))
      }
      card_notes(
        paste0(
          "Columns: a sample_id column plus these ", length(features),
          " feature columns: ", paste(features, collapse = ", "), "."
        ),
        paste0(
          "A `class` column is accepted as reference metadata and is never ",
          "used as a feature. Scoring ignores it, and the result compares it ",
          "with the predicted class."
        ),
        "Extra columns are ignored with a warning.",
        "Missing columns stop the run."
      )
    })

    output$upload_action <- shiny::renderUI({
      if (upload_ready()) {
        return(div(
          class = "btn-row",
          shiny::actionButton(session$ns("upload_predict"), "Predict", class = "btn-primary")
        ))
      }
      reason <- if (!kind_ready()) {
        if (identical(kind(), "full")) {
          "Full-matrix route closed: the main model is not available"
        } else {
          "Panel CSV route disabled: the panel model is not installed"
        }
      } else if (is.null(uploaded())) {
        if (identical(kind(), "full")) {
          "Predict (load a 20,531-column file first)"
        } else {
          "Predict (load a panel CSV first)"
        }
      } else {
        "Predict (the file did not pass the schema check)"
      }
      div(
        class = "btn-row",
        tags$button(
          class = "btn btn-primary",
          disabled = "disabled",
          `aria-disabled` = "true",
          reason
        )
      )
    })

    output$upload_status <- shiny::renderUI({
      k <- kind()
      if (!kind_ready(k)) return(status_strip(kind_reason(k), tone = "warn"))
      note <- uploaded_note()
      if (!is.null(note)) return(status_strip(note, tone = "warn"))
      df <- uploaded()
      check <- uploaded_check()
      if (is.null(check) || is.null(df)) {
        return(status_strip(
          if (identical(k, "full")) {
            "No file loaded. Load the full-matrix example or upload a 20,531-column CSV."
          } else {
            "No file loaded. Load the example or upload a panel CSV."
          },
          tone = "info"
        ))
      }
      head_line <- sprintf(
        "%s · %d row(s) · %d column(s)",
        if (is.null(uploaded_name())) "uploaded file" else uploaded_name(),
        nrow(df), ncol(df)
      )
      if (!isTRUE(check$ok)) {
        return(tagList(
          status_strip(head_line, tone = "warn"),
          validation_ui(check, ns_prefix = session$ns(""), anchor_input = "upload_file")
        ))
      }
      accepted <- if (identical(k, "full")) {
        sprintf(
          "%s gene columns, %d model features present",
          format(check$gene_columns, big.mark = ","), length(check$used)
        )
      } else {
        sprintf("%d feature column(s)", length(check$used))
      }
      tagList(
        status_strip(sprintf(
          "%s · schema accepted: %s%s.",
          head_line,
          accepted,
          if (length(check$ignored)) {
            sprintf(", %d extra column(s) ignored", length(check$ignored))
          } else ""
        ), tone = "ok"),
        if (length(check$warnings)) validation_ui(check, ns_prefix = session$ns(""), anchor_input = "upload_file")
      )
    })

    output$upload_preview <- DT::renderDT({
      df <- uploaded()
      shiny::req(df)
      if (identical(kind(), "full")) {
        keep <- intersect(c("sample_id", "class"), names(df))
        gene_cols <- setdiff(names(df), keep)
        preview <- df[, c(keep, utils::head(gene_cols, 6)), drop = FALSE]
        caption <- sprintf(
          "first 6 of %s gene columns shown",
          format(length(gene_cols), big.mark = ",")
        )
      } else {
        preview <- df
        caption <- NULL
      }
      prediction_table(preview, caption = caption)
    })

    output$upload_summary <- shiny::renderUI({
      res <- uploaded_result()
      if (is.null(res)) return(NULL)
      result_summary_ui(res)
    })

    output$upload_reference <- shiny::renderUI({
      res <- uploaded_result()
      df <- uploaded()
      if (is.null(res) || is.null(df) || !"class" %in% names(df)) return(NULL)
      truth <- as.character(df$class)
      agree <- sum(truth == res$pred_class, na.rm = TRUE)
      tagList(
        tags$p(
          class = "card-note",
          sprintf(
            "Reference labels in the file: %d of %d row(s) match the predicted class (%s).",
            agree, nrow(res),
            paste(sprintf("%s: %s", res$sample_id, truth), collapse = "; ")
          )
        ),
        if (identical(uploaded_name(), "example_full_matrix.csv")) {
          tags$p(
            class = "card-note result-reference",
            paste(
              "These example rows are part of the 801 samples used to fit main model:",
              "their high-confidence probabilities are a property of the training",
              "rows, not a generalisation estimate."
            )
          )
        }
      )
    })

    output$upload_plot <- shiny::renderPlot({
      res <- uploaded_result()
      shiny::validate(shiny::need(!is.null(res), "Probability profile appears after Predict."))
      plot_probabilities(res)
    }, res = 96)

    output$upload_plot_notes <- shiny::renderUI({
      res <- uploaded_result()
      if (is.null(res)) return(NULL)
      probability_chart_notes_ui(res)
    })

    output$upload_meta <- shiny::renderUI({
      res <- uploaded_result()
      if (is.null(res)) return(NULL)
      result_meta_ui(res)
    })

    output$upload_validation <- shiny::renderUI({
      res <- uploaded_result()
      check <- uploaded_check()
      if (is.null(res) || is.null(check)) return(NULL)
      validation_report_ui(check, result_meta_get(res), n_rows = nrow(res))
    })

    output$upload_download_ui <- shiny::renderUI({
      if (is.null(uploaded_result())) return(NULL)
      result_export_ui(session$ns, "upload")
    })

    output$upload_download <- shiny::downloadHandler(
      filename = function() {
        res <- shiny::req(uploaded_result())
        meta <- result_meta_get(res)
        prediction_csv_name(meta$route, nrow(res), meta$model_id)
      },
      content = function(file) {
        res <- shiny::req(uploaded_result())
        csv_writer(result_export_frame(res), file)
      }
    )

    output$upload_png <- shiny::downloadHandler(
      filename = function() {
        res <- shiny::req(uploaded_result())
        meta <- result_meta_get(res)
        prediction_png_name(meta$route, nrow(res), meta$model_id)
      },
      content = function(file) {
        res <- shiny::req(uploaded_result())
        write_chart_png(plot_probability_export(res), file, width = 10, height = 6)
      }
    )

    output$upload_report <- shiny::downloadHandler(
      filename = function() {
        res <- shiny::req(uploaded_result())
        meta <- result_meta_get(res)
        prediction_report_name(meta$route, nrow(res), meta$model_id)
      },
      content = function(file) {
        res <- shiny::req(uploaded_result())
        writeLines(
          prediction_report_text(
            uploaded_check(), result_meta_get(res),
            n_rows = nrow(res), summary = batch_summary_line(res)
          ),
          file
        )
      }
    )

    output$upload_template <- shiny::downloadHandler(
      filename = function() {
        if (identical(kind(), "full")) "bio215_full_matrix_template.csv" else "bio215_panel_template.csv"
      },
      content = function(file) {
        if (identical(kind(), "full")) {
          writeLines(paste(main_template_header(app_data$feature_names), collapse = ","), file)
        } else if (identical(mode, "m1")) {
          csv_writer(panel_template_frame(bundle), file)
        } else {
          header <- data.frame(sample_id = character(0), check.names = FALSE)
          for (f in placeholder_features) header[[f]] <- numeric(0)
          csv_writer(header, file)
        }
      }
    )

    # ---- Pathway (R4 / R5) -------------------------------------------------
    # One state object per session: the loaded table, its validation, the result
    # and (R4 only) the 50 computed scores. Nothing is scored until the Predict
    # button fires.
    pw <- shiny::reactiveValues(
      df = NULL, name = NULL, check = NULL, note = NULL,
      result = NULL, scores = NULL, coverage = NULL
    )
    r4_ready <- isTRUE(pathway$r4_ready)
    route_ready <- function(kind) r4_ready

    clear_pathway <- function() {
      pw$df <- NULL
      pw$name <- NULL
      pw$check <- NULL
      pw$note <- NULL
      pw$result <- NULL
      pw$scores <- NULL
      pw$coverage <- NULL
    }

    check_pathway_file <- function(df, kind) {
      validate_profile(df, pathway$bundle, mapping, pathway$gene_sets)
    }

    shiny::observeEvent(input$pathway_clear, clear_pathway())

    shiny::observeEvent(input$pathway_file, {
      shiny::req(input$pathway_file)
      info <- input$pathway_file
      kind <- "r4"
      clear_pathway()
      pw$name <- info$name

      guard <- upload_file_check(info)
      if (!isTRUE(guard$ok)) {
        pw$note <- upload_problem_text(guard)
        app_log("warn", "prediction.r4r5", sprintf(
          "upload refused (%s): %s", guard$type, log_file_summary(info$name, info$size)
        ), error_class = guard$type)
        shiny::showNotification(upload_problem_text(guard), type = "error", duration = 10)
        return()
      }
      read <- read_upload_csv(info$datapath, info$name, module = "prediction.r4r5")
      if (!isTRUE(read$ok)) {
        pw$note <- upload_problem_text(read)
        shiny::showNotification(upload_problem_text(read), type = "error", duration = 10)
        return()
      }
      pw$df <- read$df
      if (!route_ready(kind)) {
        pw$check <- NULL
        pw$note <- pathway$r4_reason_ui
        return()
      }
      check <- check_pathway_file(read$df, kind)
      if (!is.null(read$warning)) check$warnings <- c(read$warning, check$warnings)
      pw$check <- check
      if (!isTRUE(check$ok)) notify_refusal(check, "prediction.r4r5")
      pw$note <- NULL
    })

    shiny::observeEvent(input$pathway_example, {
      kind <- "r4"
      if (!route_ready(kind)) return()
      example <- read_pathway_profile_example(APP_DIR)
      if (is.null(example) || !nrow(example)) {
        pw$note <- "No profile example was shipped with this build (app/examples/example_profile.csv)."
        return()
      }
      pw$name <- "example_profile.csv"
      pw$df <- example
      pw$result <- NULL
      pw$scores <- NULL
      pw$coverage <- NULL
      pw$note <- NULL
      pw$check <- check_pathway_file(example, kind)
    })

    pathway_ready <- shiny::reactive({
      kind <- "r4"
      route_ready(kind) && !is.null(pw$df) && !is.null(pw$check) && isTRUE(pw$check$ok)
    })

    shiny::observeEvent(input$pathway_predict, {
      shiny::req(pathway_ready())
      kind <- "r4"
      label <- "Full expression profile"
      out <- scoring_feedback(label, "prediction.r4", {
        scored <- score_profile(
          pw$df, pathway$bundle, mapping, APP_DIR,
          progress = scoring_stage
        )
        list(scores = scored, coverage = attr(scored, "coverage"),
             result = predict_pathway(scored, pathway$bundle))
      })
      if (inherits(out, "error")) {
        pw$note <- conditionMessage(out)
        pw$result <- NULL
        return()
      }
      pw$scores <- out$scores
      pw$coverage <- out$coverage
      info <- prediction_model_info("r4", pathway = pathway)
      pw$result <- with_result_meta(
        out$result, info, if (is.null(pw$name)) "uploaded CSV" else pw$name
      )
      pw$note <- NULL
    })

    output$pathway_contract <- shiny::renderUI({
      if (!r4_ready) return(tags$p(class = "card-note", pathway$r4_reason_ui))
      card_notes(
        paste0(
          "Columns: a sample_id column plus all ",
          format(length(profile_features(pathway$bundle, mapping)), big.mark = ","),
          " gene_XX columns, the complete matrix axis."
        ),
        paste(
          "A subset is refused here. ssGSEA ranks each sample within the whole",
          "matrix, so scores from a handful of genes would not mean the same thing."
        ),
        paste0(
          "A `class` column is accepted as reference metadata and is never ",
          "used as a feature. Scoring ignores it, and the result compares it ",
          "with the predicted class."
        )
      )
    })

    output$pathway_status <- shiny::renderUI({
      kind <- "r4"
      if (!route_ready(kind)) {
        return(status_strip(pathway$r4_reason_ui, tone = "warn"))
      }
      if (!is.null(pw$note)) return(status_strip(pw$note, tone = "warn"))
      df <- pw$df
      check <- pw$check
      if (is.null(df)) {
        return(status_strip(
          "No profile loaded. Load the example or upload a full expression profile.",
          tone = "info"
        ))
      }
      head_line <- sprintf(
        "%s · %d row(s) · %d column(s)",
        if (is.null(pw$name)) "uploaded file" else pw$name,
        nrow(df), ncol(df)
      )
      if (is.null(check) || !isTRUE(check$ok)) {
        return(tagList(
          status_strip(head_line, tone = "warn"),
          if (!is.null(check)) validation_ui(check, ns_prefix = session$ns(""), anchor_input = "pathway_file")
        ))
      }
      tagList(
        status_strip(sprintf(
          "%s · schema accepted: %d %s column(s)%s.",
          head_line,
          length(check$used),
          "gene",
          if (length(check$ignored)) {
            sprintf(", %d extra column(s) ignored", length(check$ignored))
          } else ""
        ), tone = "ok"),
        if (length(check$warnings)) validation_ui(check, ns_prefix = session$ns(""), anchor_input = "pathway_file")
      )
    })

    output$pathway_preview <- DT::renderDT({
      df <- pw$df
      shiny::req(df)
      # 20,531 columns: show the keys plus the first gene columns and say so.
      keep <- intersect(c("sample_id", "class"), names(df))
      gene_cols <- setdiff(names(df), keep)
      preview <- df[, c(keep, utils::head(gene_cols, 6)), drop = FALSE]
      caption <- sprintf("first 6 of %s gene columns shown", format(length(gene_cols), big.mark = ","))
      prediction_table(preview, caption = caption)
    })

    output$pathway_coverage <- shiny::renderUI({
      check <- pw$check
      if (is.null(check) || !isTRUE(check$ok)) return(NULL)
      cov <- pw$coverage
      if (is.null(cov)) cov <- attr(pw$scores, "coverage")
      if (is.null(cov)) {
        cov <- profile_coverage_rows(pw$df, pathway$bundle, mapping, pathway$gene_sets)
      }
      thin <- cov[!cov$scorable, , drop = FALSE]
      tagList(
        tags$p(
          class = "card-note",
          sprintf(
            paste(
              "Mapping coverage: %d of %d Hallmark genes present, %d of %d pathways",
              "scorable at minSize = %d. The gene axis is the verified map (%s)."
            ),
            sum(cov$genes_present), sum(cov$set_size),
            sum(cov$scorable), nrow(cov), pathway$bundle$ssgsea$min_size,
            pathway$bundle$mapping$mapping_id
          )
        ),
        tags$details(
          class = "model-card-details",
          tags$summary(sprintf("Per-pathway coverage (%d rows)", nrow(cov))),
          div(class = "table-scroll",
              tags$table(
                class = "help-table pathway-coverage",
                tags$thead(tags$tr(
                  tags$th("Pathway"), tags$th("Set size"),
                  tags$th("Present here"), tags$th("Share"), tags$th("Scorable")
                )),
                tags$tbody(lapply(seq_len(nrow(cov)), function(i) {
                  tags$tr(
                    tags$td(tags$code(cov$pathway[i])),
                    tags$td(class = "num", cov$set_size[i]),
                    tags$td(class = "num", cov$genes_present[i]),
                    tags$td(class = "num", sprintf("%.0f%%", 100 * cov$share[i])),
                    tags$td(if (cov$scorable[i]) "yes" else "no")
                  )
                }))
              ))
        ),
        if (nrow(thin)) {
          tags$p(
            class = "card-note",
            sprintf("%d pathway(s) would have too few genes and are refused.",
                    nrow(thin))
          )
        }
      )
    })

    output$pathway_summary <- shiny::renderUI({
      res <- pw$result
      if (is.null(res)) return(NULL)
      tagList(
        result_summary_ui(res),
        if ("class" %in% names(pw$df)) {
          truth <- as.character(pw$df$class)
          tags$p(
            class = "card-note result-reference",
            sprintf(
              "Reference labels in the file: %d of %d row(s) match the predicted class (%s).",
              sum(truth == res$pred_class, na.rm = TRUE), nrow(res),
              paste(sprintf("%s: %s", res$sample_id, truth), collapse = "; ")
            )
          )
        }
      )
    })

    output$pathway_scores <- shiny::renderUI({
      scores <- pw$scores
      if (is.null(scores)) return(NULL)
      div(
        class = "btn-row pathway-scores",
        tags$span(
          class = "card-note",
          sprintf("%d samples x %d ssGSEA scores computed in this session.",
                  nrow(scores), length(pathway$bundle$pathway_names))
        ),
        shiny::downloadButton(
          session$ns("pathway_scores_download"),
          "Download scores CSV",
          class = "btn-outline-secondary btn-sm"
        )
      )
    })

    output$pathway_plot <- shiny::renderPlot({
      res <- pw$result
      shiny::validate(shiny::need(!is.null(res), "Probability profile appears after Predict."))
      plot_probabilities(res)
    }, res = 96)

    output$pathway_plot_notes <- shiny::renderUI({
      res <- pw$result
      if (is.null(res)) return(NULL)
      probability_chart_notes_ui(res)
    })

    output$pathway_meta <- shiny::renderUI({
      res <- pw$result
      if (is.null(res)) return(NULL)
      result_meta_ui(res)
    })

    output$pathway_validation <- shiny::renderUI({
      res <- pw$result
      check <- pw$check
      if (is.null(res) || is.null(check)) return(NULL)
      validation_report_ui(check, result_meta_get(res), n_rows = nrow(res))
    })

    output$pathway_exports <- shiny::renderUI({
      if (is.null(pw$result)) return(NULL)
      result_export_ui(session$ns, "pathway")
    })

    output$pathway_action <- shiny::renderUI({
      if (pathway_ready()) {
        return(div(
          class = "btn-row",
          shiny::actionButton(session$ns("pathway_predict"), "Predict", class = "btn-primary")
        ))
      }
      reason <- if (!route_ready("r4")) {
        "Profile scoring is closed in this session"
      } else if (is.null(pw$df)) {
        "Predict (load a full expression profile first)"
      } else {
        "Predict (the file did not pass the schema check)"
      }
      div(
        class = "btn-row",
        tags$button(
          class = "btn btn-primary",
          disabled = "disabled",
          `aria-disabled` = "true",
          reason
        )
      )
    })

    output$pathway_template <- shiny::downloadHandler(
      filename = function() "bio215_profile_template.csv",
      content = function(file) {
        header <- c("sample_id", sprintf("gene_%d", 0:(APP_META$n_features - 1)))
        writeLines(paste(header, collapse = ","), file)
      }
    )

    output$pathway_download <- shiny::downloadHandler(
      filename = function() {
        res <- shiny::req(pw$result)
        meta <- result_meta_get(res)
        prediction_csv_name(meta$route, nrow(res), meta$model_id)
      },
      content = function(file) {
        res <- shiny::req(pw$result)
        csv_writer(result_export_frame(res), file)
      }
    )

    output$pathway_png <- shiny::downloadHandler(
      filename = function() {
        res <- shiny::req(pw$result)
        meta <- result_meta_get(res)
        prediction_png_name(meta$route, nrow(res), meta$model_id)
      },
      content = function(file) {
        res <- shiny::req(pw$result)
        write_chart_png(plot_probability_export(res), file, width = 10, height = 6)
      }
    )

    output$pathway_report <- shiny::downloadHandler(
      filename = function() {
        res <- shiny::req(pw$result)
        meta <- result_meta_get(res)
        prediction_report_name(meta$route, nrow(res), meta$model_id)
      },
      content = function(file) {
        res <- shiny::req(pw$result)
        writeLines(
          prediction_report_text(
            pw$check, result_meta_get(res),
            n_rows = nrow(res), summary = batch_summary_line(res)
          ),
          file
        )
      }
    )

    output$pathway_scores_download <- shiny::downloadHandler(
      filename = function() timestamped_name("bio215_pathway_scores"),
      content = function(file) {
        shiny::req(pw$scores)
        csv_writer(pw$scores, file)
      }
    )
  })
}
