# ---------------------------------------------------------------------------
# Page 3 - Feature Explorer
#
# P4 turns the page into the visualisation workspace:
#   - one class filter feeds every chart, the table and every caption (S2c-01)
#   - a key search resolves gene_XX, an Entrez id or a source symbol through the
#     verified map, and shows the mapping status and source row of each hit
#     (S2c-02)
#   - a distribution, a <=3-feature comparison, a capped heatmap and a Pearson
#     correlation matrix (S2b-03, S2b-04, S2b-05, S2c-03)
#   - hover reads the nearest sample, and a table selection rings the same
#     samples in the distribution plot (S2c-04, S2c-06)
#   - every chart title/subtitle names the classes, the sample count and the
#     feature, and Reset restores the defaults without a page reload
#     (S2b-08, S2c-07, S2c-08)
#
# Plotly is not installed in this environment (no CRAN access), so hover and
# table-chart linking use Shiny's native plot events and a DT selection. The
# evidence file records that substitution; no chart claims a modebar it lacks.
# ---------------------------------------------------------------------------

mod_feature_ui <- function(id) {
  ns <- shiny::NS(id)
  limits <- viz_limits()
  ui_defaults <- default_features(app_data, k = 6L)

  div(
    id = id,
    class = "feature-page",
    page_head(
      "Feature Explorer",
      paste(
        "Filter the dataset by cancer class, compare the distribution of selected genes using boxplots.",
        "Observe the heatmap and the correlation matrix."
      ),
      aside = if (isTRUE(app_data$is_demo)) demo_badge() else
        soft_badge(sprintf("%s \u00d7 %s", format(app_data$n_samples, big.mark = ","),
                           format(app_data$n_features, big.mark = ",")))
    ),

    bslib::layout_columns(
      gap = "16px", col_widths = c(3, 9),

      # One filter card: class checkboxes, the shared feature selection, and the
      # reset controls. The key search lives in its own tab (P13).
      div(
        class = "side-stack",

        bslib::card(
          bslib::card_header("Filters and features"),

          shiny::checkboxGroupInput(
            ns("classes"),
            "Cancer class (all selected by default)",
            choices = CLASS_LEVELS,
            selected = CLASS_LEVELS
          ),

          div(
            class = "feature-input",
            gene_key_input(
              ns("features_text"),
              sprintf("Selected features (max %d)", limits$max_heatmap_features),
              value = feature_query_text(ui_defaults),
              placeholder = "gene_12, gene_40, 1024",
              candidates = gene_key_candidates(
                app_data, selected = ui_defaults, panel = app_panel
              )
            ),
            input_hints(
              ns("features_hints"),
              "Separate keys with commas: gene_12, gene_40.",
              sprintf("Up to %d columns; these feed Compare, Heatmap and the sample table.",
                      limits$max_heatmap_features),
              "Suggestions are examples, panel genes and the current selection.",
              "Correlation uses its own list."
            ),
            shiny::actionButton(
              ns("features_apply"),
              "Apply features",
              class = "btn-outline-secondary btn-sm feature-apply"
            ),
            shiny::uiOutput(ns("feature_chips")),
            status_strip(
              shiny::textOutput(ns("feature_note"), inline = TRUE),
              tone = "info"
            )
          ),
          div(
            class = "filter-actions",
            shiny::actionButton(
              ns("remove_all_features"), "Remove all features",
              class = "btn-outline-secondary btn-sm"
            ),
            shiny::actionButton(
              ns("reset"), "Reset view",
              class = "btn-outline-secondary btn-sm"
            )
          )
        )
      ),

      bslib::navset_card_tab(
        id = ns("tabs"),

        bslib::nav_panel(
          "Distribution",
          value = "distribution",
          div(
            class = "chart-toolbar",
            div(class = "chart-context", shiny::textOutput(ns("box_context"), inline = TRUE)),
            div(
              class = "toolbar-actions",
              shiny::downloadButton(
                ns("dl_distribution"), "PNG",
                class = "btn-outline-secondary btn-sm"
              )
            )
          ),
          div(
            class = "chart-control feature-input",
            gene_key_input(
              ns("single_text"),
              "Feature for the distribution plot",
              value = ui_defaults[1],
              placeholder = "gene_1024 or 1024",
              candidates = gene_key_candidates(
                app_data, selected = ui_defaults[1], panel = app_panel
              )
            ),
            input_hints(
              ns("single_hints"),
              "Type one gene_XX key, or a bare number such as 1024.",
              "Matching is exact; an unknown key keeps the previous feature."
            ),
            shiny::actionButton(
              ns("single_apply"),
              "Apply feature",
              class = "btn-outline-secondary btn-sm feature-apply"
            ),
            shiny::uiOutput(ns("single_note_ui"))
          ),
          plotly::plotlyOutput(ns("box_plot"), height = "380px"),
          tags$p(
            class = "chart-note",
            paste(
              "Each box is one cancer class; the middle line is the median and",
              "each dot is a sample, named on hover. A shifted box means the",
              "feature differs between classes here, not that the class causes",
              "the value."
            )
          ),

          # v0.14.0 (P11): the Samples tab became this collapsed block. The
          # table, its highlight control and the table-chart linking are all
          # still here; only the fifth tab is gone. The small script below
          # re-measures the table when the block opens, because a DataTables
          # grid initialised at zero width would otherwise keep collapsed
          # columns.
          app_details(
            class = "sample-table-details",
            id = ns("sample_details"),
            summary = "Sample table and highlight",
            div(
              class = "panel-toolbar",
              div(class = "table-caption", shiny::textOutput(ns("table_caption"), inline = TRUE)),
              shiny::selectInput(
                ns("highlight_id"),
                "Highlight sample",
                choices = NULL,
                selectize = FALSE,
                width = "200px"
              ),
              shiny::actionButton(
                ns("clear_highlight"), "Clear highlight",
                class = "btn-outline-secondary btn-sm"
              )
            ),
            div(
              class = "dataset-table",
              div(class = "table-scroll table-scroll--dt", DT::DTOutput(ns("sample_table")))
            ),
            tags$p(class = "chart-note", shiny::textOutput(ns("highlight_text"), inline = TRUE))
          ),
          tags$script(htmltools::HTML(sprintf(
            "$(document).on('toggle', '#%s', function () {
               if (!this.open) return;
               setTimeout(function () {
                 var el = document.querySelector('#%s table');
                 if (window.jQuery && jQuery.fn.dataTable && jQuery.fn.dataTable.isDataTable(el)) {
                   jQuery(el).DataTable().columns.adjust().draw(false);
                 }
               }, 80);
             });",
            ns("sample_details"), ns("sample_table")
          )))
        ),

        bslib::nav_panel(
          "Compare",
          value = "compare",
          div(
            class = "chart-toolbar",
            div(class = "chart-context", shiny::textOutput(ns("compare_context"), inline = TRUE)),
            div(
              class = "toolbar-actions",
              shiny::downloadButton(
                ns("dl_compare"), "PNG",
                class = "btn-outline-secondary btn-sm"
              )
            )
          ),
          shiny::checkboxInput(
            ns("compare_z"),
            "Standardize each feature (z-score)",
            value = FALSE
          ),
          shiny::plotOutput(ns("compare_plot"), height = "auto"),
          tags$p(class = "chart-note", shiny::textOutput(ns("compare_note"), inline = TRUE)),
          tags$p(class = "chart-note", shiny::textOutput(ns("compare_scale_note"), inline = TRUE))
        ),

        bslib::nav_panel(
          "Heatmap",
          value = "heatmap",
          div(
            class = "chart-toolbar",
            div(class = "chart-context", shiny::textOutput(ns("heat_context"), inline = TRUE)),
            div(
              class = "toolbar-actions",
              shiny::downloadButton(
                ns("dl_heatmap"), "PNG",
                class = "btn-outline-secondary btn-sm"
              )
            )
          ),
          shiny::plotOutput(ns("heatmap"), height = "430px"),
          tags$p(
            class = "chart-note",
            paste(
              "Color is the z-score within each feature.",
              "Columns are samples ordered by class; at most 50 samples and 20 features are drawn."
            )
          ),
          app_details(
            class = "annotation-details",
            summary = "Selected-feature annotation",
            shiny::uiOutput(ns("annot_note")),
            div(class = "table-scroll", shiny::tableOutput(ns("annot_table")))
          )
        ),

        bslib::nav_panel(
          "Correlation",
          value = "correlation",
          div(
            class = "chart-toolbar",
            div(class = "chart-context", shiny::textOutput(ns("cor_context"), inline = TRUE)),
            div(
              class = "toolbar-actions",
              shiny::downloadButton(
                ns("dl_correlation"), "PNG",
                class = "btn-outline-secondary btn-sm"
              )
            )
          ),
          div(
            class = "chart-control feature-input",
            gene_key_input(
              ns("cor_text"),
              "Features in the matrix (max 10)",
              value = feature_query_text(utils::head(ui_defaults, limits$max_correlation)),
              placeholder = "gene_12, gene_40",
              candidates = gene_key_candidates(
                app_data,
                selected = utils::head(ui_defaults, limits$max_correlation),
                panel = app_panel
              )
            ),
            input_hints(
              ns("cor_hints"),
              "Any gene_XX column, not only the selected features.",
              "Use 2-10 features, separated by commas.",
              "A constant feature has no defined r and is shown as n/a."
            ),
            shiny::actionButton(
              ns("cor_apply"),
              "Apply features",
              class = "btn-outline-secondary btn-sm feature-apply"
            ),
            shiny::uiOutput(ns("cor_chips")),
            status_strip(
              shiny::textOutput(ns("cor_apply_note"), inline = TRUE),
              tone = "info"
            )
          ),
          shiny::plotOutput(ns("cor_plot"), height = "auto"),
          tags$p(class = "chart-note", shiny::textOutput(ns("cor_note"), inline = TRUE)),
          tags$p(
            class = "chart-note",
            paste(
              "Pearson r between two features across the samples in view. It",
              "summarizes a linear association only: a value near 0 does not prove",
              "independence, and a constant feature has no defined r."
            )
          )
        ),

        bslib::nav_panel(
          "Find a feature",
          value = "find",
          shiny::textInput(
            ns("key_query"),
            "Search keys",
            placeholder = "gene_1024, 7157, TP53"
          ),
          tags$p(
            class = "card-note",
            "Separate several keys with a comma, space or new line."
          ),
          div(
            class = "btn-row",
            shiny::actionButton(
              ns("find"), "Find",
              class = "btn-outline-secondary btn-sm"
            )
          ),
          div(
            class = "table-scroll hit-table",
            DT::DTOutput(ns("key_hits"))
          ),
          div(
            class = "btn-row",
            shiny::actionButton(
              ns("select_all_hits"), "Select all hits",
              class = "btn-outline-secondary btn-sm"
            ),
            shiny::actionButton(
              ns("clear_ticks"), "Clear selection",
              class = "btn-outline-secondary btn-sm"
            ),
            shiny::actionButton(
              ns("add_hits"), "Add to charts",
              class = "btn-outline-secondary btn-sm"
            )
          ),
          status_strip(shiny::textOutput(ns("key_message"), inline = TRUE), tone = "info"),
          status_strip(shiny::textOutput(ns("hit_selection_note"), inline = TRUE), tone = "info"),
          tags$p(
            class = "card-note",
            paste(
              "A symbol or Entrez id resolves to its gene_XX column; the model",
              "key stays gene_XX."
            )
          )
        )
      )
    )
  )
}

mod_feature_server <- function(id, app_data, mapping = empty_feature_map(), initial = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    limits <- viz_limits()
    defaults <- default_features(app_data, k = 6L)

    # Authoritative state: the inputs are controls, this is what every output
    # reads. Reset rewrites it in one place (S2c-08). P18 B2 seeds it from a
    # view link and reflects the values back into the controls.
    initial <- initial %||% list()
    init_classes <- if (is.null(initial$classes)) {
      CLASS_LEVELS
    } else {
      intersect(as.character(initial$classes), CLASS_LEVELS)
    }
    init_features <- defaults
    if (length(initial$features)) {
      parsed <- parse_feature_query(
        paste(initial$features, collapse = ", "),
        app_data$feature_names,
        limits$max_heatmap_features
      )
      if (!isTRUE(parsed$overflow) && length(parsed$features)) {
        init_features <- parsed$features
      }
    }
    init_single <- defaults[1]
    if (!is.null(initial$single) && nzchar(initial$single)) {
      parsed <- parse_feature_query(initial$single, app_data$feature_names, 1L)
      if (length(parsed$features)) init_single <- parsed$features[1]
    }
    init_cor <- utils::head(defaults, limits$max_correlation)
    if (length(initial$cor)) {
      parsed <- parse_feature_query(
        paste(initial$cor, collapse = ", "),
        app_data$feature_names,
        limits$max_correlation
      )
      if (!isTRUE(parsed$overflow) && length(parsed$features)) {
        init_cor <- parsed$features
      }
    }
    filters <- shiny::reactiveValues(classes = init_classes, features = init_features)
    single_feature <- shiny::reactiveVal(init_single)
    cor_features <- shiny::reactiveVal(init_cor)
    feature_note <- shiny::reactiveVal(
      sprintf("%d column(s) applied.", length(init_features))
    )
    single_note <- shiny::reactiveVal(NULL)
    cor_note <- shiny::reactiveVal(sprintf(
      "%d key(s) applied.", length(init_cor)
    ))
    seen <- shiny::reactiveValues(classes = FALSE)
    highlight <- shiny::reactiveVal(character(0))
    table_epoch <- shiny::reactiveVal(0L)
    key_message <- shiny::reactiveVal(
      "Search one or more keys: a dummy key (gene_1024), an Entrez id (7157) or a symbol (TP53). Separate them with a comma, space or new line."
    )
    if (!is.null(initial$classes) || length(initial$features) ||
        !is.null(initial$single) || length(initial$cor)) {
      session$onFlushed(function() {
        shiny::updateCheckboxGroupInput(session, "classes", selected = init_classes)
        shiny::updateTextInput(
          session, "features_text", value = feature_query_text(init_features)
        )
        shiny::updateTextInput(session, "single_text", value = init_single)
        shiny::updateTextInput(
          session, "cor_text", value = feature_query_text(init_cor)
        )
      }, once = TRUE)
    }

    shiny::observeEvent(input$classes, {
      if (is.null(input$classes) && !seen$classes) return()
      seen$classes <- TRUE
      filters$classes <- if (is.null(input$classes)) character(0) else as.character(input$classes)
    }, ignoreNULL = FALSE)

    shiny::observeEvent(input$features_apply, {
      text <- input$features_text
      parsed <- parse_feature_query(text, app_data$feature_names, limits$max_heatmap_features)
      if (parsed$overflow) {
        feature_note(sprintf(
          "%d keys; at most %d. Remove %d and apply again.",
          length(parsed$features), limits$max_heatmap_features,
          length(parsed$features) - limits$max_heatmap_features
        ))
        return()
      }
      if (!length(parsed$features)) {
        if (!nzchar(trimws(if (is.null(text)) "" else as.character(text)))) {
          filters$features <- character(0)
          feature_note("No feature selected.")
        } else {
          feature_note(sprintf(
            "No valid key. Not found: %s.",
            paste(parsed$unknown, collapse = ", ")
          ))
        }
        return()
      }
      filters$features <- parsed$features
      if (!length(parsed$unknown)) {
        shiny::updateTextInput(
          session, "features_text", value = feature_query_text(parsed$features)
        )
      }
      feature_note(if (length(parsed$unknown)) {
        sprintf(
          "%d column(s) applied; not found: %s.",
          length(parsed$features), paste(parsed$unknown, collapse = ", ")
        )
      } else {
        sprintf("%d column(s) applied.", length(parsed$features))
      })
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$single_apply, {
      text <- trimws(if (is.null(input$single_text)) "" else as.character(input$single_text))
      if (!nzchar(text)) {
        single_note("Type one feature key, for example gene_1024.")
        return()
      }
      parsed <- parse_feature_query(text, app_data$feature_names, 1L)
      if (parsed$overflow) {
        single_note("Only one feature is allowed here.")
        return()
      }
      if (!length(parsed$features) || length(parsed$unknown)) {
        single_note(sprintf(
          "Not applied. Not found: %s.",
          paste(parsed$unknown, collapse = ", ")
        ))
        return()
      }
      single_feature(parsed$features[1])
      shiny::updateTextInput(session, "single_text", value = parsed$features[1])
      single_note(NULL)
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$cor_apply, {
      text <- trimws(if (is.null(input$cor_text)) "" else as.character(input$cor_text))
      if (!nzchar(text)) {
        cor_note("Type at least two feature keys, for example gene_1024, gene_2048.")
        return()
      }
      parsed <- parse_feature_query(text, app_data$feature_names, limits$max_correlation)
      if (parsed$overflow) {
        cor_note(sprintf(
          "%d keys; at most %d. Remove %d and apply again.",
          length(parsed$features), limits$max_correlation,
          length(parsed$features) - limits$max_correlation
        ))
        return()
      }
      if (!length(parsed$features)) {
        cor_note(sprintf(
          "No valid key. Not found: %s.",
          paste(parsed$unknown, collapse = ", ")
        ))
        return()
      }
      cor_features(parsed$features)
      if (!length(parsed$unknown)) {
        shiny::updateTextInput(
          session, "cor_text", value = feature_query_text(parsed$features)
        )
      }
      cor_note(if (length(parsed$unknown)) {
        sprintf(
          "%d key(s) applied; not found: %s.",
          length(parsed$features), paste(parsed$unknown, collapse = ", ")
        )
      } else {
        sprintf("%d key(s) applied.", length(parsed$features))
      })
    }, ignoreInit = TRUE)

    output$feature_chips <- shiny::renderUI(feature_chips(filters$features))
    output$feature_note <- shiny::renderText(feature_note())
    output$single_note_ui <- shiny::renderUI({
      note <- single_note()
      if (is.null(note) || !nzchar(note)) return(NULL)
      status_strip(note, tone = "warn")
    })
    output$cor_chips <- shiny::renderUI(feature_chips(cor_features()))
    output$cor_apply_note <- shiny::renderText(cor_note())

    rows <- shiny::reactive(viz_sample_index(app_data, filters$classes))

    current_feature <- shiny::reactive(single_feature())

    # ---- key search --------------------------------------------------------
    hits <- shiny::eventReactive(input$find, {
      res <- resolve_feature_keys(input$key_query, app_data, mapping, limits$key_limit)
      found <- res$hits
      terms <- key_terms(input$key_query)
      n_terms <- length(terms)
      key_message(if (!nrow(found)) {
        sprintf(
          "No column matches any of the %d keys. Try a dummy key such as gene_1024, an Entrez id, or a symbol such as TP53.",
          n_terms
        )
      } else if (length(res$unmatched)) {
        sprintf(
          "%d of %d keys matched; no column for: %s. %d hit%s below; tick the box in the first column to add.",
          n_terms - length(res$unmatched), n_terms,
          paste(res$unmatched, collapse = ", "),
          nrow(found), if (nrow(found) == 1L) "" else "s"
        )
      } else {
        sprintf(
          "%d hit%s from %d key%s. Tick the box in the first column, then press Add to charts.",
          nrow(found), if (nrow(found) == 1L) "" else "s",
          n_terms, if (n_terms == 1L) "" else "s"
        )
      })
      found
    }, ignoreInit = TRUE)

    output$key_hits <- DT::renderDT({
      found <- hits()
      shiny::req(!is.null(found))
      # A search with no match is a normal outcome, not an error: cbind() with
      # a zero-row frame throws "differing number of rows", which surfaced as a
      # red R error in the app when a shared Feature view opened with no hit.
      if (!nrow(found)) return(NULL)
      # A dedicated, empty first column carries the Select checkbox. Targeting
      # the first DATA column (v0.15.0) drew the tick over the feature text;
      # this empty column has no text to overlap. Row indexes are unchanged, so
      # input$key_hits_rows_selected still maps to the same hits.
      display <- cbind(tick = "", found)
      suppressWarnings(DT::datatable(
        display,
        rownames = FALSE,
        class = "compact",
        caption = "Search hits: tick the box in the first column to add",
        extensions = "Select",
        selection = "multiple",
        options = list(
          dom = "t", pageLength = 100, lengthChange = FALSE, ordering = FALSE,
          scrollY = "260px", scrollCollapse = FALSE, scrollX = TRUE,
          autoWidth = FALSE,
          columnDefs = list(list(
            targets = 0, className = "select-checkbox",
            orderable = FALSE, width = "32px", title = ""
          )),
          select = list(style = "multi", selector = "td:first-child")
        )
      ))
    }, server = FALSE)

    # A new search starts with nothing selected: the old row indexes would
    # otherwise point at unrelated hits.
    shiny::observeEvent(hits(), {
      proxy <- DT::dataTableProxy("key_hits", session = session)
      DT::selectRows(proxy, NULL)
    }, ignoreInit = TRUE)

    output$key_message <- shiny::renderText(key_message())

    output$hit_selection_note <- shiny::renderText({
      n <- length(input$key_hits_rows_selected)
      if (!n) {
        "No hits selected."
      } else {
        sprintf("%d hit%s selected.", n, if (n == 1L) "" else "s")
      }
    })

    shiny::observeEvent(input$select_all_hits, {
      found <- shiny::req(hits())
      proxy <- DT::dataTableProxy("key_hits", session = session)
      DT::selectRows(proxy, seq_len(nrow(found)))
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$clear_ticks, {
      proxy <- DT::dataTableProxy("key_hits", session = session)
      DT::selectRows(proxy, NULL)
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$add_hits, {
      found <- shiny::req(hits())
      sel <- as.integer(input$key_hits_rows_selected)
      picked <- if (length(sel)) {
        found$feature[sel[sel <= nrow(found)]]
      } else {
        character(0)
      }
      if (!length(picked)) {
        key_message("Tick the box in the first column, then press Add to charts.")
        return()
      }
      picked <- setdiff(picked, filters$features)
      if (!length(picked)) {
        key_message("Those features are already in Selected features.")
        return()
      }
      slots <- limits$max_heatmap_features - length(filters$features)
      if (slots <= 0L) {
        key_message(sprintf(
          "%d of %d slots are used. Remove a feature from Selected features, then add these again.",
          limits$max_heatmap_features, limits$max_heatmap_features
        ))
        return()
      }
      take <- utils::head(picked, slots)
      drop <- setdiff(picked, take)
      filters$features <- unique(c(filters$features, take))
      shiny::updateTextInput(
        session, "features_text", value = feature_query_text(filters$features)
      )
      feature_note(sprintf("%d column(s) applied.", length(filters$features)))
      proxy <- DT::dataTableProxy("key_hits", session = session)
      DT::selectRows(proxy, NULL)
      msg <- sprintf(
        "Added %d feature%s (%s). %d of %d slots used.",
        length(take), if (length(take) == 1L) "" else "s",
        paste(take, collapse = ", "),
        length(filters$features), limits$max_heatmap_features
      )
      if (length(drop)) {
        msg <- paste(msg, sprintf("Not added, pool full: %s.", paste(drop, collapse = ", ")))
      }
      key_message(msg)
    }, ignoreInit = TRUE)

    # ---- highlight picker ---------------------------------------------------
    # The Samples table's row selection and the select below are two controls
    # for one piece of state. Both stay in step, so a keyboard user is not
    # forced to click a grid, and the browser check can drive the same state.
    shiny::observeEvent(rows(), {
      highlight(character(0))
      ids <- app_data$sample_id[rows()]
      shiny::updateSelectInput(
        session, "highlight_id",
        choices = c("None" = "", stats::setNames(ids, ids)),
        selected = ""
      )
    }, ignoreInit = FALSE)

    shiny::observeEvent(input$highlight_id, {
      value <- trimws(if (is.null(input$highlight_id)) "" else as.character(input$highlight_id))
      highlight(if (nzchar(value)) value else character(0))
    }, ignoreNULL = FALSE)

    shiny::observeEvent(input$clear_highlight, {
      highlight(character(0))
      shiny::updateSelectInput(session, "highlight_id", selected = "")
      table_epoch(table_epoch() + 1L)
    }, ignoreInit = TRUE)

    # ---- distribution ------------------------------------------------------
    single_long <- shiny::reactive({
      feature <- current_feature()
      shiny::validate(shiny::need(
        !is.null(feature) && nzchar(feature),
        "Choose a feature for the distribution plot."
      ))
      idx <- rows()
      shiny::validate(shiny::need(
        length(idx) > 0L,
        "No samples match the class filter. Tick a class or press Reset view."
      ))
      class <- factor(as.character(app_data$labels[idx]), levels = CLASS_LEVELS)
      data.frame(
        sample_id = app_data$sample_id[idx],
        class = class,
        value = as.numeric(ensure_matrix(app_data)[idx, feature]),
        check.names = FALSE
      )
    })

    box_reactive <- shiny::reactive({
      df <- single_long()
      list(
        df = df,
        feature = current_feature(),
        context = viz_context(filters$classes, length(rows()), app_data$n_samples, current_feature())
      )
    })

    output$box_context <- shiny::renderText(box_reactive()$context)

    output$box_plot <- plotly::renderPlotly({
      box <- box_reactive()
      distribution_plotly(
        box$df,
        highlight_ids = highlight(),
        title = sprintf("%s by cancer class", box$feature),
        subtitle = box$context
      )
    })

    # The screen is Plotly (hover, S2c-04); the PNG is the static twin built
    # from the same frame, title and subtitle (S2d-03).
    distribution_obj <- shiny::reactive({
      box <- box_reactive()
      distribution_ggplot(
        box$df,
        highlight_ids = highlight(),
        title = sprintf("%s by cancer class", box$feature),
        subtitle = box$context
      )
    })

    output$dl_distribution <- shiny::downloadHandler(
      filename = function() {
        chart_png_name(
          "distribution", filters$classes, length(rows()),
          detail = current_feature()
        )
      },
      content = function(file) write_chart_png(distribution_obj(), file, width = 10, height = 6)
    )

    # ---- comparison: every selected feature, following the pool ----------
    compare_features <- shiny::reactive(filters$features)

    output$compare_context <- shiny::renderText({
      viz_context(filters$classes, length(rows()), app_data$n_samples)
    })

    output$compare_note <- shiny::renderText({
      shown <- length(compare_features())
      if (shown == 0L) {
        "No feature selected."
      } else {
        sprintf("%d feature%s side by side.", shown, if (shown == 1L) "" else "s")
      }
    })

    compare_data <- shiny::reactive({
      feats <- compare_features()
      idx <- rows()
      shiny::validate(shiny::need(length(feats) >= 1L, "Select at least one feature."))
      shiny::validate(shiny::need(
        length(idx) > 0L,
        "No samples match the class filter. Tick a class or press Reset view."
      ))

      class <- factor(as.character(app_data$labels[idx]), levels = CLASS_LEVELS)
      df <- do.call(rbind, lapply(feats, function(f) {
        data.frame(
          sample_id = app_data$sample_id[idx],
          class = class,
          feature = f,
          value = as.numeric(ensure_matrix(app_data)[idx, f]),
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
      }))
      df$feature <- factor(df$feature, levels = feats)
      df
    })

    compare_obj <- shiny::reactive({
      compare_ggplot(
        compare_data(),
        viz_context(filters$classes, length(rows()), app_data$n_samples),
        ncol = compare_plot_ncol(compare_width()),
        zscore = isTRUE(input$compare_z)
      )
    })

    output$compare_scale_note <- shiny::renderText({
      if (isTRUE(input$compare_z)) {
        paste(
          "Each feature is standardized within the samples in view, so one",
          "shared y-axis compares shapes. 0 is the feature mean; these are not",
          "expression values."
        )
      } else {
        paste(
          "Each feature keeps its own y-axis because the features share no",
          "common scale. A flat box says little about the class."
        )
      }
    })

    # v0.14.0 (P11): at a narrow plot width three facets cannot hold five class
    # labels each, so the comparison stacks them instead of squeezing them.
    # The width comes from the browser; before the first report the wide layout
    # (three columns) is used, which is also what the PNG export keeps.
    compare_width <- shiny::reactive({
      key <- paste0("output_", session$ns("compare_plot"), "_width")
      width <- session$clientData[[key]]
      if (is.null(width) || !is.finite(width) || width <= 0) 900 else as.numeric(width)
    })

    output$compare_plot <- shiny::renderPlot(compare_obj(), res = 96, height = function() {
      n <- length(compare_features())
      ncol <- compare_plot_ncol(compare_width())
      max(320, 215 * max(1L, ceiling(n / ncol)) + 90)
    })

    output$dl_compare <- shiny::downloadHandler(
      filename = function() {
        chart_png_name(
          "compare", filters$classes, length(rows()),
          detail = sprintf("%dfeatures", length(compare_features()))
        )
      },
      content = function(file) {
        n <- length(compare_features())
        rows_n <- max(1L, ceiling(n / 4L))
        write_chart_png(
          compare_ggplot(
            compare_data(),
            viz_context(filters$classes, length(rows()), app_data$n_samples),
            ncol = 4L,
            zscore = isTRUE(input$compare_z)
          ),
          file, width = 12, height = 1.6 * rows_n + 1.2
        )
      }
    )

    # ---- heatmap (capped rows and columns) --------------------------------
    heat <- shiny::reactive({
      shiny::validate(shiny::need(
        length(filters$features) >= 1L,
        "Select at least one feature for the heatmap."
      ))
      shiny::validate(shiny::need(
        length(filters$features) <= limits$max_heatmap_features,
        sprintf(
          "%d features are selected; the heatmap shows at most %d.",
          length(filters$features), limits$max_heatmap_features
        )
      ))
      heatmap_frame(app_data, filters$features, rows(), limits)
    })

    output$heat_context <- shiny::renderText({
      h <- heat()
      shiny::validate(shiny::need(h$shown > 0L, "No samples match the class filter."))
      sprintf(
        "%s \u00b7 %d of %d samples shown%s",
        viz_context(filters$classes, length(rows()), app_data$n_samples),
        h$shown, h$total,
        if (isTRUE(h$capped)) " (stratified cap of 50)" else ""
      )
    })

    # P18 B4: building the heatmap ggplot is the one measured heavy chart
    # (~0.9 s). The cache key is the class filter plus the applied feature keys;
    # the frame itself is small, so caching the plot object is enough.
    heat_obj <- shiny::bindCache(
      shiny::reactive({
        h <- heat()
        shiny::validate(shiny::need(h$shown > 0L, "No samples match the class filter."))
        heatmap_ggplot(h)
      }),
      filters$classes,
      filters$features,
      cache = "app"
    )

    output$heatmap <- shiny::renderPlot(heat_obj(), res = 96)

    output$dl_heatmap <- shiny::downloadHandler(
      filename = function() {
        h <- heat()
        chart_png_name(
          "heatmap", filters$classes, length(rows()),
          detail = sprintf("%dfeatures_%dof%d", length(h$features), h$shown, h$total)
        )
      },
      content = function(file) write_chart_png(heat_obj(), file, width = 10, height = 6.5)
    )

    output$annot_note <- shiny::renderUI({
      if (isTRUE(mapping$available)) return(NULL)
      tags$p(
        class = "card-note",
        "The verified map is not applied, so Symbol and Entrez are not shown."
      )
    })

    output$annot_table <- shiny::renderTable({
      feats <- utils::head(filters$features, limits$max_heatmap_features)
      shiny::validate(shiny::need(length(feats) >= 1L, "No feature selected."))
      ann <- feature_annotation(mapping, feats)
      if ("symbol" %in% names(ann)) {
        data.frame(
          Key = ann$feature,
          Symbol = ann$symbol,
          Entrez = ann$entrez,
          stringsAsFactors = FALSE,
          check.names = FALSE
        )
      } else {
        data.frame(
          Key = ann$feature,
          stringsAsFactors = FALSE,
          check.names = FALSE
        )
      }
    }, spacing = "s", bordered = FALSE, striped = FALSE, hover = FALSE)

    # ---- correlation -------------------------------------------------------
    # The correlation tab has its own selection, independent of the Selected
    # features pool: it can use any gene_XX column, up to 10.
    cor_selection <- shiny::reactive(cor_features())

    cor_data <- shiny::reactive({
      feats <- cor_selection()
      shiny::validate(shiny::need(
        length(feats) >= limits$min_correlation,
        "Select at least two features to compute a correlation."
      ))
      idx <- rows()
      shiny::validate(shiny::need(
        length(idx) >= 3L,
        "At least three samples are needed for a correlation. Widen the class filter."
      ))
      feature_correlation(app_data, feats, idx)
    })

    output$cor_context <- shiny::renderText({
      cor <- cor_data()
      sprintf(
        "%s \u00b7 %d feature%s \u00b7 %d samples",
        viz_context(filters$classes, length(rows()), app_data$n_samples),
        length(cor$features), if (length(cor$features) == 1L) "" else "s", cor$n
      )
    })

    output$cor_note <- shiny::renderText({
      cor <- cor_data()
      bits <- character(0)
      if (length(cor$constant)) {
        bits <- c(bits, sprintf(
          "%s is constant in this selection, so its r is undefined (shown as n/a).",
          paste(cor$constant, collapse = ", ")
        ))
      }
      if (!length(bits)) {
        bits <- sprintf("Pearson r over %d samples.", cor$n)
      }
      paste(bits, collapse = " ")
    })

    output$cor_plot <- shiny::renderPlot(
      correlation_ggplot(cor_data()),
      res = 96,
      height = function() max(240, 60 + 34 * length(cor_selection()))
    )

    output$dl_correlation <- shiny::downloadHandler(
      filename = function() {
        cor <- cor_data()
        chart_png_name(
          "correlation", filters$classes, length(rows()),
          detail = sprintf("%dfeatures", length(cor$features))
        )
      },
      content = function(file) {
        cor <- cor_data()
        write_chart_png(
          correlation_ggplot(cor), file, width = 9,
          height = max(7, 4 + 0.5 * length(cor$features))
        )
      }
    )

    # ---- samples table and table-chart linking -----------------------------
    current <- shiny::reactive({
      idx <- rows()
      feats <- filters$features
      df <- data.frame(
        sample_id = app_data$sample_id[idx],
        class = as.character(app_data$labels[idx]),
        check.names = FALSE
      )
      if (!length(feats)) return(df)
      cbind(
        df,
        as.data.frame(ensure_matrix(app_data)[idx, feats, drop = FALSE], check.names = FALSE)
      )
    })

    output$table_caption <- shiny::renderText({
      sprintf(
        "%d of %d samples \u00b7 %d feature%s \u00b7 %s",
        length(rows()), app_data$n_samples,
        length(filters$features), if (length(filters$features) == 1L) "" else "s",
        viz_context(filters$classes, length(rows()), app_data$n_samples)
      )
    })

    output$sample_table <- DT::renderDT({
      table_epoch()
      tbl <- DT::datatable(
        current(),
        rownames = FALSE,
        selection = "single",
        class = "compact stripe",
        options = list(
          pageLength = 10, lengthChange = FALSE, searching = FALSE,
          scrollX = TRUE, dom = "tip", autoWidth = FALSE
        )
      )
      if (length(filters$features)) {
        tbl <- DT::formatRound(tbl, columns = filters$features, digits = 2)
      }
      tint <- grDevices::adjustcolor(unname(CLASS_COLORS), alpha.f = 0.22)
      DT::formatStyle(tbl, "class", backgroundColor = DT::styleEqual(CLASS_LEVELS, tint))
    }, server = TRUE)

    shiny::observeEvent(input$sample_table_rows_selected, {
      selected <- input$sample_table_rows_selected
      if (!length(selected)) {
        highlight(character(0))
        shiny::updateSelectInput(session, "highlight_id", selected = "")
        return()
      }
      df <- current()
      ids <- stats::na.omit(df$sample_id[selected])
      highlight(ids)
      if (length(ids)) shiny::updateSelectInput(session, "highlight_id", selected = ids[1])
    }, ignoreNULL = FALSE)

    output$highlight_text <- shiny::renderText(highlight_note(highlight()))

    # ---- reset / clear -----------------------------------------------------
    shiny::observeEvent(input$remove_all_features, {
      filters$features <- character(0)
      shiny::updateTextInput(session, "features_text", value = "")
      feature_note("No feature selected.")
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$reset, {
      filters$classes <- CLASS_LEVELS
      filters$features <- defaults
      single_feature(defaults[1])
      cor_features(utils::head(defaults, limits$max_correlation))
      highlight(character(0))
      table_epoch(table_epoch() + 1L)
      feature_note(sprintf("%d column(s) applied.", length(defaults)))
      single_note(NULL)
      cor_note(sprintf(
        "%d key(s) applied.", length(utils::head(defaults, limits$max_correlation))
      ))
      key_message(
        "Search one or more keys: a dummy key (gene_1024), an Entrez id (7157) or a symbol (TP53). Separate them with a comma, space or new line."
      )

      shiny::updateCheckboxGroupInput(session, "classes", selected = CLASS_LEVELS)
      shiny::updateTextInput(session, "key_query", value = "")
      shiny::updateTextInput(
        session, "features_text", value = feature_query_text(defaults)
      )
      shiny::updateTextInput(session, "single_text", value = defaults[1])
      shiny::updateTextInput(
        session, "cor_text",
        value = feature_query_text(utils::head(defaults, limits$max_correlation))
      )
      shiny::updateSelectInput(session, "highlight_id", selected = "")
    }, ignoreInit = TRUE)

    # Text outputs are cheap and must be readable the moment a tab is shown.
    # Left at the default (suspendWhenHidden = TRUE), a tab that starts hidden
    # can keep its context line blank until an unrelated input invalidates it.
    # The plots stay suspended: they are the expensive outputs.
    for (out in c(
      "box_context", "compare_context", "compare_note", "compare_scale_note",
      "heat_context", "cor_context", "cor_note", "table_caption",
      "feature_note", "single_note_ui", "cor_apply_note", "highlight_text",
      "key_message", "hit_selection_note"
    )) {
      shiny::outputOptions(output, out, suspendWhenHidden = FALSE)
    }

    # Returned for testServer(): the values the page displays, so a test can
    # prove that captions, charts and the table describe one selection.
    list(
      n_samples = shiny::reactive(length(rows())),
      classes = shiny::reactive(filters$classes),
      features = shiny::reactive(filters$features),
      single = shiny::reactive(single_feature()),
      cor = shiny::reactive(cor_features()),
      compare = compare_features,
      cor = cor_selection,
      context = shiny::reactive(
        viz_context(filters$classes, length(rows()), app_data$n_samples)
      ),
      hot = shiny::reactive(highlight()),
      key_message = shiny::reactive(key_message()),
      heat = heat,
      current = current
    )
  })
}
