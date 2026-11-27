# ---------------------------------------------------------------------------
# Page 2 - Dataset Explorer
#
# P2: a server-side table over the real matrix. Three controls decide what the
# table, the status line and the filtered download contain: the cancer classes,
# a literal sample-id search, and up to 20 feature columns chosen from all
# 20,531. One predicate (filter_sample_rows) feeds all of them, so the caption,
# the rows on screen and the exported CSV cannot disagree.
#
# P17: the page-length menu is the reader's choice (11 / 25 / 50 / 100 / all
# 801); the Column reference moved to Dashboard (fields) and Help (mapping).
#
# The filter values live in a server-side `filters` object instead of being read
# straight off the inputs: Reset then restores the defaults in one place, and
# the behaviour is testable (testServer cannot simulate the browser's round trip
# after an update*() call).
# ---------------------------------------------------------------------------

# Limits in one place: the UI options, the DT page size and the render guard all
# read this list. A function, not a top-level constant: Shiny may source R/*.R
# before global.R, so no file may depend on another file's data.
dataset_limits <- function() {
  list(
    max_features = 20L,
    default_features = 5L,
    max_rows = 801L,
    page_rows = 11L,
    # The menu must contain the default page length, or DataTables shows a
    # value that is not in its own list. 801 is the shipped row count and is
    # the same ceiling check_selection_limits() enforces.
    page_choices = c(11L, 25L, 50L, 100L, 801L)
  )
}

# Shown inside the table when no sample matches. Plain text: DT inserts the
# language string as text, and the cell is styled by .dataTables_empty in
# www/theme.css.
dataset_empty_message <- function() {
  paste(
    "No samples match these filters.",
    "Clear the sample ID search, tick a class, or press Reset filters."
  )
}

# Human phrase for the status line: none, one, several or all classes.
class_phrase <- function(classes, all = CLASS_LEVELS) {
  classes <- as.character(classes)
  if (length(classes) == 0L) return("no cancer class selected")
  if (length(classes) == 1L) return(paste0("class ", classes))
  if (length(classes) == length(all) && all(classes %in% all)) {
    return(sprintf("all %d classes", length(all)))
  }
  sprintf("%d classes: %s", length(classes), paste(classes, collapse = ", "))
}

mod_dataset_ui <- function(id) {
  ns <- shiny::NS(id)
  limits <- dataset_limits()
  ui_defaults <- default_features(app_data, k = limits$default_features)

  shiny::tagList(
    page_head(
      "Dataset Explorer",
      paste(
        "Choose cancer classes, find samples by ID, and select up to 20 gene",
        "features to view or download."
      ),
      aside = if (isTRUE(app_data$is_demo)) demo_badge() else NULL
    ),
    shiny::uiOutput(ns("data_status")),

    bslib::layout_columns(
      gap = "16px", col_widths = c(3, 9),
      bslib::card(
        bslib::card_header("Filters"),
        shiny::checkboxGroupInput(
          ns("classes"),
          "Cancer class",
          choices = CLASS_LEVELS,
          selected = CLASS_LEVELS
        ),
        div(
          class = "feature-input",
          shiny::textInput(
            ns("sample_query"),
            "Sample ID",
            placeholder = "sample_12, 3, 100-105"
          ),
          input_hints(
            ns("sample_hints"),
            "Enter sample_12 or 12 to find the same sample. Matches are exact.",
            "Separate IDs with commas or semicolons. Use 1-100 or 1~100 to select a range.",
            "sample_0 is the first row."
          ),
          status_strip(
            shiny::textOutput(ns("query_note"), inline = TRUE),
            tone = "info"
          )
        ),
        div(
          class = "feature-input",
          gene_key_input(
            ns("features_text"),
            sprintf("Gene columns (max %d)", limits$max_features),
            value = feature_query_text(ui_defaults),
            placeholder = "gene_12, gene_40, 1024",
            candidates = gene_key_candidates(
              app_data, selected = ui_defaults, panel = app_panel
            )
          ),
          input_hints(
            ns("features_hints"),
            "Separate genes with commas: gene_12, gene_40.",
            "gene_12 and 12 mean the same column; a bare number is not an Entrez id.",
            sprintf("Up to %d columns; the order you type is kept.", limits$max_features),
            "Use Find a feature on Feature Explorer for a symbol or Entrez id."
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
            ns("reset"),
            "Reset filters",
            class = "btn-outline-secondary btn-sm"
          )
        ),
        tags$p(
          class = "card-note",
          paste(
            "All", format(app_data$n_features, big.mark = ","),
            "columns are searchable; ",
            "Values keep the source scale."
          )
        )
      ),

      bslib::card(
        bslib::card_header("Samples"),
        div(
          class = "panel-toolbar",
          div(
            class = "table-caption",
            shiny::textOutput(ns("table_caption"), inline = TRUE)
          ),
          div(
            class = "toolbar-actions",
            shiny::downloadButton(
              ns("download_filtered"),
              "Download selection (CSV)",
              class = "btn-sm btn-outline-secondary"
            )
          )
        ),
        div(
          class = "dataset-table",
          div(class = "table-scroll table-scroll--dt", DT::DTOutput(ns("table")))
        )
      )
    )
  )
}

mod_dataset_server <- function(id, app_data, initial = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    limits <- dataset_limits()
    defaults <- default_features(app_data, k = limits$default_features)

    # Authoritative filter state. The inputs are controls; this is what every
    # output reads, so Reset cannot leave the table and the controls disagreeing.
    # P18 B2: a view link seeds the filters from the parsed URL.
    initial <- initial %||% list()
    init_classes <- if (is.null(initial$classes)) {
      CLASS_LEVELS
    } else {
      intersect(as.character(initial$classes), CLASS_LEVELS)
    }
    init_query <- if (is.null(initial$query)) "" else as.character(initial$query)
    init_features <- defaults
    if (length(initial$features)) {
      parsed <- parse_feature_query(
        paste(initial$features, collapse = ", "),
        app_data$feature_names,
        limits$max_features
      )
      if (!isTRUE(parsed$overflow) && length(parsed$features)) {
        init_features <- parsed$features
      }
    }
    filters <- shiny::reactiveValues(
      classes  = init_classes,
      query    = init_query,
      features = init_features
    )
    feature_note <- shiny::reactiveVal(
      sprintf("%d column(s) applied.", length(init_features))
    )

    # A control that has not reported yet arrives as NULL. This flag keeps the
    # start-up value while "uncheck everything" really does empty the table.
    seen <- shiny::reactiveValues(classes = FALSE)

    # Reflect a view link in the controls once the session is flushed. Classes
    # and the sample query have observers; the feature keys are seeded above.
    if (!is.null(initial$classes) || !is.null(initial$query) || length(initial$features)) {
      session$onFlushed(function() {
        shiny::updateCheckboxGroupInput(session, "classes", selected = init_classes)
        shiny::updateTextInput(session, "sample_query", value = init_query)
        shiny::updateTextInput(
          session, "features_text", value = feature_query_text(init_features)
        )
      }, once = TRUE)
    }

    # Bumped by Reset so the table widget is rebuilt and paging returns to page
    # 1 even when the filters already held their default values.
    table_epoch <- shiny::reactiveVal(0L)

    shiny::observeEvent(input$classes, {
      if (is.null(input$classes) && !seen$classes) return()
      seen$classes <- TRUE
      filters$classes <- if (is.null(input$classes)) {
        character(0)
      } else {
        as.character(input$classes)
      }
    }, ignoreNULL = FALSE)

    shiny::observeEvent(input$features_apply, {
      parsed <- parse_feature_query(
        input$features_text, app_data$feature_names, limits$max_features
      )
      if (parsed$overflow) {
        feature_note(sprintf(
          "%d keys; at most %d. Remove %d and apply again.",
          length(parsed$features), limits$max_features,
          length(parsed$features) - limits$max_features
        ))
        return()
      }
      if (!length(parsed$features)) {
        feature_note("At least one feature column is required.")
        return()
      }
      filters$features <- parsed$features
      # Keep typos visible: only canonicalise the input when every key matched.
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

    shiny::observeEvent(input$sample_query, {
      filters$query <- if (is.null(input$sample_query)) "" else as.character(input$sample_query)
    }, ignoreNULL = TRUE)

    parsed_query <- shiny::reactive(
      parse_sample_query(filters$query, app_data$sample_id)
    )

    rows <- shiny::reactive(
      filter_sample_rows(app_data, filters$classes, filters$query)
    )

    output$feature_chips <- shiny::renderUI(feature_chips(filters$features))
    output$feature_note <- shiny::renderText(feature_note())
    output$query_note <- shiny::renderText({
      parsed <- parsed_query()
      if (isTRUE(parsed$empty)) return("No sample ID filter; all rows in the selected classes.")
      n <- length(rows())
      bits <- sprintf("%d sample%s match.", n, if (n == 1L) "" else "s")
      if (length(parsed$invalid)) {
        bits <- paste(bits, sprintf(
          "Not a sample ID: %s. Use sample_12, 12, or 1-100.",
          paste(utils::head(parsed$invalid, 3), collapse = ", ")
        ))
      }
      if (length(parsed$unknown)) {
        bits <- paste(bits, sprintf(
          "Not in the dataset: %s.",
          paste(utils::head(parsed$unknown, 3), collapse = ", ")
        ))
      }
      bits
    })

    # What the table and the download both contain: the keys, the label and one
    # column per selected feature, in the order the user chose them.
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

    caption_text <- shiny::reactive({
      sprintf(
        "%d of %d samples \u00b7 %d of %s features \u00b7 %s",
        length(rows()), app_data$n_samples,
        length(filters$features), format(app_data$n_features, big.mark = ","),
        class_phrase(filters$classes)
      )
    })

    # v0.14.0 (P11): the long "real data pack" strip is gone - the page-head
    # badge, the table caption and the Column reference already carry the same
    # facts. The demo warning stays, because a synthetic matrix must be labelled
    # on the page itself.
    output$data_status <- shiny::renderUI({
      if (isTRUE(app_data$is_demo)) {
        return(status_strip(
          paste0(
            "Demo matrix in use: ",
            app_data$n_samples, " synthetic samples \u00d7 ",
            app_data$n_features, " synthetic features. The local data pack is missing."
          ),
          tone = "warn"
        ))
      }
      NULL
    })

    output$table_caption <- shiny::renderText(caption_text())

    output$table <- DT::renderDT({
      # Guard first: an oversized selection is refused with a message instead of
      # being sent to the browser or silently trimmed.
      guard <- check_selection_limits(length(rows()), length(filters$features), limits)
      shiny::validate(shiny::need(
        guard$ok,
        paste(c("This selection is too large to render.", guard$problems), collapse = " ")
      ))
      table_epoch()

      tbl <- DT::datatable(
        current(),
        rownames = FALSE,
        class = "compact stripe",
        options = list(
          pageLength = limits$page_rows,
          lengthChange = TRUE,
          lengthMenu = list(limits$page_choices, c("11", "25", "50", "100", "All")),
          scrollX = TRUE,
          searching = FALSE,
          # "l" puts the page-length menu on screen; without it lengthChange
          # has no visible control.
          dom = "ltip",
          autoWidth = FALSE,
          language = list(emptyTable = dataset_empty_message())
        )
      )
      if (length(filters$features)) {
        tbl <- DT::formatRound(tbl, columns = filters$features, digits = 2)
      }

      tint <- grDevices::adjustcolor(unname(CLASS_COLORS), alpha.f = 0.22)
      DT::formatStyle(
        tbl, "class",
        backgroundColor = DT::styleEqual(CLASS_LEVELS, tint)
      )
    }, server = TRUE)

    shiny::observeEvent(input$reset, {
      filters$classes  <- CLASS_LEVELS
      filters$query    <- ""
      filters$features <- defaults
      table_epoch(table_epoch() + 1L)

      # Keep the controls in step with the restored state.
      shiny::updateCheckboxGroupInput(session, "classes", selected = CLASS_LEVELS)
      shiny::updateTextInput(session, "sample_query", value = "")
      shiny::updateTextInput(
        session, "features_text", value = feature_query_text(defaults)
      )
      feature_note(sprintf("%d column(s) applied.", length(defaults)))
    }, ignoreInit = TRUE)

    selection_name <- shiny::reactive({
      filtered_csv_name(filters$classes, length(rows()), length(filters$features))
    })

    output$download_filtered <- shiny::downloadHandler(
      filename = function() selection_name(),
      content = function(file) csv_writer(current(), file)
    )

    # Returned for testServer(): the same values the page displays, so a test
    # can prove that caption, table rows and export describe one selection.
    list(
      n_samples = shiny::reactive(length(rows())),
      n_features = shiny::reactive(length(filters$features)),
      classes = shiny::reactive(filters$classes),
      query = shiny::reactive(filters$query),
      features = shiny::reactive(filters$features),
      current = current,
      caption = shiny::reactive(caption_text()),
      table_epoch = shiny::reactive(table_epoch())
    )
  })
}
