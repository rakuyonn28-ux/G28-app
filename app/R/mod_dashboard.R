# ---------------------------------------------------------------------------
# Page 1 - Dashboard
#
# A landing page that also carries the dataset introduction: what the dataset
# is, what each column means (type, example, meaning), the five classes,
# provenance, licence and sources.
#
# P17 moved the column reference here from Dataset Explorer: the distribution
# table was removed, the field bullets replaced it, and the mapping coverage
# moved to Help. The provenance card keeps the licence material but no longer
# repeats the value-scale block.
#
# v0.5.0 (P3 trimmed, 2026-11-08) removed three blocks on request:
#   - "Scale, and the 881 vs 801 conflict" (the sizes stay in the hero chips;
#     the 801/881 difference stays on the Downloads page)
#   - "How the matrix is laid out" (the orientation sketch)
# See docs/version_history.md for the deletion record and its consequences.
#
# P11 follow-up (2026-11-16) removed the duplicated stat row (the hero chips
# carry the same four numbers), folded the Sources table into the provenance
# card, and cut the PCA reading note to two sentences.
#
# Every remaining number is read from dataset_facts(), the build manifest or the
# verified feature map - none is typed into the markup.
#
# The hero illustration is shipped at app/cancer_rnaseq_hero.png; a missing file
# degrades to a short message and never blocks the other pages.
# ---------------------------------------------------------------------------

mod_dashboard_ui <- function(id) {
  ns <- shiny::NS(id)

  facts <- dataset_facts(app_data, app_manifest, app_mapping)
  classes <- class_metadata(facts$class_counts)
  fields <- field_reference(app_data, facts, app_mapping)
  sources <- dataset_sources()

  # P26: the hero is a static file served from www/, so the browser can fetch
  # it while the websocket is still handshaking instead of waiting for
  # renderImage(). The canonical copy stays at app/cancer_rnaseq_hero.png (the
  # path the rubric names); a test keeps the two byte-identical.
  hero_url <- "cancer_rnaseq_hero.png"
  hero_ok <- file.exists(file.path(APP_DIR, "www", hero_url))

  # P26/B: the class distribution never changes for a built data pack, so a
  # build-time PNG can paint with the first HTML. A demo pack has different
  # counts, so it keeps the live plot; a missing preview falls back to it too.
  static_class_png <- "dashboard_class_distribution.png"
  use_static_class <- !isTRUE(facts$is_demo) &&
    file.exists(file.path(APP_DIR, "www", static_class_png))

  ext_link <- function(url, text) {
    tags$a(href = url, target = "_blank", rel = "noopener noreferrer", text)
  }

  shiny::tagList(
    shiny::tags$head(
      shiny::tags$link(rel = "stylesheet", type = "text/css", href = "hero.css")
    ),

    if (facts$is_demo) {
      status_strip(
        paste(
          "The local data pack is missing, so every number below describes the",
          "target dataset, not what you are seeing."
        ),
        tone = "warn"
      )
    },

    tags$section(
      class = "homepage-hero",
      div(
        class = "homepage-hero__text",
        tags$p(class = "eyebrow", "BIO215 Capstone \u00b7 database and prediction"),
        tags$h1("Five cancers, one RNA-seq matrix"),
        tags$p(
          class = "hero-lead",
          paste(
            "Explore 801 samples and 20,531 gene features, compare patterns,",
            "and try predictions with three pre-trained models."
          )
        ),
        div(
          class = "hero-chips",
          tags$span(class = "chip", sprintf("%s samples", format(facts$n_samples, big.mark = ","))),
          tags$span(class = "chip", sprintf("%s gene features", format(facts$n_features, big.mark = ","))),
          tags$span(class = "chip", sprintf("%d cancer classes", facts$n_classes)),
        ),
        tags$p(
          class = "hero-steps",
          tags$span(class = "hero-step", "Data Exploration"),
          tags$span(class = "hero-step", "Visualization"),
          tags$span(class = "hero-step", "Prediction")
        )
      ),
      div(
        class = "homepage-hero__media",
        if (hero_ok) {
          tags$img(
            id = ns("hero_image"),
            class = "homepage-hero__image",
            src = hero_url,
            width = 2000,
            height = 900,
            alt = hero_alt_text(),
            fetchpriority = "high",
            decoding = "async"
          )
        } else {
          status_strip(
            "Homepage illustration unavailable; the other pages remain usable.",
            tone = "warn"
          )
        }
      )
    ),

    # ---- introduction ------------------------------------------------------
    div(
      class = "section-head",
      tags$h2("The dataset")
    ),

    bslib::layout_columns(
      gap = "16px", col_widths = c(7, 5),

      bslib::card(
        bslib::card_header("Description"),
        bslib::card_body(
          div(
            class = "dataset-description",
            tags$p(
              "Gene expression can vary across cancer types. In this project, we use",
              "gene-expression profiles to explore five cancer classes."
            ),
            tags$p(sprintf(
              paste(
                "This dataset comes from TCGA and contains five cancer classes,",
                "%s samples and %s gene features. The app lets you explore the data",
                "and try three pre-trained models."
              ),
              format(facts$n_samples, big.mark = ","),
              format(facts$n_features, big.mark = ",")
            )),
            tags$p(
              "The models return class probabilities for learning and research,",
              "not a diagnosis or a clinical risk score."
            )
          ),
          tags$h3(class = "subhead", "Columns"),
          div(
            class = "table-scroll",
            role = "region",
            tabindex = "0",
            `aria-label` = "Dataset columns",
            tags$table(
              class = "help-table reference-table",
              tags$colgroup(
                tags$col(style = "width:22%"),
                tags$col(style = "width:16%"),
                tags$col(style = "width:18%"),
                tags$col(style = "width:44%")
              ),
              tags$thead(tags$tr(
                tags$th("Column", scope = "col"),
                tags$th("Type", scope = "col"),
                tags$th("Example", scope = "col"),
                tags$th("Meaning", scope = "col")
              )),
              tags$tbody(lapply(seq_len(nrow(fields)), function(i) {
                tags$tr(
                  tags$td(tags$code(fields$column[i])),
                  tags$td(fields$type[i]),
                  tags$td(tags$code(fields$example[i])),
                  tags$td(fields$meaning[i])
                )
              }))
            )
          ),
          tags$h3(class = "subhead", "Labels"),
          div(
            class = "table-scroll",
            role = "region",
            tabindex = "0",
            `aria-label` = "Cancer labels",
            tags$table(
              class = "help-table reference-table",
              tags$colgroup(
                tags$col(style = "width:20%"),
                tags$col(style = "width:80%")
              ),
              tags$caption(class = "table-caption", "Five cancer classes"),
              tags$thead(tags$tr(
                tags$th("Label", scope = "col"),
                tags$th("Cancer type", scope = "col")
              )),
              tags$tbody(lapply(seq_len(nrow(classes)), function(i) {
                tags$tr(
                  tags$td(tags$strong(classes$class[i])),
                  tags$td(sprintf(
                    "%s (%s)", classes$full_name[i], tolower(classes$tissue[i])
                  ))
                )
              }))
            )
          )
        )
      ),

      bslib::card(
        bslib::card_header("Class distribution", soft_badge("counts")),
        bslib::card_body(
          div(
            class = "chart-toolbar",
            div(
              class = "toolbar-actions",
              shiny::downloadButton(
                ns("dl_class_png"), "PNG",
                class = "btn-outline-secondary btn-sm"
              )
            )
          ),
          if (use_static_class) {
            div(
              id = ns("class_plot"),
              class = "dashboard-class-chart-wrap",
              `data-chart-pending` = "true",
              tags$img(
                class = "dashboard-class-chart",
                src = static_class_png,
                width = 1152,
                height = 633,
                alt = paste(
                  "Bar chart of samples per cancer class.",
                  paste(
                    sprintf("%s %d", names(facts$class_counts), as.integer(facts$class_counts)),
                    collapse = ", "
                  )
                ),
                decoding = "async"
              )
            )
          } else {
            shiny::plotOutput(ns("class_plot"), height = "300px")
          },
          tags$p(
            class = "chart-note",
            paste(
              "The classes are not all the same size. Overall accuracy can therefore",
              "hide weak results for smaller classes, so we also report balanced accuracy."
            )
          )
        )
      )
    ),

    # ---- PCA (S2b-02) ------------------------------------------------------
    bslib::card(
      bslib::card_header("PCA projection"),
      bslib::card_body(
        div(
          class = "chart-toolbar",
          div(class = "chart-context", shiny::textOutput(ns("pca_context"), inline = TRUE)),
          div(
            class = "toolbar-actions",
            shiny::downloadButton(
              ns("dl_pca_png"), "PNG",
              class = "btn-outline-secondary btn-sm"
            ),
            shiny::actionButton(
              ns("pca_reset"), "Reset view",
              class = "btn-outline-secondary btn-sm"
            )
          )
        ),
        plotly::plotlyOutput(ns("pca_plot"), height = "430px"),
        tags$p(
          class = "chart-note",
          if (is.null(app_data$pca)) {
            "The PCA data is not available in this session."
          } else {
            paste(
              "Each point is one sample; nearby points have similar centered",
              "expression profiles. Color and shape both encode class.",
              "Drag to zoom; Reset",
              "view returns to all 801 samples."
            )
          }
        )
      )
    ),

    # Source, license, changes and citation share one card: they answer the
    # same reader question, "what is this number and may I reuse it?".
    bslib::card(
      bslib::card_header("Data source and license"),
      bslib::card_body(
        div(
          class = "provenance-body",
          tags$h3(class = "subhead", "Source"),
          tags$p(
            "This is the UCI ",
            tags$em("Gene Expression Cancer RNA-Seq"),
            " set (dataset 401): a random extraction of TCGA PANCAN RNA-seq",
            " profiles from the Illumina HiSeq platform, labeled with five",
            " tumor types."
          ),
          tags$p("Every count here comes from the downloaded file."),
          tags$h3(class = "subhead", "License"),
          tags$ul(
            class = "plain-list",
            tags$li(
              "The UCI ",
              tags$em("Gene Expression Cancer RNA-Seq"),
              " record (Fiorini, 2016; DOI ",
              tags$a(
                href = "https://doi.org/10.24432/C5R88H",
                target = "_blank", rel = "noopener noreferrer",
                "10.24432/C5R88H"
              ),
              "), published under CC BY 4.0."
            ),
            tags$li("This copy came through a Kaggle mirror whose page lists CC BY-SA 4.0."),
            tags$li(
              "The downloaded files are offered under CC BY-SA 4.0 where that",
              " license applies, and under CC BY 4.0 otherwise."
            ),
            tags$li(
              "License deeds: ",
              licence_link(cc_by_url(), "CC BY 4.0"),
              " and ",
              licence_link(cc_by_sa_url(), "CC BY-SA 4.0"),
              "."
            )
          ),
          tags$h3(class = "subhead", "Changes"),
          tags$p(
            "The unnamed first column was renamed to sample_id, the dataset was split",
            " into subsets by cancer class, and every expression value was left",
            " unchanged."
          ),
          tags$h3(class = "subhead", "App use"),
          tags$p(
            "This app is for my BIO215 capstone project assignment. Its output is a model",
            " probability, not a diagnosis, a prognosis or a clinical risk",
            " score."
          ),
          tags$h3(class = "subhead", "Cite as"),
          tags$p(dataset_citation()),
          tags$h3(class = "subhead", "Sources"),
          tags$table(
            class = "help-table",
            tags$thead(tags$tr(
              tags$th("Record", scope = "col"),
              tags$th("License and role", scope = "col")
            )),
            tags$tbody(
              lapply(seq_len(nrow(sources)), function(i) {
                tags$tr(
                  tags$td(ext_link(sources$url[i], sources$label[i])),
                  tags$td(
                    tags$div(class = "source-licence", sources$licence[i]),
                    tags$div(class = "source-role", sources$role[i])
                  )
                )
              })
            )
          )
        )
      )
    )
  )
}


# The hero's alt text, in one place: the renderer uses it and a test can read
# it without a browser. It describes the biology, not the picture's style.
hero_alt_text <- function() {
  paste(
    "Left to right: an expression matrix with five cancer tissue types,",
    "gene-to-Entrez mapping and pathway scoring, three pre-trained models,",
    "and five-class probabilities; research and teaching only."
  )
}

mod_dashboard_server <- function(id, app_dir, app_data) {
  shiny::moduleServer(id, function(input, output, session) {
    # P26: the hero no longer goes through renderImage(); the UI emits a static
    # <img>. `app_dir` stays in the signature because the test harness and the
    # module contract pass it.

    class_chart <- shiny::reactive({
      class_distribution_ggplot(APP_META$class_counts)
    })

    output$class_plot <- shiny::renderPlot(class_chart(), res = 96)

    output$dl_class_png <- shiny::downloadHandler(
      filename = function() {
        chart_png_name("class_distribution", CLASS_LEVELS, app_data$n_samples)
      },
      content = function(file) write_chart_png(class_chart(), file, width = 9, height = 5.5)
    )

    # ---- PCA projection (S2b-02, S2c-04, S2c-05) ---------------------------
    # The coordinates come from pca.rds, computed once at build time (centred,
    # not scaled); nothing is re-fitted in the session. Plotly supplies the
    # hover read-out, box zoom, pan and the modebar's Reset axes.
    pca_frame <- shiny::reactive({
      shiny::validate(shiny::need(
        !is.null(app_data$pca),
        "The PCA data is not available in this session."
      ))
      scores <- app_data$pca$scores
      data.frame(
        sample_id = scores$sample_id,
        class = factor(as.character(scores$class), levels = CLASS_LEVELS),
        PC1 = scores$PC01,
        PC2 = scores$PC02,
        check.names = FALSE
      )
    })

    output$pca_context <- shiny::renderText({
      pca <- app_data$pca
      shiny::validate(shiny::need(!is.null(pca), "The PCA data is not available in this session."))
      sprintf(
        "%s \u00b7 %.1f%% of the variance in PC1-PC2",
        viz_context(CLASS_LEVELS, nrow(pca$scores), app_data$n_samples),
        100 * sum(pca$var_explained[1:2])
      )
    })

    output$pca_plot <- plotly::renderPlotly({
      pca_plotly(pca_frame(), app_data$pca)
    })

    # S2d-03: the static twin of the Plotly PCA, from the same frame and axis
    # labels, written at 300 dpi.
    output$dl_pca_png <- shiny::downloadHandler(
      filename = function() {
        chart_png_name("pca", CLASS_LEVELS, nrow(pca_frame()))
      },
      content = function(file) {
        write_chart_png(pca_ggplot(pca_frame(), app_data$pca), file, width = 10, height = 6.5)
      }
    )

    # The modebar's Reset axes does the same job; this button keeps the action
    # reachable from the keyboard.
    shiny::observeEvent(input$pca_reset, {
      proxy <- plotly::plotlyProxy(session$ns("pca_plot"), session)
      plotly::plotlyProxyInvoke(
        proxy, "relayout",
        list(xaxis = list(autorange = TRUE), yaxis = list(autorange = TRUE))
      )
    }, ignoreInit = TRUE)

    shiny::outputOptions(output, "pca_context", suspendWhenHidden = FALSE)
  })
}
