# ---------------------------------------------------------------------------
# BIO215 Cancer RNA-seq - Shiny entry point
#
# Seven top-level pages: Dashboard, Dataset Explorer, Feature Explorer,
# Downloads, Prediction, Models Info, Help. Help became its own page in
# P17 (it was a sub-tab of Models Info); the total view count is unchanged.
# Run from the project root with shiny::runApp("app"), or open app.R in RStudio
# and press Run App.
#
# P11 (v0.14.0): the navbar carries only the product name (the BIO215 mark was
# removed; the course is still named in the hero eyebrow, the footer and the
# window title), and every page is wrapped by app_page() with its own skip
# link and role="main" landmark.
# ---------------------------------------------------------------------------

# Shiny auto-sources R/*.R and global.R when it loads an app directory; a plain
# source("app.R") does not, so source global.R only when it has not run yet.
if (!exists("APP_META", inherits = FALSE)) {
  source("global.R", local = TRUE)
}

app_ui <- function(selected_page = "dashboard") {
  bslib::page_navbar(
    id = "page",
    selected = selected_page,
    title = shiny::tags$span(
    class = "navbar-brand-text",
    # The skip link is the first focusable element on the page: it lives in the
    # navbar brand, before the navigation links, and moves focus to the visible
    # role="main" landmark (P11, S4d-04).
    shiny::tags$a(
      id = "skip-link",
      class = "skip-link",
      href = "#",
      `data-skip-link` = "true",
      "Skip to main content"
    ),
    "Cancer RNA-seq"
  ),
  window_title = "BIO215 \u00b7 Cancer RNA-seq",
  lang = "en",
  theme = app_theme(),
  fillable = FALSE,
  navbar_options = bslib::navbar_options(
    bg = "#FFFFFF",
    underline = FALSE
  ),
  header = shiny::tagList(
    # P24 first-load placeholder: the HTML arrives before the websocket
    # handshake on a cold instance, and the page used to sit blank for that
    # window. The overlay is removed on shiny:connected/ready, or relabelled if
    # the handshake takes unusually long.
    shiny::tags$div(
      id = "app-boot",
      class = "app-boot",
      role = "status",
      `aria-live` = "polite",
      shiny::tags$div(class = "app-boot__spinner", `aria-hidden` = "true"),
      shiny::tags$p(
        class = "app-boot__title",
        "Starting the app"
      ),
      shiny::tags$p(
        class = "app-boot__note",
        "The first visit after a quiet period can take about 15 seconds."
      )
    ),
    shiny::tags$head(
      shiny::tags$link(rel = "stylesheet", type = "text/css", href = "theme.css"),
      # P26: first-paint placeholders and the Plotly tab-re-entry resize.
      shiny::tags$script(src = "ui.js", defer = NA),
      # P26: the hero is a static asset now; preload it so the request starts
      # with the HTML rather than after the websocket handshake. Only the
      # Dashboard shows it.
      if (identical(selected_page, "dashboard")) {
        shiny::tags$link(
          rel = "preload", as = "image", href = "cancer_rnaseq_hero.png",
          fetchpriority = "high"
        )
      },
      # No favicon asset ships with the app (owner request, 2026-11-19); the
      # empty data: icon stops the browser asking for /favicon.ico and logging a
      # failed request.
      shiny::tags$link(rel = "icon", href = "data:,"),
      shiny::tags$meta(
        name = "description",
        content = paste(
          "Cancer is a disease of altered gene expression. The expression level",
          "across genes may carry the signal, especially for where the cancer",
          "originates.",
          "This database stores a five-class TCGA cancer RNA-seq dataset",
          "(801 samples, 20,531 genes) and provides the function of predicting",
          "new samples with three pre-trained classifiers, as well as multiple",
          "visualization tools.",
          "The prediction output is the class probability, not a diagnosis or a",
          "risk score."
        )
      )
    ),
    # P24: hide the first-load overlay once Shiny owns the page. The 90 s
    # fallback only changes the sentence; it never hides a page that has not
    # connected, so a failed start stays visible instead of looking blank.
    shiny::tags$script(shiny::HTML(
      "(function () {
         function hideBoot() {
           var boot = document.getElementById('app-boot');
           if (boot) boot.classList.add('app-boot--hidden');
         }
         function ready() {
           try {
             return !!(window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected &&
                       Shiny.shinyapp.isConnected());
           } catch (e) { return false; }
         }
         // Shiny fires shiny:connected/shiny:ready as jQuery events, so a native
         // addEventListener never sees them. jQuery is loaded before this script.
         if (window.jQuery) {
           jQuery(document).on('shiny:connected', hideBoot);
           jQuery(document).on('shiny:ready', hideBoot);
         }
         // A poll is the fallback when the event fired before this script ran.
         var tries = 0;
         var timer = window.setInterval(function () {
           if (ready()) { hideBoot(); window.clearInterval(timer); }
           if (++tries > 240) window.clearInterval(timer);
         }, 500);
         window.setTimeout(function () {
           var note = document.querySelector('#app-boot .app-boot__note');
           if (note) note.textContent = 'Still starting; a cold instance can take up to a minute.';
         }, 90000);
       })();"
    )),
    # One delegated handler moves focus to whichever page landmark is visible.
    shiny::tags$script(shiny::HTML(
      "document.addEventListener('click', function (event) {
         var link = event.target.closest ? event.target.closest('.skip-link') : null;
         if (!link) return;
         event.preventDefault();
         var mains = document.querySelectorAll('[role=\"main\"]');
         for (var i = 0; i < mains.length; i++) {
           if (mains[i].offsetParent !== null) {
             mains[i].focus();
             mains[i].scrollIntoView();
             break;
           }
         }
       });"
    )),
    # Progressive enhancement: Enter in a feature-key input clicks that input's
    # own Apply button. The button is a real focusable control, so this is not
    # the only way to submit. isComposing protects Chinese IME candidate Enter.
    shiny::tags$script(shiny::HTML(
      "document.addEventListener('keydown', function (event) {
         if (event.key !== 'Enter' || event.isComposing || event.shiftKey) return;
         var wrap = event.target.closest ? event.target.closest('.feature-input') : null;
         if (!wrap) return;
         var button = wrap.querySelector('.feature-apply');
         if (!button) return;
         event.preventDefault();
         button.click();
       });"
    )),
    # Shiny's textInput() does not accept aria-describedby through ...; set it
    # from the bullet list's id once the controls exist.
    shiny::tags$script(shiny::HTML(
      "function linkFeatureHints() {
         document.querySelectorAll('.feature-input').forEach(function (wrap) {
           var input = wrap.querySelector('input[type=\"text\"]');
           var hints = wrap.querySelector('.input-hints');
           if (input && hints && hints.id) input.setAttribute('aria-describedby', hints.id);
         });
       }
       document.addEventListener('DOMContentLoaded', linkFeatureHints);
       document.addEventListener('shiny:connected', linkFeatureHints);"
    ))
  ),

  bslib::nav_panel(
    "Dashboard",
    value = "dashboard",
    icon = shiny::icon("house"),
    app_page("dashboard", mod_dashboard_ui("dashboard"))
  ),
  bslib::nav_panel(
    "Dataset Explorer",
    value = "dataset",
    icon = shiny::icon("table"),
    app_page("dataset", mod_dataset_ui("dataset"))
  ),
  bslib::nav_panel(
    "Feature Explorer",
    value = "feature",
    icon = shiny::icon("chart-column"),
    app_page("feature", mod_feature_ui("feature"))
  ),
  bslib::nav_panel(
    "Downloads",
    value = "downloads",
    icon = shiny::icon("download"),
    app_page("downloads", mod_downloads_ui("downloads"))
  ),
  bslib::nav_panel(
    "Prediction",
    value = "prediction",
    icon = shiny::icon("wand-magic-sparkles"),
    app_page("prediction", mod_prediction_ui("prediction"))
  ),
  bslib::nav_panel(
    "Models Info",
    value = "models",
    icon = shiny::icon("book-open"),
    app_page("models", mod_models_ui("models", panel = app_panel, pathway = app_pathway, main = app_main))
  ),
  bslib::nav_panel(
    "Help",
    value = "help",
    icon = shiny::icon("circle-question"),
    app_page("help", mod_help_ui("help"))
  ),

  footer = app_footer()
  )
}

# Kept as an object for the browser-free tests; the app itself builds the UI
# from the request so a view link can open on the page it names.
ui <- app_ui()

server <- function(input, output, session) {
  initial <- parse_view_state(shiny::isolate(session$clientData$url_search))
  mod_dashboard_server("dashboard", app_dir = APP_DIR, app_data = app_data)
  dataset_state <- mod_dataset_server(
    "dataset",
    app_data = app_data,
    initial = initial$dataset
  )
  feature_state <- mod_feature_server(
    "feature",
    app_data = app_data,
    mapping = app_mapping,
    initial = initial$feature
  )
  mod_downloads_server(
    "downloads",
    manifest = app_manifest
  )
  mod_prediction_server(
    "prediction",
    app_data = app_data,
    panel = app_panel,
    mapping = app_mapping,
    pathway = app_pathway,
    main = app_main
  )

  # P18 B2: keep the URL in step with the read-only browse state. Uploads,
  # results and action buttons are not inputs of this expression, so a shared
  # link never carries them.
  shiny::observe({
    page <- if (is.null(input$page)) "dashboard" else input$page
    query <- view_query_string(
      page = page,
      ds_classes = dataset_state$classes(),
      ds_query = dataset_state$query(),
      ds_features = dataset_state$features(),
      ft_classes = feature_state$classes(),
      ft_features = feature_state$features(),
      ft_single = feature_state$single(),
      ft_cor = feature_state$cor()
    )
    shiny::updateQueryString(query, mode = "replace")
  })
}

# The request-aware wrapper is what writes the page from a view link.
shinyApp(function(request) {
  state <- parse_view_state(request$QUERY_STRING)
  page <- if (is.null(state$page)) "dashboard" else state$page
  app_ui(page)
}, server)
