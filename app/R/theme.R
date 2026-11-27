# ---------------------------------------------------------------------------
# bslib theme + small layout helpers shared by every page.
# Colours come from R/palette.R; spacing/typography tokens live in
# www/theme.css. Nothing here writes a hex value that also exists in the CSS.
#
# P11 (v0.14.0) adds the accessibility shell:
#   - one skip link per page (only the active page's is focusable),
#   - a role="main" target with tabindex="-1" so the skip link really moves
#     keyboard focus,
#   - status strips that announce themselves (role="status", aria-live),
#   - a footer that carries the dataset name, the boundary statement and the
#     licence links; the release version and date are not rendered (P23).
# ---------------------------------------------------------------------------

app_theme <- function() {
  bslib::bs_theme(
    version = 5,
    primary = ACCENT_STRONG,
    bg = "#FAFBFC",
    fg = INK,
    "border-radius" = "8px",
    "border-radius-sm" = "6px",
    "card-border-radius" = "8px",
    "card-box-shadow" = "none",
    "btn-border-radius" = "6px",
    "btn-border-radius-sm" = "6px",
    "enable-shadows" = FALSE,
    "input-btn-focus-box-shadow" = "none",
    "body-color" = INK,
    "link-color" = "#1F5F8B",
    "nav-link-color" = "#3C4A57",
    "nav-link-hover-color" = ACCENT
  )
}

# A licence deed link. One helper so every copy of the CC URL is identical.
licence_link <- function(url, text = url) {
  tags$a(href = url, target = "_blank", rel = "noopener noreferrer", text)
}

cc_by_url <- function() "https://creativecommons.org/licenses/by/4.0/"
cc_by_sa_url <- function() "https://creativecommons.org/licenses/by-sa/4.0/"

# Every top-level page sits in one page shell with the P10 startup banner and a
# role="main" landmark. `page_id` is the module id, so each page has a unique
# target. The one skip link lives in the navbar (app.R) and focuses whichever
# landmark is visible; it cannot be emitted here, because a per-page link would
# sit after the navigation links in tab order.
app_page <- function(page_id, ...) {
  main_id <- paste0(page_id, "-main")
  div(
    class = "page-shell",
    div(
      id = main_id,
      class = "page-main",
      role = "main",
      tabindex = "-1",
      startup_banner(),
      ...
    )
  )
}

# One h1 per page, an optional one-line subtitle, and an optional aside slot.
page_head <- function(title, subtitle = NULL, aside = NULL) {
  div(
    class = "page-head",
    div(
      class = "page-head__main",
      tags$h1(title),
      if (!is.null(subtitle)) tags$p(class = "page-head__sub", subtitle)
    ),
    if (!is.null(aside)) div(class = "page-head__aside", aside)
  )
}

# Badge used wherever synthetic placeholder data is on screen.
demo_badge <- function(label = "demo data") {
  tags$span(class = "badge-demo", label)
}

# Neutral badge for an artefact that is loaded and verified (data pack, bundle).
soft_badge <- function(label) {
  tags$span(class = "badge-soft", label)
}

# Flat inline status strip: one sentence + optional tone. role="status" makes a
# screen reader announce a change (S4d-03); the tone classes carry the colour.
status_strip <- function(text, tone = c("info", "warn", "ok")) {
  tone <- match.arg(tone)
  div(
    class = paste("status-strip", paste0("status-strip--", tone)),
    role = "status",
    `aria-live` = "polite",
    text
  )
}

# Small key/value list used by the dashboard status card and the model cards.
kv_list <- function(items) {
  tags$dl(
    class = "kv-list",
    lapply(names(items), function(k) {
      tagList(
        tags$dt(k),
        tags$dd(items[[k]])
      )
    })
  )
}

# A collapsed block: the P11 pattern for content that must stay available but
# should not take visual weight on first sight (column reference, sample table,
# runtime files, performance record).
app_details <- function(summary, ..., class = NULL, id = NULL, open = FALSE) {
  tags$details(
    id = id,
    class = paste(c("app-details", class), collapse = " "),
    open = if (isTRUE(open)) "" else NULL,
    tags$summary(summary, class = "app-details__summary"),
    div(class = "app-details__body", ...)
  )
}

app_footer <- function() {
  div(
    class = "app-footer",
    div(
      class = "app-footer__row",
      tags$span(
        "BIO215 Capstone \u00b7 ",
        APP_META$dataset_name
      )
    ),
    tags$p(
      class = "app-footer__note",
      "Model output is a class probability, not a diagnosis, prognosis or clinical risk score."
    ),
    tags$p(
      class = "app-footer__licence",
      "Data license: CC BY 4.0 (UCI 401, ",
      licence_link(cc_by_url(), "creativecommons.org/licenses/by/4.0"),
      ") \u00b7 CC BY-SA 4.0 (Kaggle mirror, ",
      licence_link(cc_by_sa_url(), "creativecommons.org/licenses/by-sa/4.0"),
      ")."
    )
  )
}
