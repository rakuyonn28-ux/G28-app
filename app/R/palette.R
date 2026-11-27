# ---------------------------------------------------------------------------
# Single source of truth for colours and the shared ggplot theme.
# UI chrome colours live in www/theme.css; nothing else may hard-code a hex.
# ---------------------------------------------------------------------------

CLASS_LEVELS <- c("BRCA", "KIRC", "COAD", "LUAD", "PRAD")

# Okabe-Ito subset: distinguishable in colour and in grayscale by lightness.
CLASS_COLORS <- c(
  BRCA = "#E69F00",
  KIRC = "#56B4E9",
  COAD = "#009E73",
  LUAD = "#D55E00",
  PRAD = "#CC79A7"
)

# S2b-07: the same five classes also differ by point shape, so a scatter still
# reads without colour (grayscale print, colour-vision deficiency).
CLASS_SHAPES <- c(BRCA = 16, KIRC = 17, COAD = 15, LUAD = 18, PRAD = 3)

# The Plotly equivalents of those shapes (Plotly names its symbols). The two
# vectors must stay in CLASS_LEVELS order so a chart cannot pair, say, BRCA's
# colour with KIRC's shape.
CLASS_SYMBOLS <- c(
  BRCA = "circle",
  KIRC = "triangle-up",
  COAD = "square",
  LUAD = "diamond",
  PRAD = "cross"
)

ACCENT <- "#2C7FB8"            # academic blue, UI only - never a data colour
ACCENT_STRONG <- "#1F5F8B"     # primary button/link: 6.8:1 against white text
INK <- "#1B2733"
MUTED <- "#5B6B7B"
GRID <- "#E7EDF3"
SURFACE <- "#FFFFFF"

# Continuous scale: plasma, sampled at five anchor points.
PLASMA <- c("#0D0887", "#7E03A8", "#CC4778", "#F89441", "#F0F921")

# Diverging scale for a correlation matrix: blue (negative) - neutral - red
# (positive). This is a signed-quantity encoding, not the five-class palette.
CORR_DIVERGING <- c("#2166AC", "#F7F7F7", "#B2182B")

class_fill <- function() {
  ggplot2::scale_fill_manual(
    values = CLASS_COLORS,
    limits = CLASS_LEVELS,
    drop = FALSE,
    name = NULL
  )
}

class_colour <- function() {
  ggplot2::scale_colour_manual(
    values = CLASS_COLORS,
    limits = CLASS_LEVELS,
    drop = FALSE,
    name = NULL
  )
}

# Colour + shape together, for scatter plots. Both scales carry the same title,
# so ggplot2 merges them into one legend key that shows colour and shape.
class_colour_shape <- function(name = "Cancer class") {
  list(
    ggplot2::scale_colour_manual(
      values = CLASS_COLORS, limits = CLASS_LEVELS, drop = FALSE, name = name
    ),
    ggplot2::scale_shape_manual(
      values = CLASS_SHAPES, limits = CLASS_LEVELS, drop = FALSE, name = name
    )
  )
}

# Signed correlation fill, fixed to [-1, 1] so colour means the same in every
# render; an undefined r (constant feature) stays neutral grey.
corr_fill <- function(name = "Pearson r") {
  ggplot2::scale_fill_gradient2(
    low = CORR_DIVERGING[1],
    mid = CORR_DIVERGING[2],
    high = CORR_DIVERGING[3],
    midpoint = 0,
    limits = c(-1, 1),
    na.value = "#E9EDF2",
    name = name
  )
}

plasma_fill <- function(name = NULL, guide = "colourbar") {
  ggplot2::scale_fill_gradientn(
    colours = PLASMA,
    name = name,
    guide = guide,
    na.value = "#E9EDF2"
  )
}

# ---- chart typography ------------------------------------------------------
# ggplot's family= needs ONE resolvable font name, not a CSS stack. Pick the
# first face that exists on this machine; on the Windows host that is Segoe UI,
# the same face the CSS resolves to. Plotly can use the same single name.
CHART_FONT_FAMILY <- local({
  for (f in c("Segoe UI", "Helvetica Neue", "Arial")) {
    hit <- tryCatch(systemfonts::match_fonts(f), error = function(e) NULL)
    if (!is.null(hit) && nrow(hit) && nzchar(hit$path[[1]])) return(f)
  }
  "sans"
})

CHART_TEXT <- list(
  title = 14, subtitle = 12, axis_title = 12, axis_text = 11,
  legend = 11, strip = 11, caption = 11,
  annotation = 9,       # correlation cell labels: 9 pt = 3.16 mm
  dense_axis = 7.5      # 50-row probability axis; keep small
)

# ggplot geom_text(size=) is millimetres, not points. 1 pt = 25.4/72.27 mm.
mm_from_pt <- function(pt) pt * 25.4 / 72.27

# Flat academic plot style: no panel border, hairline grid, one type scale.
theme_app <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      text = ggplot2::element_text(family = CHART_FONT_FAMILY, colour = INK),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = GRID, linewidth = 0.4),
      panel.background = ggplot2::element_rect(fill = SURFACE, colour = NA),
      plot.background = ggplot2::element_rect(fill = SURFACE, colour = NA),
      plot.title = ggplot2::element_text(
        size = CHART_TEXT$title, colour = INK, face = "bold"
      ),
      plot.subtitle = ggplot2::element_text(
        size = CHART_TEXT$subtitle, colour = MUTED
      ),
      plot.caption = ggplot2::element_text(
        size = CHART_TEXT$caption, colour = MUTED, hjust = 0
      ),
      axis.title = ggplot2::element_text(
        size = CHART_TEXT$axis_title, colour = MUTED
      ),
      axis.text = ggplot2::element_text(
        size = CHART_TEXT$axis_text, colour = "#3C4A57"
      ),
      legend.title = ggplot2::element_text(
        size = CHART_TEXT$legend, colour = MUTED
      ),
      legend.text = ggplot2::element_text(
        size = CHART_TEXT$legend, colour = "#3C4A57"
      ),
      strip.text = ggplot2::element_text(
        size = CHART_TEXT$strip, colour = INK, face = "bold"
      ),
      plot.margin = ggplot2::margin(8, 12, 8, 8)
    )
}
