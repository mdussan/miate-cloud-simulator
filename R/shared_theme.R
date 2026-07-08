# =============================================================================
# Shared visual theme + helpers for the Crimson 1 / MIATE cloud simulator.
# R / Shiny replica of shared_theme.py. Executive / consulting look:
# dark headers, KPI cards, hover tooltips, Plotly charts.
# =============================================================================

library(htmltools)
library(plotly)

# Null-coalescing helper used across panels.
`%||%` <- function(a, b) if (is.null(a)) b else a

# ---- Brand palette (identical hex to the Python version) --------------------
INK      <- "#0B1F33"
INK_2    <- "#13314f"
ACCENT   <- "#2E86DE"
ACCENT_2 <- "#16A085"
WARN     <- "#E67E22"
DANGER   <- "#C0392B"
MUTED    <- "#6B7B8C"
GRID     <- "#E4E9EF"
PAPER    <- "#FFFFFF"
CARD_BG  <- "#F5F8FB"
MIATE_COL <- "#7C3AED"

PALETTE <- c(ACCENT, ACCENT_2, WARN, MIATE_COL, DANGER, MUTED)

# ---- Number formatters (match money()/num() in Python) ----------------------
money <- function(x) {
  ax <- abs(x)
  if (ax >= 1e9) return(sprintf("$%.2fB", x / 1e9))
  if (ax >= 1e6) return(sprintf("$%.1fM", x / 1e6))
  if (ax >= 1e3) return(sprintf("$%.0fK", x / 1e3))
  sprintf("$%.0f", x)
}

num <- function(x) {
  ax <- abs(x)
  if (ax >= 1e6) return(sprintf("%.2fM", x / 1e6))
  if (ax >= 1e3) return(sprintf("%.1fK", x / 1e3))
  sprintf("%.0f", x)
}

pct <- function(x, digits = 0) sprintf(paste0("%.", digits, "f%%"), x * 100)

# R's sprintf has no "," thousands flag; format() provides it.
comma <- function(x, digits = 0) format(round(x, digits), big.mark = ",",
                                        nsmall = digits, scientific = FALSE,
                                        trim = TRUE)

# ---- Global CSS (mirrors inject_css() in Python) ----------------------------
c1_css <- function() {
  tags$style(HTML(sprintf("
    body, .container-fluid { background: %s; font-family: 'Segoe UI', Helvetica, Arial, sans-serif; }
    .c1-header {
      background: linear-gradient(135deg, %s 0%%, %s 100%%);
      color: white; padding: 22px 28px; border-radius: 12px; margin-bottom: 18px;
    }
    .c1-header h1 { color:white; font-size: 26px; margin:0; font-weight:700; }
    .c1-header p { color:#B9C7D6; margin:6px 0 0 0; font-size:14px; }
    .c1-badge {
      display:inline-block; background:%s; color:white; padding:2px 10px;
      border-radius:20px; font-size:12px; font-weight:600; margin-left:8px;
      vertical-align:middle;
    }
    .c1-kpi {
      background:%s; border:1px solid %s; border-left:5px solid %s;
      border-radius:10px; padding:14px 18px; height:100%%; margin-bottom:10px;
    }
    .c1-kpi .lbl { color:%s; font-size:12.5px; font-weight:600;
                   text-transform:uppercase; letter-spacing:.4px; }
    .c1-kpi .val { color:%s; font-size:26px; font-weight:800; margin-top:2px; }
    .c1-kpi .sub { color:%s; font-size:12px; margin-top:2px; }
    .c1-insight {
      background:#FFF8EC; border:1px solid #F3D9A8; border-left:5px solid %s;
      border-radius:10px; padding:12px 16px; font-size:14.5px; color:%s; margin-top:8px;
    }
    .c1-rec {
      background:#EAF7F2; border:1px solid #BCE6D8; border-left:5px solid %s;
      border-radius:10px; padding:12px 16px; font-size:14.5px; color:%s; margin-top:8px;
    }
    .well, .c1-sidebar { background:%s !important; overflow:visible !important; }
    /* keep the slider label + ? icon on one line */
    .shiny-input-container > label, .control-label { display:inline-block; }
    .c1-sbgroup {
      background:%s; color:white; padding:8px 14px; border-radius:8px;
      margin:12px 0 8px 0; font-weight:700; font-size:13px; letter-spacing:.3px;
    }
    .c1-sbgroup.global { background:%s; }
    .c1-sbgroup .tag { font-weight:500; font-size:11px; opacity:.85;
                       display:block; margin-top:1px; }
    /* Hover help icon (matches Streamlit's '?') */
    .c1-help {
      display:inline-flex; align-items:center; justify-content:center;
      width:15px; height:15px; border-radius:50%%; background:%s; color:%s;
      font-size:10px; font-weight:700; margin-left:6px; cursor:help;
      vertical-align:middle; position:relative;
    }
    .c1-help .tip {
      visibility:hidden; opacity:0; transition:opacity .15s; position:absolute;
      bottom:135%%; left:50%%; transform:translateX(-50%%); width:230px;
      background:%s; color:white; text-align:left; padding:9px 11px;
      border-radius:8px; font-size:12px; font-weight:400; line-height:1.4;
      letter-spacing:0; text-transform:none; z-index:9999;
      box-shadow:0 6px 18px rgba(0,0,0,.25);
    }
    .c1-help .tip::after {
      content:''; position:absolute; top:100%%; left:50%%; margin-left:-6px;
      border-width:6px; border-style:solid; border-color:%s transparent transparent transparent;
    }
    .c1-help:hover .tip { visibility:visible; opacity:1; }
    /* In the narrow sidebar, open the tooltip to the RIGHT so it isn't clipped */
    .well .c1-help .tip {
      bottom:auto; top:50%%; left:135%%; transform:translateY(-50%%);
    }
    .well .c1-help .tip::after {
      top:50%%; left:auto; right:100%%; margin-left:0; margin-top:-6px;
      border-color:transparent %s transparent transparent;
    }
    /* slider help hint (matches Streamlit's help= caption) */
    .help-note {
      display:block; color:%s; font-size:11.5px; font-style:italic;
      line-height:1.35; margin:-6px 0 12px 2px;
    }
    /* Expander summary (Methodology / Export) with a click chevron */
    summary.c1-expander {
      cursor:pointer; list-style:none; font-weight:600; color:#2E86DE;
      padding:8px 12px; background:#F5F8FB; border:1px solid #E4E9EF;
      border-radius:8px; user-select:none; display:flex; align-items:center; gap:8px;
    }
    summary.c1-expander::-webkit-details-marker { display:none; }
    summary.c1-expander:hover { background:#EAF1F8; }
    .c1-chevron { display:inline-block; transition:transform .15s; font-size:12px; }
    details[open] > summary.c1-expander .c1-chevron { transform:rotate(180deg); }
    /* nav tabs styling */
    .nav-tabs > li > a { color:%s; font-weight:600; }
    .nav-tabs > li.active > a { color:%s; border-top:3px solid %s; }
  ",
  PAPER, INK, INK_2,            # body, header gradient
  MIATE_COL,                    # badge
  CARD_BG, GRID, ACCENT,        # kpi bg/border/left
  MUTED, INK, MUTED,            # kpi lbl/val/sub
  WARN, INK,                    # insight
  ACCENT_2, INK,                # rec
  CARD_BG,                      # sidebar
  INK, MIATE_COL,               # sbgroup / global
  GRID, MUTED,                  # help icon
  INK, INK,                     # tip bg / arrow
  INK,                          # sidebar tooltip arrow
  MUTED,                        # slider help-note
  MUTED, INK, ACCENT            # tabs
  )))
}

# ---- Component helpers ------------------------------------------------------
panel_header <- function(number, title, subtitle) {
  num_txt <- if (number == 0) "" else sprintf("Panel %d &nbsp;\u00b7&nbsp; ", number)
  HTML(sprintf(
    '<div class="c1-header"><h1>%s%s <span class="c1-badge">MIATE</span></h1><p>%s</p></div>',
    num_txt, title, subtitle))
}

help_icon <- function(tip) {
  if (is.null(tip) || tip == "") return("")
  sprintf('<span class="c1-help">?<span class="tip">%s</span></span>', tip)
}

kpi_card <- function(label, value, sub = "", accent = ACCENT, tip = "") {
  HTML(sprintf(
    '<div class="c1-kpi" style="border-left-color:%s;">
       <div class="lbl">%s%s</div>
       <div class="val">%s</div>
       <div class="sub">%s</div>
     </div>', accent, label, help_icon(tip), value, sub))
}

insight_box <- function(text) {
  HTML(sprintf('<div class="c1-insight"><b>Insight \u2014</b> %s</div>', text))
}

recommendation_box <- function(text) {
  HTML(sprintf('<div class="c1-rec"><b>\u25b6 Recommendation \u2014</b> %s</div>', text))
}

sidebar_group <- function(title, tag = "", is_global = FALSE) {
  cls <- if (is_global) "c1-sbgroup global" else "c1-sbgroup"
  tag_html <- if (nzchar(tag)) sprintf('<span class="tag">%s</span>', tag) else ""
  HTML(sprintf('<div class="%s">%s%s</div>', cls, title, tag_html))
}

# Slider help caption (mirrors Streamlit's help= tooltip). Renders a small
# italic hint under the slider AND exposes it as a native hover title.
slider_tip <- function(text) {
  tags$div(class = "help-note", title = text, HTML(text))
}

# Label with an inline hover "?" icon (matches Streamlit's help= tooltip).
# Use as the `label` of a sliderInput/selectInput so the ? sits next to the
# title: sliderInput(ns("x"), tip_label("Title", "explanation..."), ...).
tip_label <- function(title, tip) {
  HTML(sprintf('%s%s', title, help_icon(tip)))
}

# Clickable <summary> for a <details> expander, with a down-arrow chevron that
# signals "click to expand" (and rotates when open).
expander_summary <- function(title) {
  tags$summary(class = "c1-expander",
               tags$span(class = "c1-chevron", HTML("&#9662;")),  # down triangle
               tags$span(title))
}

# ---- Plotly theme (mirror the 'crimson1' template) --------------------------
c1_layout <- function(p, height = 380, xlab = "", ylab = "", legend_h = TRUE) {
  p <- layout(
    p,
    height = height,
    paper_bgcolor = PAPER, plot_bgcolor = PAPER,
    font = list(family = "Segoe UI, Helvetica, Arial, sans-serif",
                color = INK, size = 14),
    margin = list(l = 60, r = 30, t = 50, b = 50),
    xaxis = list(title = xlab, gridcolor = GRID, zerolinecolor = GRID,
                 linecolor = GRID, tickfont = list(color = MUTED)),
    yaxis = list(title = ylab, gridcolor = GRID, zerolinecolor = GRID,
                 linecolor = GRID, tickfont = list(color = MUTED)),
    hoverlabel = list(bgcolor = INK, font = list(color = "white"))
  )
  if (legend_h) {
    p <- layout(p, legend = list(orientation = "h", y = 1.12,
                                 bgcolor = "rgba(0,0,0,0)"))
  }
  config(p, displayModeBar = FALSE)
}
