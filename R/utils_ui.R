#--- utils_ui.R --------------------------------------------------------------
#--- UI helpers only: theme, navigation rail, stat cards, tables, badges.
#--- Typography follows one scale, defined once in www/custom.css.

APP_NAME    <- "TroughSignal"
APP_VERSION <- "1.0.4"

#--- Task: application theme -------------------------------------------------
app_theme <- function() {
  #--- No Google fonts: nothing is downloaded, the app works offline (system fonts, see custom.css).
  bslib::bs_theme(
    version      = 5,
    bg           = "#FFFFFF",
    fg           = "#101828",
    primary      = "#2563EB",
    success      = "#12805C",
    "font-size-base" = "0.875rem",     #--- body 14px
    "border-radius"  = "12px"
  )
}

#--- Task: inline SVG icons for the rail (no icon package needed) -----------
ICONS <- list(
  calc     = '<svg viewBox="0 0 20 20" fill="none" stroke="currentColor" stroke-width="1.6"><rect x="3.5" y="2.5" width="13" height="15" rx="2"/><path d="M6.5 6.5h7M6.5 10h1.5M9.3 10h1.5M12.1 10h1.5M6.5 13.5h1.5M9.3 13.5h1.5M12.1 13.5h1.5"/></svg>',
  exposure = '<svg viewBox="0 0 20 20" fill="none" stroke="currentColor" stroke-width="1.6"><path d="M2.5 16.5h15"/><rect x="4" y="9" width="2.6" height="7.5" rx=".8"/><rect x="8.7" y="5" width="2.6" height="11.5" rx=".8"/><rect x="13.4" y="11.5" width="2.6" height="5" rx=".8"/></svg>',
  model    = '<svg viewBox="0 0 20 20" fill="none" stroke="currentColor" stroke-width="1.6"><path d="M2.5 3.5v13h15"/><path d="M5.5 13l3.2-4 2.8 2.4L16 5.5"/></svg>',
  settings = '<svg viewBox="0 0 20 20" fill="none" stroke="currentColor" stroke-width="1.6"><circle cx="10" cy="10" r="2.6"/><path d="M10 2.5v2M10 15.5v2M2.5 10h2M15.5 10h2M4.7 4.7l1.4 1.4M13.9 13.9l1.4 1.4M15.3 4.7l-1.4 1.4M6.1 13.9l-1.4 1.4"/></svg>'
)

#--- Task: one navigation entry of the rail ---------------------------------
nav_item <- function(id, icon_key, label, active = FALSE) {
  tags$a(
    id = id, class = paste("nav-item", if (active) "active"), href = "#",
    onclick = sprintf("Shiny.setInputValue('nav_page', '%s', {priority:'event'}); return false;", id),
    tags$span(class = "nav-ico", HTML(ICONS[[icon_key]])), tags$span(label)
  )
}

#--- Task: the navigation rail ----------------------------------------------
#--- Settings is pinned to the bottom, as in most desktop applications.
app_sidebar <- function() {
  tags$div(
    class = "rail",
    tags$div(class = "rail-brand",
             tags$img(src = "logo.svg", class = "brand-logo", alt = APP_NAME),
             tags$div(tags$div(class = "brand-title", APP_NAME),
                      tags$div(class = "brand-sub", paste0("Early progression predictor \u00b7 v", APP_VERSION)))),
    tags$div(class = "rail-section", "Main"),
    nav_item("page_calc",     "calc",     "Risk-stratification tool", active = TRUE),
    nav_item("page_exposure", "exposure", "Exposure map"),
    nav_item("page_model",    "model",    "Model & performance"),

    tags$div(class = "rail-bottom",
      tags$div(class = "rail-section", "System"),
      nav_item("page_settings", "settings", "Settings")
    )
  )
}

#--- Task: summary card (value on top, label below - no icon) --------------
#--- sub : optional third line (e.g. the 95% interval)
stat_card <- function(label, value, sub = NULL, accent = NULL) {
  tags$div(class = "stat",
    style = if (!is.null(accent)) sprintf("border-top:3px solid %s;", accent),
    tags$div(class = "v", value),
    tags$div(class = "k", label),
    if (!is.null(sub)) tags$div(class = "s", sub))
}

#--- Task: small tag telling which model uses a covariate --------------------
src_tag <- function(used) {
  tags$span(class = "src-tags",
            lapply(used, function(u) tags$span(class = paste("src-tag", tolower(u)), u)))
}

#--- Task: light HTML table (used for every small table) -----------------------
html_table <- function(df, highlight = NULL, class = "ts-table") {
  head <- tags$thead(tags$tr(lapply(names(df), tags$th)))
  rows <- lapply(seq_len(nrow(df)), function(i) {
    tags$tr(class = if (!is.null(highlight) && i %in% highlight) "hl",
            lapply(seq_len(ncol(df)), function(j) tags$td(as.character(df[i, j]))))
  })
  tags$table(class = class, head, tags$tbody(rows))
}

#--- Task: page header (title + subtitle + optional right slot) -------------
page_header <- function(title, subtitle = NULL, right = NULL, one_line = FALSE) {
  tags$div(class = "page-head",
    tags$div(tags$h2(class = "page-title", title),
             if (!is.null(subtitle)) tags$p(class = paste("page-sub", if (one_line) "one-line"), subtitle)),
    tags$div(class = "page-head-right", right))
}

#--- Task: section title (20px / 600) ---------------------------------------
section_title <- function(txt, right = NULL) {
  tags$div(class = "section-head",
           tags$h3(class = "section-title", txt),
           tags$div(class = "section-right", right))
}

#--- Task: ggplot theme shared by every figure --------------------------------
theme_ts <- function(base = 12) {
  ggplot2::theme_minimal(base_size = base) +
    ggplot2::theme(
      plot.title      = ggplot2::element_text(face = "bold", size = base + 1),
      plot.subtitle   = ggplot2::element_text(colour = "#667085"),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "#EEF1F6"),
      axis.title      = ggplot2::element_text(colour = "#475467"),
      legend.position = "bottom",
      strip.text      = ggplot2::element_text(face = "bold", hjust = 0)
    )
}

#--- Task: percentage ring (probability 0-1) with the value inside --------------
#--- Flat and solid: grey track, coloured arc, big number in the centre.
ring_pct <- function(p, color, label, sub = NULL, size = 132) {
  r <- 52; circ <- 2 * pi * r; fill <- max(0, min(1, p)) * circ
  tags$div(class = "ring-card",
    tags$div(class = "ring-wrap", style = sprintf("width:%dpx;height:%dpx;", size, size),
      HTML(sprintf(
        '<svg viewBox="0 0 130 130" class="ring" role="img" aria-label="%s: %s"><circle cx="65" cy="65" r="%d" class="ring-track"/><circle cx="65" cy="65" r="%d" class="ring-bar" style="stroke:%s;stroke-dasharray:%.1f %.1f" transform="rotate(-90 65 65)"/></svg>',
        label, fmt_pct(p), r, r, color, fill, circ)),
      tags$div(class = "ring-num", fmt_pct(p))),
    tags$div(class = "ring-label", label),
    if (!is.null(sub)) tags$div(class = "ring-sub", sub))
}
