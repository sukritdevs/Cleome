#' @include mod_pipeline.R helpers_figure_export.R
NULL

# ── Theme ─────────────────────────────────────────────────────────────────────
# Colours/spacing live in inst/app/www/custom.css as design tokens (light +
# dark); this only aligns Bootstrap's own components with them. Type pairing:
# Source Serif 4 for headings (the app's own APA exports already speak in a
# manuscript register; this carries that into the UI) and IBM Plex Sans/Mono
# for interface and tabular content — see custom.css's header comment for the
# full design rationale.
app_theme <- bslib::bs_theme(
  version      = 5,
  primary      = "#3B4C77",
  secondary    = "#5B6672",
  success      = "#3F7A52",
  danger       = "#A6432A",
  warning      = "#B3781F",
  info         = "#2F6C7A",
  base_font    = bslib::font_google("IBM Plex Sans", wght = c(400, 500, 600)),
  heading_font = bslib::font_google("Source Serif 4", wght = c(600, 650, 700)),
  code_font    = bslib::font_google("IBM Plex Mono"),
  `enable-rounded` = TRUE
)

# ── Sidebar pieces ────────────────────────────────────────────────────────────
sidebar_button <- function(it, state, active) {
  tip <- it$desc
  if (identical(state, "locked")) {
    hint <- NAV_NEEDS_HINT[[it$needs]]
    if (!is.null(hint)) tip <- paste0(hint, " — ", it$desc)
  } else if (identical(state, "stale")) {
    tip <- paste0("Out of date: the network changed since this was run. ", it$desc)
  }
  tags$button(
    type = "button",
    class = paste("cl-nav-item", if (identical(active, it$value)) "active", if (identical(state, "locked")) "locked"),
    `data-value` = it$value,
    `data-cl-tip-text` = tip,
    `data-cl-tip-placement` = "right",
    `aria-label` = it$label,
    onclick = sprintf("Cleome.go('%s')", it$value),
    tags$span(class = "cl-nav-icon", bsicons::bs_icon(it$icon)),
    tags$span(class = "cl-nav-label", it$label),
    if (!(it$value %in% NAV_NO_DOT)) tags$span(class = paste("cl-dot", state))
  )
}

side_footer_button <- function(icon, text, onclick, kbd = NULL, id = NULL, tip = NULL) {
  tags$button(
    type = "button", class = "cl-side-btn", id = id, onclick = onclick,
    `data-cl-tip-text` = tip %||% text, `data-cl-tip-placement` = "right",
    bsicons::bs_icon(icon), tags$span(class = "cl-side-text", text),
    if (!is.null(kbd)) tags$kbd(kbd)
  )
}

# ── Page content (module UIs) ─────────────────────────────────────────────────
page_ui <- function() {
  pages <- list(
    home        = homeUI("home"),
    import      = importUI("import"),
    diagnostics = diagnosticsUI("diag"),
    powercalc   = powercalcUI("powercalc"),
    estimation  = estimationUI("est"),
    visualize   = visualizationUI("viz"),
    stability   = stabilityUI("stab"),
    centrality  = centralityUI("cen"),
    communities = communitiesUI("comm"),
    bridge      = bridgeUI("bridge"),
    predictability = predictabilityUI("pred"),
    dag         = dagUI("dag"),
    moderation  = moderationUI("moderation"),
    relimp      = relimpUI("relimp"),
    batch       = batchUI("batch"),
    comparison  = comparisonUI("comp"),
    report      = reportingUI("rep"),
    decisionlog = decisionlogUI("decisionlog"),
    glossary    = tagList(page_header("glossary"), glossaryUI_inline()),
    references  = tagList(page_header("references"), referencesUI_inline())
  )
  panels <- lapply(names(pages), function(v) {
    nav_panel_hidden(value = v, div(class = "cl-page", `data-page` = v, pages[[v]]))
  })
  do.call(navset_hidden, c(list(id = "main_nav"), panels))
}
