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
    temporal    = temporalUI("temporal"),
    confirm     = confirmUI("confirm"),
    batch       = batchUI("batch"),
    psychometrics = psychometricsUI("psy"),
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

#' Add external Resources to the Application
#'
#' Registers `inst/app/www` at the `/www` resource path and builds the
#' `<head>` block (stylesheets, scripts, tooltip payload, per-browser client
#' id). Every static asset reference below is `www/...` because golem serves
#' `inst/app/www` at that URL path (unlike plain Shiny's root-level `www/`
#' serving that v3's app.R relied on).
#'
#' @import shiny
#' @noRd
golem_add_external_resources <- function() {
  golem::add_resource_path("www", app_sys("app/www"))

  tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$link(rel = "icon", type = "image/svg+xml", href = "www/logo.svg"),
    tags$link(rel = "alternate icon", href = "www/favicon.ico"),
    tags$link(rel = "stylesheet", href = "www/custom.css"),
    tags$link(
      rel  = "stylesheet",
      href = "https://cdn.jsdelivr.net/npm/bootstrap-icons@1.11.3/font/bootstrap-icons.min.css"
    ),
    tags$script(HTML(paste0("window.CLEOME_TIPS = ", gsub("</", "<\\/", tooltip_payload(), fixed = FALSE), ";"))),
    tags$script(src = "www/js/app_ux.js"),
    tags$script(src = "www/js/tooltips.js"),
    tags$script(src = "www/js/picker_shiftclick.js"),
    tags$script(src = "www/js/ui_helpers.js"),
    tags$script(src = "www/js/var_search.js"),
    tags$script(src = "www/js/switch_shiftclick.js"),
    tags$script(HTML("
      // Stable per-browser id: keys the private autosave so users never see each other's sessions.
      (function () {
        var id; try { id = localStorage.getItem('cleome_client_id'); } catch (e) {}
        if (!id) {
          id = (window.crypto && crypto.randomUUID) ? crypto.randomUUID() : String(Date.now()) + Math.random().toString(16).slice(2);
          try { localStorage.setItem('cleome_client_id', id); } catch (e) {}
        }
        $(document).on('shiny:sessioninitialized', function () { Shiny.setInputValue('client_id', id); });
      })();
    "))
  )
}

#' The application User-Interface
#'
#' @param request Internal parameter for `{shiny}`. DO NOT REMOVE.
#' @import shiny
#' @noRd
app_ui <- function(request) {
  page_fluid(
    theme = app_theme,
    title = "Cleome — network analysis",
    lang  = "en",

    golem_add_external_resources(),

    useShinyjs(),
    useShinyFeedback(),

    tags$a(href = "#cl-main", class = "visually-hidden-focusable btn btn-primary m-2", "Skip to content"),

    div(
      class = "cl-app",

      # ── Sidebar ──────────────────────────────────────────────────────────────
      tags$aside(
        class = "cl-sidebar", role = "navigation", `aria-label` = "Analysis steps",
        tags$a(
          href = "#", class = "cl-brand", onclick = "Cleome.go('home'); return false;",
          tags$img(src = "www/logo.svg", alt = "Cleome logo"),
          tags$span(class = "cl-brand-text",
                    tags$span(class = "cl-brand-name", "Cleome"),
                    tags$span(class = "cl-brand-sub", "network analysis tool"))
        ),
        div(class = "cl-side-nav", uiOutput("sidebar_nav")),
        div(
          class = "cl-legend",
          `data-cl-tip-text` = "Green dot: done (results exist, or you have reviewed the page). Blue ring: ready to use. Amber dot: out of date, re-run because the network changed. Dashed ring: needs an earlier step first.",
          `data-cl-tip-placement` = "right",
          tags$span(class = "cl-dot done"), " done",
          tags$span(class = "cl-dot ready ms-2"), " ready",
          tags$span(class = "cl-dot stale ms-2"), " stale",
          bsicons::bs_icon("question-circle", class = "ms-auto")
        ),
        div(
          class = "cl-side-footer",
          uiOutput("project_chip"),
          side_footer_button("search", "Jump to page", "Cleome.openPalette()", "Ctrl K",
                             tip = "Search every page by name (Ctrl/Cmd + K)."),
          div(class = "cl-side-row",
            side_footer_button("folder2-open", "Projects",
                               "Shiny.setInputValue('open_projects_modal', Math.random(), {priority:'event'})",
                               tip = "Save, open and delete named projects."),
            side_footer_button("floppy", "Save",
                               "Shiny.setInputValue('quick_save', Math.random(), {priority:'event'})",
                               tip = "Save the current project (Ctrl/Cmd + S)."),
            side_footer_button("moon-stars", "Theme", "Cleome.toggleTheme()", id = "cl-theme-btn",
                               tip = "Switch between light and dark mode."),
            side_footer_button("layout-sidebar-inset", "Collapse", "Cleome.toggleCollapse()",
                               tip = "Shrink the sidebar to icons.")
          )
        )
      ),

      # ── Content ──────────────────────────────────────────────────────────────
      div(
        class = "cl-content",
        div(
          class = "cl-topbar",
          tags$button(type = "button", class = "cl-menu-btn", onclick = "Cleome.toggleSidebar()",
                      `aria-label` = "Open menu", bsicons::bs_icon("list", size = "1.3em")),
          div(class = "cl-context", uiOutput("context_bar", inline = TRUE)),
          div(class = "cl-topbar-actions",
              export_controls_ui(),
              uiOutput("topbar_actions", inline = TRUE),
              uiOutput("autosave_indicator", inline = TRUE))
        ),
        tags$main(id = "cl-main", class = "cl-main", page_ui())
      )
    ),

    uiOutput("pipeline-panel")
  )
}
