# ─────────────────────────────────────────────────────────────────────────────
# Cleome — A Network Analysis Tool
# Psychological Network Analysis Platform — R + Shiny
# ─────────────────────────────────────────────────────────────────────────────

# ── Package check & auto-install (must run before any library() call) ─────────
source("R/setup/packages.R", local = FALSE)

# DataTables must not stretch to fill their container (it made download buttons
# overlap the "Showing x of y entries" footer).
options(DT.fillContainer = FALSE)

# ── Shared utilities (must come before modules) ───────────────────────────────
source("R/utils.R")

# ── Dependencies ──────────────────────────────────────────────────────────────
library(shiny)
library(bslib)
library(shinyWidgets)
library(shinyjs)
library(shinyFeedback)
library(DT)
library(ggplot2)
library(visNetwork)
library(colourpicker)
library(corrplot)
library(qgraph)
library(bootnet)
library(EGAnet)
library(igraph)
library(networktools)
library(mgm)
library(IsingFit)
library(mice)
library(rio)
library(openxlsx)
library(rmarkdown)
library(glue)
library(patchwork)
library(svglite)
library(bsicons)
library(future)
library(promises)

# Optional — load quietly; methods that need them check availability
suppressPackageStartupMessages({
  tryCatch(library(NetworkComparisonTest), error = function(e) NULL)
  tryCatch(library(BGGM),                 error = function(e) NULL)
  tryCatch(library(leiden),               error = function(e) NULL)
  tryCatch(library(zip),                  error = function(e) NULL)
  tryCatch(library(MASS),                 error = function(e) NULL)
  tryCatch(library(missForest),           error = function(e) NULL)
})

# ── Parallel computing setup ──────────────────────────────────────────────────
# Use all available cores minus 1 (leave one for the OS / Shiny session).
# This is read by every bootnet/EGAnet call via rv$n_cores.
# Use logical (hyperthreaded) core count; keep 2 threads for OS + main session.
# For Ryzen 7 7840HS: 16 logical -> 14 workers (vs 7 with physical-only).
.n_cores_logical  <- parallel::detectCores(logical = TRUE)
.n_cores_physical <- parallel::detectCores(logical = FALSE)
.n_cores          <- max(1L, .n_cores_logical - 2L)
message(sprintf("[Cleome] CPU: %d physical / %d logical cores -> using %d workers",
                .n_cores_physical, .n_cores_logical, .n_cores))

# One async worker is enough — bootstrap parallelism runs inside the worker
# via bootnet's own nCores argument, keeping future's pool lightweight.
future::plan(multisession, workers = 1L)

# ── Source modules & helpers ──────────────────────────────────────────────────
source("R/helpers/ux_helpers.R")
source("R/helpers/info_panels.R")
source("R/helpers/citations.R")
source("R/helpers/misconceptions.R")
source("R/helpers/decision_log.R")
source("R/helpers/apa_export.R")
source("R/helpers/replication_script.R")
source("R/helpers/export_tables.R")
source("R/helpers/methods_text.R")
source("R/helpers/full_report.R")
source("R/helpers/variable_presets.R")
source("R/helpers/network_estimation_core.R")
source("R/helpers/batch_core.R")
source("R/helpers/download_naming.R")
source("R/helpers/result_importance.R")
source("R/helpers/project_store.R")
source("R/helpers/ui_state.R")

# i18n groundwork (FUTURE_PLANS.md) — i18n.R must load before the per-
# language string registries below, since register_i18n_strings() (called
# at the top level of each strings_*.R file) must already be defined.
source("R/helpers/i18n.R")
source("R/i18n/strings_en.R")
source("R/i18n/strings_es.R")
source("R/modules/mod_import.R")
source("R/modules/mod_diagnostics.R")
source("R/modules/mod_estimation.R")
source("R/modules/mod_dag.R")
source("R/modules/mod_batch.R")
source("R/modules/mod_visualization.R")
source("R/modules/mod_centrality.R")
source("R/modules/mod_stability.R")
source("R/modules/mod_communities.R")
source("R/modules/mod_bridge.R")
source("R/modules/mod_predictability.R")
source("R/modules/mod_comparison.R")
source("R/modules/mod_reporting.R")
source("R/modules/mod_decisionlog.R")
source("R/modules/mod_home.R")
source("R/modules/mod_pipeline.R")

# ── Theme ─────────────────────────────────────────────────────────────────────
# Colours/spacing live in www/custom.css as design tokens (light + dark);
# this only aligns Bootstrap's own components with them.
app_theme <- bs_theme(
  version    = 5,
  primary    = "#2563eb",
  secondary  = "#64748b",
  success    = "#16a34a",
  danger     = "#dc2626",
  warning    = "#d97706",
  info       = "#0284c7",
  base_font  = font_google("Inter"),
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

# ── UI ────────────────────────────────────────────────────────────────────────
ui <- page_fluid(
  theme = app_theme,
  title = "Cleome — network analysis",
  lang  = "en",

  tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$link(rel = "icon", type = "image/svg+xml", href = "logo.svg"),
    tags$link(rel = "alternate icon", href = "favicon.ico"),
    tags$link(rel = "stylesheet", href = "custom.css"),
    tags$link(
      rel  = "stylesheet",
      href = "https://cdn.jsdelivr.net/npm/bootstrap-icons@1.11.3/font/bootstrap-icons.min.css"
    ),
    tags$script(HTML(paste0("window.CLEOME_TIPS = ", gsub("</", "<\\\\/", tooltip_payload(), fixed = FALSE), ";"))),
    tags$script(src = "js/app_ux.js"),
    tags$script(src = "js/tooltips.js"),
    tags$script(src = "js/picker_shiftclick.js"),
    tags$script(src = "js/ui_helpers.js"),
    tags$script(src = "js/var_search.js"),
    tags$script(src = "js/switch_shiftclick.js"),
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
  ),
  theme        = app_theme,
  window_title = "Cleome",
  lang         = "en",
  navbar_options = navbar_options(bg = "#2c3e50"),

  tags$a(href = "#cl-main", class = "visually-hidden-focusable btn btn-primary m-2", "Skip to content"),

  div(
    class = "cl-app",

    # ── Sidebar ──────────────────────────────────────────────────────────────
    tags$aside(
      class = "cl-sidebar", role = "navigation", `aria-label` = "Analysis steps",
      tags$a(
        href = "#", class = "cl-brand", onclick = "Cleome.go('home'); return false;",
        tags$img(src = "logo.svg", alt = "Cleome logo"),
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
        div(class = "cl-topbar-actions", uiOutput("topbar_actions", inline = TRUE), uiOutput("autosave_indicator", inline = TRUE))
      ),
      tags$main(id = "cl-main", class = "cl-main", page_ui())
    )
  ),

  uiOutput("pipeline-panel")
)

# ── Server ────────────────────────────────────────────────────────────────────
server <- function(input, output, session) {

  # ── Global shared reactive state ─────────────────────────────────────────
  rv <- reactiveValues(
    # Data
    data              = NULL,
    data_name         = NULL,
    data_processed    = NULL,
    var_manifest      = NULL,
    variable_presets  = list(),
    analysis_data     = NULL,
    missing_method    = "pairwise",
    mice_m            = 5,
    mice_imp_list     = NULL,
    mice_imp_obj      = NULL,
    mi_pool_mode      = "dataset1",
    mi_pooled_sd      = NULL,

    # Network
    network_object    = NULL,
    weight_matrix     = NULL,
    node_names        = NULL,
    network_method    = NULL,
    estimation_params = NULL,

    # DAG (Directed Acyclic Graph) — parallel/alternative analysis; distinct
    # from network_object/weight_matrix above and NOT consumed by Steps 4-9.
    dag_object        = NULL,
    dag_adjacency     = NULL,
    dag_method        = NULL,
    dag_node_names    = NULL,
    # Hill-climbing bootstrap extras (Briganti/Ganai procedure) — populated
    # only when dag_method == "hc" and the bootstrap fitting procedure was
    # used; NULL otherwise (PC algorithm and single-fit hill-climbing don't
    # produce these). dag_hc_bootstrap flags which case is active so the UI
    # knows whether to render the BIC-weighted / directional-probability-
    # weighted plot pair or the original single DAG plot.
    dag_hc_bootstrap  = FALSE,
    dag_boot_strength = NULL,
    dag_arc_strength  = NULL,
    dag_layout        = NULL,
    dag_seed_used     = NULL,
    dag_cores_used    = NULL,

    # Batch Networks — one network per selected variable preset, all using
    # the same shared method/settings. Distinct from network_object/
    # weight_matrix above and NOT consumed by Steps 4-9.
    batch_networks    = list(),

    # Centrality
    centrality_df     = NULL,
    r2_values         = NULL,

    # Parallel
    n_cores           = .n_cores,

    # Bootstrap
    boot_accuracy     = NULL,
    boot_stability    = NULL,
    cs_coefficients   = NULL,
    boot_ci           = NULL,

    # Communities
    community_membership  = NULL,
    community_labels      = NULL,
    community_colors      = NULL,
    community_source      = NULL,
    communities_preset    = NULL,
    manual_communities    = list(),
    boot_ega              = NULL,
    ega_result            = NULL,

    # Bridge
    bridge_result     = NULL,
    goldbricker       = NULL,

    # Group definitions (from import module)
    group_defs        = list(),

    # Alerts
    shown_alerts      = list(),

    # Decision log (methodological justification trail — Step "Decision Log")
    decision_log      = list(),

    # UX state tracking (stale-result detection)
    estimation_id        = 0L,
    stability_est_id     = 0L,
    centrality_est_id    = 0L,
    communities_est_id   = 0L,
    bridge_est_id        = 0L,
    predictability_est_id = 0L,

    # Dark mode
    dark_mode = FALSE
  )

  # -- Auto-save (ISO 9241-110:2020 robustness; prevents data loss on crash) -----
  # Saves non-transient rv fields every 5 minutes if session has data.
  .autosave_path <- file.path(tempdir(), "cleome_autosave.rds")
  autosave_timer <- reactiveTimer(300000)
  observe({
    autosave_timer()
    path <- isolate(tryCatch(autosave_path(), error = function(e) NULL))
    if (is.null(path)) return()
    if (is.null(rv$network_object) && is.null(rv$data)) return()
    snap <- reactiveValuesToList(rv)
    snap$shown_alerts <- NULL
    tryCatch(saveRDS(snap, path), error = function(e) NULL)
    shinyjs::runjs("var ind = document.getElementById('pn-autosave-text'); if(ind){ ind.style.opacity='1'; setTimeout(function(){ ind.style.opacity='0'; }, 3000); }")
  })

  # Offer restore once, and only when a non-empty autosave exists.
  observeEvent(input$client_id, {
    path <- autosave_path()
    if (!file.exists(path)) return()
    snap <- tryCatch(readRDS(path), error = function(e) NULL)
    if (is.null(snap) || is.null(snap$data)) return()
    showModal(modalDialog(
      title = tags$span(bsicons::bs_icon("cloud-arrow-up"), " Restore previous session?"),
      tags$p("An autosaved session was found:"),
      tags$ul(
        tags$li(tags$b(snap$data_name %||% "dataset"), sprintf(" — %d rows × %d columns", nrow(snap$data), ncol(snap$data))),
        if (!is.null(snap$network_object)) tags$li("A fitted network and its downstream results")
      ),
      footer = tagList(
        actionButton("restore_session", "Restore session", class = "btn-primary"),
        actionButton("delete_autosave", "Start fresh", class = "btn-outline-secondary")
      ),
      easyClose = FALSE
    ))
  }, once = TRUE, ignoreInit = TRUE)

  apply_snapshot <- function(snap) {
    for (nm in names(snap)) {
      tryCatch(rv[[nm]] <- snap[[nm]], error = function(e) NULL)
    }
    # Push restored display settings back onto module widgets (R/helpers/ui_state.R)
    rv$ui_restore_token <- (isolate(rv$ui_restore_token) %||% 0) + 1
  }

  observeEvent(input$restore_session, {
    removeModal()
    tryCatch({
      apply_snapshot(readRDS(autosave_path()))
      saved_sig(isolate(state_sig()))
      showNotification("Session restored.", type = "message", duration = 5)
    }, error = function(e) {
      showNotification("Could not restore the session — starting fresh.", type = "warning", duration = 8)
    })
  }, ignoreInit = TRUE)

  observeEvent(input$delete_autosave, {
    tryCatch(file.remove(.autosave_path), error = function(e) NULL)
  }, ignoreInit = TRUE)

  output$autosave_indicator <- renderUI({
    tags$span(
      class = "pn-autosave-indicator",
      style = "opacity:0; transition: opacity 0.5s;",
      id    = "pn-autosave-text",
      bsicons::bs_icon("cloud-check"), " Saved"
    )
  })

  observeEvent(input$dark_mode_state, rv$dark_mode <- isTRUE(input$dark_mode_state), ignoreInit = TRUE)

  # ── Module servers ────────────────────────────────────────────────────────
  importServer(        "import",  rv)
  diagnosticsServer(   "diag",    rv)
  powercalcServer(     "powercalc", rv)
  estimationServer(    "est",     rv)
  dagServer(           "dag",     rv)
  batchServer(         "batch",   rv)
  moderationServer(    "moderation", rv)
  relimpServer(        "relimp",  rv)
  visualizationServer( "viz",     rv)
  centralityServer(    "cen",     rv)
  stabilityServer(     "stab",    rv)
  communitiesServer(   "comm",    rv)
  bridgeServer(        "bridge",  rv)
  predictabilityServer("pred",    rv)
  comparisonServer(    "comp",    rv)
  reportingServer(     "rep",     rv)
  decisionlogServer(   "decisionlog", rv)
  pipelineServer(      "pipeline", rv, root = session)
}

shinyApp(ui = ui, server = server)

# End of file
