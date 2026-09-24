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
source("R/helpers/layout_compat.R")
source("R/helpers/ux_helpers.R")
source("R/helpers/nav_config.R")
source("R/helpers/tooltips.R")
source("R/helpers/learn_pages.R")
source("R/helpers/info_panels.R")
source("R/helpers/citations.R")
source("R/helpers/citation_links.R")
source("R/helpers/report_html.R")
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
source("R/modules/mod_powercalc.R")
source("R/modules/mod_estimation.R")
source("R/modules/mod_dag.R")
source("R/modules/mod_batch.R")
source("R/modules/mod_moderation.R")
source("R/modules/mod_relimp.R")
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
    request_example   = NULL,   # set by Home's example cards; consumed by mod_import.R

    # Network
    network_object    = NULL,
    weight_matrix     = NULL,
    node_names        = NULL,
    network_method    = NULL,
    estimation_params = NULL,
    mgm_edge_colors   = NULL,

    # DAG — parallel analysis, not consumed by the undirected-network pages
    dag_object        = NULL,
    dag_adjacency     = NULL,
    dag_method        = NULL,
    dag_node_names    = NULL,
    dag_hc_bootstrap  = FALSE,
    dag_boot_strength = NULL,
    dag_arc_strength  = NULL,
    dag_layout        = NULL,
    dag_seed_used     = NULL,
    dag_cores_used    = NULL,

    # Batch networks — one per preset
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

    # Decision log
    decision_log      = list(),

    # Per-key APA export tier overrides
    importance_tier_overrides = list(),

    # Single-level "Undo Last Estimation" snapshot
    estimation_undo_snapshot = NULL,

    # Stale-result tracking
    estimation_id        = 0L,
    stability_est_id     = 0L,
    centrality_est_id    = 0L,
    communities_est_id   = 0L,
    bridge_est_id        = 0L,
    predictability_est_id = 0L,

    # Shell state
    dark_mode    = FALSE,
    project_name = NULL,
    export_moderation = NULL, export_relimp = NULL, export_nct = NULL,   # result tables offered by Report & Export
    analysis_params = list(),   # settings each analysis was run with (drives the replication script)
    visited      = character(0),   # pages the user has opened (drives the green status dots)

    # i18n groundwork
    app_language = "en"
  )

  # ── Navigation ─────────────────────────────────────────────────────────────
  active_page <- reactiveVal("home")

  observeEvent(input$main_nav, active_page(input$main_nav), ignoreInit = TRUE)

  # Remember which pages the user has actually opened (while they were unlocked):
  # pages that are views rather than stored results turn green once reviewed.
  observeEvent(active_page(), {
    pg <- active_page()
    st <- isolate(status())
    if (!is.null(st[pg]) && !is.na(st[pg]) && st[[pg]] != "locked" &&
        !(pg %in% (isolate(rv$visited) %||% character(0)))) {
      rv$visited <- c(isolate(rv$visited) %||% character(0), pg)
    }
  }, ignoreInit = TRUE)

  # Triggered by the sidebar, command palette, Home cards and "Go there" buttons.
  observeEvent(input$pn_navigate_to, {
    target <- resolve_nav_target(input$pn_navigate_to)
    if (is.na(target)) {
      showNotification(sprintf("Unknown page: %s", input$pn_navigate_to), type = "warning")
      return()
    }
    nav_select("main_nav", target)
    active_page(target)
    session$sendCustomMessage("cl_active_page", target)
  }, ignoreInit = TRUE, ignoreNULL = TRUE)

  observeEvent(input$home_example, {
    rv$request_example <- list(key = input$home_example, nonce = runif(1))
  }, ignoreInit = TRUE)

  # ── Sidebar ────────────────────────────────────────────────────────────────
  status <- reactive(nav_status(rv))

  output$sidebar_nav <- renderUI({
    st     <- status()
    active <- active_page()
    home_item <- list(value = "home", label = "Home", icon = "house", needs = "none",
                      desc = "Overview, examples and workflow progress.")
    tagList(
      div(class = "mt-2", sidebar_button(home_item, "ready", active)),
      lapply(NAV_GROUPS, function(g) {
        tagList(
          div(class = "cl-nav-group-label", g$label),
          lapply(g$items, function(it) sidebar_button(it, st[[it$value]], active))
        )
      })
    )
  })

  # ── Context bar: what is loaded / estimated / trustworthy ──────────────────
  output$context_bar <- renderUI({
    st <- status()

    data_chip <- if (is.null(rv$data)) {
      tags$span(class = "cl-chip cl-chip-empty", bsicons::bs_icon("database"), "No data — import to begin")
    } else {
      n_inc <- if (!is.null(rv$var_manifest))
        sum(vapply(rv$var_manifest, function(v) isTRUE(v$include), logical(1))) else NA
      tags$span(class = "cl-chip", title = "Loaded dataset (rows × columns; variables included in the network)",
                bsicons::bs_icon("database"),
                tags$b(rv$data_name %||% "data"),
                sprintf("%s × %s", format(nrow(rv$data), big.mark = ","), ncol(rv$data)),
                if (!is.na(n_inc)) sprintf("· %d included", n_inc))
    }

    net_chip <- if (is.null(rv$network_object)) {
      tags$span(class = "cl-chip cl-chip-empty", bsicons::bs_icon("diagram-3"), "No network yet")
    } else {
      wm <- rv$weight_matrix
      p  <- if (!is.null(wm)) ncol(wm) else NA
      e  <- if (!is.null(wm)) sum(wm[upper.tri(wm)] != 0, na.rm = TRUE) else NA
      method_lbl <- switch(rv$network_method %||% "", ebicglasso = "EBICglasso", pcor = "Partial corr.",
                           ising = "Ising", mgm = "MGM", cor = "Correlation", bggm = "Bayesian GGM",
                           rv$network_method %||% "network")
      tags$span(class = "cl-chip cl-chip-ok", title = "Current network",
                bsicons::bs_icon("diagram-3"), tags$b(method_lbl),
                if (!is.na(p)) sprintf("%d nodes · %d edges", p, e))
    }

    cs_chip <- if (!is.null(rv$cs_coefficients)) {
      cs <- rv$cs_coefficients
      val <- suppressWarnings(as.numeric(unlist(cs[["strength"]] %||% cs[["Strength"]] %||% cs[[1]]))[1])
      if (!is.na(val)) {
        cls <- if (val >= 0.5) "cl-chip-ok" else if (val >= 0.25) "cl-chip-warn" else "cl-chip-bad"
        tags$span(class = paste("cl-chip", cls),
                  title = "Correlation-stability coefficient for strength. ≥0.25 is the minimum for interpreting centrality; ≥0.5 is good.",
                  bsicons::bs_icon("shield-check"), sprintf("CS = %.2f", val))
      }
    }

    stale_names <- names(st)[st == "stale"]
    stale_chip <- if (length(stale_names) > 0) {
      tags$span(class = "cl-chip cl-chip-warn",
                title = paste("Re-run:", paste(NAV_ITEMS[stale_names] |> vapply(`[[`, "", "label"), collapse = ", ")),
                bsicons::bs_icon("exclamation-triangle"), sprintf("%d result(s) out of date", length(stale_names)))
    }

    tagList(data_chip, net_chip, cs_chip, stale_chip)
  })

  # ── Unsaved-changes tracking ───────────────────────────────────────────────
  state_sig <- reactive({
    paste(rv$data_name, rv$estimation_id, !is.null(rv$centrality_df), !is.null(rv$community_membership),
          !is.null(rv$bridge_result), !is.null(rv$r2_values), !is.null(rv$boot_accuracy),
          !is.null(rv$cs_coefficients), !is.null(rv$dag_object), length(rv$batch_networks),
          length(rv$decision_log), length(rv$variable_presets), sep = "|")
  })
  saved_sig <- reactiveVal(NULL)
  is_dirty  <- reactive(!is.null(rv$data) && !identical(state_sig(), saved_sig()))

  output$topbar_actions <- renderUI({
    tagList(
      if (!is.null(rv$data))
        tags$button(type = "button", class = "btn btn-primary btn-sm",
                    onclick = "Shiny.setInputValue('pipeline_open', Math.random(), {priority:'event'})",
                    `data-cl-tip-text` = "Run estimation, centrality, communities, bridge and predictability in one go.",
                    bsicons::bs_icon("play-fill"), tags$span(class = "cl-btn-text", " Run standard analysis")),
      if (!is.null(rv$data))
        tags$button(type = "button",
                    class = paste("btn btn-sm", if (is_dirty()) "btn-outline-primary" else "btn-outline-secondary"),
                    onclick = "Shiny.setInputValue('quick_save', Math.random(), {priority:'event'})",
                    `data-cl-tip-text` = "Saves the WHOLE PROJECT (data, settings and every result) so you can reopen it later (Ctrl/Cmd + S). Variable setup on the Import page is applied automatically and does not need this button.",
                    bsicons::bs_icon(if (is_dirty()) "floppy" else "check2"),
                    tags$span(class = "cl-btn-text", if (is_dirty()) " Save project" else " Project saved"))
    )
  })

  output$project_chip <- renderUI({
    div(class = "cl-project-chip",
        if (is.null(rv$project_name)) "Unsaved project" else tagList("Project: ", tags$b(rv$project_name)))
  })

  # ── Auto-save (private per browser; ISO 9241-110 robustness) ──────────────
  # Keyed by a random per-browser id (localStorage) so that, on a shared
  # server, one user's autosave can never be offered to another user.
  autosave_path <- reactive({
    req(input$client_id)
    id <- gsub("[^A-Za-z0-9-]", "", input$client_id)
    file.path(project_store_dir(), paste0("autosave_", substr(id, 1, 60), ".rds"))
  })

  autosave_timer <- reactiveTimer(120000)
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
    removeModal()
    tryCatch(file.remove(autosave_path()), error = function(e) NULL)
  }, ignoreInit = TRUE)

  # ── Named projects ─────────────────────────────────────────────────────────
  projects_version <- reactiveVal(0L)

  save_project_as <- function(name) {
    snap <- reactiveValuesToList(rv)
    snap$shown_alerts <- NULL
    snap$project_name <- name
    tryCatch({
      save_project_snapshot(snap, name, dir = project_store_dir())
      rv$project_name <- name
      saved_sig(isolate(state_sig()))
      projects_version(projects_version() + 1L)
      TRUE
    }, error = function(e) {
      showNotification(paste("Could not save project:", conditionMessage(e)), type = "error", duration = NULL)
      FALSE
    })
  }

  show_projects_modal <- function() {
    showModal(modalDialog(
      title = tags$span(bsicons::bs_icon("folder2-open"), " Projects"),
      size = "l", easyClose = TRUE,
      div(
        class = "d-flex gap-2 mb-2 align-items-start",
        textInput("new_project_name", NULL, value = rv$project_name %||% "",
                  placeholder = 'Project name (e.g. "Depression Study")', width = "100%"),
        actionButton("save_project_btn", "Save current session", class = "btn-primary text-nowrap",
                     icon = icon("floppy-disk"))
      ),
      div(class = "small text-muted mb-2",
          "Projects keep your data, settings and every result, and survive app restarts. ",
          "Saving under an existing name overwrites that project."),
      div(class = "small text-muted mb-3",
          bsicons::bs_icon("hdd"), " Saved projects are stored on this computer in ",
          tags$code(project_store_dir()), "."),
      div(
        class = "p-3 mb-3 rounded", style = "border:1px dashed var(--cl-border-strong); background:var(--cl-surface-2);",
        div(class = "fw-semibold mb-1", bsicons::bs_icon("file-earmark-arrow-down"), " Keep a copy as a file"),
        div(class = "small text-muted mb-2",
            "Download the current project as a single .cleome file to back it up, move it to another computer or share it. ",
            "Open it again later with the upload box below."),
        div(class = "d-flex gap-3 flex-wrap align-items-start",
            downloadButton("dl_current_project", "Download current project (.cleome)", class = "btn-outline-primary btn-sm"),
            fileInput("upload_project_file", NULL, buttonLabel = "Open a project file\u2026", placeholder = ".cleome",
                      accept = c(".cleome", ".rds"), width = "320px"))
      ),
      tags$hr(),
      uiOutput("saved_projects_table"),
      footer = modalButton("Close")
    ))
  }

  observeEvent(input$open_projects_modal, show_projects_modal(), ignoreInit = TRUE)

  observeEvent(input$quick_save, {
    if (is.null(rv$data)) {
      showNotification("Nothing to save yet — import data first.", type = "warning", duration = 4)
      return()
    }
    if (is.null(rv$project_name)) {
      show_projects_modal()
    } else if (save_project_as(rv$project_name)) {
      showNotification(sprintf('Saved "%s".', rv$project_name), type = "message", duration = 3)
    }
  }, ignoreInit = TRUE)

  observeEvent(input$save_project_btn, {
    name <- trimws(input$new_project_name %||% "")
    if (nchar(name) == 0) {
      showNotification("Enter a project name before saving.", type = "warning", duration = 5)
      return()
    }
    if (save_project_as(name)) {
      showNotification(sprintf('Saved as "%s".', name), type = "message", duration = 4)
    }
  }, ignoreInit = TRUE)

  output$saved_projects_table <- renderUI({
    projects_version()
    projects <- tryCatch(list_saved_projects(project_store_dir()), error = function(e) NULL)
    if (is.null(projects) || nrow(projects) == 0) {
      return(div(class = "text-muted small", "No saved projects yet — name and save your current session above."))
    }
    register_project_downloads(projects)
    tags$table(
      class = "table table-sm table-hover align-middle",
      tags$thead(tags$tr(tags$th("Name"), tags$th("Saved"), tags$th("Size"), tags$th(""))),
      tags$tbody(lapply(seq_len(nrow(projects)), function(i) {
        p <- projects[i, ]
        tags$tr(
          tags$td(tags$b(p$Name)),
          tags$td(class = "small text-muted", format(p$SavedAt, "%Y-%m-%d %H:%M")),
          tags$td(class = "small text-muted", sprintf("%.1f MB", p$SizeBytes / 1024^2)),
          tags$td(class = "text-end",
            tags$button(type = "button", class = "btn btn-sm btn-outline-primary me-1",
                        onclick = sprintf("Shiny.setInputValue('project_action', 'load:%s', {priority: 'event'});", p$Slug),
                        "Open"),
            downloadButton(paste0("dl_proj_", p$Slug), "File", class = "btn-sm btn-outline-secondary me-1"),
            tags$button(type = "button", class = "btn btn-sm btn-outline-danger",
                        onclick = sprintf("Shiny.setInputValue('project_action', 'askdelete:%s', {priority: 'event'});", p$Slug),
                        "Delete"))
        )
      }))
    )
  })

  observeEvent(input$project_action, {
    parts  <- strsplit(input$project_action, ":", fixed = TRUE)[[1]]
    action <- parts[1]
    slug   <- paste(parts[-1], collapse = ":")

    if (action == "load") {
      snap <- load_project_snapshot(slug, dir = project_store_dir())
      if (is.null(snap)) {
        showNotification("Could not open that project — it may have been deleted.", type = "error", duration = 8)
        return()
      }
      apply_snapshot(snap)
      lst <- tryCatch(list_saved_projects(project_store_dir()), error = function(e) NULL)
      nm  <- if (!is.null(lst)) lst$Name[match(slug, lst$Slug)] else NA
      rv$project_name <- if (!is.na(nm)) nm else snap$project_name
      saved_sig(isolate(state_sig()))
      removeModal()
      showNotification("Project opened.", type = "message", duration = 4)
    } else if (action == "askdelete") {
      lst <- tryCatch(list_saved_projects(project_store_dir()), error = function(e) NULL)
      nm  <- if (!is.null(lst)) lst$Name[match(slug, lst$Slug)] else slug
      showModal(modalDialog(
        title = "Delete project?",
        sprintf('"%s" will be permanently deleted. This cannot be undone.', nm),
        footer = tagList(
          actionButton("confirm_delete_project", "Delete", class = "btn-danger"),
          actionButton("cancel_delete_project", "Keep it", class = "btn-secondary")
        )
      ))
      session$userData$pending_delete <- slug
    } else if (action == "delete") {
      ok <- tryCatch(delete_project(slug, dir = project_store_dir()), error = function(e) FALSE)
      if (isTRUE(ok)) {
        showNotification("Project deleted.", type = "message", duration = 4)
        projects_version(projects_version() + 1L)
      } else {
        showNotification("Could not delete that project.", type = "warning", duration = 6)
      }
    }
  }, ignoreInit = TRUE)

  observeEvent(input$confirm_delete_project, {
    slug <- session$userData$pending_delete
    session$userData$pending_delete <- NULL
    ok <- tryCatch(delete_project(slug, dir = project_store_dir()), error = function(e) FALSE)
    showNotification(if (isTRUE(ok)) "Project deleted." else "Could not delete that project.",
                     type = if (isTRUE(ok)) "message" else "warning", duration = 4)
    projects_version(projects_version() + 1L)
    show_projects_modal()
  }, ignoreInit = TRUE)
  observeEvent(input$cancel_delete_project, show_projects_modal(), ignoreInit = TRUE)

  # ── Project files: download the current project / open one from disk ───────
  output$dl_current_project <- downloadHandler(
    filename = function() sprintf("%s (%s).cleome", rv$project_name %||% "Cleome project", format(Sys.Date(), "%Y-%m-%d")),
    content = function(file) {
      snap <- reactiveValuesToList(rv)
      snap$shown_alerts <- NULL
      saveRDS(project_file_wrap(snap, rv$project_name), file)
    }
  )

  observeEvent(input$upload_project_file, {
    up <- input$upload_project_file
    req(up)
    res <- project_file_read(up$datapath)
    if (!is.null(res$error)) {
      showNotification(res$error, type = "error", duration = 8)
      return()
    }
    apply_snapshot(res$snapshot)
    nm <- res$name
    rv$project_name <- if (!is.null(nm) && nzchar(nm)) nm else tools::file_path_sans_ext(up$name)
    saved_sig(isolate(state_sig()))
    removeModal()
    showNotification(sprintf('Opened project "%s".', rv$project_name), type = "message", duration = 5)
  }, ignoreInit = TRUE)

  # One download handler per stored project (registered when the list renders)
  registered_project_dl <- character()
  register_project_downloads <- function(projects) {
    for (i in seq_len(nrow(projects))) local({
      sl <- projects$Slug[i]; nm <- projects$Name[i]
      id <- paste0("dl_proj_", sl)
      if (!(id %in% registered_project_dl)) {
        registered_project_dl <<- c(registered_project_dl, id)
        output[[id]] <- downloadHandler(
          filename = function() sprintf("%s.cleome", nm),
          content = function(file) {
            snap <- load_project_snapshot(sl, dir = project_store_dir())
            req(snap)
            saveRDS(project_file_wrap(snap, nm), file)
          }
        )
      }
    })
  }

  output$autosave_indicator <- renderUI({
    tags$span(
      class = "pn-autosave-indicator", style = "opacity:0;", id = "pn-autosave-text",
      bsicons::bs_icon("cloud-check"), " Autosaved"
    )
  })

  observeEvent(input$dark_mode_state, rv$dark_mode <- isTRUE(input$dark_mode_state), ignoreInit = TRUE)

  # ── Module servers ────────────────────────────────────────────────────────
  homeServer(          "home",    rv)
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
