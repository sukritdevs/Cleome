# ─────────────────────────────────────────────────────────────────────────────
# Cleome — A Network Analysis Tool
# Psychological Network Analysis Platform — R + Shiny
# ─────────────────────────────────────────────────────────────────────────────

# ── Package check & auto-install (must run before any library() call) ─────────
source("R/setup/packages.R", local = FALSE)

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
source("R/helpers/variable_presets.R")
source("R/helpers/network_estimation_core.R")
source("R/helpers/download_naming.R")
source("R/helpers/result_importance.R")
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
app_theme <- bs_theme(
  version    = 5,
  bootswatch = "flatly",
  primary    = "#3498db",
  secondary  = "#95a5a6",
  success    = "#27ae60",
  danger     = "#c0392b",
  warning    = "#e67e22",
  info       = "#2980b9",
  base_font  = font_google("Inter"),
  `enable-rounded` = TRUE
)

# ── UI ────────────────────────────────────────────────────────────────────────
ui <- page_navbar(
  id    = "main_nav",
  title = tags$span(
    tags$b("Cleome", class = "text-primary"),
    tags$span(" · a network analysis tool", class = "text-secondary")
  ),
  theme        = app_theme,
  window_title = "Cleome",
  lang         = "en",
  navbar_options = navbar_options(bg = "#2c3e50"),

  # Include custom CSS, JS, shinyjs, shinyFeedback
  header = tagList(
    tags$head(
      tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
      tags$link(rel = "stylesheet", href = "custom.css"),
      tags$link(
        rel  = "stylesheet",
        href = "https://cdn.jsdelivr.net/npm/bootstrap-icons@1.11.3/font/bootstrap-icons.min.css"
      ),
      tags$script(src = "js/picker_shiftclick.js"),
      tags$script(src = "js/ui_helpers.js"),
      tags$script(src = "js/var_search.js"),
      tags$script(src = "js/switch_shiftclick.js"),
      tags$script(src = "js/app_ux.js")
    ),
    useShinyjs(),
    useShinyFeedback()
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
    if (is.null(rv$network_object) && is.null(rv$data)) return()
    snap <- reactiveValuesToList(rv)
    snap$shown_alerts <- NULL
    tryCatch(saveRDS(snap, .autosave_path), error = function(e) NULL)
    shinyjs::runjs("var ind = document.getElementById('pn-autosave-text'); if(ind){ ind.style.opacity='1'; setTimeout(function(){ ind.style.opacity='0'; }, 3000); }")
  })

  # On startup: offer session restore if a save exists
  session$onFlushed(function() {
    if (file.exists(.autosave_path)) {
      showModal(modalDialog(
        title = tags$span(bsicons::bs_icon("cloud-arrow-up"), " Restore Previous Session?"),
        tags$p("A saved session from your last visit was found."),
        tags$p(class = "text-muted small",
               "Restoring will reload your data and network. Click 'Start Fresh' to begin a new analysis."),
        footer = tagList(
          actionButton("restore_session", "Restore Session", class = "btn-primary"),
          tags$button(type = "button", class = "btn btn-secondary ms-2",
                      `data-bs-dismiss` = "modal", "Start Fresh"),
          tags$button(type = "button", class = "btn btn-sm btn-outline-danger ms-3",
                      onclick = sprintf("Shiny.setInputValue('delete_autosave', Math.random()); bootstrap.Modal.getInstance(document.getElementById('%s')).hide();",
                                        "shiny-modal"),
                      "Delete saved session")
        ),
        easyClose = FALSE
      ))
    }
  }, once = TRUE)

  observeEvent(input$restore_session, {
    removeModal()
    tryCatch({
      snap <- readRDS(.autosave_path)
      for (nm in names(snap)) {
        tryCatch(rv[[nm]] <- snap[[nm]], error = function(e) NULL)
      }
      showNotification("Session restored successfully.", type = "message", duration = 5)
    }, error = function(e) {
      showNotification("Could not restore session — starting fresh.", type = "warning", duration = 8)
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

  # -- Dark mode toggle ---------------------------------------------------------
  # Persists preference to localStorage via app_ux.js custom message handler.
  # Evidence: Shieh & Ko (2005) Ergonomics — dark mode reduces eye strain.
  observeEvent(input$toggle_dark_mode, {
    rv$dark_mode <- !isTRUE(rv$dark_mode)
    session$sendCustomMessage("pn_set_dark_mode", rv$dark_mode)
  }, ignoreInit = TRUE)

  # On session init: read stored preference from localStorage
  observeEvent(input$dark_mode_stored, {
    if (identical(input$dark_mode_stored, "1")) {
      rv$dark_mode <- TRUE
      session$sendCustomMessage("pn_set_dark_mode", TRUE)
    }
  }, ignoreInit = TRUE, once = TRUE)


  # ── Tab navigation (triggered by "Go there" buttons in modules) ──────────
  observeEvent(input$pn_navigate_to, {
    nav_select("main_nav", input$pn_navigate_to)
  }, ignoreInit = TRUE, ignoreNULL = TRUE)

  # ── Module servers ────────────────────────────────────────────────────────
  importServer(        "import",  rv)
  diagnosticsServer(   "diag",    rv)
  estimationServer(    "est",     rv)
  dagServer(           "dag",     rv)
  batchServer(         "batch",   rv)
  visualizationServer( "viz",     rv)
  centralityServer(    "cen",     rv)
  stabilityServer(     "stab",    rv)
  communitiesServer(   "comm",    rv)
  bridgeServer(        "bridge",  rv)
  predictabilityServer("pred",    rv)
  comparisonServer(    "comp",    rv)
  reportingServer(     "rep",     rv)
  decisionlogServer(   "decisionlog", rv)
}

shinyApp(ui = ui, server = server)

# End of file
