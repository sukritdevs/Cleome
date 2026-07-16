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
source("R/modules/mod_import.R")
source("R/modules/mod_diagnostics.R")
source("R/modules/mod_estimation.R")
source("R/modules/mod_visualization.R")
source("R/modules/mod_centrality.R")
source("R/modules/mod_stability.R")
source("R/modules/mod_communities.R")
source("R/modules/mod_bridge.R")
source("R/modules/mod_predictability.R")
source("R/modules/mod_comparison.R")
source("R/modules/mod_reporting.R")
source("R/modules/mod_decisionlog.R")

# ── Inline UI helpers (must be defined before ui) ────────────────────────────
glossaryUI_inline <- function() {
  terms <- list(
    "Edge weight"         = "A number representing the strength of a connection between two nodes in the network. In partial correlation networks, edge weights are partial correlations (ranging from -1 to +1).",
    "Partial correlation" = "The correlation between two variables after statistically controlling for all other variables in the network. This is what EBICglasso estimates.",
    "Regularisation"      = "A mathematical technique that shrinks weak or uncertain edges to zero to produce a sparse, interpretable network. LASSO is the regularisation method used in EBICglasso.",
    "EBIC"                = "Extended Bayesian Information Criterion — a statistical criterion used to select the best-fitting sparse network from many candidates. The gamma parameter controls how strongly EBIC penalises complexity.",
    "Centrality"          = "A family of measures that quantify how important a node is in the network. Different measures capture different aspects of importance (e.g., direct connections vs. indirect paths).",
    "Strength"            = "The sum of absolute edge weights connected to a node. The most stable and recommended centrality measure for psychological networks.",
    "Expected Influence"  = "Like strength, but preserving the sign of edges. Nodes with many negative connections can have low or negative expected influence.",
    "Bootstrap"           = "A statistical method that re-estimates the network on many resampled versions of the data to quantify uncertainty (confidence intervals).",
    "CS-coefficient"      = "Correlation Stability coefficient — the largest proportion of participants that can be dropped while the centrality rankings remain stable (correlation >= 0.70). Values below 0.25 indicate unacceptable instability.",
    "Modularity"          = "A measure of how clearly a network separates into communities. Higher modularity = denser within-community connections relative to between-community connections.",
    "Bridge centrality"   = "Measures that quantify how strongly a node is connected to nodes in OTHER communities. Proposed as a transdiagnostic intervention target (but interpret with caution).",
    "Predictability (R2)" = "For each node, the proportion of its variance explained by the other nodes in the network via nodewise regression.",
    "Ergodicity"          = "The assumption that group-level patterns generalise to individual-level dynamics over time. This assumption is likely violated in most psychological contexts.",
    "GGM"                 = "Gaussian Graphical Model — the class of network models that estimates partial correlations between continuous variables.",
    "EGA"                 = "Exploratory Graph Analysis — a method that uses community detection on a GGM to identify psychological dimensions (an alternative to exploratory factor analysis).",
    "NCT"                 = "Network Comparison Test — a permutation-based statistical test for whether two networks differ significantly in structure, global strength, or specific edges.",
    "Walktrap"            = "A community detection algorithm based on random walks through the network. The default and most widely used algorithm in psychological network analysis.",
    "Goldbricker"         = "A redundancy detection algorithm (EGAnet) that identifies variable pairs with very similar bivariate correlation profiles (r > 0.90)."
  )

  div(
    h4("Glossary of Key Terms"),
    div(
      class = "accordion",
      id    = "glossary_acc",
      lapply(names(terms), function(term) {
        safe_id <- paste0("g_", gsub("[^a-zA-Z0-9]", "_", term))
        div(
          class = "accordion-item",
          tags$h2(
            class = "accordion-header",
            tags$button(
              class = "accordion-button collapsed",
              `data-bs-toggle` = "collapse",
              `data-bs-target` = paste0("#", safe_id),
              tags$b(term)
            )
          ),
          div(
            id    = safe_id,
            class = "accordion-collapse collapse",
            `data-bs-parent` = "#glossary_acc",
            div(class = "accordion-body text-secondary", terms[[term]])
          )
        )
      })
    )
  )
}

referencesUI_inline <- function() {
  div(
    h4("Key References & Recommended Reading"),
    card(
      card_header(tags$b("Foundational")),
      card_body(tags$ul(
        tags$li(tags$a("Borsboom (2017) — A network theory of mental disorders",
                        href = "https://doi.org/10.1177/1745691616672054", target = "_blank")),
        tags$li(tags$a("Fried et al. (2017) — Moving beyond depression",
                        href = "https://doi.org/10.1017/S0033291717002550", target = "_blank"))
      ))
    ),
    card(
      class = "mt-3",
      card_header(tags$b("Methodological")),
      card_body(tags$ul(
        tags$li(tags$a("Epskamp & Fried (2018) — Tutorial on regularized partial correlation networks",
                        href = "https://doi.org/10.1080/00273171.2018.1454823", target = "_blank")),
        tags$li(tags$a("Epskamp et al. (2018) — bootnet",
                        href = "https://doi.org/10.3758/s13428-017-0862-1", target = "_blank")),
        tags$li(tags$a("Robinaugh et al. (2016) — Expected Influence",
                        href = "https://doi.org/10.1017/S0033291715002974", target = "_blank")),
        tags$li(tags$a("Jones et al. (2019) — Bridge centrality",
                        href = "https://doi.org/10.1080/00273171.2019.1614898", target = "_blank")),
        tags$li(tags$a("Haslbeck & Fried (2017) — Node predictability",
                        href = "https://doi.org/10.1371/journal.pone.0172915", target = "_blank")),
        tags$li(tags$a("van Borkulo et al. (2022) — Network Comparison Test",
                        href = "https://doi.org/10.1177/25152459211081396", target = "_blank"))
      ))
    ),
    card(
      class = "mt-3",
      card_header(tags$b("Critical Perspectives")),
      card_body(tags$ul(
        tags$li(tags$a("Bringmann et al. (2019) — What do centrality measures measure?",
                        href = "https://doi.org/10.1177/0956797619867226", target = "_blank")),
        tags$li(tags$a("Forbes et al. (2017/2019) — Replicability of network structures",
                        href = "https://doi.org/10.1080/00273171.2019.1672515", target = "_blank")),
        tags$li(tags$a("Fried & Cramer (2017) — Moving forward",
                        href = "https://doi.org/10.1177/1745691617729050", target = "_blank")),
        tags$li(tags$a("Fisher et al. (2018) — Lack of group-to-individual generalizability",
                        href = "https://doi.org/10.1037/abn0000348", target = "_blank")),
        tags$li(tags$a("Williams et al. (2019) — Limitations of penalized likelihood approaches",
                        href = "https://doi.org/10.1080/00273171.2019.1575716", target = "_blank"))
      ))
    ),
    card(
      class = "mt-3",
      card_header(tags$b("Advanced")),
      card_body(tags$ul(
        tags$li(tags$a("Golino & Epskamp (2017) — Exploratory Graph Analysis",
                        href = "https://doi.org/10.1371/journal.pone.0174035", target = "_blank")),
        tags$li(tags$a("Christensen & Golino (2021) — Bootstrap EGA stability",
                        href = "https://doi.org/10.1037/met0000380", target = "_blank")),
        tags$li(tags$a("Williams et al. (2020) — BGGM",
                        href = "https://doi.org/10.1177/2515245920930289", target = "_blank")),
        tags$li(tags$a("Haslbeck & Waldorp (2020) — mgm",
                        href = "https://doi.org/10.3758/s13428-015-0594-5", target = "_blank")),
        tags$li(tags$a("Williams & Rast (2020) — Rethinking partial correlation networks",
                        href = "https://doi.org/10.1111/bmsp.12186", target = "_blank"))
      ))
    )
  )
}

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

  # ── Step 1: Import ──────────────────────────────────────────────────────────
  nav_panel(
    title = tags$span(bsicons::bs_icon("upload"), " 1 Import"),
    value = "import",
    div(class = "container-fluid py-3", importUI("import"))
  ),

  # ── Step 2: Diagnostics ─────────────────────────────────────────────────────
  nav_panel(
    title = tags$span(bsicons::bs_icon("clipboard-data"), " 2 Diagnostics"),
    value = "diagnostics",
    div(class = "container-fluid py-3", diagnosticsUI("diag"))
  ),

  # ── Step 3: Estimation ──────────────────────────────────────────────────────
  nav_panel(
    title = tags$span(bsicons::bs_icon("diagram-3"), " 3 Estimate"),
    value = "estimation",
    div(class = "container-fluid py-3", estimationUI("est"))
  ),

  nav_panel(
    title = tags$span(bsicons::bs_icon("eye"), " 4 Visualise"),
    value = "visualize",
    div(class = "container-fluid py-3", visualizationUI("viz"))
  ),
  nav_panel(
    title = tags$span(bsicons::bs_icon("shield-check"), " 5 Stability"),
    value = "stability",
    div(class = "container-fluid py-3", stabilityUI("stab"))
  ),
  nav_panel(
    title = tags$span(bsicons::bs_icon("star"), " 6 Centrality"),
    value = "centrality",
    div(class = "container-fluid py-3", centralityUI("cen"))
  ),
  nav_panel(
    title = tags$span(bsicons::bs_icon("grid"), " 7 Communities"),
    value = "communities",
    div(class = "container-fluid py-3", communitiesUI("comm"))
  ),
  nav_panel(
    title = tags$span(bsicons::bs_icon("link"), " 8 Bridge"),
    value = "bridge",
    div(class = "container-fluid py-3", bridgeUI("bridge"))
  ),
  nav_panel(
    title = tags$span(bsicons::bs_icon("bullseye"), " 9 Predict"),
    value = "predictability",
    div(class = "container-fluid py-3", predictabilityUI("pred"))
  ),
  nav_panel(
    title = tags$span(bsicons::bs_icon("arrow-left-right"), " 10 Compare"),
    value = "comparison",
    div(class = "container-fluid py-3", comparisonUI("comp"))
  ),
  nav_panel(
    title = tags$span(bsicons::bs_icon("file-earmark-pdf"), " 11 Report"),
    value = "report",
    div(class = "container-fluid py-3", reportingUI("rep"))
  ),

  nav_panel(
    title = tags$span(bsicons::bs_icon("book"), " Glossary"),
    value = "glossary",
    div(class = "container-fluid py-3", glossaryUI_inline())
  ),

  nav_panel(
    title = tags$span(bsicons::bs_icon("journal-bookmark"), " References"),
    value = "references",
    div(class = "container-fluid py-3", referencesUI_inline())
  ),

  nav_spacer(),
  nav_item(uiOutput("autosave_indicator")),
  nav_item(
    tags$span(
      id      = "dark_mode_btn",
      class   = "nav-link text-light px-2",
      title   = "Toggle dark mode",
      style   = "cursor:pointer;",
      onclick = "Shiny.setInputValue('toggle_dark_mode', Math.random());",
      bsicons::bs_icon("moon-stars-fill")
    )
  ),
  nav_item(
    tags$a(
      class  = "nav-link text-light",
      href   = "https://github.com",
      target = "_blank",
      bsicons::bs_icon("github"), " Source"
    )
  )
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
