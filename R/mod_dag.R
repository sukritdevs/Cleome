#' @include mod_estimation.R
NULL

# Module — DAG (Directed Acyclic Graph) Estimation
#
# A parallel / alternative analysis to Step 3 (undirected GGM/Ising/MGM
# networks). Estimates a directed or partially-directed graph from
# cross-sectional data using either:
#   - PC algorithm (constraint-based causal discovery) via pcalg::pc()
#   - Hill-climbing (score-based structure learning) via bnlearn::hc(),
#     either a single fit or bnlearn's own bootstrap-and-average procedure
#     (bnlearn::boot.strength() + bnlearn::averaged.network()), replicating
#     Ganai (2025) — see REFS$ganai_autism_psychosis_dag.
#
# Both pcalg and bnlearn are OPTIONAL dependencies (see R/setup/packages.R
# .PN_OPTIONAL and install_packages.R for install paths) and are guarded
# with requireNamespace() throughout. pcalg is a Bioconductor package with
# heavier install friction (needs BiocManager + the 'graph'/'RBGL'
# packages) — the UI shows install guidance rather than erroring when it's
# missing. bnlearn and huge (the optional nonparanormal-transform package,
# also guarded with requireNamespace()) are normal CRAN packages.
#
# Results are written to dedicated rv$dag_* fields and deliberately do NOT
# touch rv$network_object / rv$weight_matrix (the undirected-GGM pipeline's
# fields) — Steps 4-9 (Visualise/Stability/Centrality/Communities/Bridge/
# Predictability) all gate on those fields and assume an undirected weight
# matrix, so a DAG must not feed into them.

# ── UI ────────────────────────────────────────────────────────────────────────

dagUI <- function(id) {
  ns <- NS(id)

  tagList(
    page_header("dag"),

    critical_warning(
      tagList(
        "This is exploratory, hypothesis-generating output, not confirmatory causal evidence — it ",
        "requires causal sufficiency, acyclicity, and faithfulness assumptions that are frequently ",
        "questionable for psychological constructs (",
        tags$a(REFS$spirtes_glymour_scheines[1], href = REFS$spirtes_glymour_scheines[2], target = "_blank"),
        "; ",
        tags$a(REFS$ryan_causal_network[1], href = REFS$ryan_causal_network[2], target = "_blank"),
        ")."
      )
    ),

    uiOutput(ns("dag_body"))
  )
}

# ── Server ────────────────────────────────────────────────────────────────────

dagServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Explains whichever hill-climbing score function is CURRENTLY selected —
    # previously this text was hardcoded to describe BIC-Gaussian only, so
    # switching the dropdown to AIC/log-likelihood/BGe left the on-screen
    # explanation silently wrong (still describing BIC). Each entry is the
    # plain-language meaning of the score plus how it differs from BIC, with
    # its own citation.
    output$hc_score_explainer <- renderUI({
      score <- input$hc_score %||% "bic-g"
      switch(score,
        "bic-g" = div(class = "small text-muted mb-2",
          tags$b("BIC — Gaussian"), " (recommended): penalises model fit (log-likelihood) by ",
          tags$code("(k/2) * log(n)"), " per parameter — the standard, most conservative default for ",
          "continuous data, and the score used in the psychopathology DAG literature this app's ",
          "bootstrap-and-threshold defaults are modelled on. See ",
          tags$a(REFS$scutari_bnlearn[1], href = REFS$scutari_bnlearn[2], target = "_blank"), "."),
        "aic-g" = div(class = "small text-muted mb-2",
          tags$b("AIC — Gaussian"), ": penalises model fit by a flat 1 point per ",
          "parameter, regardless of sample size — a lighter penalty than BIC, so AIC tends to select ",
          "denser graphs (more edges) than BIC on the same data. Prefer this only if you have a specific ",
          "reason to favour sensitivity (fewer missed edges) over parsimony. See ",
          tags$a(REFS$scutari_bnlearn[1], href = REFS$scutari_bnlearn[2], target = "_blank"), "."),
        "loglik-g" = div(class = "small text-muted mb-2",
          tags$b("Log-likelihood — Gaussian"), ": raw model fit with ", tags$em("no"), " complexity penalty at ",
          "all — the search will keep adding edges as long as they improve fit even fractionally, and will ",
          "tend to converge on a near-fully-connected (badly overfit) graph. Included mainly for teaching/",
          "comparison purposes; not recommended for a reportable final DAG. See ",
          tags$a(REFS$scutari_bnlearn[1], href = REFS$scutari_bnlearn[2], target = "_blank"), "."),
        "bge" = div(class = "small text-muted mb-2",
          tags$b("Bayesian Gaussian equivalent (BGe)"), ": a fully Bayesian score — it integrates over the ",
          "model's parameters under a Gaussian-Wishart prior rather than penalising a single maximum-",
          "likelihood fit, so it naturally accounts for parameter uncertainty (useful with smaller samples) ",
          "instead of applying a fixed per-parameter penalty like BIC/AIC. Requires choosing implicit prior ",
          "hyperparameters (bnlearn uses sensible defaults) — see ",
          tags$a(REFS$geiger_heckerman_bge[1], href = REFS$geiger_heckerman_bge[2], target = "_blank"),
          " and ", tags$a(REFS$scutari_bnlearn[1], href = REFS$scutari_bnlearn[2], target = "_blank"), "."),
        div(class = "small text-muted mb-2", "Select a score function above for an explanation.")
      )
    })

    # ── Gate + main body ──────────────────────────────────────────────────────
    # DAG estimation is runnable independently of whether Step 3's GGM has
    # been run — it only needs imported data, not rv$network_object. Gate on
    # rv$data (set immediately on upload), not rv$data_processed (only set
    # once a missing-data strategy is explicitly applied in Step 1) — the
    # run_dag observer below already falls back to rv$data via
    # `rv$data_processed %||% rv$data`, so the gate must match that fallback
    # or it incorrectly blocks users who haven't run a missing-data step yet.
    output$dag_body <- renderUI({
      if (is.null(rv$data) && is.null(rv$data_processed)) {
        return(div(class = "alert alert-info",
                    bsicons::bs_icon("info-circle"),
                    " Please import data in Import before estimating a DAG."))
      }

      pc_avail   <- requireNamespace("pcalg", quietly = TRUE)
      hc_avail   <- requireNamespace("bnlearn", quietly = TRUE)
      huge_avail <- requireNamespace("huge", quietly = TRUE)

      if (!pc_avail && !hc_avail) {
        return(div(
          class = "alert alert-warning",
          bsicons::bs_icon("exclamation-triangle-fill"),
          tags$b(" No DAG estimation package is installed. "),
          tags$p(class = "mb-1 mt-2",
            "Install at least one of the following to use this step:"),
          tags$ul(
            tags$li(tags$code('install.packages("bnlearn")'), " — Hill-climbing (score-based), installs trivially."),
            tags$li(
              "PC algorithm (constraint-based): ",
              tags$code('if (!requireNamespace("BiocManager", quietly = TRUE)) install.packages("BiocManager")'),
              tags$br(),
              tags$code('BiocManager::install("pcalg")')
            )
          )
        ))
      }

      layout_columns(
        col_widths = c(4, 8),

        # ── Left column: preprocessing + method ─────────────────────────────────
        tagList(
          card(
            card_header(tags$b("Preprocessing")),
            card_body(
              class = "p-2",
              checkboxInput(
                ns("dag_npn"),
                "Apply nonparanormal transformation before estimation (recommended for non-normal data)",
                value = FALSE
              ),
              div(class = "small text-muted",
                  "Applies ", tags$code("huge::huge.npn()"), " — a semiparametric Gaussian-copula ",
                  "transform — to every variable before building the correlation matrix (PC) or ",
                  "fitting hill-climbing/bootstrap models, following the preprocessing step used on ",
                  "non-normally distributed symptom data by ",
                  tags$a(REFS$ganai_autism_psychosis_dag[1], href = REFS$ganai_autism_psychosis_dag[2], target = "_blank"),
                  " before both network and DAG estimation."),
              if (!huge_avail)
                div(class = "text-muted small mt-1",
                    bsicons::bs_icon("info-circle"),
                    " Requires the 'huge' package, which is not installed — install with ",
                    tags$code('install.packages("huge")'),
                    ". Leaving this checked without it installed will be ignored (with a warning) at run time.")
            )
          ),

          card(
            class = "mt-3",
            card_header(tags$b("DAG Estimation Method")),
            card_body(
              class = "p-2",
              radioButtons(
                ns("dag_method"),
                label = NULL,
                choices = c(
                  if (pc_avail) c("PC Algorithm (constraint-based)" = "pc"),
                  if (hc_avail) c("Hill-Climbing (score-based)"     = "hc")
                ),
                selected = if (pc_avail) "pc" else "hc"
              ),
              if (!pc_avail)
                div(class = "text-muted small mt-1",
                    bsicons::bs_icon("info-circle"),
                    " PC algorithm unavailable — install with: ",
                    tags$code('if (!requireNamespace("BiocManager", quietly = TRUE)) install.packages("BiocManager")'),
                    "; then ", tags$code('BiocManager::install("pcalg")'), "."),
              if (!hc_avail)
                div(class = "text-muted small mt-1",
                    bsicons::bs_icon("info-circle"),
                    " Hill-climbing unavailable — install with ",
                    tags$code('install.packages("bnlearn")'), ".")
            )
          ),

          uiOutput(ns("var_preset_ui")),
          uiOutput(ns("dag_style_ui"))
        ),

        # ── Right column: params + run + results ────────────────────────────────
        tagList(
          uiOutput(ns("dag_method_params")),
          card(
            class = "mt-3",
            card_body(
              class = "p-3",
              layout_columns(
                col_widths = c(5, 7),
                actionButton(ns("run_dag"), "Run DAG Estimation",
                             class = "btn-primary btn-lg w-100",
                             icon  = icon("play-circle")),
                uiOutput(ns("dag_status"))
              ),
              uiOutput(ns("dag_boot_progress_ui")),
              uiOutput(ns("dag_boot_cores_note"))
            )
          ),
          uiOutput(ns("dag_results")),
          uiOutput(ns("dag_node_structure_ui")),
          uiOutput(ns("dag_compare_ui"))
        )
      )
    })

    # ── Variable subset (preset) selector — same pattern as Step 3 ────────────
    output$var_preset_ui <- renderUI({
      req(rv$var_manifest)
      choices <- c("All included variables" = "__all__", preset_choices(rv))
      card(
        class = "mt-3",
        card_header(tags$b("Variable Subset (optional)")),
        card_body(
          class = "p-2",
          selectInput(ns("dag_var_preset"), label = "Run this DAG estimation on:",
                      choices = choices, selected = isolate(input$dag_var_preset) %||% "__all__"),
          div(class = "small text-muted",
              "Scopes this DAG run to a saved variable preset (from Import) ",
              "instead of all currently included variables. Does not change your Import selections.")
        )
      )
    })

    # ── Method-specific parameters ─────────────────────────────────────────
    output$dag_method_params <- renderUI({
      req(input$dag_method)

      if (input$dag_method == "pc") {
        if (!requireNamespace("pcalg", quietly = TRUE)) {
          return(card(
            class = "mt-3",
            card_body(
              critical_warning(tagList(
                "The PC algorithm requires the 'pcalg' package, which is not installed. ",
                "Install it with: ",
                tags$code('if (!requireNamespace("BiocManager", quietly = TRUE)) install.packages("BiocManager")'),
                "; then ", tags$code('BiocManager::install("pcalg")'), "."
              ))
            )
          ))
        }
        card(
          class = "mt-3",
          card_header(tags$b("PC Algorithm Parameters")),
          card_body(
            div(class = "small text-muted mb-2",
                "Constraint-based: starts from a fully connected graph and removes edges between ",
                "pairs found conditionally independent, then orients what the data allow. Researchers ",
                "typically choose this when an explicit signal of directional ", tags$b("ambiguity"),
                " (an undirected CPDAG edge) is wanted rather than a forced single direction — for an ",
                "applied example on psychiatric symptom survey data, see ",
                tags$a(REFS$bebbington_dag_psychosis[1], href = REFS$bebbington_dag_psychosis[2], target = "_blank"),
                "."),
            numericInput(ns("pc_alpha"), "Significance level (alpha):", value = 0.05,
                         min = 0.001, max = 0.10, step = 0.005),
            div(class = "small text-muted mb-2",
                "The significance threshold used in each conditional-independence test. Lower alpha ",
                "(e.g. 0.01) removes more edges, yielding a sparser graph; higher alpha (e.g. 0.10) ",
                "retains more edges. alpha = 0.05 is the standard default — see ",
                tags$a(REFS$kalisch_buhlmann_pc[1], href = REFS$kalisch_buhlmann_pc[2], target = "_blank"), "."),
            div(class = "small text-muted",
                "Uses ", tags$code("qgraph::cor_auto()"), " to build the correlation matrix — the same ",
                "approach used by Estimate's EBICglasso 'Auto' correlation option — together with ",
                tags$code("pcalg::gaussCItest"), " as the conditional-independence test.")
          )
        )
      } else if (input$dag_method == "hc") {
        if (!requireNamespace("bnlearn", quietly = TRUE)) {
          return(card(
            class = "mt-3",
            card_body(
              critical_warning(tagList(
                "Hill-climbing requires the 'bnlearn' package, which is not installed. ",
                "Install it with ", tags$code('install.packages("bnlearn")'), "."
              ))
            )
          ))
        }
        card(
          class = "mt-3",
          card_header(tags$b("Hill-Climbing Parameters")),
          card_body(
            div(class = "small text-muted mb-2",
                "Score-based: greedily adds, removes, or reverses single edges to maximise a model-fit ",
                "score, searching directly over DAG structures rather than testing independencies. ",
                "Researchers analysing psychopathology/symptom data typically use the bootstrap-and-",
                "threshold procedure of ",
                tags$a(REFS$briganti_bayesian_networks_tutorial[1], href = REFS$briganti_bayesian_networks_tutorial[2], target = "_blank"),
                " (the default below) rather than a single one-shot fit."),
            selectInput(ns("hc_score"), "Score function:",
                        choices = c(
                          "BIC — Gaussian (recommended)"        = "bic-g",
                          "AIC — Gaussian"                       = "aic-g",
                          "Log-likelihood — Gaussian"             = "loglik-g",
                          "Bayesian Gaussian equivalent (BGe)"   = "bge"
                        ), selected = "bic-g"),
            uiOutput(ns("hc_score_explainer")),
            layout_columns(
              col_widths = c(6, 6),
              numericInput(ns("hc_restarts"), "Random restarts (per fit):", value = 50, min = 0, max = 200, step = 1),
              numericInput(ns("hc_perturb"), "Perturbations per restart:", value = 100, min = 0, max = 200, step = 1)
            ),
            layout_columns(
              col_widths = c(6, 6),
              numericInput(ns("dag_seed"), "Random seed:", value = 42, min = 1, max = 999999, step = 1),
              numericInput(ns("dag_n_cores_override"), "Cores to use (blank = app default):",
                           value = NA, min = 1, max = 128, step = 1)
            ),
            div(class = "small text-muted mb-3",
                "The seed is applied via ", tags$code("set.seed()"), " (single fit / PC) or as ",
                tags$code("future(..., seed = )"), " plus ", tags$code("parallel::clusterSetRNGStream()"),
                " (bootstrap) so results are reproducible run-to-run given the same data and settings — ",
                "the exact seed used is recorded in the Decision Log and included in the edge-list CSV ",
                "export for reporting. Leave \"Cores to use\" blank to inherit the app-wide core count set ",
                "for Stability's Stability bootstrap (", tags$code("rv$n_cores"), "); set it explicitly here to ",
                "use a different core count just for this DAG bootstrap run."),
            div(class = "small text-muted mb-3",
                "Random restarts perturb the search after each local optimum to reduce the chance of ",
                "settling on a poor local maximum; each restart applies the given number of random arc ",
                "perturbations before resuming the search. 50 restarts x 100 perturbations per restart is ",
                "the procedure used in a published preadolescent-sample DAG analysis — see ",
                tags$a(REFS$ganai_autism_psychosis_dag[1], href = REFS$ganai_autism_psychosis_dag[2], target = "_blank"),
                ". Applied to every hill-climbing fit below, including each bootstrap resample."),
            tags$hr(),
            radioButtons(
              ns("hc_mode"), "Fitting procedure:",
              choices = c(
                "Single fit (fast, exploratory)" = "single",
                "Bootstrap-averaged (recommended)" = "bootstrap"
              ),
              selected = "bootstrap"
            ),
            div(class = "small text-muted mb-2",
                "Single fit runs one ", tags$code("hc()"), " search on the full dataset. Bootstrap-",
                "averaged instead uses bnlearn's own ", tags$code("boot.strength()"), " to refit ",
                "hill-climbing on many resamples of the data and ", tags$code("averaged.network()"),
                " to collapse the results into one DAG — the field-standard practice in published ",
                "psychopathology DAG papers, per ",
                tags$a(REFS$briganti_bayesian_networks_tutorial[1], href = REFS$briganti_bayesian_networks_tutorial[2], target = "_blank"),
                " and ",
                tags$a(REFS$ganai_autism_psychosis_dag[1], href = REFS$ganai_autism_psychosis_dag[2], target = "_blank"),
                "."),
            conditionalPanel(
              condition = sprintf("input['%s'] == 'bootstrap'", ns("hc_mode")),
              numericInput(ns("hc_n_boot"), "Bootstrap resamples (R):", value = 10000,
                           min = 100, max = 10000, step = 100),
              div(class = "small text-muted mb-3",
                  "Both R = 1,000 (", tags$a(REFS$briganti_bayesian_networks_tutorial[1], href = REFS$briganti_bayesian_networks_tutorial[2], target = "_blank"),
                  ") and R = 10,000 (", tags$a(REFS$ganai_autism_psychosis_dag[1], href = REFS$ganai_autism_psychosis_dag[2], target = "_blank"),
                  ") appear in the published psychopathology-DAG literature — higher R trades runtime ",
                  "for precision of the strength/direction estimates."),
              radioButtons(
                ns("hc_threshold_mode"), "Edge-retention threshold:",
                choices = c(
                  "Automatic (Scutari & Nagarajan optimal cutoff — recommended)" = "auto",
                  "Manual (fixed percentage)" = "manual"
                ),
                selected = "auto"
              ),
              div(class = "small text-muted mb-2",
                  "Automatic uses the data-driven optimal-cutoff method of ",
                  tags$a(REFS$scutari_nagarajan_threshold[1], href = REFS$scutari_nagarajan_threshold[2], target = "_blank"),
                  " (as used by ", tags$a(REFS$ganai_autism_psychosis_dag[1], href = REFS$ganai_autism_psychosis_dag[2], target = "_blank"),
                  ") instead of an arbitrary fixed percentage."),
              conditionalPanel(
                condition = sprintf("input['%s'] == 'manual'", ns("hc_threshold_mode")),
                numericInput(ns("hc_threshold"), "Edge retention threshold:", value = 0.85,
                             min = 0.50, max = 1.00, step = 0.01),
                div(class = "small text-muted",
                    "A fixed threshold of >= 85% is the value used by ",
                    tags$a(REFS$briganti_bayesian_networks_tutorial[1], href = REFS$briganti_bayesian_networks_tutorial[2], target = "_blank"),
                    "; a higher threshold yields a sparser, more conservative averaged DAG.")
              )
            )
          )
        )
      }
    })

    output$dag_boot_cores_note <- renderUI({
      req(input$dag_method == "hc", (input$hc_mode %||% "bootstrap") == "bootstrap")
      override  <- suppressWarnings(as.integer(input$dag_n_cores_override))
      has_override <- length(override) == 1 && !is.na(override) && override >= 1
      n_cores_show <- if (has_override) override else (rv$n_cores %||% 1L)
      div(class = "small text-muted mt-1",
          bsicons::bs_icon("cpu"),
          sprintf(" Bootstrap hill-climbing (R = %d resamples) will use %d core(s) in parallel — %s.",
                  input$hc_n_boot %||% 10000, n_cores_show,
                  if (has_override) "set explicitly above for this DAG run"
                  else "same core count as Stability's Stability bootstrap (rv$n_cores); set a value above to override just for DAG"))
    })

    # ── Async progress indicator for the bootstrap hill-climbing path ────────
    # bnlearn::boot.strength() with R in the thousands can run for many
    # minutes even parallelized, so this runs inside future()/promises
    # (exactly like Step 5's edge/case-dropping bootstraps) rather than
    # blocking the Shiny session — the spinner+elapsed-time UI below is the
    # same pattern as mod_stability.R's acc_progress_ui/stab_progress_ui.
    dag_boot_running    <- reactiveVal(FALSE)
    dag_boot_start_time <- reactiveVal(NULL)
    dag_boot_timer      <- reactiveTimer(1500)

    output$dag_boot_progress_ui <- renderUI({
      dag_boot_timer()
      if (!dag_boot_running()) return(NULL)
      t_start <- dag_boot_start_time()
      if (is.null(t_start)) return(NULL)
      elapsed <- round(as.numeric(difftime(Sys.time(), t_start, units = "secs")))
      div(
        class = "alert alert-info d-flex align-items-center gap-2 py-2 mt-2",
        tags$span(class = "spinner-border spinner-border-sm flex-shrink-0"),
        div(
          tags$b("Bootstrap hill-climbing running"),
          tags$span(class = "ms-2 text-muted small", sprintf("%ds elapsed", elapsed)),
          div(class = "progress mt-1", style = "height:3px;",
              div(class = "progress-bar progress-bar-striped progress-bar-animated bg-info",
                  role = "progressbar", style = "width:100%;"))
        )
      )
    })

    # ── Figure style, layout and node positions ───────────────────────────────
    # One spec (R/helpers_network_figure.R) drives the arrange view, all three
    # on-screen figures, every download and the report figure; node positions
    # are computed once and cached on rv (rv$dag_layout_store), so BIC and
    # Directional-Probability figures always share positions AND the report
    # shows the arrangement you chose rather than a fresh default layout.
    spec_now <- reactive(net_input_spec(input, "dag"))
    spec_d   <- debounce(spec_now, 250)

    # Re-rendered only when a DAG first appears / disappears — not on every
    # re-estimation — so styling choices survive re-running the analysis.
    has_dag <- reactive(!is.null(rv$dag_adjacency))

    output$dag_style_ui <- renderUI({
      req(has_dag())
      session$onFlushed(function() {
        vals <- isolate(rv$dag_display_settings)
        if (!is.null(vals)) net_update_inputs(session, net_spec(vals, "dag"))
      }, once = TRUE)
      card(
        class = "mt-3",
        card_header(tags$b("Figure style")),
        card_body(class = "p-2", net_controls_ui(ns, "dag"))
      )
    })

    output$highlight_nodes_ui <- renderUI({
      selectizeInput(
        ns("highlight_nodes"), NULL,
        choices  = unname(as.character(rv$dag_node_names %||% character(0))),
        selected = isolate(input$highlight_nodes),
        multiple = TRUE,
        options  = list(placeholder = "None selected")
      )
    })

    net_controls_server(input, session, "dag", on_reset_layout = function() {
      rv$dag_manual_positions <- NULL
      rv$dag_layout_store     <- NULL
      if (identical(input$layout_algo, "manual")) updateSelectInput(session, "layout_algo", selected = "sugiyama")
      showNotification("Node positions reset to the computed layout.", type = "message")
    })

    # Preview height follows the export canvas shape, so what you see has the
    # same proportions as the file you save.
    dag_plot_height <- function(out_id) {
      function() {
        w <- session$clientData[[paste0("output_", ns(out_id), "_width")]] %||% 800
        s <- spec_d()
        max(300, min(1300, round(w * s$fig_height / s$fig_width)))
      }
    }

    # Shared post-processing for a completed DAG fit (adjacency extraction,
    # rv$ assignment, decision log, notification) — called either
    # synchronously (PC / single-fit HC, both fast) or from inside the
    # bootstrap future()'s success handler (below), so the logic only lives
    # in one place regardless of which path produced `result`.
    finalize_dag_result <- function(result, df, method, npn_applied) {
      adj <- tryCatch({
        if (result$type == "pc") extract_pc_adjacency(result$fit, colnames(df))
        else                      extract_hc_adjacency(result$fit, colnames(df))  # hc and hc_boot both yield a real bn object
      }, error = function(e) {
        showNotification(paste("Could not extract the adjacency matrix from the fitted model:", e$message),
                          type = "error", duration = NULL)
        NULL
      })

      if (is.null(adj)) return(invisible(NULL))

      is_hc_boot <- identical(result$type, "hc_boot")

      rv$dag_object        <- result$fit
      rv$dag_adjacency     <- adj
      rv$dag_method        <- method
      rv$dag_node_names    <- sapply(colnames(df), function(v) {
        lbl <- if (!is.null(rv$var_manifest)) rv$var_manifest[[v]]$label %||% v else v
        if (is.null(lbl) || nchar(trimws(as.character(lbl))) == 0) v else as.character(lbl)
      })

      rv$dag_hc_bootstrap  <- is_hc_boot
      # a new fit means new nodes/edges: drop cached + hand-placed positions
      rv$dag_layout_store     <- NULL
      rv$dag_manual_positions <- NULL
      rv$dag_boot_strength <- if (is_hc_boot) result$boot    else NULL
      rv$dag_arc_strength  <- if (is_hc_boot) result$arc_str else NULL
      rv$dag_seed_used     <- result$seed    %||% NA_integer_
      rv$dag_cores_used    <- if (is_hc_boot) (result$n_cores %||% NA_integer_) else NA_integer_
      # Persisted so the APA export's DAG main-text sentences (result_importance.R)
      # can cite "(B = N resamples)" the same way edge_accuracy's does — this was
      # previously only ever embedded in the Decision Log's free-text string
      # below, never assigned to a queryable rv$ field.
      rv$dag_n_boot        <- if (is_hc_boot) result$n_boot else NULL
      record_analysis(rv, "dag", list(
        method = method, pc_alpha = input$pc_alpha, score = result$score, restart = result$restart,
        perturb = result$perturb, threshold_mode = result$threshold_mode, threshold = result$threshold_value,
        n_boot = result$n_boot, seed = result$seed, npn = npn_applied))

      # Shared node layout for the two hill-climbing bootstrap figures
      # (Figure A / Figure B), computed once here (not per-render) so
      # they stay visually comparable side by side. This is ALSO the layout
      # mod_reporting.R's downloaded/report figures use (independent of the
      # live Plot settings card's own reactive layout) — Sugiyama to match
      # dag_base_layout()'s default above, not Fruchterman-Reingold, so a
      # reported/exported DAG figure doesn't fall back to the tangled,
      # direction-agnostic layout this file's Sugiyama fix was meant to fix.
      g_layout <- build_dag_igraph(adj, rv$dag_node_names)
      rv$dag_layout <- tryCatch({
        lay <- igraph::layout_with_sugiyama(g_layout)
        if (is.list(lay)) lay$layout else lay
      }, error = function(e) NULL)

      n_directed   <- sum(adj == 1 & t(adj) == 0)
      n_undirected <- sum(adj == 1 & t(adj) == 1) / 2

      method_label <- if (method == "pc")
        sprintf("PC algorithm (alpha=%s, seed=%s)", input$pc_alpha %||% 0.05, result$seed %||% NA)
      else if (is_hc_boot)
        sprintf(
          "Hill-climbing, bootstrap-averaged (score=%s, restart=%d, perturb=%d, R=%d, threshold=%s, seed=%d, cores=%d)",
          result$score, result$restart, result$perturb, result$n_boot,
          if (identical(result$threshold_mode, "manual"))
            sprintf("%.2f (manual)", result$threshold_value)
          else if (!is.na(result$threshold_value))
            sprintf("%.3f (automatic, Scutari-Nagarajan optimal cutoff)", result$threshold_value)
          else
            "automatic (Scutari-Nagarajan optimal cutoff)",
          result$seed %||% NA_integer_, result$n_cores %||% NA_integer_
        )
      else
        sprintf("Hill-climbing, single fit (score=%s, restarts=%s, perturb=%s, seed=%d)",
                result$score, result$restart, result$perturb, result$seed %||% NA_integer_)

      citation_keys <- if (method == "pc") {
        c("spirtes_glymour_scheines", "kalisch_buhlmann_pc")
      } else if (is_hc_boot) {
        keys <- c("scutari_bnlearn", "briganti_bayesian_networks_tutorial", "ganai_autism_psychosis_dag")
        if (!identical(result$threshold_mode, "manual")) keys <- c(keys, "scutari_nagarajan_threshold")
        keys
      } else {
        c("scutari_bnlearn")
      }

      npn_note <- if (npn_applied)
        " A nonparanormal transformation (huge::huge.npn()) was applied to all variables before estimation."
      else ""

      rationale <- if (is_hc_boot)
        sprintf(
          paste0(
            "Exploratory, hypothesis-generating directed-graph estimate from cross-sectional data, using ",
            "bnlearn::boot.strength() to refit hill-climbing (score=%s, restart=%d, perturb=%d) on R=%d ",
            "bootstrap resamples, then bnlearn::averaged.network() to collapse per-arc existence/direction ",
            "probabilities into one averaged DAG using %s — replicating the procedure of Ganai (2025) in a ",
            "preadolescent psychopathology sample. Requires causal sufficiency, acyclicity, and faithfulness ",
            "assumptions that are frequently questionable for psychological constructs; not confirmatory ",
            "causal evidence.%s"
          ),
          result$score, result$restart, result$perturb, result$n_boot,
          if (identical(result$threshold_mode, "manual"))
            sprintf("a user-specified fixed threshold (%.0f%%)", result$threshold_value * 100)
          else
            "the data-driven optimal-cutoff method of Scutari & Nagarajan (2013)",
          npn_note
        )
      else
        paste0(
          "Exploratory, hypothesis-generating directed-graph estimate from cross-sectional data — ",
          "requires causal sufficiency, acyclicity, and faithfulness assumptions that are frequently ",
          "questionable for psychological constructs; not confirmatory causal evidence.",
          npn_note
        )

      log_decision(
        rv, step = "DAG Estimation", decision = "Algorithm",
        choice = method_label,
        rationale = rationale,
        citation_keys = citation_keys,
        warning = "Undirected edges in a PC-algorithm CPDAG (or an hc edge retained in both directions across bootstrap resamples, i.e. with probability exactly 0.5 for each direction) reflect genuine statistical indeterminacy about direction, not omission; a single-fit or bootstrap-averaged hill-climbing DAG is otherwise fully directed but the direction of any given edge should still be treated as a hypothesis, not a finding."
      )

      showNotification(
        sprintf("DAG estimated — %d directed edge(s), %d undirected (ambiguous) edge(s).", n_directed, n_undirected),
        type = "message"
      )
      invisible(NULL)
    }

    # ── Run DAG estimation ────────────────────────────────────────────────────
    observeEvent(input$run_dag, {
      req(rv$data_processed %||% rv$data, input$dag_method)

      df <- rv$data_processed %||% rv$data
      if (!is.null(rv$var_manifest)) {
        included <- names(Filter(function(v) isTRUE(v$include), rv$var_manifest))

        preset_sel <- input$dag_var_preset %||% "__all__"
        if (!identical(preset_sel, "__all__") && nchar(preset_sel) > 0) {
          preset_vars <- resolve_preset_variables(rv, preset_sel, available_vars = included)
          dropped     <- attr(preset_vars, "dropped")
          if (length(dropped) > 0) {
            showNotification(
              sprintf("Preset '%s': %d variable(s) not available in the current included set and were skipped: %s",
                      preset_sel, length(dropped), paste(dropped, collapse = ", ")),
              type = "warning", duration = 8
            )
          }
          included <- preset_vars
        }

        df <- df[, intersect(included, colnames(df)), drop = FALSE]
      }
      df <- df[, sapply(df, is.numeric), drop = FALSE]

      if (ncol(df) < 3) {
        showNotification("Need at least 3 numeric variables to estimate a DAG.", type = "error", duration = NULL)
        return()
      }

      if (any(is.na(df))) {
        n_before <- nrow(df)
        df <- df[complete.cases(df), , drop = FALSE]
        showNotification(
          sprintf("DAG estimation requires complete data — %d row(s) with missing values were dropped (%d → %d). Apply imputation in Import for less data loss.",
                  n_before - nrow(df), n_before, nrow(df)),
          type = "warning", duration = 8
        )
      }

      if (nrow(df) < 3 || nrow(df) < ncol(df) + 2) {
        showNotification("Too few complete observations relative to the number of variables to estimate a DAG.", type = "error", duration = NULL)
        return()
      }

      # ── Optional nonparanormal transformation (applies to both PC and HC
      # branches below) — Ganai (2025)'s preprocessing step for non-normal
      # symptom data, via huge::huge.npn(). Guarded with requireNamespace()
      # in the same style as the pcalg/bnlearn checks elsewhere in this file.
      npn_applied <- FALSE
      if (isTRUE(input$dag_npn)) {
        if (requireNamespace("huge", quietly = TRUE)) {
          orig_names <- colnames(df)
          df_npn <- tryCatch(
            as.data.frame(huge::huge.npn(as.matrix(df), verbose = FALSE)),
            error = function(e) NULL
          )
          if (!is.null(df_npn)) {
            colnames(df_npn) <- orig_names
            df <- df_npn
            npn_applied <- TRUE
          } else {
            showNotification("Nonparanormal transformation failed — proceeding with untransformed data.",
                              type = "warning", duration = 8)
          }
        } else {
          showNotification(
            "Nonparanormal transformation requested but the 'huge' package is not installed — proceeding without it. Install with install.packages('huge').",
            type = "warning", duration = 8
          )
        }
      }

      method <- input$dag_method

      # Shared reproducibility seed — applies to PC, single-fit HC, and the
      # bootstrap path below. Reported back via finalize_dag_result() into
      # the Decision Log and the edge-list CSV export.
      seed_val <- suppressWarnings(as.integer(input$dag_seed %||% 42))
      if (length(seed_val) != 1 || is.na(seed_val)) seed_val <- 42L

      # ── Bootstrap-averaged hill-climbing: async + multi-core parallelized ──
      # This is the slow path (R can be in the thousands, each resample its
      # own hc() search with restarts/perturbations) — it runs inside
      # future()/promises exactly like Step 5's edge/case-dropping
      # bootstraps, so the Shiny session doesn't block, AND passes a real
      # parallel::makeCluster(rv$n_cores) cluster to bnlearn::boot.strength()
      # (bnlearn's documented parallelization mechanism, the direct
      # equivalent of bootnet's nCores=) so the R resamples themselves are
      # split across cores rather than run one at a time.
      if (method == "hc" && (input$hc_mode %||% "bootstrap") == "bootstrap") {
        if (!requireNamespace("bnlearn", quietly = TRUE)) {
          showNotification(
            "Hill-climbing requires the 'bnlearn' package, which is not installed. Install it with install.packages('bnlearn').",
            type = "error", duration = NULL
          )
          return()
        }

        score   <- input$hc_score %||% "bic-g"
        restart <- max(0, round(input$hc_restarts %||% 50))
        perturb <- max(0, round(input$hc_perturb %||% 100))
        n_boot         <- max(100, min(10000, round(input$hc_n_boot %||% 10000)))
        threshold_mode <- input$hc_threshold_mode %||% "auto"
        manual_threshold_input <- input$hc_threshold %||% 0.85

        cores_override <- suppressWarnings(as.integer(input$dag_n_cores_override))
        n_cores <- if (length(cores_override) == 1 && !is.na(cores_override) && cores_override >= 1) {
          cores_override
        } else {
          max(1L, round(rv$n_cores %||% 1L))
        }

        shinyjs::disable("run_dag")
        dag_boot_running(TRUE)
        dag_boot_start_time(Sys.time())
        showNotification(
          sprintf("Bootstrapping hill-climbing (R = %d resamples, %d core%s, seed=%d) — this may take a while.",
                  n_boot, n_cores, if (n_cores == 1) "" else "s", seed_val),
          id = "dag_boot_msg", duration = NULL, type = "message"
        )

        future({
          # A PSOCK cluster works cross-platform (including Windows, unlike
          # FORK); bnlearn's boot.strength(cluster=) accepts it directly and
          # handles exporting what each worker needs internally.
          # clusterSetRNGStream() gives every worker a reproducible,
          # statistically-sound L'Ecuyer-CMRG RNG substream derived from
          # seed_val, so results are exactly reproducible across runs given
          # the same data/settings/seed/core-count — the same rationale as
          # calling set.seed() before a sequential run.
          cl <- NULL
          if (n_cores > 1) {
            cl <- tryCatch(parallel::makeCluster(n_cores), error = function(e) NULL)
            if (!is.null(cl)) tryCatch(parallel::clusterSetRNGStream(cl, seed_val), error = function(e) NULL)
          } else {
            set.seed(seed_val)
          }
          if (!is.null(cl)) on.exit(parallel::stopCluster(cl), add = TRUE)

          boot <- bnlearn::boot.strength(
            data           = df,
            R              = n_boot,
            algorithm      = "hc",
            algorithm.args = list(score = score, restart = restart, perturb = perturb),
            cluster        = cl
          )

          manual_threshold <- min(1, max(0.5, manual_threshold_input))
          avg_net <- if (identical(threshold_mode, "manual")) {
            bnlearn::averaged.network(strength = boot, threshold = manual_threshold)
          } else {
            bnlearn::averaged.network(strength = boot)
          }

          # bnlearn::inclusion.threshold() is the documented, exported
          # accessor for the automatically-computed Scutari & Nagarajan
          # cutoff stored on the bn.strength object (equivalently
          # attr(boot, "threshold")) — used here purely for the decision
          # log / status text, not for any estimation logic.
          threshold_value <- if (identical(threshold_mode, "manual")) {
            manual_threshold
          } else {
            tryCatch(bnlearn::inclusion.threshold(boot), error = function(e) NA_real_)
          }

          # Separate, single computation on the FINAL averaged network (not
          # part of the bootstrap loop above) — the BIC delta each retained
          # arc contributes to overall model fit, used to weight the
          # "Figure A" plot. Always BIC (bic-g), matching the paper's
          # Table 5 / Figure legend, regardless of which score drove the
          # hill-climbing search.
          arc_str <- tryCatch(
            bnlearn::arc.strength(avg_net, df, criterion = "bic-g"),
            error = function(e) NULL
          )

          list(
            fit = avg_net, type = "hc_boot", boot = boot, arc_str = arc_str,
            n_boot = n_boot, threshold_mode = threshold_mode, threshold_value = threshold_value,
            score = score, restart = restart, perturb = perturb,
            seed = seed_val, n_cores = n_cores
          )
        }, seed = TRUE) %...>% (function(result) {
          removeNotification("dag_boot_msg")
          dag_boot_running(FALSE); dag_boot_start_time(NULL)
          shinyjs::enable("run_dag")
          finalize_dag_result(result, df, method, npn_applied)
        }) %...!% (function(e) {
          removeNotification("dag_boot_msg")
          dag_boot_running(FALSE); dag_boot_start_time(NULL)
          shinyjs::enable("run_dag")
          showNotification(paste("DAG bootstrap error:", conditionMessage(e)), type = "error", duration = NULL)
        })

        return(invisible(NULL))
      }

      # ── PC algorithm / single-fit hill-climbing: fast, kept synchronous ────
      withProgress(message = "Estimating DAG…", value = 0.1, {

        result <- tryCatch({
          set.seed(seed_val)

          if (method == "pc") {
            if (!requireNamespace("pcalg", quietly = TRUE)) {
              showNotification(
                "PC algorithm requires the 'pcalg' package (Bioconductor), which is not installed. Install with: if (!requireNamespace('BiocManager', quietly = TRUE)) install.packages('BiocManager'); BiocManager::install('pcalg')",
                type = "error", duration = NULL
              )
              return(NULL)
            }
            incProgress(0.25, message = "Computing correlation matrix…")
            cor_mat <- qgraph::cor_auto(df)
            incProgress(0.25, message = "Running PC algorithm…")
            fit <- pcalg::pc(
              suffStat  = list(C = cor_mat, n = nrow(df)),
              indepTest = pcalg::gaussCItest,
              alpha     = input$pc_alpha %||% 0.05,
              labels    = colnames(df),
              verbose   = FALSE
            )
            list(fit = fit, type = "pc", seed = seed_val)

          } else if (method == "hc") {
            if (!requireNamespace("bnlearn", quietly = TRUE)) {
              showNotification(
                "Hill-climbing requires the 'bnlearn' package, which is not installed. Install it with install.packages('bnlearn').",
                type = "error", duration = NULL
              )
              return(NULL)
            }

            score   <- input$hc_score %||% "bic-g"
            restart <- max(0, round(input$hc_restarts %||% 50))
            perturb <- max(0, round(input$hc_perturb %||% 100))

            incProgress(0.4, message = "Running hill-climbing search…")
            fit <- bnlearn::hc(df, score = score, restart = restart, perturb = perturb)
            list(fit = fit, type = "hc", score = score, restart = restart, perturb = perturb, seed = seed_val)
          }
        }, error = function(e) {
          showNotification(paste("DAG estimation error:", e$message), type = "error", duration = NULL)
          NULL
        })

        incProgress(0.5, message = "Finalising…")

        if (!is.null(result)) finalize_dag_result(result, df, method, npn_applied)
      })
    })

    # ── Status ────────────────────────────────────────────────────────────────
    output$dag_status <- renderUI({
      if (is.null(rv$dag_adjacency)) {
        div(class = "alert alert-secondary mb-0",
            bsicons::bs_icon("hourglass"), " DAG not yet estimated.")
      } else {
        adj          <- rv$dag_adjacency
        n_directed   <- sum(adj == 1 & t(adj) == 0)
        n_undirected <- sum(adj == 1 & t(adj) == 1) / 2
        method_lbl   <- switch(rv$dag_method %||% "", pc = "PC algorithm", hc = "Hill-climbing", rv$dag_method)
        div(
          class = "alert alert-success mb-0",
          bsicons::bs_icon("check-circle"), tags$b(" DAG estimated"),
          tags$br(),
          tags$small(
            "Method: ", method_lbl,
            if (isTRUE(rv$dag_hc_bootstrap)) " (bootstrap-averaged)" else "",
            " | Directed edges: ", n_directed,
            " | Undirected (ambiguous): ", n_undirected,
            " | Seed: ", rv$dag_seed_used %||% "NA",
            if (isTRUE(rv$dag_hc_bootstrap)) tagList(" | Cores: ", rv$dag_cores_used %||% "NA") else NULL
          )
        )
      }
    })

    # ── Results (plot(s) + edge list) ─────────────────────────────────────────
    dag_edge_df <- reactive({
      req(rv$dag_adjacency)
      build_dag_edge_list(rv$dag_adjacency, rv$dag_node_names,
                           arc_str = rv$dag_arc_strength, boot_strength = rv$dag_boot_strength)
    })

    output$dag_results <- renderUI({
      req(rv$dag_adjacency)

      edge_list_card <- card(
        class = "mt-3",
        card_header(tags$b("Edge List")),
        card_body(DTOutput(ns("dag_edge_table")))
      )

      arrange_card <- card(
        class = "mt-3",
        card_header(tags$b("Arrange nodes (drag)")),
        card_body(
          div(class = "small text-muted mb-2",
              "Drag nodes to untangle the graph. Your arrangement is used by every figure below, by ",
              "every download and by the report. \u201cReset positions\u201d in Figure style restores the ",
              "computed layout."),
          visNetworkOutput(ns("dag_vis"), height = "460px")
        )
      )

      fig_card <- function(title, out_id, dl_id, note) {
        card(
          class = "mt-3",
          card_header(tags$b(title)),
          card_body(
            plotOutput(ns(out_id), height = "auto"),
            div(class = "small text-muted mt-2", bsicons::bs_icon("info-circle"), " ", note),
            div(class = "mt-2", figure_download_ui(ns, dl_id))
          )
        )
      }

      csv_card <- card(
        class = "mt-3",
        card_body(
          class = "p-2",
          downloadButton(ns("dl_dag_csv"), "Edge list CSV", class = "btn-sm btn-outline-secondary")
        )
      )

      if (isTRUE(rv$dag_hc_bootstrap)) {
        tagList(
          arrange_card,
          fig_card("Directed Acyclic Graph \u2014 Arc Importance (BIC)", "dag_plot_bic", "dl_dag_bic",
                   tagList(
                     "Arrow thickness indicates the importance of each arrow to the overall model fit \u2014 ",
                     "thicker arrows correspond to a larger BIC penalty from removing that arc, computed via ",
                     tags$code('bnlearn::arc.strength(criterion = "bic-g")'),
                     " on the final averaged network. Presentation follows ",
                     tags$a(REFS$ganai_autism_psychosis_dag[1], href = REFS$ganai_autism_psychosis_dag[2], target = "_blank"), ".")),
          fig_card("Directed Acyclic Graph \u2014 Directional Probability", "dag_plot_direction", "dl_dag_direction",
                   tagList(
                     "Arrow thickness indicates directional probability \u2014 thicker arrows correspond to a ",
                     "higher bootstrap-estimated probability (", tags$code("boot.strength()"), "'s ",
                     tags$code("direction"), " column) that the arc points the way shown, given that it exists. ",
                     "Presentation follows ",
                     tags$a(REFS$ganai_autism_psychosis_dag[1], href = REFS$ganai_autism_psychosis_dag[2], target = "_blank"), ".")),
          csv_card,
          edge_list_card
        )
      } else {
        tagList(
          arrange_card,
          fig_card("DAG Plot", "dag_plot", "dl_dag",
                   tagList("Arrowheads indicate directed edges (A \u2192 B). Plain lines without an arrowhead ",
                           "indicate edges the algorithm could not orient \u2014 the direction is genuinely ",
                           "indeterminate from the data, not omitted.")),
          csv_card,
          edge_list_card
        )
      }
    })

    # ── DAG <-> undirected network comparison ─────────────────────────────────
    # Descriptive-only overlap between this DAG and the main undirected
    # network (rv$weight_matrix / rv$network_object from Step 3), addressing
    # FUTURE_PLANS.md's "DAG <-> undirected network integration" item. Only
    # ever reads rv$weight_matrix/rv$node_names — never writes them, and does
    # not feed into Steps 4-9 (see this file's header comment on why the two
    # pipelines stay separate).
    dag_compare_result <- reactive({
      req(rv$dag_adjacency)
      req(rv$weight_matrix)
      compare_dag_undirected_edges(
        rv$dag_adjacency, rv$dag_node_names,
        rv$weight_matrix, rv$node_names,
        weight_threshold = input$dag_compare_threshold %||% 0
      )
    })

    output$dag_compare_ui <- renderUI({
      req(rv$dag_adjacency)  # nothing to show before a DAG has been fit at all

      if (is.null(rv$weight_matrix)) {
        return(div(
          class = "alert alert-info mt-3",
          bsicons::bs_icon("info-circle"),
          " Estimate an undirected network in Estimate to compare it against this DAG's structure."
        ))
      }

      res <- dag_compare_result()
      if (is.null(res)) {
        return(div(
          class = "alert alert-warning mt-3",
          bsicons::bs_icon("exclamation-triangle"),
          " This DAG and the current undirected network (Estimate) don't share at least two variables in ",
          "common — likely because they were estimated on different variable-preset subsets — so there's ",
          "nothing meaningful to compare."
        ))
      }

      s <- res$summary
      card(
        class = "mt-3",
        card_header(tags$b("Comparison to Undirected Network (Estimate)")),
        card_body(
          info_panel(
            ns("dag_compare_info"),
            plain = tagList(
              tags$p(
                "This table checks, for every pair of variables the DAG and the undirected network (Estimate) ",
                "have in common, whether an edge exists between them in each structure. It does ", tags$b("not"),
                " tell you whether either structure is more \"correct\" — a directed and an undirected network ",
                "are estimated completely differently and are not expected to line up edge-for-edge even when ",
                "both are done right."
              ),
              tags$p(
                "\"Concordant\" means both structures agree an edge exists there (regardless of the DAG's ",
                "direction, since the undirected network has no direction to compare against). \"DAG only\" or ",
                "\"Undirected network only\" mean just one structure found an edge there — on their own, that's ",
                "not evidence the other one missed something real."
              )
            ),
            technical = tagList(
              tags$p(
                "Compares only the ", tags$code("dag_adj[i,j] == 1 || dag_adj[j,i] == 1"), " adjacency indicator ",
                "against ", tags$code("abs(weight_matrix[i,j]) > threshold"), ", for every pair of variables ",
                "present in both the DAG's node set and the undirected network's node set (the two pipelines ",
                "can legitimately differ if a different variable preset was used for either). The concordance ",
                "index is a Jaccard-style overlap: concordant edges divided by all edges present in ",
                tags$em("either"), " structure (excluding pairs where neither structure has an edge, which would ",
                "otherwise dominate a sparse network's score). This is a descriptive overlap statistic, not a ",
                "hypothesis test — no p-value or significance claim is computed or implied."
              )
            ),
            references = list(REFS$spirtes_glymour_scheines, REFS$ryan_causal_network),
            title = NULL
          ),
          div(
            class = "d-flex align-items-center gap-3 flex-wrap mb-3",
            div(
              style = "max-width:260px;",
              numericInput(ns("dag_compare_threshold"), "Minimum |weight| to count as an undirected edge:",
                           value = 0, min = 0, max = 1, step = 0.01)
            ),
            div(
              class = "small text-muted",
              tags$b(s$n_shared_nodes), " shared variables, ", tags$b(s$n_pairs), " pairs compared", tags$br(),
              tags$b(s$n_concordant), " concordant, ",
              tags$b(s$n_dag_only), " DAG only, ",
              tags$b(s$n_undirected_only), " undirected-network only, ",
              tags$b(s$n_neither), " neither", tags$br(),
              "Concordance index: ", tags$b(if (is.na(s$concordance_index)) "n/a (no edges in either structure)"
                                             else sprintf("%.2f", s$concordance_index))
            )
          ),
          DTOutput(ns("dag_compare_table")),
          div(class = "mt-2",
              downloadButton(ns("dl_dag_compare_csv"), "Download comparison table (.csv)",
                             class = "btn-sm btn-outline-secondary"))
        )
      )
    })

    output$dag_compare_table <- renderDT({
      res <- dag_compare_result()
      req(res)
      datatable(res$table, rownames = FALSE, options = list(pageLength = 15, dom = "ft"))
    })

    output$dl_dag_compare_csv <- downloadHandler(
      filename = function() plain_filename("DAG vs Undirected Network Comparison", "csv"),
      content  = function(file) {
        res <- dag_compare_result()
        if (is.null(res)) {
          writeLines("No comparison available.", file)
        } else {
          write.csv(res$table, file, row.names = FALSE)
        }
      }
    )

    # Log the threshold choice whenever a comparison is actually produced —
    # it's a methodological choice that changes the reported concordance
    # numbers, same reasoning as every other user-set parameter logged
    # elsewhere in the app (see R/helpers/decision_log.R).
    observeEvent(dag_compare_result(), {
      res <- dag_compare_result()
      req(res)
      log_decision(
        rv, step = "DAG",
        decision = "DAG vs undirected network comparison threshold",
        choice = sprintf("Minimum |weight| = %.3f (concordance index = %s)",
                          input$dag_compare_threshold %||% 0,
                          if (is.na(res$summary$concordance_index)) "n/a"
                          else sprintf("%.2f", res$summary$concordance_index)),
        rationale = "Descriptive adjacency overlap between the DAG and the main undirected network — not a statistical test.",
        citation_keys = c("spirtes_glymour_scheines", "ryan_causal_network")
      )
    }, ignoreInit = TRUE)

    # ── DAG node structure (root / terminal / mediator, in- & out-degree) ─────
    # One row per node. Degree counts are shared by BOTH bootstrap figures
    # (Arc Importance and Directional Probability) since they use the same
    # averaged adjacency; the weighted columns show how each figure's arrow
    # metric accumulates inbound vs outbound at each node. When a Step 3
    # undirected network exists, its per-node total degree is shown alongside
    # for the shared variables.
    dag_node_structure_result <- reactive({
      req(rv$dag_adjacency)

      undirected_degree <- NULL
      if (!is.null(rv$weight_matrix)) {
        wm  <- rv$weight_matrix
        lbl <- rv$node_names %||% colnames(wm)
        if (!is.null(wm) && nrow(wm) == length(lbl)) {
          diag(wm) <- 0
          undirected_degree <- setNames(rowSums(wm != 0 & !is.na(wm)), lbl)
        }
      }

      build_dag_node_structure(
        rv$dag_adjacency, rv$dag_node_names,
        arc_str        = rv$dag_arc_strength,
        boot_strength  = rv$dag_boot_strength,
        undirected_degree = undirected_degree
      )
    })

    output$dag_node_structure_table <- renderDT({
      res <- dag_node_structure_result()
      req(res)
      datatable(res$table, rownames = FALSE, options = list(pageLength = 20, dom = "ft"))
    })

    output$dl_dag_node_structure_csv <- downloadHandler(
      filename = function() plain_filename("DAG Node Structure", "csv"),
      content  = function(file) {
        res <- dag_node_structure_result()
        if (is.null(res)) writeLines("No DAG estimated.", file)
        else write.csv(res$table, file, row.names = FALSE)
      }
    )

    output$dag_node_structure_ui <- renderUI({
      req(rv$dag_adjacency)
      res <- dag_node_structure_result()
      req(res)
      s <- res$summary

      boot_mode <- isTRUE(rv$dag_hc_bootstrap)
      chips <- function(x) if (length(x) == 0) tags$em("none") else
        paste(x, collapse = ", ")

      card(
        class = "mt-3",
        card_header(tags$b("Node Structure — Roots, Terminal Nodes, In/Out-Degree")),
        card_body(
          info_panel(
            ns("dag_node_structure_info"),
            plain = tagList(
              tags$p(
                "Every node in the DAG is classified by the direction of its arrows. A ",
                tags$b("root (source)"), " node has arrows only pointing out of it — nothing in the ",
                "model is estimated to influence it. A ", tags$b("terminal (sink)"), " node has arrows ",
                "only pointing into it — it is only ever an outcome. A ", tags$b("mediator"),
                " has both. ", tags$b("In-degree"), " counts arrows pointing in; ",
                tags$b("out-degree"), " counts arrows pointing out."
              ),
              tags$p(
                "These counts are the same for the two DAG figures above (Arc Importance and Directional ",
                "Probability) because both draw the same set of arrows — only the arrow ",
                tags$em("thickness"), " differs. The extra columns show how each figure's thickness ",
                "metric adds up at each node, split into inbound and outbound."
              ),
              if (!is.null(res$table[["Step 3 network degree"]])) tags$p(
                "The last column is each variable's total number of connections in the undirected ",
                "network from Estimate (which has no direction, so no in/out split), shown for the ",
                "variables the two analyses have in common."
              )
            ),
            technical = tagList(
              tags$p(
                "In/out-degree are computed on the directed part of the averaged adjacency ",
                "(", tags$code("adj[i,j] == 1 & adj[j,i] == 0"), "). An edge left unoriented by ",
                tags$code("bnlearn::averaged.network()"), " (direction probability ~0.5, or a PC-algorithm ",
                "CPDAG edge) is counted in a separate ", tags$b("Unoriented edges"), " column and does ",
                "not contribute to in- or out-degree; a node that would otherwise be a root, sink, or ",
                "isolated but has such an edge is marked ", tags$em("provisional"), ". ",
                "\"In-strength (BIC)\" / \"Out-strength (BIC)\" sum ", tags$code('|bnlearn::arc.strength(criterion = "bic-g")|'),
                " over inbound / outbound arcs; \"In / Out (Σ dir. prob.)\" sum ",
                tags$code("bnlearn::boot.strength()$direction"), " the same way. Both are only shown for ",
                "bootstrap-averaged fits, which are the only fits that produce those per-arc values."
              ),
              tags$p(
                tags$b("Which figure is reported in the literature? "),
                "In psychopathology DAG papers (which almost universally use ",
                tags$code("bnlearn"), " hill-climbing with ", tags$code("boot.strength()"),
                " averaging — e.g. McNally et al., 2017; Moffa et al., 2017; Bird et al., 2019; ",
                "Briganti, Scutari & McNally, 2023; Ganai, 2025), the ", tags$b("bootstrap arc metrics"),
                " are the headline: arc ", tags$em("strength"), " (how often the arc appears across resamples, ",
                "used both as the edge label / thickness and as the inclusion threshold via Scutari & ",
                "Nagarajan, 2013) and, as a secondary annotation, the ", tags$b("direction probability"),
                " for arcs that are kept. The ", tags$b("BIC arc-importance"), " metric (score drop when ",
                "an arc is removed) is reported far less often as the primary figure — it is usually a ",
                "supplementary table column or a robustness check, and is most common for single-fit ",
                "networks. Best practice is to report both together: the bootstrap strength/direction as ",
                "the main result (with the averaging procedure, R, and threshold stated), and BIC ",
                "arc-importance alongside as a sensitivity check on which arcs carry the model fit."
              )
            ),
            references = list(
              REFS$scutari_nagarajan_threshold,
              REFS$briganti_bayesian_networks_tutorial,
              REFS$mcnally_ocd_depression_bayesian,
              REFS$ganai_autism_psychosis_dag
            ),
            title = NULL
          ),
          div(
            class = "small mb-3",
            tags$span(class = "badge bg-primary me-1", sprintf("%d root", s$n_root)),
            tags$span(class = "badge bg-dark me-1", sprintf("%d terminal", s$n_terminal)),
            tags$span(class = "badge bg-secondary me-1", sprintf("%d mediator", s$n_mediator)),
            if (s$n_isolated > 0) tags$span(class = "badge bg-light text-dark me-1", sprintf("%d isolated", s$n_isolated)),
            tags$br(),
            tags$b("Root / upstream nodes: "), chips(s$root_nodes), tags$br(),
            tags$b("Terminal / downstream nodes: "), chips(s$terminal_nodes),
            if (!boot_mode) tagList(tags$br(), tags$em(
              "Single-fit DAG — the BIC and direction-probability columns need a bootstrap-averaged fit."
            ))
          ),
          DTOutput(ns("dag_node_structure_table")),
          div(class = "mt-2",
              downloadButton(ns("dl_dag_node_structure_csv"), "Download node structure (.csv)",
                             class = "btn-sm btn-outline-secondary"))
        )
      )
    })

    # ── Figures ───────────────────────────────────────────────────────────────
    # All figures are built by dag_figure_prep() (top level, below) so the
    # report/APA export calls the exact same code with the same mirrored spec.
    output$dag_plot <- renderPlot({
      req(rv$dag_adjacency)
      net_render(dag_figure_prep(rv, "none", spec_d()))
    }, height = dag_plot_height("dag_plot"), res = 110)

    output$dag_plot_bic <- renderPlot({
      req(rv$dag_adjacency, isTRUE(rv$dag_hc_bootstrap))
      net_render(dag_figure_prep(rv, "bic", spec_d()))
    }, height = dag_plot_height("dag_plot_bic"), res = 110)

    output$dag_plot_direction <- renderPlot({
      req(rv$dag_adjacency, isTRUE(rv$dag_hc_bootstrap))
      net_render(dag_figure_prep(rv, "direction", spec_d()))
    }, height = dag_plot_height("dag_plot_direction"), res = 110)

    # Interactive arrange view. Reads manual positions isolated so a drag does
    # not rebuild the widget (and reset the user's zoom) mid-gesture.
    output$dag_vis <- renderVisNetwork({
      req(rv$dag_adjacency)
      net_build_vis(dag_figure_prep(rv, "none", spec_d(), use_manual = FALSE),
                    drag_input = ns("dag_vis_positions"))
    })

    observeEvent(input$dag_vis_positions, {
      pos <- input$dag_vis_positions
      p <- ncol(rv$dag_adjacency %||% matrix(0, 0, 0))
      m <- matrix(NA_real_, p, 2)
      for (i in seq_len(p)) {
        e <- pos[[as.character(i)]]
        if (!is.null(e)) m[i, ] <- c(e$x, -e$y) / NET_VIS_SCALE
      }
      if (anyNA(m)) return()
      rv$dag_manual_positions <- m
      if (!identical(input$layout_algo, "manual")) updateSelectInput(session, "layout_algo", selected = "manual")
    })

    # Mirror the FULL spec into rv for the report/APA export/project save, and
    # push a loaded project's settings back onto the widgets.
    observe({
      rv$dag_display_settings <- spec_now()
    })

    observeEvent(rv$ui_restore_token, {
      vals <- rv$dag_display_settings
      req(vals)
      net_update_inputs(session, net_spec(vals, "dag"))
    }, ignoreInit = TRUE)

    output$dag_edge_table <- renderDT({
      df <- dag_edge_df()
      req(df)
      datatable(df, rownames = FALSE,
                options = list(pageLength = 20, dom = "ft"),
                class = "compact stripe hover")
    })

    # ── Downloads ─────────────────────────────────────────────────────────────
    bg_of <- function() { s <- spec_now(); if (isTRUE(s$bg_transparent)) "transparent" else s$bg_color }
    for (cfg in list(
      list(id = "dl_dag",           key = "dag",           desc = "DAG",                         metric = "none"),
      list(id = "dl_dag_bic",       key = "dag_bic",       desc = "DAG Arc Importance (BIC)",    metric = "bic"),
      list(id = "dl_dag_direction", key = "dag_direction", desc = "DAG Directional Probability", metric = "direction")
    )) {
      local({
        cf <- cfg
        register_figure_downloads(
          output, cf$id, rv,
          filename = function(ext) fig_filename(rv, cf$key, cf$desc, ext),
          draw     = function() {
            req(rv$dag_adjacency)
            if (cf$metric != "none") req(isTRUE(rv$dag_hc_bootstrap))
            net_render(dag_figure_prep(rv, cf$metric, spec_now()))
          },
          width  = function() spec_now()$fig_width,
          height = function() spec_now()$fig_height,
          bg     = bg_of,
          label  = cf$desc
        )
      })
    }

    output$dl_dag_csv <- downloadHandler(
      filename = function() table_filename(rv, "dag", "DAG_Edges", "csv"),
      content  = function(file) {
        # A short "# " commented metadata header (seed, cores, method) above
        # the actual edge table, for reporting/reproducibility — write.csv()
        # ignores lines starting with "#" by default on re-import, and most
        # spreadsheet software either skips or visibly flags them, so this
        # doesn't corrupt the table itself.
        meta <- c(
          sprintf("# DAG method: %s%s", rv$dag_method %||% "NA",
                   if (isTRUE(rv$dag_hc_bootstrap)) " (hill-climbing, bootstrap-averaged)" else ""),
          sprintf("# Random seed: %s", rv$dag_seed_used %||% "NA"),
          if (isTRUE(rv$dag_hc_bootstrap))
            sprintf("# Cores used for bootstrap: %s", rv$dag_cores_used %||% "NA")
        )
        writeLines(meta, file)
        suppressWarnings(write.table(dag_edge_df(), file, sep = ",", row.names = FALSE,
                                      append = TRUE, qmethod = "double"))
      }
    )

  })
}

# ── Helpers ───────────────────────────────────────────────────────────────────

#' Extract a 0/1 adjacency matrix from a fitted pcalg pc() result.
#' m[i,j] = 1 means an edge FROM node i TO node j. For an undirected
#' (orientation-ambiguous) CPDAG edge, both m[i,j] and m[j,i] are 1 —
#' this is exactly how the 'graph' package's graphNEL -> matrix coercion
#' already represents a pcalg CPDAG, so no extra bookkeeping is needed.
extract_pc_adjacency <- function(fit, labels) {
  mat <- tryCatch({
    m <- methods::as(fit@graph, "matrix")
    m[labels, labels, drop = FALSE]
  }, error = function(e) {
    g_ig <- igraph::graph_from_graphnel(fit@graph)
    m <- as.matrix(igraph::as_adjacency_matrix(g_ig, sparse = FALSE))
    m[labels, labels, drop = FALSE]
  })
  mode(mat) <- "numeric"
  dimnames(mat) <- list(labels, labels)
  mat
}

#' Extract a 0/1 adjacency matrix from a fitted bnlearn bn object — either a
#' single hc() result or the averaged.network() output of a bootstrap run
#' (both are ordinary 'bn' objects, so the same amat() call handles both).
#' m[i,j] = 1 means an edge FROM node i TO node j. Hill-climbing (and
#' averaged.network(), which enforces acyclicity) always produces a fully
#' directed DAG, so no [i,j]/[j,i] pair is ever both 1 in practice — the
#' sole documented exception is an arc whose direction probability is
#' exactly 0.5 in both directions, which averaged.network() may leave
#' undirected.
extract_hc_adjacency <- function(fit, labels) {
  mat <- bnlearn::amat(fit)
  mat <- mat[labels, labels, drop = FALSE]
  mode(mat) <- "numeric"
  mat
}

#' Build a From/To/Type/BIC/Directional-Probability edge-list data.frame
#' from a dag adjacency matrix. Each undirected (ambiguous) pair is emitted
#' once (not twice). BIC and Directional Probability are only populated
#' when `arc_str` (bnlearn::arc.strength() output) / `boot_strength`
#' (bnlearn::boot.strength() output) are supplied — i.e. for hill-climbing
#' bootstrap results; both columns are NA for PC-algorithm and single-fit
#' hill-climbing results, which don't have a bootstrap/BIC-delta basis for
#' either value.
build_dag_edge_list <- function(adj, node_labels = NULL, arc_str = NULL, boot_strength = NULL) {
  nodes  <- colnames(adj)
  labels <- node_labels %||% setNames(nodes, nodes)
  p      <- length(nodes)

  from <- character(0); to <- character(0); type <- character(0)
  bic  <- numeric(0);   dirp <- numeric(0)

  for (i in seq_len(p)) {
    for (j in seq_len(p)) {
      if (i == j) next
      if (adj[i, j] == 1) {
        if (adj[j, i] == 1) {
          if (i < j) {
            from <- c(from, nodes[i]); to <- c(to, nodes[j]); type <- c(type, "Undirected (ambiguous)")
            bic  <- c(bic, NA_real_);  dirp <- c(dirp, NA_real_)
          }
        } else {
          from <- c(from, nodes[i]); to <- c(to, nodes[j]); type <- c(type, "Directed")

          bic_val <- NA_real_
          if (!is.null(arc_str)) {
            m <- which(arc_str$from == nodes[i] & arc_str$to == nodes[j])
            if (length(m) > 0) bic_val <- arc_str$strength[m[1]]
          }
          dir_val <- NA_real_
          if (!is.null(boot_strength)) {
            m <- which(boot_strength$from == nodes[i] & boot_strength$to == nodes[j])
            if (length(m) > 0) dir_val <- boot_strength$direction[m[1]]
          }
          bic  <- c(bic, bic_val)
          dirp <- c(dirp, dir_val)
        }
      }
    }
  }

  data.frame(
    From = unname(labels[from]),
    To   = unname(labels[to]),
    Type = type,
    BIC  = round(bic, 3),
    `Directional Probability` = round(dirp, 3),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

#' Per-node structural summary of a fitted DAG.
#'
#' Reports, for every node, its in-degree, out-degree, total (directed)
#' degree, and count of unoriented/ambiguous incident edges, plus a role
#' classification:
#'   - "Root / source"    : in-degree 0, out-degree >= 1 (exogenous — nothing
#'                          in the model points into it)
#'   - "Terminal / sink"  : out-degree 0, in-degree >= 1 (downstream — it is
#'                          only ever an effect)
#'   - "Mediator"         : in-degree >= 1 AND out-degree >= 1
#'   - "Isolated"         : no incident edges at all
#'   - "Unoriented only"  : incident edges exist but all are ambiguous
#' A node that would be Root / Terminal / Isolated on its directed edges but
#' also has an unoriented incident edge is flagged "(provisional — has an
#' unoriented edge)", because that edge could resolve either way.
#'
#' The DAG's two companion figures — "Arc Importance (BIC)" and "Directional
#' Probability" — share this adjacency, so the degree counts are identical
#' for both. What differs is the per-figure edge metric, so when `arc_str`
#' (bnlearn::arc.strength(), BIC) and/or `boot_strength` (bnlearn::boot.strength(),
#' direction probability) are supplied this also returns the summed inbound
#' and outbound metric per node — i.e. how each figure's arrow-weighting
#' accumulates at that node.
#'
#' @param adj Square 0/1 adjacency; adj[i, j] == 1 means arc i -> j; both
#'   adj[i, j] == 1 and adj[j, i] == 1 means an unoriented (ambiguous) edge —
#'   same convention as build_dag_edge_list() / build_dag_igraph().
#' @param node_labels Named character vector (rv$dag_node_names) or NULL.
#' @param arc_str bnlearn::arc.strength() output (from/to/strength) or NULL.
#' @param boot_strength bnlearn::boot.strength() output (from/to/strength/
#'   direction) or NULL.
#' @param undirected_degree Optional named numeric vector: total degree per
#'   node LABEL in the Step 3 undirected network, for a side-by-side column.
#'   Names are matched to this DAG's node labels; unmatched nodes get NA.
#'
#' @return list(table = <data.frame, one row per node>, summary = <list>).
#'   The table is ordered roots first, then mediators, then sinks, then
#'   unoriented-only / isolated, and by descending out-degree within each
#'   group. `summary` carries the root / terminal / mediator / isolated
#'   counts and the root and terminal node-label vectors (the "highlights").
build_dag_node_structure <- function(adj, node_labels = NULL, arc_str = NULL,
                                     boot_strength = NULL, undirected_degree = NULL) {
  if (is.null(adj) || nrow(adj) == 0) return(NULL)
  nodes  <- colnames(adj)
  labels <- node_labels %||% setNames(nodes, nodes)
  p      <- length(nodes)

  directed   <- (adj == 1) & (t(adj) == 0)   # directed[i, j] => i -> j only
  unoriented <- (adj == 1) & (t(adj) == 1)   # both directions present

  outdeg <- rowSums(directed)
  indeg  <- colSums(directed)
  undeg  <- rowSums(unoriented)              # symmetric, so rowSums is fine

  # Per-figure summed edge metric at each node (inbound / outbound).
  metric_in_out <- function(df, value_col) {
    din <- setNames(numeric(p), nodes); dout <- setNames(numeric(p), nodes)
    if (is.null(df) || !all(c("from", "to", value_col) %in% names(df))) {
      return(list(inb = rep(NA_real_, p), outb = rep(NA_real_, p)))
    }
    for (r in seq_len(nrow(df))) {
      f <- df$from[r]; t <- df$to[r]; v <- df[[value_col]][r]
      if (!(f %in% nodes) || !(t %in% nodes) || is.na(v)) next
      # Only count arcs that survived into the averaged DAG as directed.
      if (directed[f, t]) { dout[f] <- dout[f] + abs(v); din[t] <- din[t] + abs(v) }
    }
    list(inb = unname(din), outb = unname(dout))
  }
  bic  <- metric_in_out(arc_str, "strength")
  dirp <- metric_in_out(boot_strength, "direction")

  role <- vapply(seq_len(p), function(k) {
    i <- indeg[k]; o <- outdeg[k]; u <- undeg[k]
    base <- if (i == 0 && o == 0 && u == 0) "Isolated"
            else if (i == 0 && o == 0)      "Unoriented only"
            else if (i == 0 && o >= 1)      "Root / source"
            else if (o == 0 && i >= 1)      "Terminal / sink"
            else                            "Mediator"
    if (u > 0 && base %in% c("Root / source", "Terminal / sink", "Isolated")) {
      paste0(base, " (provisional — has an unoriented edge)")
    } else base
  }, character(1))

  tbl <- data.frame(
    Node        = unname(labels[nodes]),
    `In-degree`  = unname(indeg),
    `Out-degree` = unname(outdeg),
    `Total degree` = unname(indeg + outdeg),
    `Unoriented edges` = unname(undeg),
    Role        = role,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  if (!is.null(arc_str)) {
    tbl[["In-strength (BIC)"]]  <- round(bic$inb, 3)
    tbl[["Out-strength (BIC)"]] <- round(bic$outb, 3)
  }
  if (!is.null(boot_strength)) {
    tbl[["In (Σ dir. prob.)"]]  <- round(dirp$inb, 3)
    tbl[["Out (Σ dir. prob.)"]] <- round(dirp$outb, 3)
  }
  if (!is.null(undirected_degree)) {
    tbl[["Step 3 network degree"]] <- unname(undirected_degree[unname(labels[nodes])])
  }

  # Ordering: roots, mediators, sinks, then unoriented-only / isolated.
  rank_of <- function(r) {
    if (startsWith(r, "Root")) 1L
    else if (startsWith(r, "Mediator")) 2L
    else if (startsWith(r, "Terminal")) 3L
    else 4L
  }
  ord <- order(vapply(role, rank_of, integer(1)), -tbl[["Out-degree"]], -tbl[["In-degree"]])
  tbl <- tbl[ord, , drop = FALSE]
  rownames(tbl) <- NULL

  is_root <- startsWith(role, "Root")
  is_term <- startsWith(role, "Terminal")
  is_med  <- startsWith(role, "Mediator")
  is_iso  <- role == "Isolated"

  list(
    table = tbl,
    summary = list(
      n_nodes      = p,
      n_root       = sum(is_root),
      n_terminal   = sum(is_term),
      n_mediator   = sum(is_med),
      n_isolated   = sum(is_iso),
      root_nodes     = unname(labels[nodes][is_root]),
      terminal_nodes = unname(labels[nodes][is_term]),
      has_weighted_bic  = !is.null(arc_str),
      has_weighted_dirp = !is.null(boot_strength)
    )
  )
}

# ── DAG <-> undirected network comparison (FUTURE_PLANS.md: "DAG <-> ────────
# undirected network integration") ────────────────────────────────────────
#
#' Compare a fitted DAG's adjacency structure against the main undirected
#' network's edges (rv$weight_matrix), node pair by node pair.
#'
#' This is a purely DESCRIPTIVE overlap summary, not an agreement TEST and
#' not evidence that either structure is "correct." A DAG (directed,
#' estimated under causal-sufficiency/acyclicity/faithfulness assumptions
#' via PC or hill-climbing) and a regularised partial-correlation network
#' (undirected, estimated via a completely different objective) are not
#' expected to agree edge-for-edge even when both are estimated correctly —
#' see the causal-inference caveats already shown on this tab (`critical_warning()`
#' above, citing Spirtes/Glymour/Scheines and Ryan et al.). This function
#' deliberately compares only ADJACENCY (is there any edge between two nodes
#' at all) and never claims the undirected network's lack of direction is
#' itself informative about the DAG's direction.
#'
#' @param dag_adj Square 0/1 adjacency matrix from the DAG fit
#'   (rv$dag_adjacency). dag_adj[i, j] == 1 means a directed edge FROM node i
#'   TO node j — same convention as build_dag_edge_list()/build_dag_igraph()
#'   above; an edge with both dag_adj[i,j] == 1 and dag_adj[j,i] == 1 is the
#'   "Undirected (ambiguous)" case those functions already use.
#' @param dag_nodes Character vector of dag_adj's node names (rv$dag_node_names).
#'   Falls back to colnames(dag_adj) if NULL.
#' @param weight_matrix The undirected network's symmetric edge-weight matrix
#'   (rv$weight_matrix).
#' @param undirected_nodes Character vector of weight_matrix's node names
#'   (rv$node_names). Falls back to colnames(weight_matrix) if NULL.
#' @param weight_threshold Minimum |weight| for an undirected edge to count
#'   as "present" (default 0 = any nonzero edge — matches how edges are
#'   counted elsewhere in the app, e.g. the "Non-zero edges" count in
#'   R/modules/mod_reporting.R's build_full_report_html()).
#'
#' @return NULL if either matrix is missing or fewer than 2 node names are
#'   shared between the two (nothing meaningful to compare — e.g. the DAG
#'   was fit on a different variable subset than the undirected network).
#'   Otherwise a list with `table` (one row per shared node pair) and
#'   `summary` (counts + a Jaccard-style concordance index over the edges
#'   present in at least one of the two structures).
compare_dag_undirected_edges <- function(dag_adj, dag_nodes, weight_matrix,
                                          undirected_nodes, weight_threshold = 0) {
  if (is.null(dag_adj) || is.null(weight_matrix)) return(NULL)
  if (is.null(dag_nodes)) dag_nodes <- colnames(dag_adj)
  if (is.null(undirected_nodes)) undirected_nodes <- colnames(weight_matrix)
  if (is.null(dag_nodes) || is.null(undirected_nodes)) {
    stop("compare_dag_undirected_edges() requires node names for both matrices.")
  }

  # Node sets can genuinely differ — the DAG may have been fit on a
  # different variable-preset subset than the current undirected network
  # (both pipelines are independent — see this file's header comment).
  # Only nodes present in BOTH are compared; order follows dag_nodes so the
  # result is deterministic regardless of the two matrices' own orderings.
  shared <- intersect(dag_nodes, undirected_nodes)
  shared <- shared[order(match(shared, dag_nodes))]
  if (length(shared) < 2) return(NULL)

  pairs <- utils::combn(shared, 2, simplify = FALSE)

  rows <- lapply(pairs, function(pr) {
    n1 <- pr[1]; n2 <- pr[2]
    i_d <- match(n1, dag_nodes);        j_d <- match(n2, dag_nodes)
    i_u <- match(n1, undirected_nodes); j_u <- match(n2, undirected_nodes)

    fwd <- dag_adj[i_d, j_d] == 1
    bwd <- dag_adj[j_d, i_d] == 1
    in_dag  <- fwd || bwd
    dag_dir <- if (!in_dag) "—" else if (fwd && bwd) {
      "Undirected (ambiguous)"
    } else if (fwd) paste0(n1, " → ", n2) else paste0(n2, " → ", n1)

    w <- weight_matrix[i_u, j_u]
    in_undirected <- !is.na(w) && abs(w) > weight_threshold

    agreement <- if (in_dag && in_undirected) "Concordant (edge in both)"
                 else if (in_dag && !in_undirected) "DAG only"
                 else if (!in_dag && in_undirected) "Undirected network only"
                 else "Neither"

    data.frame(
      Node1 = n1, Node2 = n2,
      In_DAG = in_dag, DAG_Direction = dag_dir,
      In_Undirected_Network = in_undirected,
      Undirected_Weight = round(unname(w), 3),
      Agreement = agreement,
      stringsAsFactors = FALSE
    )
  })

  df <- do.call(rbind, rows)

  n_concordant  <- sum(df$Agreement == "Concordant (edge in both)")
  n_dag_only    <- sum(df$Agreement == "DAG only")
  n_undir_only  <- sum(df$Agreement == "Undirected network only")
  n_neither     <- sum(df$Agreement == "Neither")
  denom         <- n_concordant + n_dag_only + n_undir_only

  list(
    table = df,
    summary = list(
      n_shared_nodes      = length(shared),
      n_pairs             = nrow(df),
      n_dag_edges         = n_concordant + n_dag_only,
      n_undirected_edges  = n_concordant + n_undir_only,
      n_concordant        = n_concordant,
      n_dag_only          = n_dag_only,
      n_undirected_only   = n_undir_only,
      n_neither           = n_neither,
      concordance_index   = if (denom > 0) n_concordant / denom else NA_real_
    )
  )
}

#' Build an igraph directed graph (with a per-edge "type" attribute) from a
#' dag adjacency matrix, for plotting. Edges are added in the same
#' i-then-j, "Directed" vs "Undirected (ambiguous)" (i < j only) order used
#' by build_dag_edge_list() above, so a per-edge value vector derived from
#' that data.frame's row order (e.g. its BIC or Directional Probability
#' column) lines up directly with igraph::E(g) here — this is relied on by
#' plot_dag_publication()'s callers below.
build_dag_igraph <- function(adj, node_labels = NULL) {
  nodes <- colnames(adj)
  p     <- length(nodes)

  g <- igraph::make_empty_graph(n = p, directed = TRUE)
  igraph::V(g)$name <- nodes

  edge_pairs <- integer(0); types <- character(0)
  for (i in seq_len(p)) {
    for (j in seq_len(p)) {
      if (i == j) next
      if (adj[i, j] == 1) {
        if (adj[j, i] == 1) {
          if (i < j) { edge_pairs <- c(edge_pairs, i, j); types <- c(types, "Undirected (ambiguous)") }
        } else {
          edge_pairs <- c(edge_pairs, i, j); types <- c(types, "Directed")
        }
      }
    }
  }
  if (length(edge_pairs) > 0) g <- igraph::add_edges(g, edge_pairs)
  if (igraph::ecount(g) > 0)  igraph::E(g)$type <- types

  labels <- node_labels %||% setNames(nodes, nodes)
  igraph::V(g)$label <- unname(labels[nodes])
  g
}

#' Per-node role in the DAG (root / mediator / terminal ...), as a factor.
dag_role_groups <- function(adj) {
  directed <- (adj == 1) & (t(adj) == 0)
  unor     <- (adj == 1) & (t(adj) == 1)
  indeg <- colSums(directed); outdeg <- rowSums(directed); un <- rowSums(unor)
  role <- ifelse(indeg == 0 & outdeg == 0 & un == 0, "Isolated",
          ifelse(indeg == 0 & outdeg == 0,           "Unoriented only",
          ifelse(indeg == 0,                         "Root (source)",
          ifelse(outdeg == 0,                        "Terminal (sink)", "Mediator"))))
  lv <- c("Root (source)", "Mediator", "Terminal (sink)", "Unoriented only", "Isolated")
  factor(role, levels = intersect(lv, unique(role)))
}

DAG_ROLE_COLORS <- c("Root (source)" = "#56B4E9", "Mediator" = "#F0E442", "Terminal (sink)" = "#E69F00",
                     "Unoriented only" = "#CC79A7", "Isolated" = "#CCCCCC")

#' Everything needed to draw a DAG figure, from rv + the figure spec.
#'
#' The single entry point used by the on-screen figures, the downloads and the
#' report/APA export, so they cannot disagree. Node positions come from (and
#' are written back to) rv$dag_layout_store, so repeated calls — and the BIC
#' and Directional-Probability figures — share one arrangement.
#'
#' @param metric "none" (plain DAG), "bic" (arc importance) or "direction"
#'   (bootstrap directional probability) — what drives edge thickness.
#' @param settings Raw spec list; defaults to the mirrored rv$dag_display_settings.
#' @param use_manual FALSE reads hand-placed positions without taking a
#'   reactive dependency on them (used by the interactive arrange widget).
dag_figure_prep <- function(rv, metric = c("none", "bic", "direction"), settings = NULL,
                            use_manual = TRUE) {
  metric <- match.arg(metric)
  adj <- rv$dag_adjacency
  raw <- colnames(adj)
  lbl_map <- rv$dag_node_names
  lbl <- if (!is.null(lbl_map)) unname(as.character(lbl_map[raw])) else raw
  lbl[is.na(lbl)] <- raw[is.na(lbl)]
  s <- net_spec(settings %||% rv$dag_display_settings, "dag")

  tbl <- tryCatch(
    build_dag_edge_list(adj, lbl_map, arc_str = rv$dag_arc_strength, boot_strength = rv$dag_boot_strength),
    error = function(e) NULL)
  vals <- if (metric == "bic" && !is.null(tbl)) abs(tbl$BIC)
          else if (metric == "direction" && !is.null(tbl)) tbl[["Directional Probability"]]
          else NULL
  edges <- net_edges_from_adjacency(adj, vals)
  edge_labels <- if (is.null(vals)) rep("", nrow(edges)) else
    ifelse(is.na(vals), "", formatC(vals, digits = s$edge_label_digits, format = "f"))
  if (metric == "none") s$edge_width_mode <- "proportional"

  # node colour groups
  by <- s$node_color_by
  groups <- NULL; gcols <- NULL
  if (identical(by, "role")) {
    groups <- dag_role_groups(adj)
    gcols  <- DAG_ROLE_COLORS[levels(groups)]
  } else if (identical(by, "group")) {
    gi <- net_group_info(s, lbl, raw, var_manifest = rv$var_manifest, group_defs = rv$group_defs)
    groups <- gi$groups; gcols <- gi$colors
  }

  manual <- if (use_manual) rv$dag_manual_positions else isolate(rv$dag_manual_positions)
  res <- net_layout_cached(isolate(rv$dag_layout_store), adj, s$layout_algo, s$layout_seed,
                           nodes = lbl, groups = groups, manual = manual, directed = TRUE)
  if (!identical(isolate(rv$dag_layout_store)$sig, res$store$sig)) rv$dag_layout_store <- res$store

  size_values <- if (!identical(s$node_size_by, "none")) net_node_metric(s$node_size_by, lbl, wm = adj) else NULL
  net_prepare(lbl, res$positions, edges, s, groups = groups, group_colors = gcols,
              size_values = size_values, edge_ref = if (metric == "none") 1 / 0.35 else NULL,
              edge_labels = edge_labels, directed = TRUE)
}

#' Plot a DAG adjacency matrix: arrowheads for directed edges, plain lines for
#' unoriented ones. Thin compatibility wrapper (used by the batch page and
#' tests) over the shared renderer; the arguments keep their historic names.
plot_dag <- function(adj, node_labels = NULL, layout = NULL,
                     vertex_size_scale = 1, vertex_label_cex = 0.85,
                     edge_curved = 0.1, edge_arrow_size = 0.6, edge_arrow_width = 1,
                     vertex_fill = "#FFFFFF", frame_color = "#1D2530", frame_width = 1.5,
                     highlight_nodes = character(0), highlight_color = "#e74c3c",
                     highlight_width = 4, settings = list()) {
  .dag_plot_compat(adj, node_labels, layout, NULL, c(1, 8), vertex_size_scale, vertex_label_cex,
                   edge_curved, edge_arrow_size, edge_arrow_width, vertex_fill, frame_color,
                   frame_width, highlight_nodes, highlight_color, highlight_width, settings)
}

#' Same as plot_dag(), with edge thickness driven by a per-edge metric
#' (`edge_width`, in the row order of build_dag_edge_list()).
plot_dag_publication <- function(adj, node_labels = NULL, layout = NULL,
                                 edge_width = NULL, edge_width_range = c(1, 8),
                                 vertex_size_scale = 1, vertex_label_cex = 0.8,
                                 edge_curved = 0.1, edge_arrow_size = 0.6, edge_arrow_width = 1,
                                 vertex_fill = "white", frame_color = "black", frame_width = 1.5,
                                 highlight_nodes = character(0), highlight_color = "#e74c3c",
                                 highlight_width = 4, settings = list()) {
  .dag_plot_compat(adj, node_labels, layout, edge_width, edge_width_range, vertex_size_scale,
                   vertex_label_cex, edge_curved, edge_arrow_size, edge_arrow_width, vertex_fill,
                   frame_color, frame_width, highlight_nodes, highlight_color, highlight_width, settings)
}

.dag_plot_compat <- function(adj, node_labels, layout, edge_width, edge_width_range, vertex_size_scale,
                             vertex_label_cex, edge_curved, edge_arrow_size, edge_arrow_width,
                             vertex_fill, frame_color, frame_width, highlight_nodes, highlight_color,
                             highlight_width, settings) {
  nodes <- colnames(adj)
  lbl <- if (!is.null(node_labels)) unname(as.character(node_labels[nodes])) else nodes
  lbl[is.na(lbl)] <- nodes[is.na(lbl)]
  n_edges <- nrow(net_edges_from_adjacency(adj))
  use_metric <- !is.null(edge_width) && length(edge_width) == n_edges
  s <- net_spec(utils::modifyList(list(
    node_size = 38 * vertex_size_scale, label_size = vertex_label_cex * 14,
    edge_curve = edge_curved, arrow_size = edge_arrow_size / 0.6, arrow_width = edge_arrow_width,
    node_color = vertex_fill, node_border = frame_color, border_width = frame_width,
    highlight_nodes = highlight_nodes, highlight_color = highlight_color, highlight_width = highlight_width,
    edge_min_width = edge_width_range[1], edge_max_width = edge_width_range[2],
    edge_width_mode = if (use_metric) "range" else "proportional"
  ), settings), "dag")
  edges <- net_edges_from_adjacency(adj, if (use_metric) edge_width)
  if (is.null(layout) || nrow(layout) != nrow(adj)) {
    layout <- compute_net_layout(adj, s$layout_algo, s$layout_seed, directed = TRUE)
  }
  prep <- net_prepare(lbl, layout, edges, s, directed = TRUE,
                      edge_ref = if (use_metric) NULL else 1 / 0.35)
  net_render(prep)
  invisible(prep)
}
