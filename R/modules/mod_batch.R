# Module — Batch Networks
#
# Estimates one network per selected variable preset (Import), all using a
# single shared estimation method + settings, so a researcher can compare
# several symptom subsets or scale variants from the same sample side by
# side without re-picking variables and re-running Estimate by hand each time.
# Optional extra analyses per preset: centrality, bridge, predictability,
# bootstrap stability, a directed graph (DAG), and a Network Comparison Test.
#
# Results are written to rv$batch_networks (a named list, one entry per
# successfully-estimated preset) and deliberately do NOT touch
# rv$network_object / rv$weight_matrix, the fields the single-network pages
# read from, so this page is a parallel analysis, not a replacement for Estimate.
# Heavy computation lives in R/helpers/batch_core.R.

# ── UI ────────────────────────────────────────────────────────────────────────

batchUI <- function(id) {
  ns <- NS(id)

  tagList(
    page_header("batch"),

    div(class = "cl-lead",
        tags$p("Estimates one network per saved variable preset (Import) using a single shared method and ",
               "settings, so you can compare symptom subsets or scale variants side by side without re-running ",
               "Estimate for each one. It does not replace or overwrite your Estimate network.")),

    uiOutput(ns("batch_body"))
  )
}

# ── Server ────────────────────────────────────────────────────────────────────

batchServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    make_safe_id <- function(x) gsub("[^A-Za-z0-9]", "_", x)

    # Columns that can define NCT groups: a real grouping split (gender, site,
    # condition) is very often a demographic column that is not a network node,
    # so this is deliberately not restricted to the included variables.
    nct_candidate_cols <- reactive({
      df_src <- rv$data_processed %||% rv$data
      req(df_src)
      names(df_src)[vapply(df_src, function(x) {
        nu <- length(unique(stats::na.omit(x))); nu >= 2 && nu <= 10
      }, logical(1))]
    })

    output$batch_nct_levels_ui <- renderUI({
      df_src <- rv$data_processed %||% rv$data
      col <- input$batch_nct_group_col
      req(df_src, col, col %in% names(df_src))
      tab <- sort(table(df_src[[col]]), decreasing = TRUE)
      lv  <- names(tab)
      ch  <- setNames(lv, sprintf("%s (n = %d)", lv, as.integer(tab)))
      layout_columns(
        col_widths = c(6, 6),
        selectInput(ns("batch_nct_level_a"), "Group A:", choices = ch, selected = lv[1]),
        selectInput(ns("batch_nct_level_b"), "Group B:", choices = ch, selected = lv[min(2, length(lv))])
      )
    })

    # ── Gate + main body ──────────────────────────────────────────────────────
    output$batch_body <- renderUI({
      if (is.null(rv$data) && is.null(rv$data_processed)) {
        return(div(class = "alert alert-info",
                    bsicons::bs_icon("info-circle"),
                    " Please import data in Import before running batch estimation."))
      }

      n_presets <- length(rv$variable_presets %||% list())
      if (n_presets < 2) {
        return(div(
          class = "alert alert-warning",
          bsicons::bs_icon("exclamation-triangle-fill"),
          tags$b(" Not enough saved presets yet. "),
          tags$p(class = "mb-1 mt-2",
                 "Batch Networks needs at least 2 saved variable presets to compare (you currently have ",
                 n_presets, ")."),
          tags$p(class = "mb-0",
                 "Go to ",
                 tags$a(
                   href = "#", "the Import page",
                   onclick = "Cleome.go('import'); return false;"
                 ),
                 " and save a few variable presets (e.g. 'Anxiety items', 'Depression items', 'Full scale') first.")
        ))
      }

      dag_methods <- c(
        if (requireNamespace("bnlearn", quietly = TRUE)) c("Hill-climbing (score-based)" = "hc"),
        if (requireNamespace("pcalg", quietly = TRUE))   c("PC algorithm (constraint-based)" = "pc")
      )
      cols <- tryCatch(nct_candidate_cols(), error = function(e) character(0))

      tagList(
        layout_columns(
          col_widths = c(4, 8),

          # ── Left column: presets + method + extra analyses ──────────────────
          tagList(
            card(
              style = "overflow: visible;",
              card_header(tags$b("1. Select presets (2 or more)")),
              card_body(
                style = "overflow: visible;",
                class = "p-2",
                pickerInput(
                  ns("batch_presets"), label = NULL,
                  choices = preset_choices(rv), multiple = TRUE, width = "100%",
                  # container = "body" renders the dropdown outside the card so it is never clipped
                  options = list(`live-search` = TRUE, `actions-box` = TRUE, container = "body",
                                 `selected-text-format` = "count > 2", `none-selected-text` = "Choose presets")
                ),
                div(class = "small text-muted",
                    "Each selected preset is estimated as its own network, using the same method and settings on the right.")
              )
            ),
            card(
              class = "mt-3",
              card_header(tags$b("2. Estimation method")),
              card_body(
                class = "p-2",
                radioButtons(
                  ns("batch_method"),
                  label = NULL,
                  choices = c(
                    "EBICglasso (GGM — recommended)"     = "ebicglasso",
                    "Unregularized Partial Correlations"  = "pcor",
                    "Ising Model (binary data)"            = "ising",
                    "Mixed Graphical Model"                = "mgm",
                    "Correlation Network (exploratory)"    = "cor",
                    if (requireNamespace("BGGM", quietly = TRUE))
                      c("Bayesian GGM (expert)" = "bggm")
                  ),
                  selected = "ebicglasso"
                ),
                if (!requireNamespace("BGGM", quietly = TRUE))
                  div(class = "text-muted small mt-1",
                      bsicons::bs_icon("info-circle"),
                      " Bayesian GGM unavailable — install the ",
                      tags$code("BGGM"), " package to enable it.")
              )
            ),
            critical_warning(
              "This one method/settings choice is applied to every preset selected. If your presets mix very different variable types or sample sizes, consider running them separately in Estimate instead."
            ),
            card(
              class = "mt-3",
              card_header(tags$b("3. Additional analyses (optional)")),
              card_body(
                class = "p-2",
                checkboxGroupInput(
                  ns("batch_extra"), label = NULL,
                  choices = c(
                    "Centrality"                                = "centrality",
                    "Bridge (community detection)"              = "bridge",
                    "Predictability (R²)"                       = "predictability",
                    "Stability (edge accuracy + case-dropping)" = "stability",
                    "Directed graph (DAG)"                      = "dag",
                    "Network Comparison Test (NCT)"             = "nct"
                  )
                ),
                conditionalPanel(
                  condition = sprintf("input['%s'] && input['%s'].includes('stability')", ns("batch_extra"), ns("batch_extra")),
                  numericInput(ns("batch_nboots"), "Bootstraps (stability):", value = 500, min = 100, max = 2000, step = 100)
                ),
                conditionalPanel(
                  condition = sprintf("input['%s'] && (input['%s'].includes('stability') || input['%s'].includes('nct') || input['%s'].includes('dag'))",
                                      ns("batch_extra"), ns("batch_extra"), ns("batch_extra"), ns("batch_extra")),
                  numericInput(ns("batch_seed"), "Random seed:", value = 42, min = 1, step = 1)
                ),

                # ── Centrality options ────────────────────────────────────────
                conditionalPanel(
                  condition = sprintf("input['%s'] && input['%s'].includes('centrality')",
                                       ns("batch_extra"), ns("batch_extra")),
                  tags$hr(),
                  tags$b("Centrality options", class = "small"),
                  checkboxGroupInput(
                    ns("batch_cent_measures"), "Measures to plot:",
                    choices = c("Strength" = "Strength", "Betweenness" = "Betweenness",
                                "Closeness" = "Closeness",
                                "Expected Influence (1-step)" = "ExpectedInfluence",
                                "Expected Influence (2-step)" = "ExpectedInfluence2step"),
                    selected = c("Strength", "ExpectedInfluence")
                  ),
                  radioButtons(ns("batch_cent_mode"), "Scaling:",
                               choices = c("Raw" = "raw", "Standardised (z)" = "z", "Both" = "both"),
                               selected = "z", inline = TRUE)
                ),

                # ── Bridge / community options ──────────────────────────────────
                conditionalPanel(
                  condition = sprintf("input['%s'] && input['%s'].includes('bridge')", ns("batch_extra"), ns("batch_extra")),
                  tags$hr(),
                  tags$b("Bridge / community options", class = "small"),
                  radioButtons(
                    ns("batch_comm_method"), "Community assignment:",
                    choices = c("Auto-detect per preset" = "auto",
                                "Reuse the Communities page assignment" = "step7"),
                    selected = "auto"
                  ),
                  conditionalPanel(
                    condition = sprintf("input['%s'] == 'auto'", ns("batch_comm_method")),
                    selectInput(
                      ns("batch_comm_algo"), "Algorithm:",
                      choices = c("Walktrap (recommended)" = "walktrap",
                                  "Louvain (25-run consensus)" = "louvain",
                                  if (requireNamespace("leiden", quietly = TRUE)) c("Leiden" = "leiden"),
                                  "Spinglass (fully-connected networks only)" = "spinglass"),
                      selected = "walktrap"
                    )
                  ),
                  div(class = "small text-muted",
                      "\"Reuse\" applies the community structure currently set on the Communities page (manual or algorithmic) to every preset, ",
                      "matched by variable name. A preset falls back to auto-detection if that page has not been run ",
                      "or does not cover all of the preset's variables.")
                ),

                # ── DAG options ─────────────────────────────────────────────────
                conditionalPanel(
                  condition = sprintf("input['%s'] && input['%s'].includes('dag')", ns("batch_extra"), ns("batch_extra")),
                  tags$hr(),
                  tags$b("Directed graph (DAG) options", class = "small"),
                  if (length(dag_methods) == 0) div(class = "alert alert-warning small py-2 mt-1",
                    "DAG estimation needs the bnlearn (hill-climbing) or pcalg (PC algorithm) package, and neither is installed.")
                  else tagList(
                    selectInput(ns("batch_dag_method"), "Algorithm:", choices = dag_methods, selected = dag_methods[[1]]),
                    conditionalPanel(
                      condition = sprintf("input['%s'] == 'hc'", ns("batch_dag_method")),
                      radioButtons(ns("batch_dag_mode"), "Fitting procedure:",
                                   choices = c("Bootstrap-averaged (recommended)" = "bootstrap", "Single fit (fast, exploratory)" = "single"),
                                   selected = "bootstrap"),
                      conditionalPanel(
                        condition = sprintf("input['%s'] == 'bootstrap'", ns("batch_dag_mode")),
                        numericInput(ns("batch_dag_nboot"), "Bootstrap resamples (R):", value = 500, min = 100, max = 10000, step = 100),
                        radioButtons(ns("batch_dag_thr_mode"), "Edge-retention threshold:",
                                     choices = c("Automatic (Scutari & Nagarajan)" = "auto", "Manual" = "manual"), selected = "auto"),
                        conditionalPanel(
                          condition = sprintf("input['%s'] == 'manual'", ns("batch_dag_thr_mode")),
                          numericInput(ns("batch_dag_thr"), "Retain arcs appearing in at least:", value = 0.85, min = 0.5, max = 1, step = 0.05)
                        )
                      ),
                      selectInput(ns("batch_dag_score"), "Score function:",
                                  choices = c("BIC — Gaussian (recommended)" = "bic-g", "AIC — Gaussian" = "aic-g",
                                              "Log-likelihood — Gaussian" = "loglik-g", "Bayesian Gaussian equivalent (BGe)" = "bge")),
                      layout_columns(
                        col_widths = c(6, 6),
                        numericInput(ns("batch_dag_restart"), "Random restarts:", value = 50, min = 0, step = 10),
                        numericInput(ns("batch_dag_perturb"), "Perturbations:", value = 100, min = 0, step = 10)
                      )
                    ),
                    conditionalPanel(
                      condition = sprintf("input['%s'] == 'pc'", ns("batch_dag_method")),
                      numericInput(ns("batch_dag_alpha"), "Significance level (alpha):", value = 0.05, min = 0.001, max = 0.2, step = 0.005)
                    ),
                    checkboxInput(ns("batch_dag_npn"), "Nonparanormal transformation first (recommended for non-normal data)", FALSE),
                    div(class = "small text-muted", "DAG estimation is slow with many resamples. See the Directed (DAG) page for what each setting means.")
                  )
                ),

                # ── NCT options ────────────────────────────────────────────────
                conditionalPanel(
                  condition = sprintf("input['%s'] && input['%s'].includes('nct')", ns("batch_extra"), ns("batch_extra")),
                  tags$hr(),
                  tags$b("Network Comparison Test (NCT) options", class = "small"),
                  radioButtons(
                    ns("batch_nct_mode"), "Groups to compare:",
                    choices = c("Split by a data column (e.g. gender, site, condition)" = "column",
                                "Random split-half (replicability check)" = "random"),
                    selected = "column"
                  ),
                  conditionalPanel(
                    condition = sprintf("input['%s'] == 'column'", ns("batch_nct_mode")),
                    if (length(cols) == 0) div(class = "alert alert-warning small py-2",
                      "No column with 2 to 10 distinct values was found, so there is nothing to split by. Use the random split-half instead.")
                    else tagList(
                      selectInput(ns("batch_nct_group_col"), "Grouping column:", choices = cols, selected = cols[1]),
                      uiOutput(ns("batch_nct_levels_ui")),
                      div(class = "small text-muted",
                          "Only columns with 2 to 10 distinct values are listed. The column does not need to be one of the network variables. ",
                          "Each preset's network is compared between Group A and Group B.")
                    )
                  ),
                  conditionalPanel(
                    condition = sprintf("input['%s'] == 'random'", ns("batch_nct_mode")),
                    div(class = "alert alert-info small py-2", bsicons::bs_icon("info-circle"), " ", NCT_RANDOM_SPLIT_NOTE)
                  ),
                  numericInput(ns("batch_nct_iter"), "Permutations:", value = 1000, min = 100, max = 10000, step = 100),
                  checkboxInput(ns("batch_nct_edges"), "Test individual edges", TRUE),
                  checkboxInput(ns("batch_nct_cent"), "Test centrality invariance", FALSE),
                  conditionalPanel(
                    condition = sprintf("input['%s']", ns("batch_nct_cent")),
                    checkboxGroupInput(ns("batch_nct_cent_measures"), "Centrality measures:",
                                       choices = c("Strength" = "strength", "Expected influence" = "expectedInfluence"),
                                       selected = c("strength", "expectedInfluence"))
                  ),
                  selectInput(ns("batch_nct_padj"), "Multiple-comparison correction (edges):",
                              choices = c("Holm (recommended)" = "holm", "Bonferroni" = "bonferroni",
                                          "Benjamini-Hochberg (FDR)" = "BH", "None" = "none"), selected = "holm")
                ),

                div(class = "small text-muted mt-2",
                    "Runs the selected analyses for every successfully estimated preset, on top of network estimation. This can take several minutes for many presets, many resamples, or DAG bootstrapping.")
              )
            )
          ),

          # ── Right column: params + plot settings + run ──────────────────────
          tagList(
            uiOutput(ns("batch_method_params")),

            tags$details(
              class = "cl-guide-more mt-3",
              tags$summary("Plot settings (layout, node size, edges, colours, centrality style)"),
              div(
                class = "p-3 mt-2 rounded",
                style = "border:1px solid var(--cl-border); background:var(--cl-surface);",
                tags$b("Network figures", class = "small d-block mb-2"),
                layout_columns(
                  col_widths = c(6, 6),
                  tagList(
                    selectInput(ns("batch_layout"), "Layout:", c("Spring (force-directed)" = "spring", "Circle" = "circle"), "spring"),
                    sliderInput(ns("batch_node_size"), "Node size:", 3, 16, 8, 1),
                    sliderInput(ns("batch_label_size"), "Label size:", 0.4, 2, 0.85, 0.05),
                    colourInput(ns("batch_node_col"), "Node colour:", value = "#ffffff")
                  ),
                  tagList(
                    sliderInput(ns("batch_edge_width"), "Maximum edge width:", 1, 20, 8, 1),
                    sliderInput(ns("batch_edge_alpha"), "Edge transparency (1 = solid):", 0.1, 1, 0.9, 0.05),
                    sliderInput(ns("batch_min_edge"), "Hide edges lighter than:", 0, 0.3, 0, 0.01),
                    layout_columns(
                      col_widths = c(6, 6),
                      colourInput(ns("batch_pos_col"), "Positive edges:", value = "#0072B2"),
                      colourInput(ns("batch_neg_col"), "Negative edges:", value = "#D55E00")
                    ),
                    checkboxInput(ns("batch_edge_labels"), "Show edge weights", FALSE)
                  )
                ),
                tags$hr(class = "my-2"),
                tags$b("Centrality, bridge and predictability plots", class = "small d-block mb-2"),
                layout_columns(
                  col_widths = c(4, 4, 4),
                  sliderInput(ns("batch_cent_text"), "Text size:", 6, 16, 10, 1),
                  sliderInput(ns("batch_cent_point"), "Point size:", 0.5, 5, 2, 0.5),
                  sliderInput(ns("batch_cent_line"), "Line width:", 0.2, 2, 0.6, 0.1)
                ),
                layout_columns(
                  col_widths = c(6, 6),
                  colourInput(ns("batch_cent_col"), "Line colour:", value = "#000000"),
                  checkboxInput(ns("batch_cent_cb"), "Colourblind-safe palette", FALSE)
                )
              )
            ),

            card(
              class = "mt-3",
              card_body(
                class = "p-3",
                actionButton(ns("run_batch"), "Run all",
                             class = "btn-primary btn-lg w-100",
                             icon  = icon("play-circle"))
              )
            )
          )
        ),

        uiOutput(ns("batch_results_ui")),
        uiOutput(ns("batch_table_ui")),
        uiOutput(ns("batch_full_results_ui"))
      )
    })

    # ── Method-specific parameters — same choices/defaults as Step 3 ─────────
    output$batch_method_params <- renderUI({
      req(input$batch_method)
      switch(input$batch_method,

        ebicglasso = card(
          class = "mt-3",
          card_header(tags$b("EBICglasso Parameters")),
          card_body(
            layout_columns(
              col_widths = c(6, 6),
              sliderInput(ns("batch_gamma"), "EBIC gamma (γ):",
                          min = 0, max = 0.5, value = 0.5, step = 0.05),
              tagList(
                selectInput(ns("batch_cor_type_ebic"), "Correlation type:",
                            choices = c(
                              "Auto — recommended (polychoric/pearson by variable type)" = "cor_auto",
                              "Pearson (continuous only)"                                = "cor",
                              "Spearman (robust to non-normality)"                      = "spearman"
                            ),
                            selected = "cor_auto"),
                numericInput(ns("batch_nlambda"), "Lambda steps (nlambda):", value = 100, min = 50, max = 200, step = 10)
              )
            ),
            div(class = "small text-muted mt-1",
                "Same γ / correlation-type / nlambda semantics as Estimate — see Estimate for the full rationale.")
          )
        ),

        pcor = card(
          class = "mt-3",
          card_header(tags$b("Partial Correlation Parameters")),
          card_body(
            numericInput(ns("batch_alpha_pcor"), "Alpha threshold (α):", value = 0.05,
                         min = 0.001, max = 0.10, step = 0.005),
            div(class = "small text-muted",
                "Edges with p > α are set to zero. The standard α = 0.05 is recommended.")
          )
        ),

        ising = card(
          class = "mt-3",
          card_header(tags$b("Ising Model Parameters")),
          card_body(
            radioButtons(ns("batch_ising_rule"), "Edge inclusion rule:",
                         choices = c(
                           "AND rule — conservative (both regressions must agree)" = "AND",
                           "OR rule — liberal (either regression sufficient)"      = "OR"
                         ),
                         selected = "AND")
          )
        ),

        mgm = card(
          class = "mt-3",
          card_header(tags$b("MGM Parameters")),
          card_body(
            numericInput(ns("batch_mgm_k"), "Interaction order (k):", value = 2, min = 2, max = 3),
            div(class = "small text-muted", "k = 2 (pairwise) is the standard choice.")
          )
        ),

        cor = card(
          class = "mt-3",
          card_body(
            critical_warning("Correlation networks show raw associations, not partial correlations. Apparent connections may reflect shared third variables rather than direct relationships. Use EBICglasso for inference.")
          )
        ),

        bggm = card(
          class = "mt-3",
          card_header(tags$b("Bayesian GGM Parameters")),
          card_body(
            selectInput(ns("batch_bggm_type"), "Analysis type:",
                        choices = c("Exploratory" = "explore", "Confirmatory" = "confirm")),
            numericInput(ns("batch_bggm_iter"), "Posterior samples:", value = 5000,
                         min = 1000, max = 50000),
            div(class = "small text-muted",
                "5000 samples is the default. Increase to 10000–25000 for final publication analyses.")
          )
        )
      )
    })

    # ── Run All ────────────────────────────────────────────────────────────────
    observeEvent(input$run_batch, {
      req(rv$data_processed %||% rv$data, input$batch_method)

      # Same fallback mod_estimation.R's run_estimation observer uses — data
      # is usable as soon as it's imported (rv$data), even before a
      # missing-data strategy has been explicitly applied in Step 1
      # (rv$data_processed).
      df_source <- rv$data_processed %||% rv$data

      selected_presets <- input$batch_presets
      if (length(selected_presets) < 2) {
        showNotification("Select at least 2 presets to run a batch.", type = "error", duration = NULL)
        return()
      }

      method      <- input$batch_method
      missing_arg <- if (isTRUE(rv$missing_method == "listwise")) "listwise" else "pairwise"

      # Same param-list construction as Step 3's run_estimation observer —
      # see R/helpers/network_estimation_core.R for the per-branch mapping.
      params_list <- list(
        gamma          = input$batch_gamma,
        cor_type_ebic  = input$batch_cor_type_ebic,
        nlambda        = input$batch_nlambda,
        alpha_pcor     = input$batch_alpha_pcor,
        ising_rule     = input$batch_ising_rule,
        missing_method = rv$missing_method,
        mgm_k          = input$batch_mgm_k,
        var_manifest   = rv$var_manifest,
        bggm_iter      = input$batch_bggm_iter,
        missing_arg    = missing_arg
      )

      included <- if (!is.null(rv$var_manifest)) {
        names(Filter(function(v) isTRUE(v$include), rv$var_manifest))
      } else {
        colnames(df_source)
      }

      results <- list()
      errors  <- list()
      n       <- length(selected_presets)

      withProgress(message = "Running batch estimation…", value = 0, {
        for (i in seq_along(selected_presets)) {
          preset_name <- selected_presets[i]
          incProgress(1 / n, message = sprintf("Estimating '%s' (%d/%d)…", preset_name, i, n))

          res <- tryCatch({
            preset_vars <- resolve_preset_variables(rv, preset_name, available_vars = included)
            dropped     <- attr(preset_vars, "dropped")
            if (length(dropped) > 0) {
              showNotification(
                sprintf("Preset '%s': %d variable(s) not available in the current included set and were skipped: %s",
                        preset_name, length(dropped), paste(dropped, collapse = ", ")),
                type = "warning", duration = 8
              )
            }

            df <- df_source[, intersect(preset_vars, colnames(df_source)), drop = FALSE]
            df <- df[, sapply(df, is.numeric), drop = FALSE]
            if (ncol(df) < 3) stop("Need at least 3 numeric variables to estimate a network.")

            fit <- estimate_network_core(df, method, params_list)
            wm  <- extract_weight_matrix(fit, method)
            if (is.null(wm) || nrow(wm) != ncol(df) || ncol(wm) != ncol(df)) {
              stop("Weight matrix extraction failed (unexpected size) — the fitted model may not have converged for this preset.")
            }

            node_names <- sapply(colnames(df), function(v) {
              lbl <- if (!is.null(rv$var_manifest)) rv$var_manifest[[v]]$label %||% v else v
              if (is.null(lbl) || nchar(trimws(as.character(lbl))) == 0) v else as.character(lbl)
            })

            # Force weight-matrix dimnames to the raw variable names (same
            # order as node_names) so downstream matching (combined table,
            # plot labels) can rely on positional/name alignment even for
            # methods whose fitted object doesn't preserve column names.
            dimnames(wm) <- list(names(node_names), names(node_names))

            list(
              weight_matrix = wm,
              node_names    = node_names,
              n             = nrow(df),
              p             = ncol(df),
              method        = method,
              params        = params_list,
              # Kept (small memory cost) so the optional "Full Analysis" pass
              # below can run stability bootstraps (needs the bootnet
              # estimateNetwork `fit` object, not just its weight matrix) and
              # predictability/NCT (need the raw per-preset data frame)
              # without re-fitting the network from scratch.
              fit           = fit,
              df            = df
            )
          }, error = function(e) {
            errors[[preset_name]] <<- conditionMessage(e)
            NULL
          })

          if (!is.null(res)) results[[preset_name]] <- res
        }
      })

      rv$batch_networks <- results
      record_analysis(rv, "batch", list(
        presets = names(results), method = method, extras = input$batch_extra,
        preset_vars = lapply(results, function(r) names(r$node_names))))

      n_ok  <- length(results)
      n_tot <- length(selected_presets)

      if (n_ok > 0) {
        method_label <- switch(method,
          ebicglasso = sprintf("EBICglasso (gamma=%s, correlation=%s)",
                                input$batch_gamma %||% "?", input$batch_cor_type_ebic %||% "?"),
          pcor       = sprintf("Unregularised partial correlation (threshold=%s)", input$batch_alpha_pcor %||% "?"),
          ising      = sprintf("Ising model (IsingFit, %s rule)", input$batch_ising_rule %||% "AND"),
          mgm        = sprintf("Mixed graphical model (mgm, k=%s)", input$batch_mgm_k %||% "?"),
          cor        = "Correlation network (unregularised, exploratory)",
          bggm       = sprintf("Bayesian GGM (BGGM, iter=%s)", input$batch_bggm_iter %||% "?"),
          method
        )
        method_citations <- switch(method,
          ebicglasso = c("friedman_glasso", "foygel_ebic", "epskamp_tutorial", "epskamp_bootnet"),
          pcor       = c("williams_rast"),
          ising      = c("van_borkulo_ising"),
          mgm        = c("haslbeck_mgm"),
          cor        = character(0),
          bggm       = c("williams_bggm"),
          character(0)
        )
        log_decision(
          rv, step = "Batch Estimation", decision = "Presets run",
          choice = sprintf("%s on %d preset%s: %s",
                            method_label, n_ok, if (n_ok == 1) "" else "s",
                            paste(names(results), collapse = ", ")),
          rationale = "Applies a single shared estimation method/settings across multiple saved variable-subset presets, to compare symptom subsets or scale variants from the same sample without re-running Estimate repeatedly for each one.",
          citation_keys = method_citations
        )
      }

      if (length(errors) > 0) {
        err_txt <- paste(sprintf("'%s' — %s", names(errors), unlist(errors)), collapse = "; ")
        showNotification(
          sprintf("%d of %d networks estimated successfully. Failed: %s", n_ok, n_tot, err_txt),
          type = if (n_ok > 0) "warning" else "error", duration = NULL
        )
      } else {
        showNotification(
          sprintf("Batch complete — all %d networks estimated successfully.", n_ok),
          type = "message"
        )
      }

      # ── Optional additional analyses ────────────────────────────────────────
      extras <- input$batch_extra
      if (n_ok > 0 && length(extras) > 0) {
        nct_group_vec <- NULL
        if ("nct" %in% extras && identical(input$batch_nct_mode %||% "column", "column")) {
          gc <- input$batch_nct_group_col
          if (!is.null(gc) && nzchar(gc) && gc %in% colnames(df_source)) nct_group_vec <- df_source[[gc]]
        }
        opts <- list(
          n_boots = input$batch_nboots %||% 500, seed = input$batch_seed %||% 42, n_cores = rv$n_cores %||% 1L,
          var_manifest = rv$var_manifest,
          comm_method = input$batch_comm_method %||% "auto", comm_algo = input$batch_comm_algo %||% "walktrap",
          dag = list(method = input$batch_dag_method %||% "hc", mode = input$batch_dag_mode %||% "bootstrap",
                     nboot = input$batch_dag_nboot %||% 500, thr_mode = input$batch_dag_thr_mode %||% "auto",
                     thr = input$batch_dag_thr %||% 0.85, score = input$batch_dag_score %||% "bic-g",
                     restart = input$batch_dag_restart %||% 50, perturb = input$batch_dag_perturb %||% 100,
                     alpha = input$batch_dag_alpha %||% 0.05, npn = isTRUE(input$batch_dag_npn)),
          nct = list(mode = input$batch_nct_mode %||% "column", group_col = input$batch_nct_group_col, group_vec = nct_group_vec,
                     level_a = input$batch_nct_level_a, level_b = input$batch_nct_level_b,
                     iter = input$batch_nct_iter %||% 1000, edges = isTRUE(input$batch_nct_edges %||% TRUE),
                     cent = isTRUE(input$batch_nct_cent), cent_measures = input$batch_nct_cent_measures %||% c("strength", "expectedInfluence"),
                     padj = input$batch_nct_padj %||% "holm")
        )
        run_full_batch_analysis(results, extras, opts)
      } else {
        rv$batch_full_results <- NULL
      }
    })

    # Community detection for Bridge. Either auto-detects per preset (choice
    # of algorithm mirrors Step 7's own choices, including a lightweight
    # 25-run Louvain consensus reusing Step 7's max-overlap label alignment)
    # or, when `override_comm` is supplied, reuses an already-decided
    # community structure (e.g. Step 7's manual/theory-driven assignment)
    # instead of detecting anything at all.
    batch_compute_bridge <- function(wm, nodes, algo = "walktrap", override_comm = NULL) {
      if (!is.null(override_comm)) {
        membership <- as.integer(override_comm$membership)
        labels     <- override_comm$labels
      } else {
        g <- igraph::graph_from_adjacency_matrix(abs(wm), mode = "undirected", weighted = TRUE, diag = FALSE)
        result <- tryCatch({
          switch(algo,
            walktrap  = igraph::cluster_walktrap(g, steps = 4),
            louvain   = {
              raw_runs <- lapply(seq_len(25), function(i) igraph::cluster_louvain(g)$membership)
              ref_labels   <- raw_runs[[1]]
              aligned_runs <- lapply(raw_runs, function(run) align_labels_to_reference(run, ref_labels))
              modal <- apply(do.call(rbind, aligned_runs), 2, function(x)
                as.integer(names(sort(table(x), decreasing = TRUE)[1])))
              list(membership = modal)
            },
            leiden    = {
              if (!requireNamespace("leiden", quietly = TRUE)) stop("leiden package not installed")
              list(membership = leiden::leiden(g, resolution_parameter = 1))
            },
            spinglass = {
              if (!igraph::is.connected(g)) stop("network is not fully connected — spinglass requires connectivity")
              igraph::cluster_spinglass(g, spins = 25)
            },
            igraph::cluster_walktrap(g, steps = 4)
          )
        }, error = function(e) NULL)
        if (is.null(result)) return(NULL)

        membership <- if (is.list(result) && "membership" %in% names(result)) {
          result$membership
        } else if (inherits(result, "communities")) {
          igraph::membership(result)
        } else {
          result
        }
        membership <- as.integer(membership)
        n_comms    <- max(membership, na.rm = TRUE)
        if (is.na(n_comms) || n_comms < 2) return(NULL)   # bridge needs >= 2 communities
        labels <- paste0("Community ", seq_len(n_comms))
      }

      comm <- unname(as.character(membership))
      if (length(unique(comm)) < 2) return(NULL)
      br <- tryCatch(networktools::bridge(wm, communities = comm), error = function(e) NULL)
      if (is.null(br)) return(NULL)
      list(bridge = br, membership = membership, labels = labels)
    }

    batch_compute_predictability <- function(df, var_manifest) {
      df <- df[, sapply(df, is.numeric), drop = FALSE]
      df[] <- lapply(df, function(x) { x[!is.finite(x)] <- NA_real_; x })
      df   <- df[rowSums(!is.na(df)) > 0, , drop = FALSE]
      sd_ok <- sapply(df, function(x) { s <- sd(x, na.rm = TRUE); !is.na(s) && s > 0 })
      if (!all(sd_ok)) df <- df[, sd_ok, drop = FALSE]
      if (ncol(df) < 3) return(NULL)

      types <- if (!is.null(var_manifest)) {
        sapply(colnames(df), function(v)
          switch(var_manifest[[v]]$type %||% "continuous",
                 continuous = "g", ordinal = "g", binary = "b", categorical = "c", "g"))
      } else rep("g", ncol(df))
      levels <- sapply(seq_along(types), function(i)
        if (types[i] %in% c("b", "c")) length(unique(na.omit(df[[i]]))) else 1)

      fit <- tryCatch(mgm::mgm(data = as.matrix(df), type = types, level = levels, k = 2, verbatim = FALSE),
                       error = function(e) NULL)
      if (is.null(fit)) return(NULL)
      pred <- tryCatch(
        predict(fit, data = as.matrix(df)),
        error = function(e) tryCatch(mgm:::predict.mgm(fit, data = as.matrix(df)), error = function(e2) NULL)
      )
      if (is.null(pred)) return(NULL)

      err    <- pred$errors
      r2_col <- intersect(c("R2", "R2.1", "Accuracy", "accuracy"), colnames(err))[1]
      r2     <- if (!is.na(r2_col)) err[, r2_col] else rep(NA_real_, ncol(df))
      acc_col <- intersect(c("Accuracy", "accuracy"), colnames(err))[1]
      if (!is.na(acc_col) && all(is.na(r2))) r2 <- err[, acc_col]
      names(r2) <- colnames(df)
      r2
    }

    # Edge accuracy + case-dropping bootstraps on the kept bootnet `fit`
    # object — only possible for methods that produce a bootnet
    # estimateNetwork object (ebicglasso/pcor/cor/mgm); ising/bggm fits are
    # skipped with a per-preset note (same limitation bootnet itself has).
    batch_compute_stability <- function(fit, n_boots, n_cores) {
      acc <- tryCatch(
        bootnet::bootnet(fit, nBoots = n_boots, nCores = n_cores, type = "nonparametric",
                          statistics = c("edge", "strength", "expectedInfluence"), verbose = FALSE),
        error = function(e) NULL
      )
      stab <- tryCatch(
        bootnet::bootnet(fit, nBoots = n_boots, nCores = n_cores, type = "case",
                          statistics = c("strength", "expectedInfluence"), verbose = FALSE),
        error = function(e) NULL
      )
      cs <- if (!is.null(stab)) tryCatch(bootnet::corStability(stab, verbose = FALSE), error = function(e) NULL) else NULL
      list(accuracy = acc, case_drop = stab, cs = cs)
    }

    # ── Full analysis: options are gathered once and passed in ─────────────────
    # `opts` carries every setting so the compute code below stays free of
    # reactive reads (and can be reasoned about without a live session).
    run_full_batch_analysis <- function(results, extras, opts) {
      set.seed(opts$seed)
      presets <- names(results)
      n       <- length(presets)
      out     <- list()

      # Reuse map for Bridge: raw variable name -> community integer, built once.
      step7_map <- NULL
      if (identical(opts$comm_method, "step7") && !is.null(rv$community_membership) && !is.null(rv$node_names) &&
          length(rv$community_membership) == length(rv$node_names)) {
        step7_map <- setNames(as.integer(rv$community_membership), names(rv$node_names))
      }

      withProgress(message = "Running additional analyses…", value = 0, {
        for (i in seq_along(presets)) {
          pn  <- presets[i]
          res <- results[[pn]]
          incProgress(1 / n, message = sprintf("'%s' (%d/%d)…", pn, i, n))

          entry <- list(method = res$method)

          if ("centrality" %in% extras) {
            entry$centrality <- tryCatch(compute_batch_centrality(res$weight_matrix, unname(res$node_names)), error = function(e) NULL)
          }

          if ("bridge" %in% extras) {
            preset_vars   <- names(res$node_names)
            override_comm <- NULL
            if (identical(opts$comm_method, "step7")) {
              if (is.null(step7_map)) {
                entry$bridge_note <- sprintf("'%s': the Communities page has no community assignment yet, so auto-detection (%s) was used.", pn, opts$comm_algo)
              } else if (!all(preset_vars %in% names(step7_map))) {
                entry$bridge_note <- sprintf("'%s': the Communities assignment does not cover every variable in this preset, so auto-detection (%s) was used.", pn, opts$comm_algo)
              } else {
                mem <- unname(step7_map[preset_vars])
                if (length(unique(mem)) >= 2) {
                  override_comm <- list(membership = mem, labels = rv$community_labels)
                  entry$bridge_note <- sprintf("'%s': reused the Communities page assignment (source: %s).", pn, rv$community_source %||% "unknown")
                } else {
                  entry$bridge_note <- sprintf("'%s': the Communities assignment collapses to one community for this preset, so auto-detection (%s) was used.", pn, opts$comm_algo)
                }
              }
            }
            entry$bridge <- tryCatch(
              batch_compute_bridge(res$weight_matrix, unname(res$node_names), algo = opts$comm_algo, override_comm = override_comm),
              error = function(e) NULL
            )
          }

          if ("predictability" %in% extras) {
            entry$predictability <- tryCatch(batch_compute_predictability(res$df, opts$var_manifest), error = function(e) NULL)
            if (!is.null(entry$predictability)) {
              # show variable labels, not raw column names
              names(entry$predictability) <- relabel_nodes(names(entry$predictability), res$node_names)
            }
          }

          if ("stability" %in% extras) {
            if (res$method %in% c("ebicglasso", "pcor", "cor", "mgm")) {
              entry$stability <- tryCatch(batch_compute_stability(res$fit, opts$n_boots, opts$n_cores), error = function(e) NULL)
            } else {
              entry$stability_skipped <- sprintf(
                "Stability skipped for '%s': bootstrapping is only supported for EBICglasso, partial-correlation, correlation and MGM networks (method used: %s).",
                pn, res$method)
            }
          }

          if ("dag" %in% extras) {
            d <- opts$dag
            dag_out <- tryCatch(
              estimate_dag_core(res$df, method = d$method, npn = d$npn, seed = opts$seed, pc_alpha = d$alpha,
                                score = d$score, restart = d$restart, perturb = d$perturb, hc_mode = d$mode,
                                n_boot = d$nboot, threshold_mode = d$thr_mode, threshold = d$thr, n_cores = opts$n_cores),
              error = function(e) list(error = conditionMessage(e))
            )
            if (!is.null(dag_out$error)) entry$dag_error <- dag_out$error
            else entry$dag <- dag_out
          }

          if ("nct" %in% extras) {
            o <- opts$nct
            grp <- nct_prepare_groups(res$df, mode = o$mode, group_vec = o$group_vec,
                                      level_a = o$level_a, level_b = o$level_b, seed = opts$seed)
            if (!is.null(grp$error)) {
              entry$nct_error <- grp$error
            } else {
              nct_out <- run_nct(grp$d1, grp$d2, iterations = o$iter, test_edges = o$edges, test_centrality = o$cent,
                                 centrality = o$cent_measures, gamma = res$params$gamma %||% 0.5, p_adjust = o$padj)
              entry$nct       <- nct_out$result
              entry$nct_error <- nct_out$error
              entry$nct_meta  <- list(
                mode = if (identical(o$mode, "random")) "random split-half" else sprintf("split by '%s'", o$group_col %||% "?"),
                label1 = grp$label1, label2 = grp$label2, n1 = grp$n1, n2 = grp$n2,
                iter = o$iter, padj = o$padj, tested_edges = isTRUE(o$edges), tested_cent = isTRUE(o$cent)
              )
            }
          }

          out[[pn]] <- entry
        }
      })

      rv$batch_full_results <- out

      comm_txt <- if ("bridge" %in% extras) {
        if (identical(opts$comm_method, "step7")) "; communities reused from the Communities page" else sprintf("; communities: auto (%s)", opts$comm_algo)
      } else ""
      nct_txt <- if ("nct" %in% extras) {
        if (identical(opts$nct$mode, "random")) sprintf("; NCT: random split-half, %d permutations", opts$nct$iter)
        else sprintf("; NCT: split by '%s', %d permutations", opts$nct$group_col %||% "?", opts$nct$iter)
      } else ""
      dag_txt <- if ("dag" %in% extras) sprintf("; DAG: %s%s", opts$dag$method,
        if (identical(opts$dag$method, "hc") && identical(opts$dag$mode, "bootstrap")) sprintf(" (bootstrap-averaged, R = %d)", opts$dag$nboot) else "") else ""

      log_decision(
        rv, step = "Batch Estimation", decision = "Additional analyses run",
        choice = sprintf("Analyses [%s] run on %d preset%s (seed = %d)%s%s%s",
                          paste(extras, collapse = ", "), length(presets), if (length(presets) == 1) "" else "s",
                          opts$seed, comm_txt, nct_txt, dag_txt),
        rationale = "Extends per-preset batch estimation with the same stability, centrality, bridge, predictability, directed-graph and network-comparison procedures used for a single network, so several variable subsets can be characterised without repeating the workflow by hand.",
        citation_keys = c("epskamp_bootnet", "robinaugh_ei", "van_borkulo_nct", "briganti_bayesian_networks_tutorial")
      )

      showNotification("Additional analyses complete.", type = "message")
      invisible(out)
    }

    # ── Settings read by every figure (so screen, zip and reports match) ───────
    net_settings <- reactive(list(
      layout = input$batch_layout %||% "spring", vsize = input$batch_node_size %||% 8,
      label_cex = input$batch_label_size %||% 0.85, esize = input$batch_edge_width %||% 8,
      minimum = input$batch_min_edge %||% 0, alpha = input$batch_edge_alpha %||% 0.9,
      pos_col = input$batch_pos_col %||% "#0072B2", neg_col = input$batch_neg_col %||% "#D55E00",
      node_col = input$batch_node_col %||% "#ffffff", edge_labels = isTRUE(input$batch_edge_labels)
    ))
    ladder_style <- reactive(list(
      text = input$batch_cent_text %||% 10, point = input$batch_cent_point %||% 2, line = input$batch_cent_line %||% 0.6,
      col = input$batch_cent_col %||% "#000000", cb = isTRUE(input$batch_cent_cb)
    ))

    # Plot height scales with the number of nodes so ladder plots are never squashed.
    h_ladder <- function(n_nodes) as.integer(max(340, 24 * n_nodes + 140))

    results_nodes_for <- function(preset_name) {
      nets <- rv$batch_networks
      if (is.null(nets) || is.null(nets[[preset_name]])) return(character(0))
      nets[[preset_name]]$node_names
    }

    centrality_plot_for <- function(entry, pn) {
      st <- ladder_style()
      nodes    <- entry$centrality$Node
      measures <- intersect(input$batch_cent_measures %||% c("Strength", "ExpectedInfluence"), colnames(entry$centrality))
      if (length(measures) == 0) measures <- "Strength"
      mode_now <- input$batch_cent_mode %||% "raw"
      build_centrality_ladder(
        df_wide = entry$centrality, measures = measures,
        node_order = compute_node_order(nodes, entry$centrality, "Strength", "asc", NULL, NULL),
        mode = mode_now, mode_ei = mode_now,
        text_size = st$text, point_size = st$point, line_width = st$line, line_colour = st$col, cb_safe = st$cb
      )
    }
    bridge_plot_for <- function(entry, pn) {
      st <- ladder_style()
      build_bridge_ladder(
        br = entry$bridge$bridge,
        measures = c("bridge.strength", "bridge.expected.influence.1step"),
        nodes = unname(results_nodes_for(pn)), sort_by = "alpha", sort_dir = "asc",
        mode = input$batch_cent_mode %||% "raw", mode_ei = input$batch_cent_mode %||% "raw",
        text_size = st$text, point_size = st$point, line_width = st$line, line_colour = st$col, cb_safe = st$cb,
        community_membership = entry$bridge$membership, community_labels = entry$bridge$labels
      )
    }
    pred_plot_for <- function(entry) {
      st <- ladder_style()
      build_predictability_ladder(entry$predictability, text_size = st$text, point_size = st$point,
                                  line_width = st$line, line_colour = st$col)
    }
    dag_plot_for <- function(entry, pn) {
      d <- entry$dag
      labels <- results_nodes_for(pn)
      plot_dag(d$adj, node_labels = if (length(labels)) labels else NULL)
    }

    # ── Network grid: one panel per preset ─────────────────────────────────────
    output$batch_results_ui <- renderUI({
      nets <- rv$batch_networks
      if (is.null(nets) || length(nets) == 0) return(NULL)

      presets <- names(nets)
      n       <- length(presets)
      ncols   <- if (n <= 2) n else if (n <= 4) 2 else 3
      col_w   <- max(2, floor(12 / ncols))

      panels <- lapply(presets, function(pn) {
        res     <- nets[[pn]]
        n_edges <- sum(res$weight_matrix != 0, na.rm = TRUE) / 2
        card(
          card_header(tags$b(pn)),
          card_body(
            class = "p-2",
            plotOutput(ns(paste0("batch_plot_", make_safe_id(pn))), height = "420px"),
            div(class = "small text-muted mt-2",
                sprintf("N = %d  |  Variables = %d  |  Edges = %d", res$n, res$p, n_edges))
          )
        )
      })

      tagList(
        tags$h5("Batch results", class = "mt-4"),
        do.call(layout_columns, c(list(col_widths = rep(col_w, n)), panels))
      )
    })

    # Register (or re-register) a renderPlot for each preset's plot output
    # whenever batch_networks changes — dynamic-output pattern mirroring
    # mod_comparison.R's multi-group network grid, but one plotOutput per
    # preset (per the layout_columns grid spec) rather than one shared
    # par(mfrow=...) device.
    observe({
      nets <- rv$batch_networks
      req(length(nets) > 0)
      for (pn in names(nets)) {
        local({
          preset_name <- pn
          res <- nets[[preset_name]]
          out_id <- paste0("batch_plot_", make_safe_id(preset_name))
          output[[out_id]] <- renderPlot({
            qgraph::qgraph(
              res$weight_matrix, layout = "spring",
              labels = unname(res$node_names),
              vsize = 8, label.cex = 0.85,
              title = preset_name, mar = c(2, 2, 3, 2)
            )
          })
        })
      }
    })

    # ── Combined centrality comparison table ──────────────────────────────────
    output$batch_table_ui <- renderUI({
      req(length(rv$batch_networks) > 0)
      tagList(
        h5("Combined Centrality Comparison (Strength)", class = "mt-4"),
        div(class = "small text-muted mb-2",
            "Strength centrality for every variable across all selected presets — blank where a variable was not part of that preset's network."),
        DTOutput(ns("batch_centrality_table")),
        div(class = "mt-2",
            downloadButton(ns("dl_batch_zip"), "Download All Results (.zip)",
                           class = "btn-sm btn-outline-secondary"))
      )
    })

    output$batch_centrality_table <- renderDT({
      df <- combined_table()
      req(df)
      datatable(df, rownames = FALSE, options = list(pageLength = 30, dom = "ft"), class = "compact stripe hover")
    })

    # ── Additional-analysis results ────────────────────────────────────────────
    output$batch_full_results_ui <- renderUI({
      full <- rv$batch_full_results
      if (is.null(full) || length(full) == 0) return(NULL)
      extras <- isolate(input$batch_extra) %||% character(0)

      panels <- lapply(names(full), function(pn) {
        entry <- full[[pn]]
        safe  <- make_safe_id(pn)
        n_nodes <- length(results_nodes_for(pn))
        items <- list()
        add <- function(x) items[[length(items) + 1]] <<- x

        if (!is.null(entry$centrality)) {
          add(div(class = "mb-4", tags$b("Centrality"),
                  plotOutput(ns(paste0("bf_cent_", safe)), height = sprintf("%dpx", h_ladder(n_nodes)))))
        }

        if (!is.null(entry$bridge)) {
          add(div(class = "mb-4", tags$b("Bridge"),
                  div(class = "small text-muted",
                      entry$bridge_note %||% sprintf("%d communities.", length(entry$bridge$labels))),
                  plotOutput(ns(paste0("bf_bridge_", safe)), height = sprintf("%dpx", h_ladder(n_nodes)))))
        } else if ("bridge" %in% extras) {
          add(div(class = "small text-muted mb-3", entry$bridge_note %||% "Bridge skipped: fewer than 2 communities were found for this preset."))
        }

        if (!is.null(entry$predictability)) {
          add(div(class = "mb-4", tags$b("Predictability (R²)"),
                  plotOutput(ns(paste0("bf_pred_", safe)), height = sprintf("%dpx", h_ladder(n_nodes)))))
        }

        if (!is.null(entry$stability)) {
          cs <- entry$stability$cs
          cs_txt <- if (!is.null(cs) && length(cs) > 0) paste(sprintf("%s = %.2f", names(cs), unlist(cs)), collapse = ", ")
                    else "not available (the bootstrap may have failed)"
          add(div(class = "mb-4", tags$b("Stability"),
                  div(class = "small mb-1", paste0("CS-coefficient(s): ", cs_txt, "  (0.25 minimum, 0.50 good)")),
                  if (!is.null(entry$stability$accuracy))
                    plotOutput(ns(paste0("bf_acc_", safe)), height = sprintf("%dpx", as.integer(max(400, 12 * n_nodes^2 / 4 + 200))))))
        } else if (!is.null(entry$stability_skipped)) {
          add(div(class = "small text-muted mb-3", entry$stability_skipped))
        }

        if (!is.null(entry$dag)) {
          d <- entry$dag
          desc <- if (d$type == "pc") sprintf("PC algorithm (alpha = %s)", d$pc_alpha)
                  else if (isTRUE(d$hc_bootstrap)) sprintf("Hill-climbing, bootstrap-averaged (score = %s, R = %d)", d$score, d$n_boot)
                  else sprintf("Hill-climbing, single fit (score = %s)", d$score)
          add(div(class = "mb-4", tags$b("Directed graph (DAG)"),
                  div(class = "small text-muted", desc, sprintf(" · n = %d complete cases", d$n)),
                  plotOutput(ns(paste0("bf_dag_", safe)), height = sprintf("%dpx", as.integer(max(420, 28 * n_nodes + 220)))),
                  DTOutput(ns(paste0("bf_dag_edges_", safe)))))
        } else if (!is.null(entry$dag_error)) {
          add(div(class = "small text-muted mb-3", paste("DAG skipped:", entry$dag_error)))
        }

        if (!is.null(entry$nct)) {
          res  <- entry$nct
          meta <- entry$nct_meta
          gs_p <- tryCatch(round(res$glstrinv.pval, 3), error = function(e) NA)
          ns_p <- tryCatch(round(res$nwinv.pval, 3),   error = function(e) NA)
          grp_txt <- if (!is.null(meta) && !is.null(meta$group_labels))
            sprintf(" (%s: n=%d vs %s: n=%d)", meta$group_labels[1], meta$group_n[1], meta$group_labels[2], meta$group_n[2])
          else ""
          body_items <- c(body_items, list(div(
            class = "mb-3",
            tags$b(sprintf("NCT — %s", meta$mode %||% "split-half invariance")),
            div(class = "small",
                sprintf("Network structure invariance p = %s; Global strength invariance p = %s%s",
                        if (is.na(ns_p)) "NA" else ns_p,
                        if (is.na(gs_p)) "NA" else gs_p,
                        grp_txt))
          )))
        } else if (!is.null(entry$nct_error)) {
          body_items <- c(body_items, list(div(class = "small text-muted mb-3", paste("NCT skipped —", entry$nct_error))))
        } else if ("nct" %in% (input$batch_extra %||% character(0))) {
          body_items <- c(body_items, list(div(
            class = "small text-muted mb-3",
            "NCT skipped for this preset."
          )))
        }

        if (length(items) == 0) items <- list(div(class = "small text-muted", "No additional results for this preset."))
        accordion_panel(title = pn, do.call(tagList, items))
      })

      tagList(
        h5("Full Analysis Results", class = "mt-4"),
        do.call(accordion, c(list(id = ns("batch_full_accordion"), open = FALSE), panels)),
        div(class = "mt-2",
            downloadButton(ns("dl_batch_full_zip"), "Download Full Analysis Results (.zip)",
                           class = "btn-sm btn-outline-secondary"))
      )
    })

    # Register (or re-register) the dynamic per-preset plot outputs whenever
    # batch_full_results changes — same dynamic-output pattern as the network
    # grid above (one real plotOutput per preset/measure combination).
    observe({
      full <- rv$batch_full_results
      req(length(full) > 0)
      for (pn in names(full)) {
        local({
          preset_name <- pn
          entry       <- full[[preset_name]]
          safe        <- make_safe_id(preset_name)

          if (!is.null(entry$centrality)) {
            out_id <- paste0("bf_cent_", safe)
            output[[out_id]] <- renderPlot({
              nodes    <- entry$centrality$Node
              measures <- intersect(input$batch_cent_measures %||% c("Strength", "ExpectedInfluence"),
                                     colnames(entry$centrality))
              if (length(measures) == 0) measures <- "Strength"
              mode_now <- input$batch_cent_mode %||% "z"
              build_centrality_ladder(
                df_wide     = entry$centrality,
                measures    = measures,
                node_order  = compute_node_order(nodes, entry$centrality, "Strength", "asc", NULL, NULL),
                mode        = mode_now, mode_ei = mode_now,
                text_size = 10, point_size = 2, line_width = 0.6
              )
            })
          }

          if (!is.null(entry$bridge)) {
            out_id <- paste0("bf_bridge_", safe)
            output[[out_id]] <- renderPlot({
              br    <- entry$bridge$bridge
              nodes <- unname(results_nodes_for(preset_name))
              build_bridge_ladder(
                br = br,
                measures = c("bridge.strength", "bridge.expected.influence.1step"),
                nodes = nodes,
                sort_by = "alpha", sort_dir = "asc",
                mode = "z", mode_ei = "z",
                text_size = 10, point_size = 2, line_width = 0.6,
                community_membership = entry$bridge$membership,
                community_labels     = entry$bridge$labels
              )
            })
          }

          if (!is.null(entry$predictability)) {
            out_id <- paste0("bf_pred_", safe)
            output[[out_id]] <- renderPlot({
              build_predictability_ladder(entry$predictability, text_size = 10, point_size = 2, line_width = 0.6)
            })
          }

          if (!is.null(entry$stability) && !is.null(entry$stability$accuracy)) {
            out_id <- paste0("bf_acc_", safe)
            output[[out_id]] <- renderPlot({
              draw_ci_plot(entry$stability$accuracy, text_size = 9)
            })
          }
        })
      }
    })

    # Small lookup used only by the bridge-plot renderer above: bridge()'s
    # node ordering matches the weight matrix's column order, which is what
    # rv$batch_networks[[preset]]$node_names is keyed/ordered by.
    results_nodes_for <- function(preset_name) {
      nets <- rv$batch_networks
      if (is.null(nets) || is.null(nets[[preset_name]])) return(character(0))
      nets[[preset_name]]$node_names
    }

    # ── Download all results (.zip) ───────────────────────────────────────────
    output$dl_batch_zip <- downloadHandler(
      filename = function() plain_filename("Batch_Networks_Results", "zip"),
      content  = function(file) {
        nets <- rv$batch_networks
        req(length(nets) > 0)

        tmp_dir <- file.path(tempdir(), paste0("batch_", format(Sys.time(), "%H%M%S")))
        dir.create(tmp_dir, showWarnings = FALSE)
        files <- c()

        for (pn in names(nets)) {
          res  <- nets[[pn]]
          # `slugify(pn)` here (Title_Case, filesystem-safe) — NOT
          # make_safe_id(pn) — since this is a FILE name, not a Shiny output
          # id. The two must stay independent: renderPlot/plotOutput ids
          # elsewhere in this module still use make_safe_id() and must not
          # change, or the dynamic per-preset outputs would stop matching.
          safe <- slugify(pn)

          png_path <- file.path(tmp_dir, paste0(safe, " - Network (", dl_date(), ").png"))
          grDevices::png(png_path, width = 7, height = 7, units = "in", res = 300)
          qgraph::qgraph(
            res$weight_matrix, layout = "spring",
            labels = unname(res$node_names),
            vsize = 8, label.cex = 0.85, title = pn, mar = c(2, 2, 3, 2)
          )
          grDevices::dev.off()
          files <- c(files, png_path)

          wm_df <- as.data.frame(round(res$weight_matrix, 4))
          rownames(wm_df) <- colnames(wm_df) <- unname(res$node_names)
          wm_path <- file.path(tmp_dir, paste0(safe, " - Weight Matrix (", dl_date(), ").csv"))
          write.csv(wm_df, wm_path)
          files <- c(files, wm_path)
        }

        cen_df <- combined_table()
        if (!is.null(cen_df)) {
          cen_path <- file.path(tmp_dir, plain_filename("Combined_Centrality_Comparison", "csv"))
          write.csv(cen_df, cen_path, row.names = FALSE)
          files <- c(files, cen_path)
        }

        zip::zip(file, files = basename(files), root = tmp_dir)
        unlink(tmp_dir, recursive = TRUE)
      }
    )

    # ── Download full-analysis results (.zip) ─────────────────────────────────
    output$dl_batch_full_zip <- downloadHandler(
      filename = function() plain_filename("Batch_Full_Analysis_Results", "zip"),
      content  = function(file) {
        full <- rv$batch_full_results
        req(length(full) > 0)

        tmp_dir <- file.path(tempdir(), paste0("batch_full_", format(Sys.time(), "%H%M%S")))
        dir.create(tmp_dir, showWarnings = FALSE)
        files <- c()

        for (pn in names(full)) {
          entry <- full[[pn]]
          # slugify(), not make_safe_id() — see the identical comment in
          # dl_batch_zip above; this `safe` only ever touches file paths.
          safe  <- slugify(pn)

          if (!is.null(entry$centrality)) {
            csv_path <- file.path(tmp_dir, paste0(safe, " - Centrality (", dl_date(), ").csv"))
            write.csv(entry$centrality, csv_path, row.names = FALSE)
            files <- c(files, csv_path)

            png_path <- file.path(tmp_dir, paste0(safe, " - Centrality (", dl_date(), ").png"))
            grDevices::png(png_path, width = 7, height = 5, units = "in", res = 300)
            nodes    <- entry$centrality$Node
            measures <- intersect(input$batch_cent_measures %||% c("Strength", "ExpectedInfluence"),
                                   colnames(entry$centrality))
            if (length(measures) == 0) measures <- "Strength"
            mode_now <- input$batch_cent_mode %||% "z"
            print(build_centrality_ladder(
              df_wide    = entry$centrality,
              measures   = measures,
              node_order = compute_node_order(nodes, entry$centrality, "Strength", "asc", NULL, NULL),
              mode = mode_now, mode_ei = mode_now, text_size = 10, point_size = 2, line_width = 0.6
            ))
            grDevices::dev.off()
            files <- c(files, png_path)
          }

          if (!is.null(entry$bridge)) {
            br <- entry$bridge$bridge
            bridge_df <- data.frame(
              Node = unname(results_nodes_for(pn)),
              Community = entry$bridge$labels[entry$bridge$membership],
              stringsAsFactors = FALSE
            )
            for (slot in names(BRIDGE_SLOTS)) {
              vals <- br[[BRIDGE_SLOTS[[slot]]]]
              if (!is.null(vals) && length(vals) == nrow(bridge_df)) bridge_df[[slot]] <- as.numeric(vals)
            }
            csv_path <- file.path(tmp_dir, paste0(safe, " - Bridge (", dl_date(), ").csv"))
            write.csv(bridge_df, csv_path, row.names = FALSE)
            files <- c(files, csv_path)

            png_path <- file.path(tmp_dir, paste0(safe, " - Bridge (", dl_date(), ").png"))
            grDevices::png(png_path, width = 7, height = 5, units = "in", res = 300)
            print(build_bridge_ladder(
              br = br, measures = c("bridge.strength", "bridge.expected.influence.1step"),
              nodes = unname(results_nodes_for(pn)), sort_by = "alpha", sort_dir = "asc",
              mode = "z", mode_ei = "z", text_size = 10, point_size = 2, line_width = 0.6,
              community_membership = entry$bridge$membership, community_labels = entry$bridge$labels
            ))
            grDevices::dev.off()
            files <- c(files, png_path)
          }

          if (!is.null(entry$predictability)) {
            csv_path <- file.path(tmp_dir, paste0(safe, " - Predictability R2 (", dl_date(), ").csv"))
            write.csv(data.frame(Node = names(entry$predictability),
                                  R2 = round(entry$predictability, 4)),
                      csv_path, row.names = FALSE)
            files <- c(files, csv_path)

            png_path <- file.path(tmp_dir, paste0(safe, " - Predictability R2 (", dl_date(), ").png"))
            grDevices::png(png_path, width = 7, height = 5, units = "in", res = 300)
            print(build_predictability_ladder(entry$predictability, text_size = 10, point_size = 2, line_width = 0.6))
            grDevices::dev.off()
            files <- c(files, png_path)
          }

          if (!is.null(entry$stability)) {
            cs <- entry$stability$cs
            txt_path <- file.path(tmp_dir, paste0(safe, " - Stability Summary (", dl_date(), ").txt"))
            writeLines(c(
              paste("Preset:", pn),
              paste("CS-coefficients:",
                    if (!is.null(cs) && length(cs) > 0)
                      paste(sprintf("%s = %.3f", names(cs), unlist(cs)), collapse = "; ")
                    else "not available"),
              "(>= 0.25 acceptable, >= 0.50 good — Epskamp, Borsboom & Fried, 2018)"
            ), txt_path)
            files <- c(files, txt_path)

            if (!is.null(entry$stability$accuracy)) {
              png_path <- file.path(tmp_dir, paste0(safe, " - Edge Accuracy (", dl_date(), ").png"))
              grDevices::png(png_path, width = 7, height = 8, units = "in", res = 300)
              draw_ci_plot(entry$stability$accuracy, text_size = 9)
              grDevices::dev.off()
              files <- c(files, png_path)
            }
          }

          if (!is.null(entry$nct)) {
            res  <- entry$nct
            meta <- entry$nct_meta
            grp_line <- if (!is.null(meta) && !is.null(meta$group_labels))
              sprintf("  Groups: %s (n=%d) vs %s (n=%d)", meta$group_labels[1], meta$group_n[1], meta$group_labels[2], meta$group_n[2])
            else NULL
            txt_path <- file.path(tmp_dir, paste0(safe, " - NCT (", dl_date(), ").txt"))
            writeLines(c(
              paste("Preset:", pn),
              paste0("NCT (", meta$mode %||% "split-half", "):"),
              grp_line,
              paste("  Network structure invariance p =", tryCatch(round(res$nwinv.pval, 4), error = function(e) NA)),
              paste("  Global strength invariance p   =", tryCatch(round(res$glstrinv.pval, 4), error = function(e) NA))
            ), txt_path)
            files <- c(files, txt_path)
          } else if (!is.null(entry$nct_error)) {
            txt_path <- file.path(tmp_dir, paste0(safe, " - NCT (", dl_date(), ").txt"))
            writeLines(c(paste("Preset:", pn), paste("NCT skipped:", entry$nct_error)), txt_path)
            files <- c(files, txt_path)
          }
        }

        if (length(files) == 0) {
          placeholder <- file.path(tmp_dir, "No Results.txt")
          writeLines("No full-analysis results were available to export.", placeholder)
          files <- placeholder
        }

        zip::zip(file, files = basename(files), root = tmp_dir)
        unlink(tmp_dir, recursive = TRUE)
      }
    )

  })
}
