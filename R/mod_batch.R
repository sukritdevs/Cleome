#' @include mod_dag.R
NULL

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
                  condition = sprintf("input['%s'] && input['%s'].includes('centrality')", ns("batch_extra"), ns("batch_extra")),
                  tags$hr(),
                  tags$b("Centrality options", class = "small"),
                  checkboxGroupInput(
                    ns("batch_cent_measures"), "Measures to plot:",
                    choices = BATCH_CENTRALITY_MEASURES,
                    selected = c("Strength", "ExpectedInfluence")
                  ),
                  radioButtons(ns("batch_cent_mode"), "Scaling:",
                               choices = c("Raw" = "raw", "Standardised (z)" = "z", "Both" = "both"),
                               selected = "raw", inline = TRUE)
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
                    colourpicker::colourInput(ns("batch_node_col"), "Node colour:", value = "#ffffff")
                  ),
                  tagList(
                    sliderInput(ns("batch_edge_width"), "Maximum edge width:", 1, 20, 8, 1),
                    sliderInput(ns("batch_edge_alpha"), "Edge transparency (1 = solid):", 0.1, 1, 0.9, 0.05),
                    sliderInput(ns("batch_min_edge"), "Hide edges lighter than:", 0, 0.3, 0, 0.01),
                    layout_columns(
                      col_widths = c(6, 6),
                      colourpicker::colourInput(ns("batch_pos_col"), "Positive edges:", value = "#0072B2"),
                      colourpicker::colourInput(ns("batch_neg_col"), "Negative edges:", value = "#D55E00")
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
                  colourpicker::colourInput(ns("batch_cent_col"), "Line colour:", value = "#000000"),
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

      selected_presets <- input$batch_presets
      if (length(selected_presets) < 2) {
        showNotification("Select at least 2 presets to run a batch.", type = "error", duration = NULL)
        return()
      }

      method      <- input$batch_method
      missing_arg <- if (isTRUE(rv$missing_method == "listwise")) "listwise" else "pairwise"

      results <- list()
      errors  <- list()
      n       <- length(selected_presets)

      rv$batch_networks <- results
      record_analysis(rv, "batch", list(
        presets = names(results), method = method, extras = input$batch_extra,
        preset_vars = lapply(results, function(r) names(r$node_names))))

      n_ok  <- length(results)
      n_tot <- length(selected_presets)

      # ── Optional additional analyses ────────────────────────────────────────
      extras <- input$batch_extra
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

      showNotification("Additional analyses complete.", type = "message")
      invisible(out)
    ladder_style <- reactive(list(
      text = input$batch_cent_text %||% 10, point = input$batch_cent_point %||% 2, line = input$batch_cent_line %||% 0.6,
      col = input$batch_cent_col %||% "#000000", cb = isTRUE(input$batch_cent_cb)
    ))

    # Plot height scales with the number of nodes so ladder plots are never squashed.
    h_ladder <- function(n_nodes) as.integer(max(340, 24 * n_nodes + 140))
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
        safe  <- make_safe_id(pn)
        n_nodes <- length(results_nodes_for(pn))
        items <- list()
        add <- function(x) items[[length(items) + 1]] <<- x

        if (!is.null(entry$centrality)) {
          add(div(class = "mb-4", tags$b("Centrality"),
                  plotOutput(ns(paste0("bf_cent_", safe)), height = sprintf("%dpx", h_ladder(n_nodes)))))
        }

        if (!is.null(entry$predictability)) {
          add(div(class = "mb-4", tags$b("Predictability (R²)"),
                  plotOutput(ns(paste0("bf_pred_", safe)), height = sprintf("%dpx", h_ladder(n_nodes)))))
        }

        if (length(items) == 0) items <- list(div(class = "small text-muted", "No additional results for this preset."))
        accordion_panel(title = pn, do.call(tagList, items))
    }
    )
  }
  )
}
