
# ── Server ────────────────────────────────────────────────────────────────────

batchServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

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
                )
        )
      )
    }
    )
  }
  )
}
