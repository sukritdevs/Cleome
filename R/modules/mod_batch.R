# Module — Batch Networks
#
# Estimates one network per selected variable preset (Step 1), all using a
# single shared estimation method + settings, so a researcher can compare
# several symptom subsets or scale variants from the same sample side by
# side without re-picking variables and re-running Step 3 by hand each time.
#
# Results are written to rv$batch_networks (a named list, one entry per
# successfully-estimated preset) and deliberately do NOT touch
# rv$network_object / rv$weight_matrix — the fields Steps 4-9's
# single-network pipeline reads from — so this step is a parallel/
# alternative analysis, not a replacement for Step 3.

# ── UI ────────────────────────────────────────────────────────────────────────

batchUI <- function(id) {
  ns <- NS(id)

  tagList(
    h4("Batch Networks — Estimate Multiple Presets at Once", class = "mb-3"),

    div(class = "small text-muted mb-2",
        "Estimates one network per saved variable preset (Step 1) using a single shared method and ",
        "settings, so you can compare symptom subsets or scale variants side by side without ",
        "re-running Step 3 for each one — it does not replace or overwrite your Step 3 network."),

    uiOutput(ns("batch_body"))
  )
}

# ── Server ────────────────────────────────────────────────────────────────────

batchServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    make_safe_id <- function(x) gsub("[^A-Za-z0-9]", "_", x)

    # Populate the NCT grouping-column picker from whatever data is loaded —
    # deliberately NOT restricted to the network/included variables, since a
    # real grouping split (gender, site, condition) is very often a
    # demographic column that was never meant to be a network node.
    observe({
      df_src <- rv$data_processed %||% rv$data
      req(df_src)
      cand <- names(df_src)[sapply(df_src, function(x) {
        nu <- length(unique(stats::na.omit(x)))
        nu >= 2 && nu <= 10
      })]
      updateSelectInput(session, "batch_nct_group_col",
                         choices = cand, selected = if (length(cand) > 0) cand[1] else character(0))
    })

    # ── Gate + main body ──────────────────────────────────────────────────────
    # Gate on rv$data (set immediately on upload) as well as rv$data_processed
    # (only set once a missing-data strategy is explicitly applied in Step 1)
    # — same fallback the run_batch observer below uses, so this doesn't
    # incorrectly block users who haven't run a missing-data step yet.
    output$batch_body <- renderUI({
      if (is.null(rv$data) && is.null(rv$data_processed)) {
        return(div(class = "alert alert-info",
                    bsicons::bs_icon("info-circle"),
                    " Please import data in Step 1 before running batch estimation."))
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
                   href = "#", "Step 1 — Import",
                   onclick = sprintf(
                     "Shiny.setInputValue('pn_navigate_to', 'import', {priority:'event'}); return false;"
                   )
                 ),
                 " and save a few variable presets (e.g. 'Anxiety items', 'Depression items', 'Full scale') first.")
        ))
      }

      tagList(
        layout_columns(
          col_widths = c(4, 8),

          # ── Left column: presets + method ───────────────────────────────────
          tagList(
            card(
              card_header(tags$b("1. Select Presets (2 or more)")),
              card_body(
                class = "p-2",
                pickerInput(
                  ns("batch_presets"), label = NULL,
                  choices = preset_choices(rv), multiple = TRUE,
                  options = list(`live-search` = TRUE, `actions-box` = TRUE)
                ),
                div(class = "small text-muted",
                    "Each selected preset is estimated as its own network, using the same method and settings on the right.")
              )
            ),
            card(
              class = "mt-3",
              card_header(tags$b("2. Estimation Method")),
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
              "This one method/settings choice is applied to every preset selected. If your presets mix very different variable types or sample sizes, consider running them separately in Step 3 instead."
            ),
            card(
              class = "mt-3",
              card_header(tags$b("3. Full Analysis (optional)")),
              card_body(
                class = "p-2",
                checkboxGroupInput(
                  ns("batch_extra"), label = NULL,
                  choices = c(
                    "Centrality"                                 = "centrality",
                    "Bridge (automatic community detection)"     = "bridge",
                    "Predictability (R²)"                        = "predictability",
                    "Stability (edge accuracy + case-dropping)"  = "stability",
                    "NCT — invariance / group-comparison test"   = "nct"
                  )
                ),
                conditionalPanel(
                  condition = sprintf(
                    "input['%s'] && (input['%s'].includes('stability') || input['%s'].includes('nct'))",
                    ns("batch_extra"), ns("batch_extra"), ns("batch_extra")
                  ),
                  layout_columns(
                    col_widths = c(6, 6),
                    numericInput(ns("batch_nboots"), "Bootstraps:", value = 500, min = 100, max = 2000, step = 100),
                    numericInput(ns("batch_seed"), "Random seed:", value = 42, min = 1, step = 1)
                  )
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
                  condition = sprintf("input['%s'] && input['%s'].includes('bridge')",
                                       ns("batch_extra"), ns("batch_extra")),
                  tags$hr(),
                  tags$b("Bridge / community options", class = "small"),
                  radioButtons(
                    ns("batch_comm_method"), "Community assignment:",
                    choices = c("Auto-detect per preset" = "auto",
                                "Reuse Step 7 community assignment" = "step7"),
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
                      "\"Reuse Step 7\" applies whatever community structure is currently set in Step 7 — ",
                      "manual/theory-driven (e.g. a priori symptom clusters) or algorithmic — to every preset, ",
                      "matched by variable name. A preset falls back to auto-detection (with a note) if Step 7 ",
                      "hasn't been run yet or doesn't cover all of that preset's variables.")
                ),

                # ── NCT options ────────────────────────────────────────────────
                conditionalPanel(
                  condition = sprintf("input['%s'] && input['%s'].includes('nct')",
                                       ns("batch_extra"), ns("batch_extra")),
                  tags$hr(),
                  tags$b("NCT options", class = "small"),
                  radioButtons(
                    ns("batch_nct_mode"), "Grouping:",
                    choices = c("Random 50/50 split (per-preset robustness check)" = "random",
                                "Split by a data column (e.g. gender, site, condition)" = "column"),
                    selected = "random"
                  ),
                  conditionalPanel(
                    condition = sprintf("input['%s'] == 'column'", ns("batch_nct_mode")),
                    selectInput(ns("batch_nct_group_col"), "Grouping column:", choices = NULL),
                    div(class = "small text-muted",
                        "Only columns with 2–10 distinct values are listed. The column doesn't need to be one of ",
                        "the network variables — e.g. a demographic column like gender or site works, and NCT will ",
                        "compare each preset's network structure between the two most common levels of that column.")
                  )
                ),

                div(class = "small text-muted mt-2",
                    "Runs the selected extra analyses for every successfully-estimated preset above, on top of network estimation. This can take several minutes for many presets or high bootstrap counts.")
              )
            )
          ),

          # ── Right column: params + run ───────────────────────────────────────
          tagList(
            uiOutput(ns("batch_method_params")),
            card(
              class = "mt-3",
              card_body(
                class = "p-3",
                actionButton(ns("run_batch"), "Run All",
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
                "Same γ / correlation-type / nlambda semantics as Step 3 — see Step 3 for the full rationale.")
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
    }
    )
  }
  )
}
