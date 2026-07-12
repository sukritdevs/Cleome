# Module 3 — Network Estimation

# ── UI ────────────────────────────────────────────────────────────────────────

estimationUI <- function(id) {
  ns <- NS(id)

  tagList(
    h4("Step 3 — Estimate Your Network", class = "mb-3"),

    layout_columns(
      col_widths = c(4, 8),

      # ── Left column: method ────────────────────────────────────────────────
      tagList(

        # Method selector
        card(
          card_header(tags$b("Estimation Method")),
          card_body(
            class = "p-2",
            radioButtons(
              ns("method"),
              label = NULL,
              choices = c(
                "EBICglasso (GGM — recommended)"     = "ebicglasso",
                "Unregularized Partial Correlations"  = "pcor",
                "Ising Model (binary data)"            = "ising",
                "Mixed Graphical Model"                = "mgm",
                "Correlation Network (exploratory)"    = "cor",
                "Bayesian GGM (expert)"                = "bggm"
              ),
              selected = "ebicglasso"
            )
          )
        )
      ),

      # ── Right column: method info + params + run ───────────────────────────
      tagList(
        uiOutput(ns("data_source_banner")),
        uiOutput(ns("method_suggestion")),
        uiOutput(ns("method_description")),
        uiOutput(ns("method_params")),
        card(
          class = "mt-3",
          card_body(
            class = "p-3",
            layout_columns(
              col_widths = c(5, 7),
              actionButton(ns("run_estimation"), "Estimate Network",
                           class = "btn-primary btn-lg w-100",
                           icon  = icon("play-circle")),
              uiOutput(ns("estimation_status"))
            )
          )
        )
      )
    )
  )
}

# ── Server ────────────────────────────────────────────────────────────────────

estimationServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Data source banner ────────────────────────────────────────────────────
    output$data_source_banner <- renderUI({
      req(rv$data)
      method <- rv$missing_method %||% "none"
      is_imputed <- !is.null(rv$data_processed) &&
                    !identical(rv$data_processed, rv$data) &&
                    method %in% c("mice_pmm", "mice_cart", "missforest", "mean")

      if (is_imputed) {
        label <- switch(method,
          mice_pmm   = sprintf("mice PMM (%d datasets)", rv$mice_m %||% 1),
          mice_cart  = sprintf("mice CART (%d datasets)", rv$mice_m %||% 1),
          missforest = "missForest (single imputed dataset)",
          mean       = "Mean substitution",
          method
        )
        is_mice_method <- method %in% c("mice_pmm", "mice_cart")
        pooled_selected <- is_mice_method && isTRUE(rv$mi_pool_mode == "pooled")

        tagList(
          div(
            class = "alert alert-success d-flex align-items-center gap-2 py-2 mb-2",
            style = "font-size:0.87rem;",
            bsicons::bs_icon("check-circle-fill"),
            div(
              tags$b("Imputed data active: "), label,
              tags$span(class = "text-muted ms-2",
                        if (pooled_selected)
                          sprintf("· Pooled mode selected — will estimate on all %d datasets and average edge weights (EBICglasso only).", rv$mice_m %||% 1)
                        else
                          "· Network will be estimated on Dataset 1.")
            )
          ),
          if (pooled_selected && input$method != "ebicglasso")
            div(class = "alert alert-warning py-2 mb-3", style = "font-size:0.85rem;",
                bsicons::bs_icon("exclamation-triangle-fill"),
                " Pooled mode is only implemented for EBICglasso. This method will fall back to Dataset 1.")
        )
      } else {
        n_miss <- sum(is.na(rv$data))
        if (n_miss > 0) {
          div(
            class = "alert alert-warning d-flex align-items-center gap-2 py-2 mb-3",
            style = "font-size:0.87rem;",
            bsicons::bs_icon("exclamation-triangle-fill"),
            div(
              tags$b("Using original data with missing values."),
              tags$span(class = "ms-2 text-muted",
                        sprintf("%d missing cell(s) detected. Go to Step 1 → Strategy to apply imputation.", n_miss))
            )
          )
        } else {
          div(
            class = "alert alert-success d-flex align-items-center gap-2 py-2 mb-3",
            style = "font-size:0.87rem;",
            bsicons::bs_icon("check-circle-fill"),
            "No missing data — original dataset will be used."
          )
        }
      }
    })

    # ── Method auto-suggestion based on variable types ────────────────────
    # Empirical basis: matching estimator to data type reduces estimation errors
    # (Haslbeck & Waldorp, 2020 — MGM for mixed; van Borkulo et al., 2014 — Ising for binary).
    output$method_suggestion <- renderUI({
      req(rv$var_manifest)
      types <- sapply(rv$var_manifest, function(v) v$type %||% "continuous")
      all_binary  <- all(types %in% c("binary"))
      has_binary  <- any(types == "binary")
      has_cat     <- any(types == "categorical")
      has_mixed   <- has_binary || has_cat || length(unique(types)) > 1

      suggestion <- if (all_binary) {
        list(
          cls = "alert-info",
          icon = "lightbulb-fill",
          msg = "All variables appear binary (0/1). ",
          rec = "Ising Model",
          val = "ising"
        )
      } else if (has_mixed) {
        list(
          cls = "alert-info",
          icon = "lightbulb-fill",
          msg = "Mixed variable types detected. ",
          rec = "Mixed Graphical Model",
          val = "mgm"
        )
      } else {
        list(
          cls = "alert-success",
          icon = "check-circle-fill",
          msg = "Continuous/ordinal data detected. ",
          rec = "EBICglasso",
          val = "ebicglasso"
        )
      }

      div(
        class = paste("alert d-flex align-items-center gap-2 py-2 mb-2", suggestion$cls),
        style = "font-size:0.86rem;",
        bsicons::bs_icon(suggestion$icon, class = "flex-shrink-0"),
        div(
          tags$b("Suggestion: "), suggestion$msg,
          tags$a(
            class   = "alert-link",
            href    = "#",
            onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority:'event'}); return false;",
                              ns("method"), suggestion$val),
            paste0(suggestion$rec, " is recommended.")
          )
        )
      )
    })

    # ── Method description ─────────────────────────────────────────────────
    output$method_description <- renderUI({
      switch(input$method,
        ebicglasso = method_card(
          title    = "EBICglasso — Gaussian Graphical Model",
          plain    = "Estimates partial correlations using LASSO regularisation. Shows only connections that survive controlling for all other variables. The most widely used method in psychological network analysis.",
          when_yes = "Continuous or ordinal Likert data; N ≥ 100",
          when_no  = "Binary items (use Ising); mixed types (use MGM); N < 50",
          refs     = list(REFS$friedman_glasso, REFS$foygel_ebic, REFS$epskamp_tutorial),
          debate   = tagList(
            "EBICglasso can produce false positives at low N and regularisation shrinks edge weights.
             Bootstrap stability analysis is essential. (",
            tags$a("Williams et al., 2019",
                   href = "https://doi.org/10.1080/00273171.2019.1575716", target = "_blank"),
            "; ",
            tags$a("Williams & Rast, 2020",
                   href = "https://doi.org/10.1111/bmsp.12186", target = "_blank"),
            ")"
          )
        ),
        pcor = method_card(
          title    = "Unregularized Partial Correlations",
          plain    = "Estimates all partial correlations, then prunes non-significant edges. More accurate edge weights at large N but produces dense, unreliable networks at small N.",
          when_yes = "N > 500; when edge weight accuracy matters most",
          when_no  = "Small samples — produces very dense, unreliable networks",
          refs     = list(REFS$williams_rast)
        ),
        ising = method_card(
          title    = "Ising Model",
          plain    = "Designed for binary (0/1) data such as symptom-present/absent checklists.",
          when_yes = "All variables binary (0/1 only)",
          when_no  = "Continuous or ordinal data",
          refs     = list(REFS$van_borkulo_ising)
        ),
        mgm = method_card(
          title    = "Mixed Graphical Model",
          plain    = "Handles mixtures of continuous, binary, count, and categorical variables in one network.",
          when_yes = "Real-world clinical datasets with mixed measurement levels",
          when_no  = "All-continuous data (EBICglasso is better validated)",
          refs     = list(REFS$haslbeck_mgm)
        ),
        cor = method_card(
          title    = "Correlation Network",
          plain    = "Shows raw correlations as edges. NOT a partial correlation network — edges can be present due to shared third variables.",
          when_yes = "Initial exploration only",
          when_no  = "Any inference or publication — use EBICglasso instead",
          refs     = list(REFS$epskamp_tutorial)
        ),
        bggm = method_card(
          title    = "Bayesian GGM",
          plain    = "Uses Bayesian inference to estimate posterior probability of each edge. Best for confirmatory analyses or replication.",
          when_yes = "Confirmatory analyses; replication studies",
          when_no  = "Pure exploration with no prior hypotheses",
          refs     = list(REFS$williams_bggm)
        )
      )
    })

    # ── Method-specific parameters ─────────────────────────────────────────
    output$method_params <- renderUI({
      switch(input$method,
        ebicglasso = card(
          class = "mt-3",
          card_header(tags$b("EBICglasso Parameters")),
          card_body(
            layout_columns(
              col_widths = c(6, 6),
              div(
                sliderInput(ns("gamma"), "EBIC gamma (γ):",
                            min = 0, max = 0.5, value = 0.5, step = 0.05),
                div(class = "small text-muted",
                  tags$b("γ controls sparsity (range: 0–0.5). "),
                  tags$b("γ = 0.5 is the standard"), " in psychological network research — ",
                  tags$a("Foygel & Drton (2010)",
                         href = "https://proceedings.neurips.cc/paper/2010/hash/072b030ba126b2f4b2374f342be9ed44-Abstract.html",
                         target = "_blank"),
                  " showed this value optimises false-positive control. ",
                  tags$a("Epskamp & Fried (2018)",
                         href = "https://doi.org/10.1080/00273171.2018.1454823",
                         target = "_blank"),
                  " and the majority of published psychological network studies use γ = 0.5. ",
                  "Lower γ (e.g., 0.25) yields more edges but higher false-positive risk. γ = 0 reduces to BIC selection."
                )
              ),
              div(
                selectInput(ns("cor_type_ebic"), "Correlation type:",
                            choices = c(
                              "Auto — recommended (polychoric/pearson by variable type)" = "cor_auto",
                              "Pearson (continuous only)"                                = "cor",
                              "Spearman (robust to non-normality)"                      = "spearman"
                            ),
                            selected = "cor_auto"),
                numericInput(ns("nlambda"), "Lambda steps (nlambda):", value = 100, min = 50, max = 200, step = 10),
                div(class = "small text-muted",
                  tags$b("nlambda"), " = number of regularization path steps (the grid of λ values searched).
                   100 is the field standard — ",
                  tags$a("Epskamp & Fried (2018)",
                         href = "https://doi.org/10.1080/00273171.2018.1454823",
                         target = "_blank"),
                  " use 100 in all examples. Values 50–200 produce identical selected models in practice;
                   increasing beyond 100 rarely changes results but slows computation."
                )
              )
            )
          )
        ),

        pcor = card(
          class = "mt-3",
          card_header(tags$b("Partial Correlation Parameters")),
          card_body(
            style = "overflow: visible;",
            numericInput(ns("alpha_pcor"), "Alpha threshold (α):", value = 0.05,
                         min = 0.001, max = 0.10, step = 0.005),
            div(class = "small text-muted mb-3",
                "Edges with p > α are set to zero. The standard α = 0.05 is recommended.
                 At large N (> 1000), even trivially small partial correlations become
                 significant — consider α = 0.01 or a stricter threshold. See ",
                tags$a("Williams & Rast (2020)",
                       href = "https://doi.org/10.1111/bmsp.12186", target = "_blank"), "."),
            selectInput(ns("fdr_method"), "Multiple comparison correction:",
                        choices = c("Holm (recommended)" = "holm",
                                    "Benjamini-Hochberg (FDR)" = "BH",
                                    "None (uncorrected)"   = "none")),
            div(class = "small text-muted",
                tags$dl(
                  class = "mb-0",
                  tags$dt("Holm"),
                  tags$dd("A step-down procedure that controls the familywise error rate (FWER) —
                            the probability of making ", tags$em("any"), " false positive. More
                            conservative than BH. Recommended for most network analyses. Equivalent
                            to Bonferroni but uniformly more powerful. Reference: Holm (1979),
                            Scandinavian Journal of Statistics, 6(2), 65–70."),
                  tags$dt("Benjamini-Hochberg (FDR)"),
                  tags$dd("Controls the False Discovery Rate — the expected proportion of false
                            positives among edges retained, rather than any single false positive.
                            More liberal than Holm; retains more edges in exploratory work. Standard
                            in genomics/neuroimaging contexts. ",
                            tags$a("Benjamini & Hochberg (1995)",
                                   href = "https://doi.org/10.1111/j.2517-6161.1995.tb02031.x",
                                   target = "_blank"), "."),
                  tags$dt("None"),
                  tags$dd("No correction applied. Highly likely to produce false-positive edges
                            when p (variables) is large. Not recommended for publication.")
                )
            )
          )
        ),

        ising = card(
          class = "mt-3",
          card_header(tags$b("Ising Model Parameters")),
          card_body(
            radioButtons(ns("ising_rule"), "Edge inclusion rule:",
                         choices = c(
                           "AND rule — conservative (both regressions must agree)" = "AND",
                           "OR rule — liberal (either regression sufficient)"      = "OR"
                         ),
                         selected = "AND"),
            div(class = "small text-muted mt-1",
                tags$dl(
                  class = "mb-0",
                  tags$dt("AND rule (recommended)"),
                  tags$dd("An edge between nodes i and j is included only if ", tags$em("both"),
                           " nodewise logistic regressions (i predicting j, and j predicting i)
                            agree that the connection exists. More conservative — fewer edges,
                            lower false positive rate. The default in most published binary
                            network analyses."),
                  tags$dt("OR rule"),
                  tags$dd("An edge is included if ", tags$em("either"), " regression is significant.
                            More liberal — more edges, higher sensitivity but also higher false
                            positive rate. May be preferable in very small samples where power
                            is limited.")
                ),
                tags$p(class = "mt-1 mb-0",
                       "Introduced by ",
                       tags$a("van Borkulo et al. (2014)",
                              href = "https://doi.org/10.1371/journal.pone.0112375",
                              target = "_blank"),
                       ". AND rule is the standard choice in comorbidity research.")
            )
          )
        ),

        mgm = card(
          class = "mt-3",
          card_header(tags$b("MGM Parameters")),
          card_body(
            numericInput(ns("mgm_k"), "Interaction order (k):", value = 2, min = 2, max = 3),
            div(class = "small text-muted",
                tags$dl(
                  class = "mb-0",
                  tags$dt("k = 2 (pairwise — recommended)"),
                  tags$dd("Estimates only pairwise interactions between variables. This is the
                            standard choice and is what most network papers report. Equivalent to
                            a mixed generalisation of a GGM."),
                  tags$dt("k = 3 (three-way interactions)"),
                  tags$dd("Adds three-variable interaction terms (e.g., depression × anxiety × sleep).
                            Substantially increases computation time and model complexity. Only
                            use with N > 500 and a specific theoretical reason to expect
                            higher-order interactions.")
                ),
                tags$p(class = "mt-1 mb-0",
                       "See ",
                       tags$a("Haslbeck & Waldorp (2015/2020)",
                              href = "https://doi.org/10.3758/s13428-015-0594-5",
                              target = "_blank"),
                       " for the full MGM framework.")
            )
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
            style = "overflow: visible;",
            selectInput(ns("bggm_type"), "Analysis type:",
                        choices = c("Exploratory" = "explore", "Confirmatory" = "confirm")),
            div(class = "small text-muted mb-3",
                tags$dl(
                  class = "mb-0",
                  tags$dt("Exploratory"),
                  tags$dd("Estimates posterior inclusion probabilities for each edge.
                            Edges with Bayes factor > 3 in favour of inclusion are retained.
                            Best for data-driven analyses where no prior hypotheses exist."),
                  tags$dt("Confirmatory"),
                  tags$dd("Tests specific hypotheses about network structure (e.g.,
                            'edge A–B > edge C–D'). Requires pre-specified hypotheses.
                            Produces formal Bayes factors for hypothesis comparison.")
                )
            ),
            numericInput(ns("bggm_iter"), "Posterior samples:", value = 5000,
                         min = 1000, max = 50000),
            div(class = "small text-muted",
                "5000 samples is the default. Increase to 10000–25000 for final
                 publication analyses. More samples = more stable posteriors but
                 longer computation. ",
                tags$a("Williams et al. (2020)",
                       href = "https://doi.org/10.1177/2515245920930289",
                       target = "_blank"), ".")
          )
        )
      )
    })

    # ── Run estimation ────────────────────────────────────────────────────────
    observeEvent(input$run_estimation, {
      req(rv$data)

      df <- rv$data_processed %||% rv$data
      if (!is.null(rv$var_manifest)) {
        included <- names(Filter(function(v) isTRUE(v$include), rv$var_manifest))
        df <- df[, intersect(included, colnames(df)), drop = FALSE]
      }
      df <- df[, sapply(df, is.numeric), drop = FALSE]
      if (ncol(df) < 3) {
        showNotification("Need at least 3 numeric variables to estimate a network.", type = "error", duration = NULL)
        return()
      }

      rv$analysis_data  <- df
      rv$network_method <- input$method
      rv$network_object <- NULL
      rv$weight_matrix  <- NULL

      missing_arg <- if (isTRUE(rv$missing_method == "listwise")) "listwise" else "pairwise"

      withProgress(message = "Estimating network…", value = 0.1, {

        result <- tryCatch({
          switch(input$method,

            ebicglasso = {
              incProgress(0.4, message = "Running EBICglasso…")
              bootnet::estimateNetwork(
                df,
                default   = "EBICglasso",
                corMethod = input$cor_type_ebic,
                tuning    = input$gamma,
                nlambda   = input$nlambda,
                missing   = missing_arg
              )
            },

            pcor = {
              incProgress(0.4, message = "Running partial correlations…")
              bootnet::estimateNetwork(
                df,
                default   = "pcor",
                threshold = input$alpha_pcor,
                missing   = missing_arg
              )
            },

            ising = {
              incProgress(0.4, message = "Running Ising model…")
              # IsingFit cannot handle NAs — require complete data
              if (any(is.na(df))) {
                if (isTRUE(rv$missing_method == "mice_pmm") ||
                    isTRUE(rv$missing_method == "mice_cart") ||
                    isTRUE(rv$missing_method == "missforest") ||
                    isTRUE(rv$missing_method == "mean")) {
                  # data_processed should already be complete — use it (already assigned to df above)
                } else {
                  showNotification(
                    "Ising model requires complete data. Applying listwise deletion automatically. Apply mice or missForest in Step 1 for less data loss.",
                    type = "warning", duration = 8
                  )
                  df <- df[complete.cases(df), , drop = FALSE]
                }
              }
              mat <- as.matrix(df)
              mode(mat) <- "integer"
              fit <- IsingFit::IsingFit(mat, AND = (input$ising_rule == "AND"),
                                        plot = FALSE, progressbar = FALSE)
              fit
            },

            mgm = {
              incProgress(0.4, message = "Running MGM…")
              # mgm rejects Inf/-Inf — convert to NA (mgm handles NA via pairwise deletion)
              for (col in colnames(df)) {
                df[[col]] <- ifelse(is.infinite(df[[col]]), NA_real_, df[[col]])
              }
              types <- if (!is.null(rv$var_manifest)) {
                sapply(colnames(df), function(v) {
                  t <- rv$var_manifest[[v]]$type
                  switch(t %||% "continuous", continuous="g", ordinal="g", binary="b", categorical="c", "g")
                })
              } else rep("g", ncol(df))
              levels <- sapply(colnames(df), function(v) {
                if (types[v] %in% c("b", "c")) length(unique(na.omit(df[[v]]))) else 1
              })
              mgm::mgm(data = as.matrix(df), type = types, level = levels,
                       k = input$mgm_k, verbatim = FALSE)
            },

            cor = {
              incProgress(0.4, message = "Computing correlations…")
              bootnet::estimateNetwork(df, default = "cor", corMethod = "cor")
            },

            bggm = {
              incProgress(0.4, message = "Running Bayesian GGM…")
              BGGM::explore(df, iter = input$bggm_iter)
            }
          )
        }, error = function(e) {
          showNotification(paste("Estimation error:", e$message), type = "error", duration = NULL)
          NULL
        })

        incProgress(0.4, message = "Finalising…")
      }
      )
    }
    )
  }
  )
}
