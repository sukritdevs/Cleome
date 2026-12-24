#' @include mod_powercalc.R
NULL

# Module 3 — Network Estimation

# ── UI ────────────────────────────────────────────────────────────────────────

estimationUI <- function(id) {
  ns <- NS(id)

  tagList(
    page_header("estimation"),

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

        uiOutput(ns("var_preset_ui"))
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
            ),
            uiOutput(ns("undo_estimation_ui"))
          )
        )
      )
    )
  )
}

# ── Undo last estimation (FUTURE_PLANS.md: "Undo/redo for destructive ───────
# actions ... beyond the existing stale-result warnings") ──────────────────
#
# Re-running Step 3 is genuinely destructive: run_estimation_body() clears
# rv$network_object/rv$weight_matrix immediately, before the new fit even
# starts, so a failed or unwanted re-estimation could previously not be
# recovered from except by re-running the OLD settings from scratch (and,
# for a randomly-tie-broken method or a since-changed dataset, not even
# reliably that). This is a single-level undo (one snapshot, not a full
# undo/redo history/stack) — scoped deliberately narrowly, matching how the
# item is phrased in FUTURE_PLANS.md ("beyond the existing stale-result
# warnings"), not as a general app-wide undo system (see FUTURE_PLANS.md's
# separate, still-open "background/async job queue" item for the more
# invasive app-wide changes that are out of scope here).
#
# Deliberately touches ONLY the Step-3-owned fields below, never the
# downstream results (centrality/stability/communities/bridge/etc.) —
# restoring a prior network makes those downstream results CURRENT again
# automatically, since they were computed against the exact network being
# restored; the existing rv$*_est_id vs rv$estimation_id staleness-tracking
# mechanism (see README.md's "Stale-result tracking") handles this without
# any extra code here.

#' Snapshot the Step-3-owned estimation fields, for a later
#' restore_estimation_snapshot() call. Returns NULL when there is no
#' previous estimation to snapshot (nothing has been estimated yet this
#' session) — callers should treat a NULL return as "don't overwrite any
#' existing undo snapshot," since capturing NULL-vs-NULL is a no-op either way.
capture_estimation_snapshot <- function(rv) {
  if (is.null(rv$network_object)) return(NULL)
  list(
    analysis_data     = rv$analysis_data,
    network_object    = rv$network_object,
    weight_matrix     = rv$weight_matrix,
    node_names        = rv$node_names,
    network_method    = rv$network_method,
    estimation_params = rv$estimation_params,
    estimation_id     = rv$estimation_id,
    mi_pooled_sd      = rv$mi_pooled_sd,
    mgm_edge_colors   = rv$mgm_edge_colors
  )
}

#' Restore a snapshot captured by capture_estimation_snapshot() above onto
#' `rv`, undoing the most recent re-estimation. `rv` must support `$<-`
#' with reference semantics (a real reactiveValues object in the app; an
#' environment works identically for testing purposes, which is how this
#' function's tests exercise it without needing the shiny package installed).
#' Returns invisible(FALSE) with no changes made when `snapshot` is NULL
#' (nothing to restore), invisible(TRUE) otherwise.
restore_estimation_snapshot <- function(rv, snapshot) {
  if (is.null(snapshot)) return(invisible(FALSE))
  rv$analysis_data     <- snapshot$analysis_data
  rv$network_object    <- snapshot$network_object
  rv$weight_matrix     <- snapshot$weight_matrix
  rv$node_names        <- snapshot$node_names
  rv$network_method    <- snapshot$network_method
  rv$estimation_params <- snapshot$estimation_params
  rv$estimation_id     <- snapshot$estimation_id
  rv$mi_pooled_sd       <- snapshot$mi_pooled_sd
  rv$mgm_edge_colors   <- snapshot$mgm_edge_colors
  invisible(TRUE)
}

# ── Server ────────────────────────────────────────────────────────────────────

estimationServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Variable subset (preset) selector ─────────────────────────────────────
    # Lets a single run be scoped to a saved variable preset (Step 1) instead
    # of always using every include = TRUE variable. Defaults to the full
    # included set so existing behaviour is unchanged unless a preset is
    # explicitly chosen.
    output$var_preset_ui <- renderUI({
      req(rv$var_manifest)
      choices <- c("All included variables" = "__all__", preset_choices(rv))
      card(
        class = "mt-3",
        card_header(tags$b("Variable Subset (optional)")),
        card_body(
          class = "p-2",
          selectInput(ns("var_preset"), label = "Run this estimation on:",
                      choices = choices, selected = isolate(input$var_preset) %||% "__all__"),
          div(class = "small text-muted",
              "Scopes this estimation run to a saved variable preset (from Import) ",
              "instead of all currently included variables. Does not change your Import selections.")
        )
      )
    })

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
                        sprintf("%d missing cell(s) detected. Go to Import → Strategy to apply imputation.", n_miss))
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
          plain    = "Estimates partial correlations using LASSO regularisation. Shows only connections that survive controlling for all other variables. The most widely used method in psychological network analysis. A missing edge means the data did not support one, not that the two variables are unrelated once the others are controlled (Epskamp & Fried, 2018).",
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
                   href = "https://doi.org/10.1111/bmsp.12173", target = "_blank"),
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
                         href = "https://doi.org/10.1037/met0000167",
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
                         href = "https://doi.org/10.1037/met0000167",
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
                       href = "https://doi.org/10.1111/bmsp.12173", target = "_blank"), "."),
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
                              href = "https://doi.org/10.1038/srep05918",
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
            selectInput(ns("mgm_rule"), "Edge combination rule:",
                        choices = c("AND — conservative (both nodewise regressions agree)" = "AND",
                                    "OR — liberal (either regression sufficient)"          = "OR"),
                        selected = "AND"),
            selectInput(ns("mgm_criterion"), "Regularisation selection:",
                        choices = c("EBIC (extended BIC)"       = "EBIC",
                                    "Cross-validation (10-fold)" = "CV"),
                        selected = "EBIC"),
            conditionalPanel(
              condition = "input.mgm_criterion == 'EBIC'", ns = ns,
              sliderInput(ns("mgm_tuning"), "EBIC tuning (γ):",
                          min = 0, max = 0.5, value = 0.25, step = 0.05)
            ),
            div(class = "small text-muted mb-2",
                tags$dl(
                  class = "mb-0",
                  tags$dt("Edge combination rule"),
                  tags$dd("AND (recommended) keeps an edge only if both nodewise regressions
                            agree it exists — fewer edges, lower false-positive rate. OR keeps it
                            if either does — more sensitive, more false positives."),
                  tags$dt("Regularisation selection"),
                  tags$dd("EBIC picks the LASSO penalty by extended BIC; the tuning γ (0–0.5,
                            default 0.25) trades sensitivity for sparsity, exactly as in
                            EBICglasso. CV picks it by 10-fold cross-validation instead —
                            slower, no γ to set, and not deterministic across runs.")
                )
            ),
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
                              href = "https://doi.org/10.18637/jss.v093.i08",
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
                       href = "https://doi.org/10.31234/osf.io/t2cn7",
                       target = "_blank"), ".")
          )
        )
      )
    })

    # ── Run estimation ────────────────────────────────────────────────────────
    # The whole handler body is wrapped in an outer tryCatch (below) so that
    # ANY uncaught error — not just a failure inside estimate_network_core()
    # itself, which already has its own inner tryCatch/showNotification —
    # always surfaces as a visible notification instead of aborting the
    # observer silently. Shiny's default behaviour for an uncaught error in
    # an observer is to log it to the R console and otherwise do nothing
    # visible to the user; from the browser this is indistinguishable from
    # "the button did nothing." This outer boundary turns every such failure
    # into user-visible feedback (and a console message with the real cause,
    # for diagnosis) instead of silence.
    observeEvent(input$run_estimation, {
      if (is.null(rv$data)) {
        showNotification(
          "No data found — please import a dataset in Import before estimating a network.",
          type = "error", duration = NULL
        )
        return()
      }

      tryCatch({
        run_estimation_body(input, output, session, rv, ns)
      }, error = function(e) {
        showNotification(
          paste("Unexpected error while estimating the network:", conditionMessage(e),
                "— check the R console/log for the full traceback."),
          type = "error", duration = NULL
        )
        message("[mod_estimation] run_estimation observer error: ", conditionMessage(e))
      })
    })

    # Body of the run_estimation handler, factored into its own function
    # purely so the outer tryCatch above can wrap it as a single call — the
    # logic itself is unchanged from before this safety net was added.
    run_estimation_body <- function(input, output, session, rv, ns) {
      df <- rv$data_processed %||% rv$data
      if (!is.null(rv$var_manifest)) {
        included <- names(Filter(function(v) isTRUE(v$include), rv$var_manifest))

        # If a variable preset was selected, scope this run to it (still
        # bounded by the currently included set) instead of all included vars.
        preset_sel <- input$var_preset %||% "__all__"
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
        showNotification("Need at least 3 numeric variables to estimate a network.", type = "error", duration = NULL)
        return()
      }

      # Snapshot whatever was estimated before, so a bad/unwanted
      # re-estimation can be undone (see capture_estimation_snapshot()'s
      # comment above). Only overwrite the undo snapshot if there's
      # something real to capture — an already-empty snapshot from a
      # previous undo is preserved rather than clobbered with another NULL.
      prev_snapshot <- capture_estimation_snapshot(rv)
      if (!is.null(prev_snapshot)) rv$estimation_undo_snapshot <- prev_snapshot

      rv$analysis_data  <- df
      rv$network_method <- input$method
      rv$network_object <- NULL
      rv$weight_matrix  <- NULL

      missing_arg <- if (isTRUE(rv$missing_method == "listwise")) "listwise" else "pairwise"

      withProgress(message = "Estimating network…", value = 0.1, {

        # Params list mirrors exactly what the old inline switch() read from
        # input$/rv$ for each method branch — see R/helpers/network_estimation_core.R
        # for the full per-branch mapping.
        params_list <- list(
          gamma          = input$gamma,
          cor_type_ebic  = input$cor_type_ebic,
          nlambda        = input$nlambda,
          alpha_pcor     = input$alpha_pcor,
          ising_rule     = input$ising_rule,
          missing_method = rv$missing_method,
          mgm_k          = input$mgm_k,
          mgm_rule       = input$mgm_rule,
          mgm_criterion  = input$mgm_criterion,
          mgm_tuning     = input$mgm_tuning,
          var_manifest   = rv$var_manifest,
          bggm_iter      = input$bggm_iter,
          missing_arg    = missing_arg
        )

        result <- tryCatch({
          estimate_network_core(df, input$method, params_list)
        }, error = function(e) {
          showNotification(paste("Estimation error:", e$message), type = "error", duration = NULL)
          NULL
        })

        incProgress(0.4, message = "Finalising…")

        if (!is.null(result)) {
          rv$mi_pooled_sd <- NULL

          # ── Multiple-imputation pooling (Rubin's Rule 1) ────────────────────
          # Only supported for EBICglasso: estimate one network per imputed
          # dataset with identical settings, then average edge weights across
          # them. The Dataset-1 `result` object is kept as the carrier (its
          # $data is what Step 5 Stability resamples from) — only its $graph
          # is overwritten with the pooled matrix.
          use_pooling <- isTRUE(rv$mi_pool_mode == "pooled") &&
            input$method == "ebicglasso" &&
            !is.null(rv$mice_imp_list) && length(rv$mice_imp_list) >= 2

          if (use_pooling) {
            incProgress(0.05, message = "Pooling across imputed datasets…")
            imp_list <- rv$mice_imp_list
            mats <- lapply(imp_list, function(d) {
              d <- d[, intersect(colnames(df), colnames(d)), drop = FALSE]
              tryCatch({
                net_i <- bootnet::estimateNetwork(
                  d, default = "EBICglasso", corMethod = input$cor_type_ebic,
                  tuning = input$gamma, nlambda = input$nlambda, verbose = FALSE
                )
                as.matrix(net_i$graph)
              }, error = function(e) NULL)
            })
            mats <- Filter(Negate(is.null), mats)

            if (length(mats) >= 2) {
              pooled <- Reduce("+", mats) / length(mats)
              arr    <- array(unlist(mats), dim = c(dim(mats[[1]]), length(mats)))
              dimnames(pooled) <- dimnames(mats[[1]])
              result$graph    <- pooled
              rv$mi_pooled_sd <- apply(arr, 1:2, sd)
              showNotification(
                sprintf("Pooled network estimated across %d imputed datasets (Rubin's Rule 1: mean edge weight). Stability Stability will still resample from Dataset 1.", length(mats)),
                type = "message", duration = 10
              )
            } else {
              showNotification(
                "Pooling failed — fewer than 2 imputed networks estimated successfully. Using Dataset 1 only.",
                type = "warning", duration = 10
              )
            }
          }

          rv$network_object <- result
          rv$weight_matrix  <- extract_weight_matrix(result, input$method)
          # MGM (via bootnet) exposes per-edge colours: "gray" marks an edge
          # touching a categorical variable, which has no defined sign. Stored
          # so Steps 4/6/7/8 can caption "magnitude only" for those edges.
          rv$mgm_edge_colors <- if (identical(input$method, "mgm")) result$edgeColors else NULL
          rv$node_names     <- sapply(colnames(df), function(v) {
            lbl <- if (!is.null(rv$var_manifest)) rv$var_manifest[[v]]$label %||% v else v
            if (is.null(lbl) || nchar(trimws(as.character(lbl))) == 0) v else as.character(lbl)
          })
          rv$estimation_params <- list(
            method   = input$method,
            gamma    = input$gamma %||% NA,
            cor_type = input$cor_type_ebic %||% NA,
            nlambda  = input$nlambda %||% NA,
            n        = nrow(df),
            p        = ncol(df),
            pooled   = use_pooling && !is.null(rv$mi_pooled_sd),
            alpha_pcor = if (identical(input$method, "pcor")) input$alpha_pcor %||% 0.05 else NA,
            ising_rule = if (identical(input$method, "ising")) input$ising_rule %||% "AND" else NA,
            bggm_iter  = if (identical(input$method, "bggm")) input$bggm_iter %||% 5000 else NA,
            mgm_k         = if (identical(input$method, "mgm")) input$mgm_k %||% 2 else NA,
            mgm_rule      = if (identical(input$method, "mgm")) input$mgm_rule %||% "AND" else NA,
            mgm_criterion = if (identical(input$method, "mgm")) input$mgm_criterion %||% "EBIC" else NA,
            mgm_tuning    = if (identical(input$method, "mgm")) input$mgm_tuning %||% 0.25 else NA
          )
          # Increment estimation_id so downstream modules can detect stale results
          rv$estimation_id <- (rv$estimation_id %||% 0L) + 1L

          method_label <- switch(input$method,
            ebicglasso = sprintf("EBICglasso (gamma=%s, correlation=%s)",
                                  input$gamma %||% "?", input$cor_type_ebic %||% "?"),
            pcor       = sprintf("Unregularised partial correlation (threshold=%s)", input$alpha_pcor %||% "?"),
            ising      = sprintf("Ising model (IsingFit, %s rule)", input$ising_rule %||% "AND"),
            mgm        = sprintf("Mixed graphical model (mgm via bootnet, k=%s, %s rule, %s%s)",
                                  input$mgm_k %||% "?", input$mgm_rule %||% "AND",
                                  input$mgm_criterion %||% "EBIC",
                                  if (identical(input$mgm_criterion %||% "EBIC", "EBIC"))
                                    sprintf(" gamma=%s", input$mgm_tuning %||% 0.25) else ""),
            cor        = "Correlation network (unregularised, exploratory)",
            bggm       = sprintf("Bayesian GGM (BGGM, iter=%s)", input$bggm_iter %||% "?"),
            input$method
          )
          method_citations <- switch(input$method,
            ebicglasso = c("friedman_glasso", "foygel_ebic", "epskamp_tutorial", "epskamp_bootnet"),
            pcor       = c("williams_rast"),
            ising      = c("van_borkulo_ising"),
            mgm        = c("haslbeck_mgm"),
            cor        = character(0),
            bggm       = c("williams_bggm"),
            character(0)
          )
          log_decision(
            rv, step = "Network Estimation", decision = "Estimation method",
            choice = paste0(method_label, if (use_pooling && !is.null(rv$mi_pooled_sd)) " — pooled across imputed datasets (Rubin's Rule 1)" else ""),
            rationale = "Method chosen based on variable measurement level and missing-data strategy from Import.",
            citation_keys = method_citations,
            warning = if (input$method == "ebicglasso")
              "EBICglasso can produce false positives at low N and shrinks edge weight magnitudes; bootstrap stability analysis is recommended before interpretation."
            else NULL
          )

          showNotification("Network estimated successfully!", type = "message")
        }
      })
    }

    # ── Estimation status ─────────────────────────────────────────────────────
    output$estimation_status <- renderUI({
      if (is.null(rv$network_object)) {
        div(class = "alert alert-secondary mb-0",
            bsicons::bs_icon("hourglass"), " Network not yet estimated.")
      } else {
        p  <- rv$estimation_params
        wm <- rv$weight_matrix
        n_edges <- if (!is.null(wm)) sum(wm != 0, na.rm = TRUE) / 2 else "?"
        tagList(
          div(
            class = "alert alert-success mb-0",
            bsicons::bs_icon("check-circle"), tags$b(" Network estimated"),
            tags$br(),
            tags$small(
              "Method: ", p$method, " | N = ", p$n, " | p = ", p$p,
              " | Edges: ", n_edges,
              if (isTRUE(p$pooled)) tags$span(class = "badge bg-info ms-1", "Pooled (Rubin's Rule 1)")
            )
          )
        )
      }
    })

    # ── Undo last estimation ───────────────────────────────────────────────────
    output$undo_estimation_ui <- renderUI({
      req(rv$estimation_undo_snapshot)
      snap <- rv$estimation_undo_snapshot
      p    <- snap$estimation_params %||% list()
      div(
        class = "mt-2 d-flex align-items-center gap-2 flex-wrap",
        actionButton(ns("undo_estimation"), "Undo Last Estimation",
                     class = "btn-outline-secondary btn-sm", icon = icon("rotate-left")),
        tags$span(
          class = "small text-muted",
          "Restores the previous network (",
          p$method %||% "unknown method",
          if (!is.null(p$n)) paste0(", N = ", p$n) else "",
          ")."
        )
      )
    })

    observeEvent(input$undo_estimation, {
      snap <- rv$estimation_undo_snapshot
      req(snap)
      restore_estimation_snapshot(rv, snap)
      rv$estimation_undo_snapshot <- NULL  # single-level undo — consumed on use
      log_decision(
        rv, step = "Estimate",
        decision = "Undo last estimation",
        choice = sprintf("Reverted to previous network (%s, N = %s, p = %s)",
                          snap$estimation_params$method %||% "unknown",
                          snap$estimation_params$n %||% "?",
                          snap$estimation_params$p %||% "?"),
        rationale = "User-initiated undo of the most recent re-estimation."
      )
      showNotification("Reverted to the previous network estimation.", type = "message", duration = 5)
    })

  })
}

# ── Helpers ───────────────────────────────────────────────────────────────────

extract_weight_matrix <- function(result, method) {
  tryCatch({
    switch(method,
      ebicglasso = as.matrix(result$graph),
      pcor       = as.matrix(result$graph),
      cor        = as.matrix(result$graph),
      ising      = {
        if (!is.null(result$weiadj)) as.matrix(result$weiadj)
        else if (!is.null(result$graph)) as.matrix(result$graph)
        else matrix(0)
      },
      mgm = {
        # MGM now comes back as a bootnetResult whose $graph is already a
        # signed, symmetric weight matrix (sign defined for Gaussian–Gaussian
        # and 0/1 binary edges; categorical edges stay positive magnitude).
        # Fall back to the old raw-mgm path only for a stale pre-refactor
        # object loaded from a saved project.
        if (!is.null(result$graph)) {
          m <- as.matrix(result$graph)
          # bootnet's mgm graph can come back without dimnames — attach the
          # variable labels so downstream qgraph/centrality calls stay named.
          if (is.null(dimnames(m)) && !is.null(result$labels) &&
              length(result$labels) == nrow(m)) {
            dimnames(m) <- list(result$labels, result$labels)
          }
          m
        } else {
          wadj <- result$pairwise$wadj
          (wadj + t(wadj)) / 2
        }
      },
      bggm = {
        if (!requireNamespace("BGGM", quietly = TRUE)) {
          showNotification(
            "Bayesian GGM requires the 'BGGM' package, which is not installed.",
            type = "error", duration = NULL
          )
          return(matrix(0))
        }
        sel <- BGGM::select(result)
        as.matrix(sel$pcor_mat_zero)
      },
      matrix(0)
    )
  }, error = function(e) matrix(0))
}

method_card <- function(title, plain, when_yes, when_no, refs, debate = NULL) {
  ref_links <- lapply(seq_along(refs), function(i) {
    r <- refs[[i]]
    tagList(
      tags$a(r[1], href = r[2], target = "_blank"),
      if (i < length(refs)) tags$span("; ")
    )
  })
  div(
    class = "p-3 border rounded bg-light",
    tags$h6(tags$b(title)),
    tags$p(class = "small text-secondary mb-2", plain),
    div(class = "small mb-1",
      tags$span(class = "badge bg-success me-1", "Use when"), when_yes),
    div(class = "small mb-2",
      tags$span(class = "badge bg-danger me-1", "Avoid when"), when_no),
    if (!is.null(debate))
      div(class = "alert alert-warning py-2 px-2 mb-2 small",
          tags$i(class = "bi bi-flag-fill me-1"),
          tags$b("Active debate: "), debate),
    div(class = "small text-muted",
      tags$b("References: "),
      do.call(tagList, ref_links)
    )
  )
}

