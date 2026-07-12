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
  }
  )
}
