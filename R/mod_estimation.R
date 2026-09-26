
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
        )
  }
  )
}
