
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
    }
    )
  }
  )
}
