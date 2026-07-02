# Module 11 — Reporting & Export
# Methods paragraph, figure exports, APA tables, R script, reproducibility bundle

reportingUI <- function(id) {
  ns <- NS(id)
  tagList(
    h4("Step 11 — Reporting & Export", class = "mb-3"),
    uiOutput(ns("reporting_content"))
  )
}

reportingServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$reporting_content <- renderUI({
      navset_card_tab(

        # ── Methods paragraph ─────────────────────────────────────────────────
        nav_panel(
          "Methods Paragraph",
          icon = bsicons::bs_icon("file-text"),
          uiOutput(ns("methods_text_ui")),
          div(
            class = "mt-2",
            downloadButton(ns("dl_methods_txt"), "Download .txt",
                           class = "btn-sm btn-outline-secondary")
          )
        ),

        # ── R replication script ──────────────────────────────────────────────
        nav_panel(
          "R Replication Script",
          icon = bsicons::bs_icon("code-slash"),
          div(
            class = "alert alert-success",
            icon("check-circle"),
            " Downloading this script lets you reproduce all analyses in R without
             using this platform. Share it with reviewers to verify your results."
          ),
          verbatimTextOutput(ns("r_script_preview")),
          downloadButton(ns("dl_r_script"), "Download R Script (.R)",
                         class = "btn-primary")
        ),

        # ── Export tables ─────────────────────────────────────────────────────
        nav_panel(
          "Export Tables",
          icon = bsicons::bs_icon("table"),

          h6("Available Tables"),
          layout_columns(
            col_widths = c(6, 6),

            card(
              card_header("Edge Weight Matrix"),
              card_body(
                uiOutput(ns("weight_matrix_preview")),
                div(
                  class = "d-flex gap-2 mt-2",
                  downloadButton(ns("dl_wm_csv"),  "CSV",   class = "btn-sm btn-outline-secondary"),
                  downloadButton(ns("dl_wm_xlsx"), "Excel", class = "btn-sm btn-outline-secondary")
                )
              )
            ),

            card(
              card_header("Centrality Indices"),
              card_body(
                uiOutput(ns("centrality_preview")),
                div(
                  class = "d-flex gap-2 mt-2",
                  downloadButton(ns("dl_cen_csv"),   "CSV",   class = "btn-sm btn-outline-secondary"),
                  downloadButton(ns("dl_cen_xlsx"),  "Excel", class = "btn-sm btn-outline-secondary"),
                  downloadButton(ns("dl_cen_latex"), "LaTeX", class = "btn-sm btn-outline-secondary")
                )
              )
            )
          ),

          if (!is.null(rv$boot_accuracy)) {
            card(
              card_header("Bootstrap CI Table (Edges)"),
              card_body(
                downloadButton(ns("dl_boot_csv"), "Download Bootstrap CIs (.csv)",
                               class = "btn-sm btn-outline-secondary")
              )
            )
          }
        ),

        # ── Full report ───────────────────────────────────────────────────────
        nav_panel(
          "Full Analysis Report",
          icon = bsicons::bs_icon("file-earmark-pdf"),
          div(
            class = "alert alert-info",
            icon("info-circle"),
            " The full report compiles your methods paragraph, all tables, and
             stability results into a single PDF document."
          ),
          checkboxGroupInput(
            ns("report_sections"),
            "Include in report:",
            choices = c(
              "Methods paragraph"         = "methods",
              "Network summary statistics" = "summary",
              "Centrality table"          = "centrality",
              "Bootstrap stability"       = "stability",
              "Community membership"      = "communities",
              "Bridge centrality"         = "bridge"
            ),
            selected = c("methods", "summary", "centrality", "stability")
          ),
          downloadButton(ns("dl_full_report"), "Generate Full Report (HTML)",
                         class = "btn-primary", icon = icon("file-code"))
        ),

        # ── Download all results as ZIP ───────────────────────────────────────
        nav_panel(
          "Download All (.zip)",
          icon = bsicons::bs_icon("file-zip"),
          div(
            class = "alert alert-info",
            bsicons::bs_icon("info-circle"),
            " Packages every available result file into a single ZIP — useful before sharing or archiving."
          ),
          uiOutput(ns("all_zip_summary")),
          downloadButton(ns("dl_all_zip"), "Download All Results (.zip)",
                         class = "btn-primary mt-2", icon = icon("download"))
        ),

        # ── Reproducibility bundle ────────────────────────────────────────────
        nav_panel(
          "Reproducibility Bundle",
          icon = bsicons::bs_icon("archive"),
          div(
            class = "alert alert-warning",
            icon("exclamation-triangle"),
            tags$b(" Data privacy notice: "),
            "The reproducibility bundle may include your raw data. Ensure you
             have the right to share it before distributing."
          ),
          checkboxGroupInput(
            ns("bundle_contents"),
            "Bundle contents:",
            choices = c(
              "R replication script"      = "rscript",
              "Session/analysis file (.rds)" = "session",
              "Exported figures (PNG/SVG)"   = "figures",
              "Software version manifest"    = "versions"
            ),
            selected = c("rscript", "session", "versions")
          ),
          checkboxInput(ns("include_data"), "Include raw data (check privacy first)", FALSE),
          downloadButton(ns("dl_bundle"), "Download Reproducibility Bundle (.zip)",
                         class = "btn-primary", icon = icon("download"))
        )
      )
    })

    # ── Methods paragraph ─────────────────────────────────────────────────────
    # Plain-text version (for download)
    methods_text_plain <- reactive({
      p      <- rv$estimation_params %||% list()
      method <- p$method %||% "EBICglasso"
      n      <- p$n %||% "?"
      pvar   <- p$p %||% "?"
      gamma  <- p$gamma %||% 0.5
      r_ver  <- paste(R.version$major, R.version$minor, sep = ".")
      qg_ver <- tryCatch(as.character(packageVersion("qgraph")), error = function(e) "?")
      bn_ver <- tryCatch(as.character(packageVersion("bootnet")), error = function(e) "?")

      est_sent <- switch(method,
        ebicglasso = paste0(
          "Networks were estimated using the Extended Bayesian Information Criterion graphical LASSO ",
          "(EBICglasso; Friedman et al., 2008; Foygel & Drton, 2010) with EBIC hyperparameter ",
          "γ = ", gamma, ", the value recommended by Epskamp and Fried (2018) for psychological network ",
          "analysis. EBICglasso applies L₁ regularisation to partial correlations, enforcing sparsity ",
          "by shrinking weak connections to exactly zero, thus retaining only edges that survive ",
          "penalisation when all other variables are controlled for."
        ),
        pcor = paste0(
          "Networks were estimated as unregularized partial correlation networks. Non-significant ",
          "edges were pruned using Holm-corrected p-values (Holm, 1979), controlling the family-wise ",
          "error rate across all tested edges (Williams & Rast, 2020)."
        ),
        ising = paste0(
          "Networks were estimated using the Ising model (van Borkulo et al., 2014) via nodewise ",
          "logistic regression with LASSO regularisation (IsingFit), appropriate for binary ",
          "symptom-present/absent data. The AND rule was applied such that an edge was retained ",
          "only when both nodewise regressions agreed on its presence."
        ),
        mgm = paste0(
          "Networks were estimated using a mixed graphical model (Haslbeck & Waldorp, 2020) to ",
          "accommodate variables of mixed measurement levels within a unified framework."
        ),
        bggm = paste0(
          "Networks were estimated using a Bayesian Gaussian Graphical Model (Williams et al., 2020) ",
          "implemented in the BGGM package, yielding posterior inclusion probabilities for each edge."
        ),
        "Psychological network analysis was conducted."
      )

      boot_sent <- if (!is.null(rv$boot_accuracy)) {
        "Edge weight accuracy was assessed using non-parametric case bootstrapping (B = 1,000) and centrality stability was evaluated using case-dropping subset bootstrapping (Epskamp et al., 2018). The case-stability (CS) coefficient was computed to indicate the proportion of data that can be removed while maintaining a Spearman rank-order correlation of ≥ 0.70 with the full-sample centrality order."
      } else ""

      pkg_sent <- paste0(
        "All analyses were conducted in R (v", r_ver, "; R Core Team, 2024) using the ",
        "qgraph (v", qg_ver, "; Epskamp et al., 2012) and bootnet (v", bn_ver, "; Epskamp et al., 2018) ",
        "packages, implemented via the PsychoNet Studio platform."
      )

      refs <- paste(
        "\nREFERENCES",
        "Epskamp, S., Borsboom, D., & Fried, E. I. (2018). Estimating psychological networks and their accuracy: A tutorial paper. Behavior Research Methods, 50(1), 195-212. https://doi.org/10.3758/s13428-017-0862-1",
        "Epskamp, S., Cramer, A. O. J., Waldorp, L. J., Schmittmann, V. D., & Borsboom, D. (2012). qgraph: Network visualizations of relationships in psychometric data. Journal of Statistical Software, 48(4), 1-18. https://doi.org/10.18637/jss.v048.i04",
        "Epskamp, S., & Fried, E. I. (2018). A tutorial on regularized partial correlation networks. Psychological Methods, 23(4), 617-634. https://doi.org/10.1080/00273171.2018.1454823",
        "Foygel, R., & Drton, M. (2010). Extended Bayesian information criteria for Gaussian graphical models. Advances in Neural Information Processing Systems, 23. https://proceedings.neurips.cc/paper/2010/hash/072b030ba126b2f4b2374f342be9ed44-Abstract.html",
        "Friedman, J., Hastie, T., & Tibshirani, R. (2008). Sparse inverse covariance estimation with the graphical lasso. Biostatistics, 9(3), 432-441. https://doi.org/10.1093/biostatistics/kxm045",
        sep = "\n"
      )

      paste0(
        "Psychological network analysis was employed to examine the structure of associations among ",
        pvar, " variables (N = ", n, "). ", est_sent, " ",
        boot_sent, if (nchar(boot_sent) > 0) " " else "",
        pkg_sent,
        refs
      )
    })

    # HTML version (for display in app, with hyperlinked citations)
    output$methods_text_ui <- renderUI({
      p      <- rv$estimation_params %||% list()
      method <- p$method %||% "EBICglasso"
      n      <- p$n %||% "?"
      pvar   <- p$p %||% "?"
      gamma  <- p$gamma %||% 0.5
      r_ver  <- paste(R.version$major, R.version$minor, sep = ".")
      qg_ver <- tryCatch(as.character(packageVersion("qgraph")), error = function(e) "?")
      bn_ver <- tryCatch(as.character(packageVersion("bootnet")), error = function(e) "?")

      ref <- function(txt, url) tags$a(txt, href = url, target = "_blank")

    # ── R replication script ──────────────────────────────────────────────────
    r_script <- reactive({
      p      <- rv$estimation_params %||% list()
      method <- p$method %||% "EBICglasso"
      gamma  <- p$gamma %||% 0.5
      n_boot <- 1000

      # Resolve actual variable names and labels
      raw_vars  <- if (!is.null(rv$weight_matrix)) colnames(rv$weight_matrix) else character(0)
      node_lbls <- if (!is.null(rv$node_names) && length(rv$node_names) == length(raw_vars))
        rv$node_names else raw_vars
    })

    output$r_script_preview <- renderText({
      r_script()
    })

    output$dl_r_script <- downloadHandler(
      filename = function() paste0("network_analysis_replication_", Sys.Date(), ".R"),
      content  = function(file) writeLines(r_script(), file)
    )
    }
    )
  }
  )
}
