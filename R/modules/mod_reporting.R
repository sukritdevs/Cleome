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
                  class = "d-flex gap-2 mt-2 flex-wrap",
                  downloadButton(ns("dl_wm_csv"),   "CSV",   class = "btn-sm btn-outline-secondary"),
                  downloadButton(ns("dl_wm_xlsx"),  "Excel", class = "btn-sm btn-outline-secondary"),
                  downloadButton(ns("dl_wm_latex"), "LaTeX", class = "btn-sm btn-outline-secondary")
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

          if (!is.null(rv$bridge_result)) {
            card(
              class = "mt-3",
              card_header("Bridge Centrality"),
              card_body(
                div(class = "small text-muted mb-2", "Bridge centrality indices, ready for export."),
                div(
                  class = "d-flex gap-2 mt-2",
                  downloadButton(ns("dl_bridge_latex"), "LaTeX", class = "btn-sm btn-outline-secondary")
                )
              )
            )
          },

          if (!is.null(rv$boot_accuracy)) {
            card(
              class = "mt-3",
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
          icon = bsicons::bs_icon("file-earmark-code"),
          div(
            class = "alert alert-info",
            icon("info-circle"),
            " This report compiles your methods paragraph, all tables, and
             stability results into a single self-contained HTML document
             (viewable in any browser). It does not require any extra software
             to open. For a Word (.docx) document formatted with APA-style
             tables — suitable for pasting into a manuscript — use the ",
            tags$b("Download APA-Ready Word Report"), " button below instead."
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
          div(
            class = "d-flex gap-2 flex-wrap",
            downloadButton(ns("dl_full_report"), "Generate Full Report (HTML)",
                           class = "btn-outline-primary", icon = icon("file-code")),
            if (requireNamespace("officer", quietly = TRUE)) {
              downloadButton(ns("dl_apa_docx"), "Download APA-Ready Word Report (.docx)",
                             class = "btn-primary", icon = icon("file-word"))
            } else {
              div(class = "alert alert-warning small mb-0 py-2 px-3",
                  icon("exclamation-triangle"),
                  " Word export unavailable — the ", tags$code("officer"),
                  " package is not installed.")
            }
          )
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
    # Plain-text version (for download). Logic lives in the top-level
    # methods_paragraph_text()/methods_estimation_sentence() functions above
    # (also reused by R/helpers/apa_export.R's Word export) so it isn't
    # duplicated between this reactive and the .docx builder.
    methods_text_plain <- reactive({
      methods_paragraph_text(rv)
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

      est_html <- switch(method,
        ebicglasso = tagList(
          "Networks were estimated using the Extended Bayesian Information Criterion graphical LASSO (EBICglasso; ",
          ref("Friedman et al., 2008", "https://doi.org/10.1093/biostatistics/kxm045"), "; ",
          ref("Foygel & Drton, 2010", "https://proceedings.neurips.cc/paper/2010/hash/072b030ba126b2f4b2374f342be9ed44-Abstract.html"),
          paste0(") with EBIC hyperparameter γ = ", gamma, ", the value recommended by "),
          ref("Epskamp and Fried (2018)", "https://doi.org/10.1080/00273171.2018.1454823"),
          " for psychological network analysis. EBICglasso applies L₁ regularisation to partial correlations, ",
          "enforcing sparsity by shrinking weak connections to exactly zero, thus retaining only edges that survive ",
          "penalisation when all other variables are controlled for."
        ),
        pcor = tagList(
          "Networks were estimated as unregularized partial correlation networks. Non-significant edges were pruned using Holm-corrected p-values (",
          ref("Holm, 1979", "https://doi.org/10.2307/4615733"), "), controlling the family-wise error rate across all tested edges (",
          ref("Williams & Rast, 2020", "https://doi.org/10.1111/bmsp.12186"), ")."
        ),
        ising = tagList(
          "Networks were estimated using the Ising model (",
          ref("van Borkulo et al., 2014", "https://doi.org/10.1371/journal.pone.0112375"),
          ") via nodewise logistic regression with LASSO regularisation (IsingFit), appropriate for binary symptom-present/absent data. The AND rule was applied such that an edge was retained only when both nodewise regressions agreed on its presence."
        ),
        mgm = tagList(
          "Networks were estimated using a mixed graphical model (",
          ref("Haslbeck & Waldorp, 2020", "https://doi.org/10.3758/s13428-015-0594-5"),
          ") to accommodate variables of mixed measurement levels within a unified framework."
        ),
        bggm = tagList(
          "Networks were estimated using a Bayesian Gaussian Graphical Model (",
          ref("Williams et al., 2020", "https://doi.org/10.1177/2515245920930289"),
          ") implemented in the BGGM package, yielding posterior inclusion probabilities for each edge."
        ),
        tags$span("Psychological network analysis was conducted.")
      )

      boot_html <- if (!is.null(rv$boot_accuracy)) {
        tagList(
          "Edge weight accuracy was assessed via non-parametric case bootstrapping (B = 1,000) and centrality stability via case-dropping subset bootstrapping (",
          ref("Epskamp et al., 2018", "https://doi.org/10.3758/s13428-017-0862-1"),
          "). The case-stability (CS) coefficient was computed to indicate the proportion of data removable while maintaining a Spearman correlation of ≥ 0.70 with the full-sample centrality order."
        )
      } else NULL

      pkg_html <- tagList(
        "All analyses were conducted in R (v", r_ver, "; R Core Team, 2024) using the ",
        ref(paste0("qgraph (v", qg_ver, "; Epskamp et al., 2012)"),
            "https://doi.org/10.18637/jss.v048.i04"),
        " and ",
        ref(paste0("bootnet (v", bn_ver, "; Epskamp et al., 2018)"),
            "https://doi.org/10.3758/s13428-017-0862-1"),
        " packages, implemented via the PsychoNet Studio platform."
      )

      refs_list <- tags$ul(
        tags$li(ref("Epskamp et al. (2018) — bootnet", "https://doi.org/10.3758/s13428-017-0862-1")),
        tags$li(ref("Epskamp et al. (2012) — qgraph", "https://doi.org/10.18637/jss.v048.i04")),
        tags$li(ref("Epskamp & Fried (2018) — EBICglasso tutorial", "https://doi.org/10.1080/00273171.2018.1454823")),
        tags$li(ref("Foygel & Drton (2010) — Extended BIC for GGMs", "https://proceedings.neurips.cc/paper/2010/hash/072b030ba126b2f4b2374f342be9ed44-Abstract.html")),
        tags$li(ref("Friedman et al. (2008) — graphical LASSO", "https://doi.org/10.1093/biostatistics/kxm045"))
      )

      tagList(
        div(
          class = "card border-0 bg-light p-3 mb-2",
          div(
            class = "d-flex justify-content-between align-items-start mb-2",
            tags$b("Draft Methods Paragraph — edit before submission:"),
            copy_button("pn-methods-prose-text", "methods text", "Copy")
          ),
          div(
            id    = "pn-methods-prose-text",
            class = "methods-prose",
            tags$p(
              paste0("Psychological network analysis was employed to examine the structure of associations among ",
                     pvar, " variables (N = ", n, "). "),
              est_html
            ),
            if (!is.null(boot_html)) tags$p(boot_html),
            tags$p(pkg_html)
          )
        ),
        card(
          class = "mt-3",
          card_header(tags$b("References")),
          card_body(refs_list)
        ),
        div(
          class = "alert alert-warning small mt-2",
          icon("exclamation-triangle"),
          " Machine-generated draft. Verify all package versions, confirm parameter values, and add your own theoretical framing before submission."
        )
      )
    })

    output$dl_methods_txt <- downloadHandler(
      filename = function() paste0("methods_paragraph_", Sys.Date(), ".txt"),
      content  = function(file) writeLines(methods_text_plain(), file)
    )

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

      # Build var selection block
      if (length(raw_vars) > 0) {
        vars_str  <- paste0('"', raw_vars, '"', collapse = ", ")
        label_comments <- paste(
          mapply(function(v, l) sprintf('  # %s = "%s"', v, l), raw_vars, node_lbls),
          collapse = "\n"
        )
        var_block <- paste0(
          "vars <- c(", vars_str, ")\n",
          "# Variable labels used in analysis:\n",
          label_comments, "\n",
          "df <- data[, vars]\n",
          "colnames(df) <- c(", paste0('"', node_lbls, '"', collapse = ", "), ")  # apply labels\n"
        )
      } else {
        var_block <- '# vars <- c("var1", "var2", ...)  # No network estimated yet\n# df <- data[, vars]\n'
      }

      # Build method-specific estimation chunk
      estimation_chunk <- switch(method,
        ebicglasso = paste0(
          'network <- bootnet::estimateNetwork(df,\n',
          '                default   = "EBICglasso",\n',
          '                corMethod = "cor_auto",\n',
          '                tuning    = ', gamma, ',\n',
          '                nlambda   = ', p$nlambda %||% 100, ',\n',
          '                missing   = "pairwise")\n',
          'qgraph::qgraph(network$graph, layout = "spring", labels = colnames(df))'
        ),
        pcor = paste0(
          'network <- bootnet::estimateNetwork(df, default = "pcor", threshold = "sig")\n',
          'qgraph::qgraph(network$graph, layout = "spring", labels = colnames(df))'
        ),
        ising = paste0(
          'fit <- IsingFit::IsingFit(as.matrix(df), AND = TRUE, plot = FALSE)\n',
          'qgraph::qgraph(fit$weiadj, layout = "spring", labels = colnames(df))'
        ),
        paste0(
          'network <- bootnet::estimateNetwork(df, default = "EBICglasso", tuning = 0.5)\n',
          'qgraph::qgraph(network$graph, layout = "spring", labels = colnames(df))'
        )
      )

      paste0(
        "# NetworkAutomationTool — R Replication Script\n",
        "# Generated: ", Sys.Date(), "\n",
        "# Analysis: ", method, " network | N = ", p$n %||% "?",
        " | p = ", p$p %||% "?", " variables\n\n",
        "# --- 1. Install & load packages ---\n",
        'required_packages <- c("qgraph", "bootnet", "NetworkComparisonTest",\n',
        '                       "IsingFit", "mgm", "EGAnet", "networktools",\n',
        '                       "corrplot", "ggplot2", "igraph")\n',
        "install_if_missing <- function(pkg) if (!requireNamespace(pkg, quietly=TRUE)) install.packages(pkg)\n",
        "invisible(lapply(required_packages, install_if_missing))\n",
        "lapply(required_packages, library, character.only = TRUE)\n\n",
        "# --- 2. Load your data ---\n",
        '# Replace with your actual file path:\n',
        '# data <- rio::import("your_data_file.csv")\n\n',
        "# --- 3. Select variables ---\n",
        var_block, "\n",
        "# --- 4. Estimate network ---\n",
        estimation_chunk, "\n\n",
        "# --- 5. Centrality ---\n",
        'qgraph::centralityPlot(network, include = c("Strength", "ExpectedInfluence"))\n\n',
        "# --- 6. Bootstrap accuracy (edge CIs) ---\n",
        "boot_acc <- bootnet::bootnet(network, nBoots = ", n_boot, ', type = "nonparametric",\n',
        '                             statistics = c("edge", "strength", "expectedInfluence"))\n',
        'plot(boot_acc, labels = TRUE, order = "sample")\n\n',
        "# --- 7. Case-dropping bootstrap (centrality stability) ---\n",
        "boot_stab <- bootnet::bootnet(network, nBoots = ", n_boot, ', type = "case",\n',
        '                              statistics = c("strength", "expectedInfluence"))\n',
        'plot(boot_stab, statistics = c("strength", "expectedInfluence"))\n',
        "bootnet::corStability(boot_stab)\n\n",
        "# --- 8. Community detection ---\n",
        "g     <- igraph::graph_from_adjacency_matrix(abs(network$graph),\n",
        '          mode = "undirected", weighted = TRUE, diag = FALSE)\n',
        "comms  <- igraph::cluster_walktrap(g)\n",
        "groups <- igraph::membership(comms)\n",
        'qgraph::qgraph(network$graph, layout = "spring",\n',
        "               groups = as.factor(groups), labels = colnames(df))\n\n",
        "# --- 9. Session info ---\n",
        "sessionInfo()\n"
      )
    })

    output$r_script_preview <- renderText({
      r_script()
    })

    output$dl_r_script <- downloadHandler(
      filename = function() paste0("network_analysis_replication_", Sys.Date(), ".R"),
      content  = function(file) writeLines(r_script(), file)
    )

    # ── Table exports ─────────────────────────────────────────────────────────
    output$weight_matrix_preview <- renderUI({
      req(rv$weight_matrix)
      wm <- round(rv$weight_matrix, 3)
      n  <- ncol(wm)
      div(class = "small text-muted",
          paste0(n, " × ", n, " weight matrix ready for export."))
    })

    output$dl_wm_csv <- downloadHandler(
      filename = function() table_filename(rv, "weight_matrix", "Weight_Matrix", "csv"),
      content  = function(file) {
        req(rv$weight_matrix)
        wm <- as.data.frame(round(rv$weight_matrix, 4))
        rownames(wm) <- colnames(wm) <- rv$node_names %||% colnames(wm)
        write.csv(wm, file)
      }
    )
    output$dl_wm_xlsx <- downloadHandler(
      filename = function() table_filename(rv, "weight_matrix", "Weight_Matrix", "xlsx"),
      content  = function(file) {
        req(rv$weight_matrix)
        wm <- as.data.frame(round(rv$weight_matrix, 4))
        rownames(wm) <- colnames(wm) <- rv$node_names %||% colnames(wm)
        openxlsx::write.xlsx(cbind(Node = rownames(wm), wm), file)
      }
    )
    output$dl_wm_latex <- downloadHandler(
      filename = function() table_filename(rv, "weight_matrix", "Weight_Matrix", "tex"),
      content  = function(file) {
        req(rv$weight_matrix)
        wm <- as.data.frame(round(rv$weight_matrix, 3))
        rownames(wm) <- colnames(wm) <- rv$node_names %||% colnames(wm)
        tbl <- knitr::kable(cbind(Node = rownames(wm), wm), format = "latex", booktabs = TRUE,
                             row.names = FALSE)
        writeLines(as.character(tbl), file)
      }
    )

    output$centrality_preview <- renderUI({
      req(rv$centrality_df)
      div(class = "small text-muted",
          paste0(nrow(rv$centrality_df), " nodes × ",
                 ncol(rv$centrality_df) - 1, " centrality measures ready."))
    })

    output$dl_cen_csv <- downloadHandler(
      filename = function() paste0("centrality_", Sys.Date(), ".csv"),
      content  = function(file) {
        req(rv$centrality_df)
        write.csv(round(rv$centrality_df, 4), file, row.names = FALSE)
      }
    )
    output$dl_cen_xlsx <- downloadHandler(
      filename = function() paste0("centrality_", Sys.Date(), ".xlsx"),
      content  = function(file) {
        req(rv$centrality_df)
        openxlsx::write.xlsx(round(rv$centrality_df, 4), file)
      }
    )
    output$dl_cen_latex <- downloadHandler(
      filename = function() paste0("centrality_", Sys.Date(), ".tex"),
      content  = function(file) {
        req(rv$centrality_df)
        tbl <- knitr::kable(round(rv$centrality_df, 3), format = "latex", booktabs = TRUE)
        writeLines(as.character(tbl), file)
      }
    )
    output$dl_boot_csv <- downloadHandler(
      filename = function() table_filename(rv, "edge_accuracy", "Edge_Accuracy_CI", "csv"),
      content  = function(file) {
        req(rv$boot_accuracy)
        write.csv(summary(rv$boot_accuracy), file, row.names = FALSE)
      }
    )
    output$dl_bridge_latex <- downloadHandler(
      filename = function() table_filename(rv, "bridge", "Bridge_Centrality", "tex"),
      content  = function(file) {
        req(rv$bridge_result)
        br_df <- build_bridge_apa_df(rv$bridge_result, rv$node_names)
        req(br_df)
        tbl <- knitr::kable(br_df, format = "latex", booktabs = TRUE, row.names = FALSE)
        writeLines(as.character(tbl), file)
      }
    )

    # ── APA-ready Word (.docx) export (R/helpers/apa_export.R) ───────────────
    output$dl_apa_docx <- downloadHandler(
      filename = function() plain_filename("APA_Network_Analysis_Report", "docx"),
      content  = function(file) {
        if (!requireNamespace("officer", quietly = TRUE)) {
          showNotification(
            "The 'officer' package is required to generate the Word report and is not installed.",
            type = "error", duration = NULL
          )
          writeLines("The 'officer' package is required to generate this report but is not installed.", file)
          return(invisible(NULL))
        }
        # build_apa_report_docx() previously had no error handling at all in
        # this handler — any single failure anywhere inside it (a bad table,
        # a missing rv field an internal helper didn't expect, an officer
        # style-name issue on this machine's Word template) meant Shiny
        # aborted the download with no file and often no visible message,
        # which is indistinguishable from "the button does nothing." Wrap
        # the whole build + write step so any failure surfaces as an actual
        # error notification AND a .docx-named file the user can still open
        # (as a plain-text explanation) rather than a silent no-op.
        tryCatch({
          doc <- build_apa_report_docx(rv)
          print(doc, target = file)
        }, error = function(e) {
          msg <- conditionMessage(e)
          showNotification(
            paste("Word report generation failed:", msg),
            type = "error", duration = NULL
          )
          # Still write something to `file` — downloadHandler has already
          # committed to sending a response at this point; an empty/missing
          # file at this path can otherwise manifest as a browser-side
          # "failed - no file" download error with no indication why.
          fallback <- officer::read_docx()
          fallback <- officer::body_add_par(
            fallback,
            paste0("Word report generation failed: ", msg,
                   ". Please report this error message so it can be fixed."),
            style = "Normal"
          )
          print(fallback, target = file)
        })
      }
    )

    # ── Full report (HTML — reliable, no LaTeX needed) ───────────────────────
    output$dl_full_report <- downloadHandler(
      filename = function() plain_filename("Network_Analysis_Full_Report", "html"),
      content  = function(file) {
       tryCatch({
        sections <- input$report_sections %||% c("methods", "summary", "centrality")
        p <- rv$estimation_params %||% list()

        # Build HTML report without LaTeX dependencies
        html_parts <- c(
          '<!DOCTYPE html><html><head>',
          '<meta charset="UTF-8">',
          '<title>Cleome — Analysis Report</title>',
          '<style>body{font-family:Arial,sans-serif;max-width:900px;margin:40px auto;padding:0 20px;line-height:1.6;}',
          'h1{color:#2c3e50;border-bottom:2px solid #3498db;padding-bottom:8px;}',
          'h2{color:#34495e;margin-top:2em;}',
          'table{border-collapse:collapse;width:100%;}',
          'th,td{border:1px solid #ddd;padding:8px;text-align:left;}',
          'th{background:#f2f2f2;}tr:nth-child(even){background:#f9f9f9;}',
          '.footer{color:#999;font-size:0.85em;margin-top:3em;border-top:1px solid #eee;padding-top:1em;}',
          '</style></head><body>',
          '<h1>Cleome — Analysis Report</h1>',
          paste0('<p><strong>Date:</strong> ', Sys.Date(), '</p>')
        )

        if ("methods" %in% sections) {
          html_parts <- c(html_parts,
            '<h2>Methods</h2>',
            paste0('<p>', gsub("\n", " ", methods_text_plain()), '</p>'))
        }
        if ("summary" %in% sections) {
          n_edges <- if (!is.null(rv$weight_matrix))
            sum(rv$weight_matrix[upper.tri(rv$weight_matrix)] != 0, na.rm = TRUE) else "?"
          html_parts <- c(html_parts,
            '<h2>Network Summary</h2><ul>',
            paste0('<li>Estimation method: ', p$method %||% "Unknown", '</li>'),
            paste0('<li>N = ', p$n %||% "?", ', p = ', p$p %||% "?", '</li>'),
            paste0('<li>Non-zero edges: ', n_edges, '</li>'),
            '</ul>')
        }
        if ("centrality" %in% sections && !is.null(rv$centrality_df)) {
          # round() cannot be called directly on a data.frame that contains
          # a non-numeric column — rv$centrality_df's "Node" column is
          # character, so `round(rv$centrality_df, 3)` threw immediately
          # ("non-numeric argument to mathematical function"), aborting this
          # entire downloadHandler with no file written and no visible
          # error (before the tryCatch added below). Round only the numeric
          # columns, same pattern already used correctly in apa_export.R's
          # build_apa_report_docx().
          df_r <- rv$centrality_df
          num_cols <- vapply(df_r, is.numeric, logical(1))
          df_r[num_cols] <- lapply(df_r[num_cols], round, digits = 3)
          thead <- paste0('<th>', colnames(df_r), '</th>', collapse = "")
          tbody <- paste(apply(df_r, 1, function(row)
            paste0('<tr><td>', paste(row, collapse = '</td><td>'), '</td></tr>')), collapse = "")
          html_parts <- c(html_parts,
            '<h2>Centrality Indices</h2>',
            paste0('<table><thead><tr>', thead, '</tr></thead><tbody>', tbody, '</tbody></table>'))
        }
        if ("stability" %in% sections && !is.null(rv$cs_coefficients)) {
          cs_rows <- paste(sapply(names(rv$cs_coefficients), function(m)
            paste0('<li>', m, ': CS = ', round(rv$cs_coefficients[[m]], 3), '</li>')),
            collapse = "")
          html_parts <- c(html_parts,
            '<h2>Centrality Stability (CS-Coefficients)</h2>',
            paste0('<ul>', cs_rows, '</ul>'),
            '<p><em>CS ≥ 0.50: Excellent | CS 0.25–0.50: Adequate | CS < 0.25: Do not interpret</em></p>')
        }
        if ("communities" %in% sections && !is.null(rv$community_membership)) {
          nodes <- rv$node_names %||% paste0("V", seq_along(rv$community_membership))
          comms <- rv$community_labels[rv$community_membership]
          tbody <- paste(mapply(function(v, c)
            paste0('<tr><td>', v, '</td><td>', c, '</td></tr>'), nodes, comms),
            collapse = "")
          html_parts <- c(html_parts,
            '<h2>Community Membership</h2>',
            paste0('<table><thead><tr><th>Variable</th><th>Community</th></tr></thead><tbody>',
                   tbody, '</tbody></table>'))
        }

        # Software versions
        v <- function(pkg) tryCatch(as.character(packageVersion(pkg)), error = function(e) "?")
        html_parts <- c(html_parts,
          '<h2>Software Versions</h2><ul>',
          paste0('<li>R: ', paste(R.version$major, R.version$minor, sep = "."), '</li>'),
          paste0('<li>qgraph: ', v("qgraph"), '</li>'),
          paste0('<li>bootnet: ', v("bootnet"), '</li>'),
          paste0('<li>EGAnet: ', v("EGAnet"), '</li>'),
          '</ul>',
          '<div class="footer">Generated by Cleome</div>',
          '</body></html>')

        writeLines(html_parts, file)
       }, error = function(e) {
         # This handler previously had no error handling at all — a single
         # failure anywhere while building html_parts (e.g. the round() on
         # a non-numeric column bug just fixed above) meant the download
         # aborted with no file and no visible explanation. Now any failure
         # surfaces as a notification AND still writes a viewable .html
         # explaining what broke, so a recurrence is diagnosable instead of
         # just "the button does nothing".
         msg <- conditionMessage(e)
         showNotification(paste("HTML report generation failed:", msg),
                           type = "error", duration = NULL)
         writeLines(c(
           "<!DOCTYPE html><html><body>",
           paste0("<p>Report generation failed: ", htmltools::htmlEscape(msg), "</p>"),
           "<p>Please report this error message so it can be fixed.</p>",
           "</body></html>"
         ), file)
       })
      }
    )

    # ── Reproducibility bundle ────────────────────────────────────────────────
    # ── All-results ZIP summary ───────────────────────────────────────────────
    output$all_zip_summary <- renderUI({
      items <- list(
        list(label = "Methods paragraph (.txt)",   available = !is.null(rv$estimation_params)),
        list(label = "R replication script (.R)",  available = !is.null(rv$weight_matrix)),
        list(label = "Edge weight matrix (.csv)",  available = !is.null(rv$weight_matrix)),
        list(label = "Centrality indices (.csv)",  available = !is.null(rv$centrality_df)),
        list(label = "Community membership (.csv)", available = !is.null(rv$community_membership)),
        list(label = "Bridge centrality (.csv)",   available = !is.null(rv$bridge_result)),
        list(label = "Predictability R² (.csv)",   available = !is.null(rv$r2_values)),
        list(label = "Session info (.txt)",        available = TRUE)
      )
      n_ready <- sum(sapply(items, `[[`, "available"))
      tagList(
        tags$p(class = "small text-muted mb-2",
               paste0(n_ready, " of ", length(items), " result files ready:")),
        tags$ul(class = "small mb-0",
                lapply(items, function(it)
                  tags$li(
                    if (it$available)
                      tags$span(class = "text-success", bsicons::bs_icon("check-circle"), " ", it$label)
                    else
                      tags$span(class = "text-muted",   bsicons::bs_icon("circle"), " ", it$label,
                                tags$em(" (not yet computed)"))
                  )
                ))
      )
    })

    output$dl_all_zip <- downloadHandler(
      filename = function() paste0("psychonet_results_", Sys.Date(), ".zip"),
      content  = function(file) {
        tmp_dir <- file.path(tempdir(), paste0("nat_all_", format(Sys.time(), "%H%M%S")))
        dir.create(tmp_dir, showWarnings = FALSE)
        files <- c()

        # Methods text
        if (!is.null(rv$estimation_params)) {
          p_file <- file.path(tmp_dir, "methods_paragraph.txt")
          writeLines(methods_text_plain(), p_file)
          files <- c(files, p_file)
        }
        # R script
        if (!is.null(rv$weight_matrix)) {
          r_file <- file.path(tmp_dir, "replication_script.R")
          writeLines(r_script(), r_file)
          files <- c(files, r_file)
        }
        # Weight matrix
        if (!is.null(rv$weight_matrix)) {
          wm <- as.data.frame(round(rv$weight_matrix, 4))
          rownames(wm) <- colnames(wm) <- rv$node_names %||% colnames(wm)
          wm_file <- file.path(tmp_dir, "edge_weight_matrix.csv")
          write.csv(wm, wm_file)
          files <- c(files, wm_file)
        }
        # Centrality
        if (!is.null(rv$centrality_df)) {
          cen_file <- file.path(tmp_dir, "centrality_indices.csv")
          write.csv(round(rv$centrality_df, 4), cen_file, row.names = FALSE)
          files <- c(files, cen_file)
        }
        # Communities
        if (!is.null(rv$community_membership)) {
          m     <- rv$community_membership
          nodes <- rv$node_names %||% paste0("V", seq_along(m))
          comm_file <- file.path(tmp_dir, "community_membership.csv")
          write.csv(data.frame(Variable = nodes, Community = rv$community_labels[m]),
                    comm_file, row.names = FALSE)
          files <- c(files, comm_file)
        }
        # Bridge
        if (!is.null(rv$bridge_result)) {
          br   <- rv$bridge_result
          nodes <- rv$node_names %||% names(br[[1]])
          br_df <- data.frame(Node = nodes,
                              Bridge_Strength = br[["Bridge Strength"]] %||% NA,
                              Bridge_EI_1step = br[["Bridge Expected Influence (1-step)"]] %||% NA)
          br_file <- file.path(tmp_dir, "bridge_centrality.csv")
          write.csv(round(br_df, 4), br_file, row.names = FALSE)
          files <- c(files, br_file)
        }
        # Predictability R²
        if (!is.null(rv$r2_values)) {
          r2 <- rv$r2_values
          r2_file <- file.path(tmp_dir, "predictability_r2.csv")
          write.csv(data.frame(Node = names(r2), R2 = round(r2, 4)), r2_file, row.names = FALSE)
          files <- c(files, r2_file)
        }
        # Session info
        si_file <- file.path(tmp_dir, "session_info.txt")
        writeLines(capture.output(sessionInfo()), si_file)
        files <- c(files, si_file)

        zip::zip(file, files = basename(files), root = tmp_dir)
        unlink(tmp_dir, recursive = TRUE)
      }
    )

    output$dl_bundle <- downloadHandler(
      filename = function() paste0("nat_reproducibility_", Sys.Date(), ".zip"),
      content  = function(file) {
        tmp_dir <- tempdir()
        files   <- c()

        if ("rscript" %in% input$bundle_contents) {
          rscript_path <- file.path(tmp_dir, "replication_script.R")
          writeLines(r_script(), rscript_path)
          files <- c(files, rscript_path)
        }
        if ("session" %in% input$bundle_contents) {
          session_path <- file.path(tmp_dir, "analysis_session.rds")
          saveRDS(list(
            weight_matrix      = rv$weight_matrix,
            node_names         = rv$node_names,
            centrality_df      = rv$centrality_df,
            community_membership = rv$community_membership,
            cs_coefficients    = rv$cs_coefficients,
            estimation_params  = rv$estimation_params
          ), session_path)
          files <- c(files, session_path)
        }
        if ("versions" %in% input$bundle_contents) {
          vers_path <- file.path(tmp_dir, "session_info.txt")
          writeLines(capture.output(sessionInfo()), vers_path)
          files <- c(files, vers_path)
        }
        if (isTRUE(input$include_data) && !is.null(rv$data)) {
          data_path <- file.path(tmp_dir, "data.csv")
          write.csv(rv$data, data_path, row.names = FALSE)
          files <- c(files, data_path)
        }

        if (length(files) > 0) {
          zip::zip(file, files = basename(files), root = tmp_dir)
        } else {
          writeLines("No files selected.", file)
        }
      }
    )

  })
}

