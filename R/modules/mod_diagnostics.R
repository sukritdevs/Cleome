# Module 2 — Data Diagnostics

# ── UI ────────────────────────────────────────────────────────────────────────

diagnosticsUI <- function(id) {
  ns <- NS(id)

  tagList(
    h4("Step 2 — Data Diagnostics", class = "mb-3"),

    uiOutput(ns("no_data_msg")),

    uiOutput(ns("sample_size_banner")),

    navset_card_tab(
      id = ns("diag_tabs"),

      nav_panel(
        "Distributions",
        icon = bsicons::bs_icon("bar-chart-fill"),
        div(
          class = "p-3",
          uiOutput(ns("distribution_ui")),
          uiOutput(ns("distribution_plots"))
        )
      ),

      nav_panel(
        "Normality Summary",
        icon = bsicons::bs_icon("table"),
        div(class = "p-3", uiOutput(ns("normality_summary_ui")))
      ),

      nav_panel(
        "Redundancy",
        icon = bsicons::bs_icon("layers-fill"),
        div(class = "p-3", uiOutput(ns("redundancy_ui")))
      ),

      nav_panel(
        "Correlation Matrix",
        icon = bsicons::bs_icon("grid-fill"),
        div(class = "p-3", uiOutput(ns("cormat_ui")))
      )
    ),
    next_step_card("Estimate Network", "estimate",
                   "Use EBICglasso, Ising, or MGM to estimate your psychological network.")
  )
}

# ── Server ────────────────────────────────────────────────────────────────────

diagnosticsServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    active_data <- reactive({
      df <- rv$data_processed %||% rv$data
      req(df)
      if (!is.null(rv$var_manifest)) {
        included <- names(Filter(function(v) isTRUE(v$include), rv$var_manifest))
        df <- df[, intersect(included, colnames(df)), drop = FALSE]
      }
      df[, sapply(df, is.numeric), drop = FALSE]
    })

    # ── No data message ───────────────────────────────────────────────────────
    output$no_data_msg <- renderUI({
      if (is.null(rv$data))
        div(class = "alert alert-secondary", bsicons::bs_icon("info-circle"),
            " Load data in Step 1 to see diagnostics.")
    })

    # ── Sample size banner (replaces big value boxes) ─────────────────────────
    output$sample_size_banner <- renderUI({
      req(rv$data)
      df <- active_data()
      n  <- nrow(df)
      p  <- ncol(df)
      bi <- sample_size_badge(n, p)

      {
        ratio <- n / p
        guidance <- if (ratio < 3)
          "N:p ratio is critically low. Network edge weights will be highly unstable and should not be interpreted without very large uncertainty acknowledgements. Consider reducing the number of variables or collecting substantially more data."
        else if (ratio < 5)
          "N:p ratio is low. Regularisation (e.g. EBICglasso) is essential. Run and report stability analysis before drawing any conclusions. Fried & Cramer (2017) flag N:p < 5 as high-risk."
        else if (ratio < 10)
          "N:p ratio is borderline. Stability analysis is essential before publication. Epskamp et al. (2018) recommend N:p ≥ 5 as a minimum; ≥ 10 is preferable for reliable centrality estimates."
        else if (ratio < 20)
          "N:p ratio is adequate. Standard analysis is appropriate. Stability analysis is still recommended to verify centrality ordering (Epskamp et al., 2018)."
        else
          "N:p ratio is excellent. This sample is well-powered for reliable network estimation and centrality interpretation."

        div(
          class = paste0("alert alert-", bi$class, " mb-3"),
          style = "font-size:0.87rem;",
          div(
            class = "d-flex align-items-center gap-3 mb-1",
            tags$i(class = paste0("bi bi-", bi$icon, " fs-4")),
            div(
              tags$strong(bi$label),
              tags$span(class = "text-muted ms-3 small",
                        paste0("N = ", n, "  |  p = ", p, " variables  |  N:p = ", round(ratio, 1)))
            )
          ),
          div(class = "mt-1", guidance),
          div(
            class = "mt-1 small text-muted",
            "Ratio guidance: < 3 = critical, 3–5 = low, 5–10 = borderline, 10–20 = adequate, ≥ 20 = excellent. ",
            "See ",
            tags$a("Epskamp et al. (2018)", target = "_blank",
                   href = "https://doi.org/10.3758/s13428-017-0862-1"), " and ",
            tags$a("Fried & Cramer (2017)", target = "_blank",
                   href = "https://doi.org/10.1080/00273171.2016.1277625"), "."
          )
        )
      }
    })

    # ── Distributions ──────────────────────────────────────────────────────────
    output$distribution_ui <- renderUI({
      req(rv$data)
      df <- active_data()
      keep <- isolate(input$dist_var)
      sel  <- if (!is.null(keep) && keep %in% colnames(df)) keep else colnames(df)[1]
      tagList(
        div(
          class = "cl-stepper d-flex align-items-end gap-2 flex-wrap mb-2",
          actionButton(ns("dist_prev"), bsicons::bs_icon("chevron-left"),
                       class = "btn-outline-secondary cl-var-prev mb-3", `aria-label` = "Previous variable"),
          div(style = "flex:1; min-width:200px; max-width:360px;",
              selectInput(ns("dist_var"), "Variable", choices = colnames(df), selected = sel, width = "100%")),
          actionButton(ns("dist_next"), bsicons::bs_icon("chevron-right"),
                       class = "btn-outline-secondary cl-var-next mb-3", `aria-label` = "Next variable"),
          div(class = "pb-3 text-muted small", uiOutput(ns("dist_counter"), inline = TRUE))
        ),
        uiOutput(ns("dist_stats_inline"))
      )
    })

    # Step through variables with the arrow buttons (or the left/right arrow keys)
    step_variable <- function(delta) {
      vars <- colnames(active_data())
      if (length(vars) == 0) return()
      cur <- match(input$dist_var, vars)
      if (is.na(cur)) cur <- 1L
      new <- ((cur - 1L + delta) %% length(vars)) + 1L
      updateSelectInput(session, "dist_var", selected = vars[new])
    }
    observeEvent(input$dist_prev, step_variable(-1L))
    observeEvent(input$dist_next, step_variable(+1L))

    output$dist_counter <- renderUI({
      vars <- colnames(active_data())
      cur  <- match(input$dist_var, vars)
      if (is.na(cur)) return(NULL)
      tagList(sprintf("%d of %d", cur, length(vars)), tags$span(class = "d-none d-md-inline", " \u00b7 use \u2190 \u2192 keys"))
    })

    output$dist_stats_inline <- renderUI({
      req(input$dist_var)
      col   <- active_data()[[input$dist_var]]
      s     <- compute_dist_stats(col)
      warns <- dist_warnings(s)

      # Choose which normality test to show based on N
      norm_pill <- if (s$n <= 50 && !is.na(s$sw_p)) {
        stat_pill("SW p", round(s$sw_p, 4))
      } else if (s$n > 50 && !is.na(s$ad_p)) {
        stat_pill("AD p", round(s$ad_p, 4))
      } else if (!is.na(s$ks_p)) {
        stat_pill("KS p", round(s$ks_p, 4))
      } else NULL

      div(
        class = "d-flex gap-3 align-items-center flex-wrap",
        stat_pill("N",        s$n),
        stat_pill("Mean",     round(s$mean, 2)),
        stat_pill("SD",       round(s$sd, 2)),
        stat_pill("Skewness", round(s$skew %||% NA, 2)),
        stat_pill("Kurtosis", round(s$kurt %||% NA, 2)),
        norm_pill,
        if (length(warns) > 0)
          div(class = "ms-auto",
              lapply(warns, function(w)
                span(class = paste0("badge bg-", w$class, " me-1"), w$text_short)))
      )
    })

    output$distribution_plots <- renderUI({
      req(input$dist_var)
      df  <- active_data()
      col <- df[[input$dist_var]]
      s   <- compute_dist_stats(col)
      warns <- dist_warnings(s)

      # Explain which normality test is being used and why
      test_note <- if (s$n <= 50) {
        div(class = "alert alert-secondary small py-2 mt-2",
            tags$b("Normality test: "), "Shapiro-Wilk (SW) — optimal power for N ≤ 50. ",
            tags$a("Razali & Wah (2011)",
                   href = "https://doi.org/10.1080/10629360600870576", target = "_blank"), ".")
      } else if (s$n <= 2000) {
        div(class = "alert alert-secondary small py-2 mt-2",
            tags$b("Normality test: "), "Anderson-Darling (AD) — more sensitive to tail departures than SW; ",
            "preferred for N 50–2000 and for Likert/symptom distributions (Stephens, 1974). ",
            tags$a("Razali & Wah (2011)",
                   href = "https://doi.org/10.1080/10629360600870576", target = "_blank"),
            ". Note: at N > 200, even trivially small departures become statistically significant — ",
            "assess practical significance via Q-Q plot and skewness magnitude, not p-value alone.")
      } else {
        div(class = "alert alert-secondary small py-2 mt-2",
            tags$b("Normality test: "), "Kolmogorov-Smirnov/Lilliefors — used at N > 2000. ",
            "At very large N, virtually all distributions test as non-normal. ",
            "Focus on the Q-Q plot shape and |skew| > 2 as practical thresholds rather than p-values.")
      }

      tagList(
        layout_columns(
          col_widths = c(6, 6),
          card(card_body(class = "p-2", plotOutput(ns("hist_plot"), height = "220px"))),
          card(card_body(class = "p-2", plotOutput(ns("qq_plot"),   height = "220px")))
        ),
        test_note,
        if (length(warns) > 0)
          div(
            class = "mt-2",
            lapply(warns, function(w)
              div(class = paste0("alert alert-", w$class, " py-2 mb-1 small"),
                  tags$i(class = paste0("bi bi-", w$icon, " me-1")), w$text))
          )
      )
    })

    output$hist_plot <- renderPlot({
      req(input$dist_var)
      col <- active_data()[[input$dist_var]]
      ggplot(data.frame(x = col), aes(x = x)) +
        geom_histogram(aes(y = after_stat(density)), bins = 20,
                       fill = "#5B9BD5", colour = "white", alpha = 0.85) +
        stat_function(fun = dnorm,
                      args = list(mean = mean(col, na.rm = TRUE), sd = sd(col, na.rm = TRUE)),
                      colour = "#e74c3c", linewidth = 1) +
        labs(x = input$dist_var, y = "Density") +
        theme_minimal(base_size = 12) +
        theme(panel.grid.minor = element_blank())
    })

    output$qq_plot <- renderPlot({
      req(input$dist_var)
      col <- na.omit(active_data()[[input$dist_var]])
      ggplot(data.frame(s = sort(col), t = qnorm(ppoints(length(col)))), aes(x = t, y = s)) +
        geom_point(colour = "#5B9BD5", alpha = 0.6, size = 1.5) +
        geom_abline(colour = "#e74c3c", linewidth = 1) +
        labs(x = "Theoretical Quantiles", y = "Sample Quantiles") +
        theme_minimal(base_size = 12)
    })

    # ── Normality summary (all variables at once) ────────────────────────────
    # The Distributions tab above already lets a researcher inspect one
    # variable at a time (histogram/Q-Q/compute_dist_stats()'s full set of
    # numbers). For a p = 10-30 variable dataset, clicking through each one
    # individually to build a sense of "which variables are the problem
    # children" is slow — this table puts skewness, kurtosis, and all three
    # normality-test p-values for every variable side by side in one place,
    # reusing compute_dist_stats() (already used per-variable above) so the
    # numbers are guaranteed identical to what the Distributions tab shows.
    normality_summary_df <- reactive({
      req(rv$data)
      df <- active_data()
      req(ncol(df) > 0)

      rows <- lapply(colnames(df), function(v) {
        s <- compute_dist_stats(df[[v]])

        # Flag 1 — skewness/kurtosis-based rule of thumb: |skew| <= 2 and
        # |excess kurtosis| <= 7 is the same "severe" cutoff already used
        # elsewhere in this module's warning banners (West, Finney &
        # DiStefano's widely-cited continuous-data convention).
        sk_ok <- !is.na(s$skew) && !is.na(s$kurt) && abs(s$skew) <= 2 && abs(s$kurt) <= 7
        flag_skew_kurt <- if (is.na(s$skew) || is.na(s$kurt)) "Unable to assess" else if (sk_ok) "Yes" else "No"

        # Flag 2 — formal-test-based: normal only if EVERY test that could
        # actually be computed for this variable's N (see compute_dist_stats()
        # for the N-based applicability of each test) failed to reject H0
        # (p > .05). A test that returned NA because it wasn't applicable at
        # this N is excluded rather than counted as a "fail".
        p_vals <- c(SW = s$sw_p, KS = s$ks_p, AD = s$ad_p)
        p_avail <- p_vals[!is.na(p_vals)]
        flag_formal <- if (length(p_avail) == 0) "Unable to assess"
                       else if (all(p_avail > 0.05)) "Yes" else "No"

        data.frame(
          Variable  = v, N = s$n,
          Skewness  = round(s$skew, 3), Kurtosis = round(s$kurt, 3),
          KS_p      = round(s$ks_p, 4), AD_p = round(s$ad_p, 4), SW_p = round(s$sw_p, 4),
          Normal_SkewKurtosis = flag_skew_kurt,
          Normal_FormalTests  = flag_formal,
          stringsAsFactors = FALSE
        )
      })
      do.call(rbind, rows)
    })

    output$normality_summary_ui <- renderUI({
      req(rv$data)
      tagList(
        div(
          class = "alert alert-light border mb-3", style = "font-size:0.85rem;",
          tags$p(class = "mb-1",
            tags$b("How to read this table: "),
            "One row per variable. ", tags$b("KS"), " = Kolmogorov-Smirnov (Lilliefors correction when available), ",
            tags$b("AD"), " = Anderson-Darling (more sensitive to tail departures — preferred for Likert/skewed ",
            "data), ", tags$b("SW"), " = Shapiro-Wilk (best power for N ≤ 50; not computed above N = 5000). ",
            "A blank p-value means that test isn't applicable at this variable's N (see the Distributions tab ",
            "for the exact per-test N thresholds)."),
          tags$p(class = "mb-1",
            tags$b("Normal (Skew/Kurtosis)"), " = Yes when |skewness| ≤ 2 and |excess kurtosis| ≤ 7 — ",
            "the same rule-of-thumb cutoff used for the severe-skewness warning elsewhere in this step."),
          tags$p(class = "mb-0",
            tags$b("Normal (Formal Tests)"), " = Yes only when every applicable formal test above returned ",
            "p > .05 for that variable (fails to reject the null of normality). With larger samples, formal ",
            "tests routinely flag trivial/inconsequential departures as \"significant\" — treat this flag as a ",
            "secondary check alongside the skew/kurtosis flag and the Q-Q plots, not as a standalone verdict.")
        ),
        DTOutput(ns("normality_summary_table")),
        div(class = "mt-2 d-flex gap-2",
            downloadButton(ns("dl_normality_csv"),  "CSV",  class = "btn-sm btn-outline-secondary"),
            downloadButton(ns("dl_normality_xlsx"), "XLSX", class = "btn-sm btn-outline-secondary"))
      )
    })

    output$normality_summary_table <- renderDT({
      df <- normality_summary_df()
      req(df)
      datatable(
        df, rownames = FALSE,
        colnames = c("Variable", "N", "Skewness", "Kurtosis", "KS p", "AD p", "SW p",
                     "Normal (Skew/Kurtosis)", "Normal (Formal Tests)"),
        options = list(pageLength = 25, dom = "ftip"),
        class = "compact stripe hover"
      ) |>
        formatStyle("Normal_SkewKurtosis",
                    color = styleEqual(c("Yes", "No", "Unable to assess"), c("#27ae60", "#e74c3c", "#7f8c8d"))) |>
        formatStyle("Normal_FormalTests",
                    color = styleEqual(c("Yes", "No", "Unable to assess"), c("#27ae60", "#e74c3c", "#7f8c8d")))
    })

    output$dl_normality_csv <- downloadHandler(
      filename = function() plain_filename("Normality Summary (All Variables)", "csv"),
      content  = function(file) write.csv(normality_summary_df(), file, row.names = FALSE)
    )
    output$dl_normality_xlsx <- downloadHandler(
      filename = function() plain_filename("Normality Summary (All Variables)", "xlsx"),
      content  = function(file) openxlsx::write.xlsx(normality_summary_df(), file)
    )

    # ── Redundancy ────────────────────────────────────────────────────────────
    output$redundancy_ui <- renderUI({
      req(rv$data)
      tagList(
        div(
          class = "alert alert-info small mb-3",
          tags$b("What this does: "),
          "Identifies variable pairs with very similar correlation profiles (r > 0.90).
           Including near-identical items can distort edge weights and inflate centrality.
           Removal is a ",
          tags$em("theoretical"), " decision — check your measurement model before excluding any item."
        ),
        actionButton(ns("run_redundancy"), "Run Redundancy Analysis",
                     class = "btn-outline-primary mb-3", icon = icon("search")),
        uiOutput(ns("redundancy_results"))
      )
    })

    observeEvent(input$run_redundancy, {
      df <- active_data()
      withProgress(message = "Running redundancy analysis…", {
        tryCatch({
          # Try EGAnet::UVA (v1.0+), fall back to correlation-based detection
          result <- redundancy_detect(df)
          rv$goldbricker <- result
        }, error = function(e) {
          showNotification(paste("Redundancy error:", e$message), type = "error", duration = NULL)
        })
      })
    })

    output$redundancy_results <- renderUI({
      req(rv$goldbricker)
      gb <- rv$goldbricker
      has_pairs <- length(gb$pairs) > 0

      tagList(
        if (!has_pairs)
          div(class = "alert alert-success small",
              bsicons::bs_icon("check-circle"), " ",
              "No pairs with r > 0.90 detected — no redundancy concerns found. ",
              tags$a("Christensen, Garrido, & Golino (2023)",
                     href = "https://doi.org/10.1080/00273171.2023.2194606", target = "_blank"),
              " recommend the r > 0.90 threshold as the point at which partial correlations
               become unreliable due to near-collinearity.")
        else
          div(class = "alert alert-warning small",
              bsicons::bs_icon("exclamation-triangle"), " ",
              length(gb$pairs), " pair(s) with r > 0.90 flagged. See ",
              tags$a("Christensen, Garrido, & Golino (2023)",
                     href = "https://doi.org/10.1080/00273171.2023.2194606", target = "_blank"),
              " (Goldbricker). Highlighted pairs may share so much variance that
               their network edges are unstable. Removing one variable is a ",
              tags$em("theoretical"), " decision — check measurement model first."),

        div(class = "small text-muted mb-2",
            "Detection method: ",
            if (gb$method == "UVA")
              tagList("EGAnet Unique Variable Analysis — ",
                      tags$a("Christensen, Garrido, & Golino (2023)",
                             href = "https://doi.org/10.1080/00273171.2023.2194606", target = "_blank"))
            else
              tagList("Pairwise Pearson correlation (r > 0.90 threshold) — ",
                      tags$a("Christensen, Garrido, & Golino (2023)",
                             href = "https://doi.org/10.1080/00273171.2023.2194606", target = "_blank"))),

        tags$h6(class = "mt-3", "Pairwise Correlation Matrix"),
        DTOutput(ns("redundancy_cormat")),

        if (has_pairs) tagList(
          tags$hr(),
          tags$h6("Flagged High-Correlation Pairs"),
          DTOutput(ns("redundancy_table"))
        )
      )
    })

    output$redundancy_cormat <- renderDT({
      req(rv$goldbricker)
      df   <- active_data()
      cmat <- round(cor(df, use = "pairwise.complete.obs"), 3)
      df_out <- as.data.frame(cmat)
      datatable(df_out,
                options = list(scrollX = TRUE, pageLength = 30, dom = "t"),
                class   = "compact stripe") |>
        formatStyle(
          columns    = colnames(df_out),
          background = styleInterval(
            c(-0.91, -0.75, 0.75, 0.91),
            c("#f8b4b4", "#fce8e8", "#ffffff", "#fce8e8", "#f8b4b4")
          )
        )
    })

    output$redundancy_table <- renderDT({
      req(rv$goldbricker)
      pairs <- rv$goldbricker$pairs
      if (is.null(pairs) || length(pairs) == 0) return(NULL)
      df_out <- data.frame(
        Pair        = names(pairs),
        Correlation = round(as.numeric(pairs), 3)
      )
      datatable(df_out, rownames = FALSE, options = list(dom = "t", pageLength = 30),
                class = "compact stripe")
    })

    # ── Correlation Matrix ────────────────────────────────────────────────────
    output$cormat_ui <- renderUI({
      req(rv$data)
      tagList(
        div(
          class = "alert alert-info small mb-3",
          tags$b("Why look at this? "),
          "The correlation matrix shows how all your variables relate to each other ",
          tags$em("before"), " network estimation. It helps you spot highly correlated clusters, ",
          "potential issues with floor/ceiling effects, and decide which correlation type to use in Step 3. ",
          "Note: high raw correlations do ", tags$em("not"), " mean you will see strong network edges — ",
          "EBICglasso controls for all other variables."
        ),
        layout_columns(
          col_widths = c(3, 3, 3, 3),
          selectInput(ns("cor_method"), "Correlation type:",
                      choices  = c("Auto (recommended)" = "auto",
                                   "Pearson"             = "pearson",
                                   "Spearman"            = "spearman"),
                      selected = "auto"),
          selectInput(ns("cor_order"), "Variable order:",
                      choices = c("Original" = "original", "Clustered" = "hclust")),
          selectInput(ns("cormat_view"), "Display:",
                      choices = c("Heatmap" = "plot", "Table" = "table")),
          checkboxInput(ns("cor_show_values"), "Show values", value = FALSE)
        ),
        conditionalPanel(
          condition = paste0("input['", ns("cormat_view"), "'] == 'plot'"),
          card(card_body(class = "p-2", plotOutput(ns("cormat_plot"), height = "500px")))
        ),
        conditionalPanel(
          condition = paste0("input['", ns("cormat_view"), "'] == 'table'"),
          card(card_body(DTOutput(ns("cormat_table"))))
        )
      )
    })

    cormat_data <- reactive({
      df <- active_data()
      req(ncol(df) >= 2)
      tryCatch({
        if (input$cor_method == "auto") {
          qgraph::cor_auto(df)
        } else {
          cor(df, use = "pairwise.complete.obs", method = input$cor_method)
        }
      }, error = function(e) {
        cor(df, use = "pairwise.complete.obs", method = "pearson")
      })
    })

    output$cormat_plot <- renderPlot({
      req(input$cor_method)
      cor_mat   <- cormat_data()
      order_arg <- if (input$cor_order == "hclust") "hclust" else "original"
      corrplot::corrplot(
        cor_mat,
        method     = "color",
        type       = "lower",
        order      = order_arg,
        tl.cex     = 0.85,
        tl.col     = "black",
        addCoef.col = if (isTRUE(input$cor_show_values)) "black" else NULL,
        number.cex  = 0.65,
        col         = corrplot::COL2("RdBu", 200),
        mar         = c(0, 0, 1, 0)
      )
    })

    output$cormat_table <- renderDT({
      req(input$cor_method)
      cor_mat <- cormat_data()
      df_out  <- round(as.data.frame(cor_mat), 3)
      datatable(
        df_out,
        options = list(scrollX = TRUE, pageLength = 30, dom = "t"),
        class   = "compact stripe hover"
      ) |>
        formatStyle(
          columns    = colnames(df_out),
          background = styleInterval(
            c(-0.5, -0.2, 0.2, 0.5),
            c("#f8b4b4", "#fce8e8", "#ffffff", "#d4edda", "#a8d5a2")
          )
        )
    })

  })
}

# ── Helpers ───────────────────────────────────────────────────────────────────

redundancy_detect <- function(df) {
  # Try EGAnet::UVA first (v1.0+), then fall back to simple correlation method
  result <- tryCatch({
    res <- EGAnet::UVA(data = df, reduce = FALSE, verbose = FALSE)
    # Extract pairs from UVA result
    pairs <- list()
    if (!is.null(res$redundant)) {
      rmat <- res$redundant
      for (i in seq_len(nrow(rmat))) {
        key <- paste(rmat[i, 1], "-", rmat[i, 2])
        pairs[[key]] <- if (!is.null(res$wto)) res$wto[rmat[i,1], rmat[i,2]] else NA
      }
    }
    list(pairs = pairs, method = "UVA")
  }, error = function(e) {
    # Fallback: simple high-correlation detection
    cor_mat <- cor(df, use = "pairwise.complete.obs")
    diag(cor_mat) <- 0
    idx <- which(abs(cor_mat) > 0.90, arr.ind = TRUE)
    idx <- idx[idx[,1] < idx[,2], , drop = FALSE]
    pairs <- list()
    if (nrow(idx) > 0) {
      for (k in seq_len(nrow(idx))) {
        v1 <- colnames(df)[idx[k,1]]
        v2 <- colnames(df)[idx[k,2]]
        key <- paste(v1, "-", v2)
        pairs[[key]] <- cor_mat[idx[k,1], idx[k,2]]
      }
    }
    list(pairs = pairs, method = "correlation")
  })
  result
}

compute_dist_stats <- function(col) {
  col <- na.omit(col)
  n   <- length(col)
  m   <- mean(col)
  s   <- sd(col)
  skw <- if (s > 0) (sum((col - m)^3) / n) / (s^3) else NA_real_
  krt <- if (s > 0) (sum((col - m)^4) / n) / (s^4) - 3 else NA_real_
  floor_pct   <- 100 * mean(col == min(col))
  ceiling_pct <- 100 * mean(col == max(col))

  # Shapiro-Wilk: valid 3 ≤ N ≤ 5000; unreliable with very large N (trivial departures become significant)
  sw_p <- if (n >= 3 && n <= 5000)
    tryCatch(shapiro.test(col)$p.value, error = function(e) NA_real_)
  else NA_real_

  # Kolmogorov-Smirnov (Lilliefors): better for N > 5000 (uses estimated mean/sd, not fixed)
  ks_p <- tryCatch({
    if (requireNamespace("nortest", quietly = TRUE) && n >= 5) {
      nortest::lillie.test(col)$p.value
    } else {
      ks.test(col, "pnorm", mean = m, sd = s)$p.value
    }
  }, error = function(e) NA_real_)

  # Anderson-Darling: more sensitive to tails; preferred for Likert/skewed distributions
  ad_p <- tryCatch({
    if (requireNamespace("nortest", quietly = TRUE) && n >= 8)
      nortest::ad.test(col)$p.value
    else NA_real_
  }, error = function(e) NA_real_)

  list(mean = m, sd = s, skew = skw, kurt = krt,
       floor_pct = floor_pct, ceiling_pct = ceiling_pct,
       sw_p = sw_p, ks_p = ks_p, ad_p = ad_p, n = n)
}

dist_warnings <- function(s) {
  # text fields may be plain strings OR tagList — div() handles both
  w <- list()

  if (!is.na(s$skew) && abs(s$skew) > 2)
    w <- c(w, list(list(class = "warning", icon = "exclamation-triangle",
      text = paste0("Severe skewness (", round(s$skew, 2),
        ") — |skew| > 2 departs substantially from normality. Consider Spearman correlations ",
        "or the non-paranormal transformation (Liu et al., 2009). EBICglasso with cor_auto ",
        "handles ordinal items via polychoric correlations, which is the recommended approach ",
        "for Likert-scale data."),
      text_short = paste0("Skew: ", round(s$skew, 2)))))

  # Floor/ceiling: 15–20% cutoff per standard psychometric guidance
  if (s$floor_pct > 15)
    w <- c(w, list(list(class = "warning", icon = "exclamation-triangle",
      text = tagList(
        paste0("Floor effect: ", round(s$floor_pct, 1),
          "% of responses at the minimum scale value. Standard psychometric cutoff is 15–20% ("),
        tags$a("Bowling, 2005", href = "https://www.worldcat.org/isbn/0335214819",
               target = "_blank"), "; ",
        tags$a("Terwee et al., 2007", target = "_blank",
               href = "https://doi.org/10.1016/j.jclinepi.2006.03.012"),
        "). Floor effects compress distributions and attenuate correlations, leading to underestimated ",
        "edge weights. Consider: (1) treating the variable as ordinal with polychoric correlations, ",
        "(2) collapsing scale categories, or (3) excluding the variable if > 50% at floor."
      ),
      text_short = paste0("Floor: ", round(s$floor_pct, 1), "%"))))

  if (s$ceiling_pct > 15)
    w <- c(w, list(list(class = "warning", icon = "exclamation-triangle",
      text = tagList(
        paste0("Ceiling effect: ", round(s$ceiling_pct, 1),
          "% of responses at the maximum scale value. Same concern as floor effects — attenuates ",
          "correlations and distorts network edges. Common in low-distress samples using symptom scales. ",
          "Cutoff: > 15% is flagged; > 50% is severe ("),
        tags$a("Terwee et al., 2007", target = "_blank",
               href = "https://doi.org/10.1016/j.jclinepi.2006.03.012"), ")."
      ),
      text_short = paste0("Ceiling: ", round(s$ceiling_pct, 1), "%"))))

  # Normality tests — method chosen by sample size
  if (!is.na(s$sw_p) && s$n <= 50 && s$sw_p < 0.05)
    w <- c(w, list(list(class = "info", icon = "info-circle",
      text = tagList(
        paste0("Shapiro-Wilk (N ≤ 50): p = ", round(s$sw_p, 4),
          " — significant departure from normality. SW has optimal power for small samples ("),
        tags$a("Razali & Wah, 2011", target = "_blank",
               href = "https://doi.org/10.1080/10629360600870576"),
        "). At N > 2000, SW detects trivially small departures — interpret Q-Q plot shape instead."
      ),
      text_short = paste0("SW p=", round(s$sw_p, 3)))))

  if (!is.na(s$ad_p) && s$n > 50 && s$ad_p < 0.05)
    w <- c(w, list(list(class = "info", icon = "info-circle",
      text = tagList(
        paste0("Anderson-Darling (N > 50): p = ", round(s$ad_p, 4),
          " — departure from normality. AD weights tail departures more heavily than SW, making it ",
          "appropriate for Likert-type and symptom data (Stephens, 1974; "),
        tags$a("Razali & Wah, 2011", target = "_blank",
               href = "https://doi.org/10.1080/10629360600870576"),
        paste0("). At N > 200 even trivially small departures become significant — assess practical ",
          "significance via Q-Q plot and skewness magnitude.")
      ),
      text_short = paste0("AD p=", round(s$ad_p, 3)))))

  if (!is.na(s$ks_p) && s$n > 2000 && s$ks_p < 0.05)
    w <- c(w, list(list(class = "info", icon = "info-circle",
      text = paste0("Kolmogorov-Smirnov/Lilliefors (N = ", s$n, "): p = ", round(s$ks_p, 4),
        " — at large N, virtually all distributions differ significantly from normality. ",
        "Focus on skewness magnitude and Q-Q plot shape for substantive decisions."),
      text_short = paste0("KS p=", round(s$ks_p, 3)))))
  w
}

stat_pill <- function(label, value) {
  div(
    class = "text-center px-3 py-1 border rounded bg-light",
    div(class = "text-muted", style = "font-size:0.7rem;", label),
    div(class = "fw-bold", style = "font-size:0.95rem;", value)
  )
}

