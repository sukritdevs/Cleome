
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
      df[, vapply(df, is.numeric, logical(1)), drop = FALSE]
    })

    # ── No data message ───────────────────────────────────────────────────────
    output$no_data_msg <- renderUI({
      if (is.null(rv$data))
        div(class = "alert alert-secondary", bsicons::bs_icon("info-circle"),
            " Load data in Import to see diagnostics.")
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

    output$dist_counter <- renderUI({
      vars <- colnames(active_data())
      cur  <- match(input$dist_var, vars)
      if (is.na(cur)) return(NULL)
      tagList(sprintf("%d of %d", cur, length(vars)), tags$span(class = "d-none d-md-inline", " \u00b7 use \u2190 \u2192 keys"))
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
          "potential issues with floor/ceiling effects, and decide which correlation type to use in Estimate. ",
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
  }
  )
}
