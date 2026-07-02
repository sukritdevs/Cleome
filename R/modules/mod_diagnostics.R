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
      layout_columns(
        col_widths = c(4, 8),
        selectInput(ns("dist_var"), "Select variable:",
                    choices = colnames(df), selected = colnames(df)[1]),
        uiOutput(ns("dist_stats_inline"))
      )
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
  }
  )
}
