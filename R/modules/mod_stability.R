# Module 6 — Stability and Accuracy Assessment
# Edge bootstrap (accuracy), difference testing, case-dropping (stability), CS-coefficients

# ── UI ────────────────────────────────────────────────────────────────────────

stabilityUI <- function(id) {
  ns <- NS(id)

  tagList(
    h4("Step 5 — Stability and Accuracy", class = "mb-3"),

    uiOutput(ns("no_network_msg")),
    uiOutput(ns("stability_content"))
  )
}

# ── Server ────────────────────────────────────────────────────────────────────

stabilityServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$no_network_msg <- renderUI({
      if (is.null(rv$network_object))
        div(class = "alert alert-info", icon("info-circle"),
            " Estimate a network in Step 3 first.")
    })

    output$stability_content <- renderUI({
      req(rv$network_object)

      stale <- !is.null(rv$boot_accuracy) &&
               !is.null(rv$stability_est_id) &&
               rv$stability_est_id != (rv$estimation_id %||% 0L)

      tagList(
        if (stale) stale_banner("Stability results") else NULL,
        navset_card_tab(

        # ── Tab 1: Edge accuracy ─────────────────────────────────────────────
        nav_panel(
          "Edge Accuracy (Bootstrap CIs)",
          icon = bsicons::bs_icon("arrows-expand"),

          layout_sidebar(
            sidebar = sidebar(
              width = 260,
              sliderInput(ns("n_boots_acc"), "Bootstrap samples (B):",
                          500, 2000, 1000, 100),
              uiOutput(ns("time_est_acc")),
              actionButton(ns("run_accuracy"), "Run Edge Bootstrap",
                           class = "btn-primary w-100", icon = icon("play")),
              uiOutput(ns("acc_progress_ui")),
              div(
                class = "d-flex align-items-center gap-2 mt-1",
                bsicons::bs_icon("cpu"),
                numericInput(ns("n_cores_ui"), NULL,
                             value = isolate(rv$n_cores %||% 1L),
                             min = 1L, max = parallel::detectCores(logical = TRUE),
                             step = 1L, width = "65px"),
                span(class = "small text-muted", "cores")
              ),
              uiOutput(ns("accuracy_status")),
              tags$hr(),
              checkboxInput(ns("show_only_nonzero"), "Show only non-zero edges", TRUE),
              sliderInput(ns("ci_plot_width"),  "Plot text size:", 6, 16, 10, 1),
              tags$hr(),
              tags$b("Plot elements:", class = "small d-block mb-1"),
              checkboxInput(ns("show_sig_points"), "Significance dots (green/grey)", value = TRUE),
              checkboxInput(ns("show_mean_bar"),   "Mean estimate bar", value = TRUE),
              checkboxInput(ns("show_ci_bars"),    "CI error bars", value = TRUE)
            ),
            div(
              uiOutput(ns("boot_error_diag_acc")),
              uiOutput(ns("accuracy_summary")),
              plotOutput(ns("ci_plot"), height = "auto"),
              div(
                class = "mt-2 d-flex gap-2",
                downloadButton(ns("dl_ci_png"),  "PNG",  class = "btn-sm btn-outline-secondary"),
                downloadButton(ns("dl_ci_csv"),  "CSV",  class = "btn-sm btn-outline-secondary")
              ),
              card(
                class = "mt-3 border-0 bg-light",
                card_body(
                  class = "small p-3",
                  tags$p(
                    tags$b("What this plot shows: "),
                    "Each row is one network edge. The horizontal bar is the 95% confidence interval
                     across ", tags$b("B bootstrap samples"), " — the range of edge weights seen when
                     your data are randomly resampled. Narrow bars = reliable estimate;
                     wide bars = high uncertainty."
                  ),
                  tags$p(
                    tags$b("Green dots"), " = CI excludes zero (edge is reliably non-zero). ",
                    tags$b("Grey dots"), " = CI includes zero (edge may not be distinguishable from zero)."
                  ),
                  tags$p(
                    tags$b("Mean CI Width"), " (shown above): values < 0.2 indicate good precision;
                     0.2–0.4 = moderate uncertainty; > 0.4 = high uncertainty — note in manuscript. ",
                    tags$a("Epskamp et al. (2018)",
                           href = "https://doi.org/10.3758/s13428-017-0862-1",
                           target = "_blank"),
                    " recommend reporting mean CI width alongside network figures."
                  )
                )
              )
            )
          )
        ),

        # ── Tab 2: Edge difference testing ───────────────────────────────────
        nav_panel(
          "Edge Difference Tests",
          icon = bsicons::bs_icon("arrows-collapse"),

          uiOutput(ns("diff_test_ui")),
          card(
            class = "mt-3 border-0 bg-light",
            card_body(
              class = "small p-3",
              tags$p(
                tags$b("What this shows: "),
                "Two edges that look different in your network may not be statistically
                 distinguishable once sampling variability is accounted for. This matrix
                 compares every pair of edges using their bootstrap distributions."
              ),
              tags$p(
                tags$b("Black cell"), " = the two edges differ significantly (their bootstrap
                 distributions do not overlap). ",
                tags$b("Grey cell"), " = no reliable difference. The diagonal shows
                 CI width for each individual edge (not a significance test)."
              ),
              tags$p(
                "Interpretation: do not rank or compare individual edge weights unless the
                 difference test confirms they are distinguishable. See ",
                tags$a("Epskamp et al. (2018)",
                       href = "https://doi.org/10.3758/s13428-017-0862-1",
                       target = "_blank"), "."
              )
            )
          )
        ),

        # ── Tab 3: Case-dropping stability ───────────────────────────────────
        nav_panel(
          "Centrality Stability (Case-Dropping)",
          icon = bsicons::bs_icon("person-dash"),

          layout_sidebar(
            sidebar = sidebar(
              width = 260,
              sliderInput(ns("n_boots_stab"), "Bootstrap samples (B):",
                          500, 2000, 1000, 100),
              uiOutput(ns("time_est_stab")),
              checkboxGroupInput(
                ns("stab_measures"),
                "Centrality measures:",
                choices  = c("Strength"              = "strength",
                             "Expected Influence"    = "expectedInfluence",
                             "Betweenness"           = "betweenness",
                             "Closeness"             = "closeness"),
                selected = c("strength", "expectedInfluence")
              ),
              actionButton(ns("run_stability"), "Run Case-Dropping Bootstrap",
                           class = "btn-primary w-100", icon = icon("play")),
              uiOutput(ns("stab_progress_ui")),
              uiOutput(ns("cores_display")),
              uiOutput(ns("stability_run_status")),
              tags$hr(),
              tags$b("Line colours:", class = "small d-block mb-1"),
              div(class = "d-flex align-items-center gap-2 mb-1",
                  colourpicker::colourInput(ns("col_strength"), "Strength", value = "#2980b9", showColour = "background"),
                  tags$span(class = "small", "Strength")),
              div(class = "d-flex align-items-center gap-2 mb-1",
                  colourpicker::colourInput(ns("col_ei"), "Exp. Influence", value = "#27ae60", showColour = "background"),
                  tags$span(class = "small", "Exp. Influence")),
              div(class = "d-flex align-items-center gap-2 mb-1",
                  colourpicker::colourInput(ns("col_between"), "Betweenness", value = "#e74c3c", showColour = "background"),
                  tags$span(class = "small", "Betweenness")),
              div(class = "d-flex align-items-center gap-2 mb-1",
                  colourpicker::colourInput(ns("col_close"), "Closeness", value = "#8e44ad", showColour = "background"),
                  tags$span(class = "small", "Closeness"))
            ),
            div(
              uiOutput(ns("boot_error_diag_stab")),
              uiOutput(ns("cs_dashboard")),
              tags$hr(),
              plotOutput(ns("stability_plot"), height = "400px"),
              div(
                class = "mt-2 d-flex gap-2",
                downloadButton(ns("dl_stab_png"), "PNG",  class = "btn-sm btn-outline-secondary"),
                downloadButton(ns("dl_stab_csv"), "CSV",  class = "btn-sm btn-outline-secondary")
              ),
              card(
                class = "mt-3 border-0 bg-light",
                card_body(
                  class = "small p-3",
                  tags$p(
                    tags$b("What this checks: "),
                    "Drops an increasing proportion of participants (10%, 20%, … 80%), re-estimates
                     the network each time, and measures whether centrality rankings remain stable.
                     The ", tags$b("CS-coefficient"), " (Correlation Stability coefficient) is the
                     largest proportion of cases that can be dropped while keeping average
                     rank-order correlation ≥ 0.70. Higher CS = more stable."
                  ),
                  tags$p(class = "mb-1", tags$b("CS thresholds (", tags$a("Epskamp et al., 2018",
                    href = "https://doi.org/10.3758/s13428-017-0862-1", target = "_blank"), "):"),
                  ),
                  tags$ul(class = "mb-2",
                    tags$li(tags$b("CS ≥ 0.50"), " — Excellent: centrality can be interpreted"),
                    tags$li(tags$b("CS 0.25–0.50"), " — Adequate: interpret cautiously, note limitation"),
                    tags$li(tags$b("CS < 0.25"), " — Poor: do NOT interpret centrality rankings")
                  ),
                  div(class = "alert alert-warning py-2 mb-0 small",
                      bsicons::bs_icon("exclamation-triangle"),
                      " CS < 0.25 means your sample is too small or your network too variable
                        to report stable centrality rankings. This finding itself should be
                        reported as a limitation.")
                )
              )
            )
          )
        )
        )
      )
    }
    )
  }
  )
}
