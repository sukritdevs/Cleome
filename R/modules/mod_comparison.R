# Module 10 — Network Comparison
# Supports: within-dataset group split (2 groups) · multi-group (N groups) ·
#           cross-dataset · sub-network (variable subsets)

# ── UI ────────────────────────────────────────────────────────────────────────

comparisonUI <- function(id) {
  ns <- NS(id)
  tagList(
    h4("Step 10 — Network Comparison", class = "mb-3"),
    uiOutput(ns("gate_msg")),
    uiOutput(ns("comparison_ui"))
  )
}

# ── Server ────────────────────────────────────────────────────────────────────

comparisonServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Reactive state ────────────────────────────────────────────────────────
    net_matrix_A       <- reactiveVal(NULL)
    net_matrix_B       <- reactiveVal(NULL)
    raw_data_A         <- reactiveVal(NULL)
    raw_data_B         <- reactiveVal(NULL)
    label_A            <- reactiveVal("Network A")
    label_B            <- reactiveVal("Network B")
    nct_res            <- reactiveVal(NULL)
    bridge_compare_res <- reactiveVal(NULL)
    networks_ready     <- reactiveVal(FALSE)

    # Multi-group state
    net_matrices_multi <- reactiveVal(list())
    raw_data_multi     <- reactiveVal(list())
    group_labels_multi <- reactiveVal(character())

    # ── Gate ──────────────────────────────────────────────────────────────────
    output$gate_msg <- renderUI({
      if (is.null(rv$data))
        div(class = "alert alert-info",
            bsicons::bs_icon("info-circle"),
            " Import data in Step 1 first.")
    })

    # ── Main UI ───────────────────────────────────────────────────────────────
    output$comparison_ui <- renderUI({
      req(rv$data)

      tagList(
        layout_columns(
          col_widths = c(5, 7),

          # ── LEFT: design panel ─────────────────────────────────────────────
          tagList(
            card(
              card_header(tags$b("1. What would you like to compare?")),
              card_body(
                radioButtons(
                  ns("comp_type"),
                  label = NULL,
                  choices = c(
                    "Split data by group — 2 groups (NCT available)"     = "within",
                    "Split data by group — all N groups (multi-network)"  = "multigroup",
                    "Compare to a second uploaded dataset"                = "cross",
                    "Compare two variable subsets (sub-networks)"         = "subnet"
                  ),
                  selected = "within"
                )
              )
            ),

            uiOutput(ns("config_ui")),
            uiOutput(ns("estimation_ui")),

            card(
              class = "mt-2",
              card_header(tags$b("4. Choose analysis methods")),
              card_body(
                uiOutput(ns("method_checkboxes")),
                uiOutput(ns("method_info"))
              )
            ),

            uiOutput(ns("bridge_compare_settings_ui")),

            div(
              class = "mt-3 d-grid",
              actionButton(ns("run_comparison"), "Run Comparison",
                           class = "btn-primary btn-lg", icon = icon("play"))
            )
          ),

          # ── RIGHT: results ─────────────────────────────────────────────────
          uiOutput(ns("results_ui"))
        )
      )
    })

    # ── Config UI ─────────────────────────────────────────────────────────────
    output$config_ui <- renderUI({
      req(rv$data, input$comp_type)
      df   <- rv$data_processed %||% rv$data
      type <- input$comp_type

      card(
        class = "mt-2",
        card_header(tags$b("2. Define your comparison")),
        card_body(

          if (type == "within") {
            tagList(
              tags$p(class = "small text-muted mb-2",
                     "Select a grouping column. The data will be split on the first two levels and a separate network estimated for each. NCT is available for 2-group comparisons."),
              selectInput(ns("group_var"), "Grouping variable:",
                choices = c("— select —" = "none",
                  setNames(
                    names(rv$data)[sapply(rv$data, function(x) { u <- length(unique(na.omit(x))); u >= 2 && u <= 20 })],
                    names(rv$data)[sapply(rv$data, function(x) { u <- length(unique(na.omit(x))); u >= 2 && u <= 20 })]
                  ))),
              uiOutput(ns("group_size_info"))
            )

          } else if (type == "multigroup") {
            tagList(
              tags$p(class = "small text-muted mb-2",
                     "Select a grouping column with 2–10 levels. A separate network will be estimated for each group, with individual centrality profiles and bridge analysis. NCT is only available for 2-group comparisons."),
              selectInput(ns("multi_group_var"), "Grouping variable:",
                choices = c("— select —" = "none",
                  setNames(
                    names(rv$data)[sapply(rv$data, function(x) { u <- length(unique(na.omit(x))); u >= 2 && u <= 10 })],
                    names(rv$data)[sapply(rv$data, function(x) { u <- length(unique(na.omit(x))); u >= 2 && u <= 10 })]
                  ))),
              uiOutput(ns("multi_group_size_info"))
            )

          } else if (type == "cross") {
            tagList(
              tags$p(class = "small text-muted mb-2",
                     "Upload a second dataset to compare against. Variables present in only one dataset will be excluded."),
              fileInput(ns("file_b"), "Second dataset:",
                        accept = c(".csv", ".xlsx", ".xls", ".sav", ".dta", ".rds"),
                        buttonLabel = "Browse…", placeholder = "CSV, Excel, SPSS, Stata, R"),
              uiOutput(ns("cross_column_info"))
            )

          } else {  # subnet
            req(rv$var_manifest)
            incl_vars <- names(Filter(function(v) isTRUE(v$include), rv$var_manifest))
            if (length(incl_vars) < 4) incl_vars <- colnames(rv$data)
            tagList(
              tags$p(class = "small text-muted mb-2",
                     "Select two variable subsets to estimate as separate networks within the same sample. NCT is not applicable when variable sets differ."),
              pickerInput(ns("subnet_a"), "Network A variables:", choices = incl_vars,
                          selected = head(incl_vars, ceiling(length(incl_vars)/2)),
                          multiple = TRUE, options = list(`live-search` = TRUE, `actions-box` = TRUE)),
              pickerInput(ns("subnet_b"), "Network B variables:", choices = incl_vars,
                          selected = tail(incl_vars, floor(length(incl_vars)/2)),
                          multiple = TRUE, options = list(`live-search` = TRUE, `actions-box` = TRUE)),
              uiOutput(ns("subnet_info"))
            )
          }
        )
      )
    })

    # ── Group size infos ──────────────────────────────────────────────────────
    output$group_size_info <- renderUI({
      req(rv$data, input$group_var, input$group_var != "none")
      df  <- rv$data_processed %||% rv$data
      gv  <- df[[input$group_var]]
      lvs <- sort(unique(na.omit(gv)))[1:2]
      n1  <- sum(gv == lvs[1], na.rm = TRUE)
      n2  <- sum(gv == lvs[2], na.rm = TRUE)
      layout_columns(col_widths = c(6, 6),
        div(class = "text-center border rounded p-2 mt-2",
            div(class = "text-muted small", paste0("Group A: ", lvs[1])),
            div(class = paste0("fw-bold ", n_size_class(n1)), paste0("N = ", n1)),
            div(class = "small text-muted", n_size_label(n1))),
        div(class = "text-center border rounded p-2 mt-2",
            div(class = "text-muted small", paste0("Group B: ", lvs[2])),
            div(class = paste0("fw-bold ", n_size_class(n2)), paste0("N = ", n2)),
            div(class = "small text-muted", n_size_label(n2)))
      )
    })

    output$multi_group_size_info <- renderUI({
      req(rv$data, input$multi_group_var, input$multi_group_var != "none")
      df  <- rv$data_processed %||% rv$data
      gv  <- df[[input$multi_group_var]]
      lvs <- sort(unique(na.omit(gv)))
      if (length(lvs) > 10) {
        return(div(class = "alert alert-warning small mt-1",
                   bsicons::bs_icon("exclamation-triangle"),
                   sprintf(" Variable has %d levels — too many for multi-network analysis. Please choose a variable with ≤ 10 levels.", length(lvs))))
      }
      tags_list <- lapply(lvs, function(lv) {
        n <- sum(gv == lv, na.rm = TRUE)
        div(class = "text-center border rounded p-2",
            div(class = "text-muted small text-truncate", as.character(lv)),
            div(class = paste0("fw-bold ", n_size_class(n)), paste0("N=", n)),
            div(class = "small text-muted", n_size_label(n)))
      })
      div(
        class = "mt-2",
        div(class = "small fw-semibold mb-1", sprintf("%d groups detected:", length(lvs))),
        div(class = "d-flex flex-wrap gap-1", tags_list)
      )
    })

    # ── Cross-dataset info ────────────────────────────────────────────────────
    output$cross_column_info <- renderUI({
      req(input$file_b)
      df_b <- tryCatch(as.data.frame(rio::import(input$file_b$datapath)), error = function(e) NULL)
      if (is.null(df_b)) return(div(class = "alert alert-danger small mt-1", "Could not read file."))
      df_a <- rv$data_processed %||% rv$data
      if (!is.null(rv$var_manifest)) {
        incl <- names(Filter(function(v) isTRUE(v$include), rv$var_manifest))
        df_a <- df_a[, intersect(incl, colnames(df_a)), drop = FALSE]
      }
      df_a   <- df_a[, sapply(df_a, is.numeric), drop = FALSE]
      shared <- intersect(colnames(df_a), colnames(df_b))
      only_a <- setdiff(colnames(df_a), colnames(df_b))
      only_b <- setdiff(colnames(df_b), colnames(df_a))
      div(class = "mt-2",
        layout_columns(col_widths = c(4, 4, 4),
          div(class = "text-center border rounded p-2",
              div(class = "text-muted small", "Shared variables"),
              div(class = "fw-bold fs-5 text-success", length(shared))),
          div(class = "text-center border rounded p-2",
              div(class = "text-muted small", "Only in Dataset A"),
              div(class = "fw-bold fs-5 text-warning", length(only_a))),
          div(class = "text-center border rounded p-2",
              div(class = "text-muted small", "Only in Dataset B"),
              div(class = "fw-bold fs-5 text-warning", length(only_b)))
        ),
        if (length(shared) < 3)
          div(class = "alert alert-danger small mt-2", bsicons::bs_icon("x-circle"),
              " Fewer than 3 shared variables — need at least 3.")
        else
          div(class = "alert alert-success small mt-2", bsicons::bs_icon("check-circle"),
              sprintf(" %d shared variables will be used.", length(shared)))
      )
    })

    # ── Sub-network info ──────────────────────────────────────────────────────
    output$subnet_info <- renderUI({
      req(input$subnet_a, input$subnet_b)
      nA <- length(input$subnet_a); nB <- length(input$subnet_b)
      ov <- length(intersect(input$subnet_a, input$subnet_b))
      div(class = "mt-2 small text-muted",
          sprintf("Network A: %d variables · Network B: %d variables", nA, nB),
          if (ov > 0) sprintf(" · %d shared", ov) else " · No overlap",
          if (nA < 3 || nB < 3)
            div(class = "alert alert-warning mt-1", "Each sub-network needs ≥ 3 variables."))
    })

    # ── Estimation settings ───────────────────────────────────────────────────
    output$estimation_ui <- renderUI({
      req(input$comp_type)
      card(
        class = "mt-2",
        card_header(tags$b("3. Estimation settings")),
        card_body(
          tags$p(class = "small text-muted mb-2",
                 "All networks are estimated using EBICglasso with the same settings for comparability."),
          sliderInput(ns("gamma"), "EBIC gamma:", 0, 0.5, 0.5, 0.05),
          div(class = "small text-muted",
              "γ = 0.5 (conservative, sparser). γ = 0 (less penalisation, more edges). See ",
              tags$a("Foygel & Drton (2010)", href = REFS$foygel_ebic[2], target = "_blank"), "."),
          if (!input$comp_type %in% c("subnet", "multigroup")) {
            div(class = "mt-2",
                checkboxInput(ns("incl_all_vars"),
                              "Include ALL numeric variables (ignore Step 1 selection)",
                              value = FALSE),
                tags$p(class = "small text-muted",
                       "By default, only variables marked as included in Step 1 are used."))
          }
        )
      )
    })

    # ── Method checkboxes ─────────────────────────────────────────────────────
    output$method_checkboxes <- renderUI({
      req(input$comp_type)
      is_subnet    <- input$comp_type == "subnet"
      is_multi     <- input$comp_type == "multigroup"
      nct_avail    <- requireNamespace("NetworkComparisonTest", quietly = TRUE)
      nct_eligible <- !is_subnet && !is_multi
      nt_avail     <- requireNamespace("networktools", quietly = TRUE)
      comms_ready  <- !is.null(rv$community_membership)

      tagList(
        if (nct_eligible && nct_avail)
          checkboxInput(ns("do_nct"), "Network Comparison Test (NCT)", value = TRUE),
        if (nct_eligible && !nct_avail)
          div(class = "text-muted small mb-1",
              bsicons::bs_icon("x-circle"), " NCT not available — install ",
              tags$code("NetworkComparisonTest")),
        if (!nct_eligible)
          div(class = "text-muted small mb-1",
              bsicons::bs_icon("info-circle"),
              if (is_multi) " NCT is only available for 2-group comparisons."
              else " NCT requires identical variable sets — not available for sub-network comparison."),
        checkboxInput(ns("do_visual"),     "Visual comparison (network plot grid)",      value = TRUE),
        checkboxInput(ns("do_centrality"), "Centrality profile comparison",               value = TRUE),
        if (is_multi)
          checkboxInput(ns("do_bridge"), "Bridge centrality per group (requires Step 7 communities)", value = FALSE),
        if (nct_eligible && nt_avail && comms_ready)
          checkboxInput(ns("do_bridge_compare"),
                        "Bridge centrality comparison with permutation test (bootstrap CIs + Holm-corrected group difference)",
                        value = FALSE),
        if (nct_eligible && !nt_avail)
          div(class = "text-muted small mb-1",
              bsicons::bs_icon("x-circle"), " Bridge comparison not available — install ",
              tags$code("networktools")),
        if (nct_eligible && nt_avail && !comms_ready)
          div(class = "text-muted small mb-1",
              bsicons::bs_icon("info-circle"),
              " Bridge comparison requires a fixed community partition — run Step 7 (Communities) first.")
      )
    })

    # ── Method info ───────────────────────────────────────────────────────────
    output$method_info <- renderUI({
      req(input$comp_type)
      is_subnet <- input$comp_type == "subnet"
      is_multi  <- input$comp_type == "multigroup"
      nct_avail <- requireNamespace("NetworkComparisonTest", quietly = TRUE)
      nct_eligible <- !is_subnet && !is_multi

      tagList(
        tags$hr(),
        if (!is_subnet && !is_multi && nct_avail) div(class = "mb-3",
          tags$b("Network Comparison Test (NCT)", class = "small"),
          tags$p(class = "small text-muted mb-1",
            "Permutation-based test comparing two networks on: (1) ", tags$b("global strength invariance"),
            "; (2) ", tags$b("network structure invariance"), "; and (3) ", tags$b("edge-specific invariance"),
            " (Holm-corrected). Group labels are randomly permuted under the null."),
          tags$small(tags$a(REFS$van_borkulo_nct[1], href = REFS$van_borkulo_nct[2], target = "_blank"))
        ),
        div(class = "mb-3",
          tags$b("Visual comparison", class = "small"),
          tags$p(class = "small text-muted mb-1",
            "Renders all networks using the same edge weight scale so thickness is directly comparable. Spring layout is computed independently per network.")),
        div(class = "mb-3",
          tags$b("Centrality profile comparison", class = "small"),
          tags$p(class = "small text-muted mb-1",
            if (is_multi)
              "Computes node strength (and other measures) for each group and displays overlaid bar charts. Spearman rank correlation between every pair of groups is reported."
            else if (!is_subnet)
              tags$span("Computes node strength for both networks with the ", tags$b("Spearman rank correlation"),
                        " of centrality orderings. High ρ (> 0.70) = consistent rankings across groups.")
            else
              "Shows strength centrality per network for qualitative inspection (variable sets differ)."
          )
        ),
        if (nct_eligible) div(class = "mb-3",
          tags$b("Bridge centrality comparison", class = "small"),
          tags$p(class = "small text-muted mb-1",
            "Fixes the community partition from Step 7 (the same partition for both groups — bridge centrality is only ",
            "interpretable relative to a fixed community structure, ",
            tags$a(REFS$jones_bridge[1], href = REFS$jones_bridge[2], target = "_blank"),
            "), computes bridge centrality per group, bootstraps each group's network to get a 95% CI per node, and runs ",
            "a permutation test (group labels shuffled, bridge-EI difference recomputed per shuffle) exactly parallel to ",
            "NCT's own approach, Holm-corrected across nodes.")),
        div(class = "alert alert-warning", style = "font-size:0.82rem;",
            bsicons::bs_icon("exclamation-triangle-fill"), " ",
            tags$b("Important: "),
            "NCT assumes comparable sample sizes, same variables, and equivalent measurement. Comparing networks from different instruments is methodologically questionable even if NCT returns p-values. Cross-sectional networks assume ergodicity — likely violated in psychological contexts. ",
            tags$a("Fisher et al. (2018)", href = REFS$fisher_idiographic[2], target = "_blank"), ".")
      )
    })

    # ── Bridge comparison settings ────────────────────────────────────────────
    output$bridge_compare_settings_ui <- renderUI({
      req(isTRUE(input$do_bridge_compare))
      card(
        class = "mt-2",
        card_header(tags$b("Bridge comparison settings")),
        card_body(
          div(class = "small text-muted mb-2",
              "Bridge Strength, Betweenness, and both Expected Influence (1-step / 2-step) are all computed in the ",
              "same run — pick which one to view after results are ready, no need to re-run for each."),
          layout_columns(
            col_widths = c(6, 6),
            sliderInput(ns("bc_nboot"), "Bootstrap resamples per group (CI):", 100, 1000, 250, 50),
            sliderInput(ns("bc_nperm"), "Permutations (group-difference test):", 100, 2000, 500, 100)
          ),
          div(class = "small text-muted",
              "Both loops re-estimate an EBICglasso network each iteration, so this is the slowest option here — ",
              "expect roughly ", tags$b(textOutput(ns("bc_time_est"), inline = TRUE)), " with current settings.")
        )
      )
    })

    output$bc_time_est <- renderText({
      req(input$bc_nboot, input$bc_nperm)
      # ~2 EBICglasso fits per bootstrap iter (one per group), ~2 per permutation
      secs <- (input$bc_nboot * 2 + input$bc_nperm * 2) * 0.15
      if (secs < 60) sprintf("%ds", round(secs)) else sprintf("%.1f min", secs / 60)
    })

    # ── Run comparison ────────────────────────────────────────────────────────
    observeEvent(input$run_comparison, {
      req(rv$data, input$comp_type)

      net_matrix_A(NULL); net_matrix_B(NULL)
      raw_data_A(NULL);   raw_data_B(NULL)
      nct_res(NULL);      networks_ready(FALSE)
      bridge_compare_res(NULL)
      net_matrices_multi(list()); raw_data_multi(list()); group_labels_multi(character())

      df_full <- rv$data_processed %||% rv$data
      type    <- input$comp_type
      gamma   <- input$gamma %||% 0.5

      get_net_cols <- function(df) {
        use_all <- isTRUE(input$incl_all_vars) || type %in% c("subnet", "multigroup")
        if (!use_all && !is.null(rv$var_manifest)) {
          incl <- names(Filter(function(v) isTRUE(v$include), rv$var_manifest))
          df   <- df[, intersect(incl, colnames(df)), drop = FALSE]
        }
        df[, sapply(df, is.numeric), drop = FALSE]
      }

      withProgress(message = "Estimating networks…", value = 0, {
        tryCatch({

          # ── Within (2-group) ────────────────────────────────────────────────
          if (type == "within") {
            req(input$group_var, input$group_var != "none")
            df_net <- get_net_cols(df_full)
            gv     <- df_full[[input$group_var]]
            lvs    <- sort(unique(na.omit(gv)))[1:2]
            g1 <- df_net[!is.na(gv) & gv == lvs[1], , drop = FALSE]
            g2 <- df_net[!is.na(gv) & gv == lvs[2], , drop = FALSE]
            if (nrow(g1) < 20 || nrow(g2) < 20)
              showNotification("One group has < 20 observations — estimates may be unreliable.", type = "warning")
            incProgress(0.2, "Estimating network A…")
            nA <- bootnet::estimateNetwork(g1, default = "EBICglasso", tuning = gamma, verbose = FALSE)
            incProgress(0.5, "Estimating network B…")
            nB <- bootnet::estimateNetwork(g2, default = "EBICglasso", tuning = gamma, verbose = FALSE)
            net_matrix_A(nA$graph); net_matrix_B(nB$graph)
            raw_data_A(g1);         raw_data_B(g2)
            label_A(paste0("Group: ", lvs[1])); label_B(paste0("Group: ", lvs[2]))

          # ── Multi-group (N groups) ───────────────────────────────────────────
          } else if (type == "multigroup") {

          networks_ready(TRUE)
          incProgress(1, "Done")
          n_nets <- if (type == "multigroup") length(net_matrices_multi()) else 2
          showNotification(sprintf("Comparison complete — %d network(s) estimated.", n_nets), type = "message")

    output$multi_network_plot <- renderPlot({ req(networks_ready()); draw_multi_networks() })

    output$side_by_side_plot <- renderPlot({ req(networks_ready()); draw_side_by_side() })

    multi_group_palette <- c("#2980b9", "#e74c3c", "#27ae60", "#f39c12",
                              "#8e44ad", "#16a085", "#d35400", "#c0392b", "#1abc9c", "#7f8c8d")

    output$centrality_comparison_plot <- renderPlot({ req(networks_ready()); draw_centrality_plot() })

    output$multi_bridge_plot <- renderPlot({ req(networks_ready()); draw_multi_bridge() })

    output$bridge_compare_plot <- renderPlot({ req(bridge_compare_res()); draw_bridge_compare() })

n_size_class <- function(n) {
  if (n < 100) "text-danger" else if (n < 250) "text-warning" else "text-success"
}

n_size_label <- function(n) {
  if (n < 100) "Very small" else if (n < 250) "Moderate" else "Adequate"
}

`%||%` <- function(a, b) if (!is.null(a) && !identical(a, "")) a else b

          }
        }
        )
      }
      )
    }
    )
  }
  )
}
