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
  )
}
