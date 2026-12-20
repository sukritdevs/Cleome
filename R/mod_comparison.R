#' @include mod_predictability.R
NULL

# Module 10 — Network Comparison
# Supports: within-dataset group split (2 groups) · multi-group (N groups) ·
#           cross-dataset · sub-network (variable subsets)

# ── k-group NCT extension ─────────────────────────────────────────────────────
# NetworkComparisonTest::NCT() itself is inherently pairwise (van Borkulo et
# al., 2022) — there is no established "k-group NCT". What was actually
# missing per FUTURE_PLANS.md ("a k-group extension (with appropriate
# multiple-comparison correction) would remove the need to run several
# pairwise comparisons manually") was running NCT once for every pair of
# groups AND correcting across that whole family of tests, rather than the
# user re-running the 2-group "within" mode C(k,2) times by hand and eyeballing
# significance at the uncorrected alpha = .05 level each time.
#
# Pulled out as a pure formatting/correction function (top-level, no Shiny or
# NetworkComparisonTest dependency) so it's directly testable: the caller runs
# NCT() once per pair (that part genuinely needs the optional
# NetworkComparisonTest package and is done in comparisonServer() below) and
# passes the raw per-pair statistics in here for Holm correction + tabulation.
#'
#' @param group1, group2 Character vectors (same length, one entry per pair)
#'   naming each pair's two groups.
#' @param glstrinv_real, glstrinv_pval  Numeric vectors: each pair's observed
#'   global strength difference / raw (uncorrected) p-value.
#' @param nwinv_real, nwinv_pval        Same, for network structure invariance.
#' @return A data.frame with one row per pair, both test families' raw AND
#'   Holm-corrected (across ALL pairs tested, i.e. the whole family) p-values,
#'   or NULL if no pairs were supplied.
build_pairwise_nct_summary <- function(group1, group2,
                                        glstrinv_real, glstrinv_pval,
                                        nwinv_real, nwinv_pval) {
  n <- length(group1)
  if (n == 0) return(NULL)
  stopifnot(
    length(group2) == n, length(glstrinv_real) == n, length(glstrinv_pval) == n,
    length(nwinv_real) == n, length(nwinv_pval) == n
  )

  data.frame(
    Group_1                  = group1,
    Group_2                  = group2,
    Global_Strength_Diff     = round(glstrinv_real, 4),
    Global_Strength_p        = round(glstrinv_pval, 4),
    Global_Strength_p_Holm   = round(stats::p.adjust(glstrinv_pval, method = "holm"), 4),
    Network_Structure_Diff   = round(nwinv_real, 4),
    Network_Structure_p      = round(nwinv_pval, 4),
    Network_Structure_p_Holm = round(stats::p.adjust(nwinv_pval, method = "holm"), 4),
    stringsAsFactors = FALSE
  )
}

# ── UI ────────────────────────────────────────────────────────────────────────

comparisonUI <- function(id) {
  ns <- NS(id)
  tagList(
    page_header("comparison"),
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
    adj_cor_res        <- reactiveVal(NULL)
    bridge_compare_res <- reactiveVal(NULL)
    centrality_compare_res <- reactiveVal(NULL)
    bridge_compare_error      <- reactiveVal(NULL)
    centrality_compare_error <- reactiveVal(NULL)
    custom_perm_res    <- reactiveVal(NULL)
    networks_ready     <- reactiveVal(FALSE)

    # output$method_checkboxes below is a single renderUI whose deps include
    # input$comp_type and rv$community_membership — EVERY checkbox inside it
    # (including "Bridge centrality comparison…") gets torn down and rebuilt
    # from a hardcoded `value = ...` literal whenever either changes, e.g.
    # switching comp_type while exploring options, or simply re-running Step
    # 7 Communities in another tab (this module's server runs continuously
    # regardless of which tab is visible). That silently reverted a checkbox
    # the user HAD checked back to unchecked before "Run Comparison" was
    # ever clicked — the reported "Bridge comparison was not run" message
    # even though bridge comparison genuinely was enabled at some point.
    # Fix: track each checkbox's last-known value here, independent of the
    # renderUI's own lifecycle, and rebuild each checkbox from THIS instead
    # of a hardcoded default.
    method_checkbox_state <- reactiveValues(
      do_nct = TRUE, do_visual = TRUE, do_centrality = TRUE, do_bridge = FALSE,
      do_bridge_compare = FALSE, do_centrality_compare = FALSE
    )
    observeEvent(input$do_nct,               { method_checkbox_state$do_nct               <- input$do_nct })
    observeEvent(input$do_visual,             { method_checkbox_state$do_visual             <- input$do_visual })
    observeEvent(input$do_centrality,         { method_checkbox_state$do_centrality         <- input$do_centrality })
    observeEvent(input$do_bridge,             { method_checkbox_state$do_bridge             <- input$do_bridge })
    observeEvent(input$do_bridge_compare,     { method_checkbox_state$do_bridge_compare     <- input$do_bridge_compare })
    observeEvent(input$do_centrality_compare, { method_checkbox_state$do_centrality_compare <- input$do_centrality_compare })

    # Multi-group state
    net_matrices_multi <- reactiveVal(list())
    raw_data_multi     <- reactiveVal(list())
    group_labels_multi <- reactiveVal(character())
    multi_nct_res       <- reactiveVal(NULL)
    multi_nct_error     <- reactiveVal(NULL)
    multi_nct_running   <- reactiveVal(FALSE)
    multi_nct_start_time <- reactiveVal(NULL)

    # ── Gate ──────────────────────────────────────────────────────────────────
    output$gate_msg <- renderUI({
      if (is.null(rv$data))
        div(class = "alert alert-info",
            bsicons::bs_icon("info-circle"),
            " Import data in Import first.")
    })

    # ── Main UI ───────────────────────────────────────────────────────────────
    output$comparison_ui <- renderUI({
      req(rv$data)

      tagList(
        if (isTRUE((rv$network_method %||% "") == "mgm")) div(
          class = "alert alert-warning d-flex gap-2 align-items-start mb-3",
          bsicons::bs_icon("exclamation-triangle-fill", class = "fs-5 mt-1 flex-shrink-0"),
          div(
            tags$b("This tab does not use your MGM model. "),
            tags$p(class = "mb-0 small mt-1",
              "The Network Comparison Test and the group / subgroup comparisons below
               re-estimate EBICglasso Gaussian networks from the raw data regardless of the
               method chosen in Estimate. NetworkComparisonTest has no mixed-graphical-model
               mode. Results here are GGM comparisons, not MGM comparisons — report them as
               such, or compare MGM networks outside this tool.")
          )
        ),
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
                    "Random split-half of the sample (replicability check)" = "random",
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
            uiOutput(ns("comp_var_preset_ui")),

            card(
              class = "mt-2",
              card_header(tags$b("4. Choose analysis methods")),
              card_body(
                uiOutput(ns("method_checkboxes")),
                uiOutput(ns("method_info"))
              )
            ),

            uiOutput(ns("bridge_compare_settings_ui")),
            uiOutput(ns("centrality_compare_settings_ui")),

            div(
              class = "mt-3 d-grid",
              actionButton(ns("run_comparison"), "Run Comparison",
                           class = "btn-primary btn-lg", icon = icon("play"))
            )
          ),

          # ── RIGHT: results ─────────────────────────────────────────────────
          uiOutput(ns("results_ui"))
        ),

        # ── Custom permutation test (ad hoc hypothesis, independent of the
        #    two-network comparison workflow above — uses the Step 3 network
        #    directly) ─────────────────────────────────────────────────────
        card(
          class = "mt-4",
          card_header(tags$b("5. Custom Permutation Test (Advanced)")),
          card_body(
            uiOutput(ns("custom_perm_ui"))
          )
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

          } else if (type == "random") {
            tagList(
              div(class = "alert alert-warning small py-2",
                  bsicons::bs_icon("exclamation-triangle"), tags$b(" Limited utility. "), NCT_RANDOM_SPLIT_NOTE),
              tags$p(class = "small mb-2",
                     tags$b("What it is good for: "),
                     "(1) an internal replicability check: if the networks from the two halves have similar edge weights (see the network correlation) and centrality profiles, your structure is unlikely to be a fluke of this particular sample; ",
                     "(2) a sanity check that NCT is not flagging differences where none can exist; ",
                     "(3) a rough feel for how much your estimates change when the sample is roughly halved. ",
                     "Results depend on the particular random split, so re-run with a few different seeds. ",
                     "It does not replace the bootstrap on the Stability page."),
              numericInput(ns("rand_seed"), "Random seed:", value = 42, min = 1, step = 1),
              uiOutput(ns("rand_size_info"))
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
            incl_vars  <- names(Filter(function(v) isTRUE(v$include), rv$var_manifest))
            if (length(incl_vars) < 4) incl_vars <- colnames(rv$data)
            preset_ch  <- c("— none —" = "", preset_choices(rv))
            tagList(
              tags$p(class = "small text-muted mb-2",
                     "Select two variable subsets to estimate as separate networks within the same sample. NCT is not applicable when variable sets differ."),
              layout_columns(
                col_widths = c(8, 4),
                pickerInput(ns("subnet_a"), "Network A variables:", choices = incl_vars,
                            selected = head(incl_vars, ceiling(length(incl_vars)/2)),
                            multiple = TRUE, options = list(`live-search` = TRUE, `actions-box` = TRUE)),
                selectInput(ns("subnet_a_preset"), "Load from preset:", choices = preset_ch)
              ),
              layout_columns(
                col_widths = c(8, 4),
                pickerInput(ns("subnet_b"), "Network B variables:", choices = incl_vars,
                            selected = tail(incl_vars, floor(length(incl_vars)/2)),
                            multiple = TRUE, options = list(`live-search` = TRUE, `actions-box` = TRUE)),
                selectInput(ns("subnet_b_preset"), "Load from preset:", choices = preset_ch)
              ),
              uiOutput(ns("subnet_info"))
            )
          }
        )
      )
    })

    # ── Sub-network mode: "Load from preset" pre-fills the pickers ────────────
    # These do not replace the manual multi-select — they just set its
    # selected values, so users can still hand-tweak afterwards.
    observeEvent(input$subnet_a_preset, {
      req(nchar(input$subnet_a_preset %||% "") > 0)
      incl_vars <- names(Filter(function(v) isTRUE(v$include), rv$var_manifest))
      if (length(incl_vars) < 4) incl_vars <- colnames(rv$data)
      preset_vars <- resolve_preset_variables(rv, input$subnet_a_preset, available_vars = incl_vars)
      dropped <- attr(preset_vars, "dropped")
      if (length(dropped) > 0) {
        showNotification(
          sprintf("Preset '%s': %d variable(s) not available and were skipped: %s",
                  input$subnet_a_preset, length(dropped), paste(dropped, collapse = ", ")),
          type = "warning", duration = 8
        )
      }
      updatePickerInput(session, "subnet_a", selected = preset_vars)
    }, ignoreInit = TRUE)

    observeEvent(input$subnet_b_preset, {
      req(nchar(input$subnet_b_preset %||% "") > 0)
      incl_vars <- names(Filter(function(v) isTRUE(v$include), rv$var_manifest))
      if (length(incl_vars) < 4) incl_vars <- colnames(rv$data)
      preset_vars <- resolve_preset_variables(rv, input$subnet_b_preset, available_vars = incl_vars)
      dropped <- attr(preset_vars, "dropped")
      if (length(dropped) > 0) {
        showNotification(
          sprintf("Preset '%s': %d variable(s) not available and were skipped: %s",
                  input$subnet_b_preset, length(dropped), paste(dropped, collapse = ", ")),
          type = "warning", duration = 8
        )
      }
      updatePickerInput(session, "subnet_b", selected = preset_vars)
    }, ignoreInit = TRUE)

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

    output$rand_size_info <- renderUI({
      req(rv$data)
      df <- rv$data_processed %||% rv$data
      if (!is.null(rv$var_manifest)) {
        incl <- names(Filter(function(v) isTRUE(v$include), rv$var_manifest))
        df <- df[, intersect(incl, colnames(df)), drop = FALSE]
      }
      df <- df[, vapply(df, is.numeric, logical(1)), drop = FALSE]
      n_ok <- sum(complete.cases(df))
      div(class = "small text-muted", sprintf("%d complete cases will be split into two halves of about %d each.", n_ok, floor(n_ok / 2)))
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
                              "Include ALL numeric variables (ignore Import selection)",
                              value = FALSE),
                tags$p(class = "small text-muted",
                       "By default, only variables marked as included in Import are used."))
          }
        )
      )
    })

    # ── Variable subset (preset) selector — same pattern as DAG (Step "DAG") ──
    output$comp_var_preset_ui <- renderUI({
      req(rv$var_manifest)
      choices <- c("All included variables" = "__all__", preset_choices(rv))
      card(
        class = "mt-2",
        card_header(tags$b("Variable Subset (optional)")),
        card_body(
          class = "p-2",
          selectInput(ns("comp_var_preset"), label = "Run this comparison on:",
                      choices = choices, selected = isolate(input$comp_var_preset) %||% "__all__"),
          div(class = "small text-muted",
              "Scopes every network in this comparison to a saved variable preset (from Import) ",
              "instead of all currently included variables. Does not change your Import selections. ",
              "Applied in addition to (not instead of) the sub-network variable pickers below, when using ",
              tags$em("Compare two variable subsets"), ".")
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

      s <- method_checkbox_state  # isolate() not needed for the value= literals below —
                                   # reading reactiveValues here only under renderUI's own
                                   # existing invalidation (comp_type/community_membership),
                                   # not on every checkbox click, since the checkboxes' own
                                   # observeEvent()s above already write here without going
                                   # through this renderUI.

      tagList(
        if (nct_eligible && nct_avail)
          checkboxInput(ns("do_nct"), "Network Comparison Test (NCT)", value = isolate(s$do_nct)),
        if (nct_eligible && !nct_avail)
          div(class = "text-muted small mb-1",
              bsicons::bs_icon("x-circle"), " NCT not available — install ",
              tags$code("NetworkComparisonTest")),
        if (!nct_eligible)
          div(class = "text-muted small mb-1",
              bsicons::bs_icon("info-circle"),
              if (is_multi) " NCT is only available for 2-group comparisons."
              else " NCT requires identical variable sets — not available for sub-network comparison."),
        checkboxInput(ns("do_visual"),     "Visual comparison (network plot grid)",      value = isolate(s$do_visual)),
        checkboxInput(ns("do_centrality"), "Centrality profile comparison",               value = isolate(s$do_centrality)),
        if (is_multi)
          checkboxInput(ns("do_bridge"), "Bridge centrality per group (requires Communities communities)", value = isolate(s$do_bridge)),
        if (nct_eligible && nt_avail && comms_ready)
          checkboxInput(ns("do_bridge_compare"),
                        "Bridge centrality comparison with permutation test (bootstrap CIs + Holm-corrected group difference)",
                        value = isolate(s$do_bridge_compare)),
        if (nct_eligible && !nt_avail)
          div(class = "text-muted small mb-1",
              bsicons::bs_icon("x-circle"), " Bridge comparison not available — install ",
              tags$code("networktools")),
        if (nct_eligible && nt_avail && !comms_ready)
          div(class = "text-muted small mb-1",
              bsicons::bs_icon("info-circle"),
              " Bridge comparison requires a fixed community partition — run Communities first."),
        if (nct_eligible)
          checkboxInput(ns("do_centrality_compare"),
                        "Standard centrality comparison with permutation test (bootstrap CIs + Holm-corrected group difference)",
                        value = isolate(s$do_centrality_compare))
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
            "Fixes the community partition from Communities (the same partition for both groups — bridge centrality is only ",
            "interpretable relative to a fixed community structure, ",
            tags$a(REFS$jones_bridge[1], href = REFS$jones_bridge[2], target = "_blank"),
            "), computes bridge centrality per group, bootstraps each group's network to get a 95% CI per node, and runs ",
            "a permutation test (group labels shuffled, bridge-EI difference recomputed per shuffle) exactly parallel to ",
            "NCT's own approach, Holm-corrected across nodes.")),
        if (nct_eligible) div(class = "mb-3",
          tags$b("Standard centrality comparison", class = "small"),
          tags$p(class = "small text-muted mb-1",
            "The same bootstrap + permutation-test machinery as bridge centrality above, applied instead to ",
            "Strength, Expected Influence, Betweenness, and Closeness (all four computed in one run). Bootstraps ",
            "each group's network for a 95% CI per node per measure, then shuffles group labels to build a ",
            "Holm-corrected p-value for the group difference — a formal difference test for standard centrality ",
            "beyond what NCT itself reports. See ",
            tags$a(REFS$bringmann_centrality[1], href = REFS$bringmann_centrality[2], target = "_blank"), ".")),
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
          div(class = "small mb-2",
              tags$dl(
                class = "mb-2",
                tags$dt("Bootstrap resamples (CI)"),
                tags$dd("Each group's network is re-estimated on B resampled versions of that group's own data, ",
                        "and the spread of bridge values across the B refits becomes the confidence interval. ",
                        tags$a("Efron & Tibshirani (1993)", href = REFS$efron_bootstrap[2], target = "_blank"),
                        " suggest ≥ 1000 resamples for stable percentile CIs in general, but every resample here ",
                        "refits a full EBICglasso network, so applied network studies commonly trade some CI ",
                        "precision for speed — 200–500 is a typical range for exploratory bridge-centrality work ",
                        "(see ", tags$a("Jones, Ma & McNally, 2021", href = REFS$jones_bridge[2], target = "_blank"),
                        "). Increase toward 1000 for a final/publication run if time allows."),
                tags$dt("Permutations (difference test)"),
                tags$dd("Group labels are shuffled and the bridge-value difference recomputed each time, building ",
                        "a null distribution the observed difference is compared against. ",
                        tags$a("van Borkulo et al. (2022)", href = REFS$van_borkulo_nct[2], target = "_blank"),
                        "'s NCT — the standard permutation-based network-comparison test in this literature — uses ",
                        "1000 permutations by default; this is the most common value reported in published network ",
                        "comparisons, though 500 is sometimes used when many networks must be compared.")
              )),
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

    # ── Standard centrality comparison settings ──────────────────────────────
    output$centrality_compare_settings_ui <- renderUI({
      req(isTRUE(input$do_centrality_compare))
      card(
        class = "mt-2",
        card_header(tags$b("Standard centrality comparison settings")),
        card_body(
          div(class = "small text-muted mb-2",
              "Strength, Expected Influence, Betweenness, and Closeness are all computed in the ",
              "same run — pick which one to view after results are ready, no need to re-run for each."),
          layout_columns(
            col_widths = c(6, 6),
            sliderInput(ns("cc_nboot"), "Bootstrap resamples per group (CI):", 100, 1000, 250, 50),
            sliderInput(ns("cc_nperm"), "Permutations (group-difference test):", 100, 2000, 500, 100)
          ),
          div(class = "small mb-2",
              tags$dl(
                class = "mb-2",
                tags$dt("Bootstrap resamples (CI)"),
                tags$dd("Each group's network is re-estimated on B resampled versions of that group's own data, ",
                        "and the spread of centrality values across the B refits becomes the confidence interval. ",
                        tags$a("Efron & Tibshirani (1993)", href = REFS$efron_bootstrap[2], target = "_blank"),
                        " suggest ≥ 1000 resamples for stable percentile CIs in general, but every resample here ",
                        "refits a full EBICglasso network, so applied network studies commonly trade some CI ",
                        "precision for speed — 200–500 is a typical range for exploratory centrality-comparison work ",
                        "(see ", tags$a("Epskamp et al., 2018", href = REFS$epskamp_bootnet[2], target = "_blank"),
                        "). Increase toward 1000 for a final/publication run if time allows."),
                tags$dt("Permutations (difference test)"),
                tags$dd("Group labels are shuffled and the centrality difference recomputed each time, building ",
                        "a null distribution the observed difference is compared against. ",
                        tags$a("van Borkulo et al. (2022)", href = REFS$van_borkulo_nct[2], target = "_blank"),
                        "'s NCT — the standard permutation-based network-comparison test in this literature — uses ",
                        "1000 permutations by default; this is the most common value reported in published network ",
                        "comparisons, though 500 is sometimes used when many networks must be compared.")
              )),
          div(class = "small text-muted",
              "Both loops re-estimate an EBICglasso network each iteration, so this is slow — ",
              "expect roughly ", tags$b(textOutput(ns("cc_time_est"), inline = TRUE)), " with current settings.")
        )
      )
    })

    output$cc_time_est <- renderText({
      req(input$cc_nboot, input$cc_nperm)
      secs <- (input$cc_nboot * 2 + input$cc_nperm * 2) * 0.15
      if (secs < 60) sprintf("%ds", round(secs)) else sprintf("%.1f min", secs / 60)
    })

    # ── Run comparison ────────────────────────────────────────────────────────
    observeEvent(input$run_comparison, {
      req(rv$data, input$comp_type)

      net_matrix_A(NULL); net_matrix_B(NULL)
      raw_data_A(NULL);   raw_data_B(NULL)
      nct_res(NULL);      networks_ready(FALSE)
      adj_cor_res(NULL)
      bridge_compare_res(NULL)
      centrality_compare_res(NULL)
      bridge_compare_error(NULL)
      centrality_compare_error(NULL)
      net_matrices_multi(list()); raw_data_multi(list()); group_labels_multi(character())

      df_full <- rv$data_processed %||% rv$data
      type    <- input$comp_type
      gamma   <- input$gamma %||% 0.5
      record_analysis(rv, "comparison", list(
        type = type, gamma = gamma,
        group_var = if (type == "multigroup") input$multi_group_var else input$group_var,
        do_nct = isTRUE(input$do_nct), nct_iter = 1000, rand_seed = input$rand_seed))

      get_net_cols <- function(df) {
        use_all <- isTRUE(input$incl_all_vars) || type %in% c("subnet", "multigroup")
        if (!use_all && !is.null(rv$var_manifest)) {
          incl <- names(Filter(function(v) isTRUE(v$include), rv$var_manifest))
          df   <- df[, intersect(incl, colnames(df)), drop = FALSE]
        }

        # Variable-preset restriction (optional) — mirrors DAG's "Variable
        # Subset" card. Applied on top of whichever variable set comp_type
        # already resolved to above, so it composes with subnet/multigroup's
        # own "use all variables" behaviour rather than replacing it.
        preset_sel <- input$comp_var_preset %||% "__all__"
        if (!identical(preset_sel, "__all__") && nchar(preset_sel) > 0) {
          preset_vars <- resolve_preset_variables(rv, preset_sel, available_vars = colnames(df))
          dropped     <- attr(preset_vars, "dropped")
          if (length(dropped) > 0) {
            showNotification(
              sprintf("Preset '%s': %d variable(s) not available in the current set and were skipped: %s",
                      preset_sel, length(dropped), paste(dropped, collapse = ", ")),
              type = "warning", duration = 8
            )
          }
          if (length(preset_vars) > 0) {
            df <- df[, intersect(preset_vars, colnames(df)), drop = FALSE]
          }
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

          # ── Random split-half (replicability check) ─────────────────────────
          } else if (type == "random") {
            df_net <- get_net_cols(df_full)
            grp <- nct_prepare_groups(df_net, mode = "random", seed = input$rand_seed %||% 42)
            if (!is.null(grp$error)) {
              showNotification(grp$error, type = "error", duration = NULL)
              return()
            }
            incProgress(0.2, "Estimating network for half 1…")
            nA <- bootnet::estimateNetwork(grp$d1, default = "EBICglasso", tuning = gamma, verbose = FALSE)
            incProgress(0.5, "Estimating network for half 2…")
            nB <- bootnet::estimateNetwork(grp$d2, default = "EBICglasso", tuning = gamma, verbose = FALSE)
            net_matrix_A(nA$graph); net_matrix_B(nB$graph)
            raw_data_A(grp$d1);     raw_data_B(grp$d2)
            label_A(sprintf("Random half 1 (n = %d)", grp$n1)); label_B(sprintf("Random half 2 (n = %d)", grp$n2))
            log_decision(
              rv, step = "Network Comparison", decision = "Random split-half",
              choice = sprintf("Sample randomly split into two halves (n = %d and %d, seed = %s).", grp$n1, grp$n2, input$rand_seed %||% 42),
              rationale = "Internal replicability check of the network structure. Both halves come from the same sample, so a significant NCT result is only expected at the nominal false-positive rate.",
              citation_keys = c("van_borkulo_nct")
            )

          # ── Multi-group (N groups) ───────────────────────────────────────────
          } else if (type == "multigroup") {
            req(input$multi_group_var, input$multi_group_var != "none")
            df_net <- get_net_cols(df_full)
            gv     <- df_full[[input$multi_group_var]]
            lvs    <- sort(unique(na.omit(gv)))

            if (length(lvs) < 2) {
              showNotification("Need at least 2 group levels.", type = "error", duration = NULL)
              return()
            }
            if (length(lvs) > 10) {
              showNotification("Too many group levels (> 10). Please choose a variable with fewer categories.", type = "error", duration = NULL)
              return()
            }

            mats  <- list()
            datas <- list()
            for (i in seq_along(lvs)) {
              lv <- lvs[i]
              g  <- df_net[!is.na(gv) & gv == lv, , drop = FALSE]
              if (nrow(g) < 10) {
                showNotification(sprintf("Group '%s' has < 10 observations — skipping.", lv), type = "warning")
                next
              }
              incProgress((i - 0.5) / length(lvs) * 0.8,
                          message = sprintf("Estimating network for '%s' (%d/%d)…", lv, i, length(lvs)))
              n_obj <- tryCatch(
                bootnet::estimateNetwork(g, default = "EBICglasso", tuning = gamma, verbose = FALSE),
                error = function(e) {
                  showNotification(sprintf("Failed for group '%s': %s", lv, e$message), type = "warning")
                  NULL
                }
              )
              if (!is.null(n_obj)) {
                mats[[as.character(lv)]]  <- n_obj$graph
                datas[[as.character(lv)]] <- g
              }
            }

            if (length(mats) < 2) {
              showNotification("At least 2 groups need sufficient data (≥ 10 obs).", type = "error", duration = NULL)
              return()
            }

            net_matrices_multi(mats)
            raw_data_multi(datas)
            group_labels_multi(names(mats))
            # Also populate A/B for any downstream code that uses them
            net_matrix_A(mats[[1]]); net_matrix_B(mats[[2]])
            raw_data_A(datas[[1]]); raw_data_B(datas[[2]])
            label_A(names(mats)[1]); label_B(names(mats)[2])

          # ── Cross-dataset ────────────────────────────────────────────────────
          } else if (type == "cross") {
            req(input$file_b)
            df_a <- get_net_cols(df_full)
            df_b <- tryCatch(as.data.frame(rio::import(input$file_b$datapath)),
                             error = function(e) { showNotification(paste("Cannot read second file:", e$message), type = "error", duration = NULL); NULL })
            req(!is.null(df_b))
            shared <- intersect(colnames(df_a), colnames(df_b))
            if (length(shared) < 3) { showNotification("Fewer than 3 shared variables.", type = "error", duration = NULL); return() }
            g1 <- df_a[, shared, drop = FALSE]
            g2 <- as.data.frame(df_b)[, shared, drop = FALSE]
            g2 <- g2[, sapply(g2, is.numeric), drop = FALSE]
            g1 <- g1[, colnames(g2), drop = FALSE]
            incProgress(0.2, "Estimating network A (current data)…")
            nA <- bootnet::estimateNetwork(g1, default = "EBICglasso", tuning = gamma, verbose = FALSE)
            incProgress(0.5, "Estimating network B (uploaded data)…")
            nB <- bootnet::estimateNetwork(g2, default = "EBICglasso", tuning = gamma, verbose = FALSE)
            net_matrix_A(nA$graph); net_matrix_B(nB$graph)
            raw_data_A(g1); raw_data_B(g2)
            label_A("Dataset A (current)"); label_B(paste0("Dataset B (", input$file_b$name, ")"))

          # ── Sub-network ──────────────────────────────────────────────────────
          } else if (type == "subnet") {
            req(input$subnet_a, input$subnet_b)
            df_net <- get_net_cols(df_full)
            vars_a <- intersect(input$subnet_a, colnames(df_net))
            vars_b <- intersect(input$subnet_b, colnames(df_net))
            if (length(vars_a) < 3 || length(vars_b) < 3) { showNotification("Each sub-network needs ≥ 3 numeric variables.", type = "error", duration = NULL); return() }
            incProgress(0.2, "Estimating sub-network A…")
            nA <- bootnet::estimateNetwork(df_net[, vars_a, drop = FALSE], default = "EBICglasso", tuning = gamma, verbose = FALSE)
            incProgress(0.5, "Estimating sub-network B…")
            nB <- bootnet::estimateNetwork(df_net[, vars_b, drop = FALSE], default = "EBICglasso", tuning = gamma, verbose = FALSE)
            net_matrix_A(nA$graph); net_matrix_B(nB$graph)
            raw_data_A(df_net[, vars_a, drop = FALSE]); raw_data_B(df_net[, vars_b, drop = FALSE])
            label_A(paste0("Sub-network A (", length(vars_a), " vars)"))
            label_B(paste0("Sub-network B (", length(vars_b), " vars)"))
          }

          incProgress(0.8, "Networks ready")

          # ── Adjacency matrix correlation (network replicability) ────────────
          # Direct Pearson correlation of the two networks' raw edge weights
          # (lower triangle, excluding the diagonal) — distinct from the
          # Spearman rank correlation of *centrality* profiles shown in the
          # Centrality tab. Only meaningful when both matrices share the same
          # node set in the same order, which "within" and "cross" guarantee
          # by construction (multigroup/subnet may have differing variable
          # sets, so this is skipped there).
          if (type %in% c("within", "random", "cross")) {
            matA <- net_matrix_A(); matB <- net_matrix_B()
            if (!is.null(matA) && !is.null(matB) &&
                identical(colnames(matA), colnames(matB)) && nrow(matA) >= 2) {
              vecA  <- matA[lower.tri(matA)]
              vecB  <- matB[lower.tri(matB)]
              r_adj <- suppressWarnings(stats::cor(vecA, vecB, method = "pearson"))
              adj_cor_res(list(r = r_adj, n_edges = length(vecA)))

              log_decision(
                rv, step = "Network Comparison", decision = "Adjacency matrix correlation",
                choice = sprintf("Pearson correlation of raw edge weights (%d unique node pairs) between %s and %s: r = %.3f",
                                  length(vecA), label_A(), label_B(),
                                  if (is.na(r_adj)) NA_real_ else round(r_adj, 3)),
                rationale = "Direct correlation of the two networks' estimated edge weights (a network-replicability check), complementing NCT's invariance tests and the Spearman rank correlation of centrality profiles.",
                citation_keys = character(0)
              )
            }
          }

          # ── NCT (2-group only: within-sample split or cross-dataset) ────────
          if (isTRUE(input$do_nct) && type %in% c("within", "random", "cross") &&
              requireNamespace("NetworkComparisonTest", quietly = TRUE)) {
            incProgress(0.85, "Running NCT (this may take a minute)…")
            clean_nct <- function(df) { df <- df[complete.cases(df), , drop = FALSE]; df[apply(df, 1, function(r) all(is.finite(r))), , drop = FALSE] }
            nct_d1 <- clean_nct(raw_data_A()); nct_d2 <- clean_nct(raw_data_B())
            if (nrow(nct_d1) < 10 || nrow(nct_d2) < 10) {
              showNotification("Too few complete cases for NCT (need ≥ 10 per group).", type = "error", duration = NULL)
            } else {
              if (nrow(nct_d1) < nrow(raw_data_A()) || nrow(nct_d2) < nrow(raw_data_B()))
                showNotification(sprintf("NCT: removed rows with missing/infinite values (%d→%d; %d→%d).",
                                         nrow(raw_data_A()), nrow(nct_d1), nrow(raw_data_B()), nrow(nct_d2)),
                                 type = "warning", duration = 8)
              res <- tryCatch(
                NetworkComparisonTest::NCT(nct_d1, nct_d2, gamma = gamma,
                                           it = 1000, binary.data = FALSE,
                                           test.edges = TRUE, edges = "all",
                                           p.adjust.methods = "holm", progressbar = FALSE),
                error = function(e) { showNotification(paste("NCT error:", e$message), type = "error", duration = NULL); NULL }
              )
              nct_res(res)

              if (!is.null(res)) {
                log_decision(
                  rv, step = "Network Comparison", decision = "Comparison method",
                  choice = "Network Comparison Test (NCT), N permutations = 1000",
                  rationale = "Formal permutation test of global strength, network structure, and (optionally) edge-level differences, rather than visual comparison alone.",
                  citation_keys = c("van_borkulo_nct")
                )
              }
            }
          }

          # ── Bridge centrality comparison (2-group only) ─────────────────────
          if (isTRUE(input$do_bridge_compare) && type %in% c("within", "random", "cross") &&
              requireNamespace("networktools", quietly = TRUE)) {

            comm <- map_communities_to_nodes(colnames(net_matrix_A()))

            if (is.null(comm)) {
              msg <- "Bridge comparison skipped — Communities community membership doesn't align with this comparison's variables. Re-run Communities on the full variable set first."
              showNotification(msg, type = "warning", duration = 10)
              # Persisted (not just a transient toast) so the results panel
              # below shows this SPECIFIC reason instead of the generic
              # "Bridge comparison was not run. Enable it in the Methods
              # panel..." message, which was misleading here — the checkbox
              # genuinely was enabled; a real Step 7 variable-alignment
              # mismatch is why nothing ran. Wrapped the same way
              # diagnose_group_comparison_failure() below wraps its own
              # message, since output$bridge_compare_ui renders this value
              # directly as UI (renderUI), not as plain text.
              bridge_compare_error(div(class = "alert alert-warning mt-2", style = "font-size:0.85rem;", msg))
            } else {
              nboot <- input$bc_nboot %||% 250
              nperm <- input$bc_nperm %||% 500
              nc    <- rv$n_cores %||% 1L

              clean_bc <- function(df) { df <- df[complete.cases(df), , drop = FALSE]; df[apply(df, 1, function(r) all(is.finite(r))), , drop = FALSE] }
              dA <- clean_bc(raw_data_A()); dB <- clean_bc(raw_data_B())

              if (nrow(dA) < 20 || nrow(dB) < 20) {
                msg <- sprintf(
                  "Bridge comparison skipped — need ≥ 20 complete cases per group (got %d in %s, %d in %s).",
                  nrow(dA), label_A(), nrow(dB), label_B()
                )
                showNotification(msg, type = "error", duration = NULL)
                bridge_compare_error(div(class = "alert alert-danger mt-2", style = "font-size:0.85rem;", msg))  # same reasoning as the comm==NULL branch above
              } else {
                incProgress(0.85, "Bootstrapping bridge centrality (group A)…")
                bootA <- bridge_boot_group(dA, comm, gamma, nboot, nc)
                incProgress(0.05, "Bootstrapping bridge centrality (group B)…")
                bootB <- bridge_boot_group(dB, comm, gamma, nboot, nc)

                if (is.null(bootA) || is.null(bootB)) {
                  showNotification("Bridge comparison failed — could not estimate bridge centrality for one or both groups. See the details panel below for likely reasons.", type = "error", duration = NULL)
                  bridge_compare_error(diagnose_group_comparison_failure(dA, dB, label_A(), label_B(), bootA, bootB))
                } else {
                  bridge_compare_error(NULL)
                  incProgress(0.05, sprintf("Permutation test (%d shuffles)…", nperm))
                  perm <- bridge_permutation_test(dA, dB, comm, gamma, nperm, nc)

                  nodes    <- rownames(bootA$point)
                  measures <- colnames(bootA$point)
                  obs_diff <- bootA$point - bootB$point   # nodes x measures

                  if (!is.null(perm) && perm$n_ok >= 20) {
                    p_raw <- matrix(NA_real_, length(nodes), length(measures), dimnames = list(nodes, measures))
                    for (mi in seq_along(measures)) {
                      for (j in seq_along(nodes)) {
                        null_j <- perm$diffs[j, mi, ]
                        p_raw[j, mi] <- (1 + sum(abs(null_j) >= abs(obs_diff[j, mi]), na.rm = TRUE)) / (sum(!is.na(null_j)) + 1)
                      }
                    }
                    p_holm <- apply(p_raw, 2, p.adjust, method = "holm")
                    dimnames(p_holm) <- dimnames(p_raw)
                  } else {
                    p_raw  <- matrix(NA_real_, length(nodes), length(measures), dimnames = list(nodes, measures))
                    p_holm <- p_raw
                    showNotification("Permutation test failed for most shuffles — group-difference p-values unavailable (bootstrap CIs above are still valid).", type = "warning", duration = 10)
                  }

                  bridge_compare_res(list(
                    measures = measures, nodes = nodes,
                    labels   = get_net_labels(nodes),
                    A = bootA, B = bootB, diff = obs_diff,
                    p_raw = p_raw, p_holm = p_holm,
                    n_perm_ok = if (!is.null(perm)) perm$n_ok else 0L, n_perm = nperm,
                    labA = label_A(), labB = label_B()
                  ))
                }
              }
            }
          }

          # ── Standard centrality comparison (2-group only) ────────────────────
          # Uses the same generalized bootstrap + permutation machinery as the
          # bridge comparison above (centrality_boot_group() / centrality_
          # permutation_test()), applied to Strength / Expected Influence /
          # Betweenness / Closeness instead of bridge measures. Does not
          # require networktools or a Step 7 community partition.
          if (isTRUE(input$do_centrality_compare) && type %in% c("within", "random", "cross")) {

            nboot <- input$cc_nboot %||% 250
            nperm <- input$cc_nperm %||% 500
            nc    <- rv$n_cores %||% 1L

            clean_cc <- function(df) { df <- df[complete.cases(df), , drop = FALSE]; df[apply(df, 1, function(r) all(is.finite(r))), , drop = FALSE] }
            dA <- clean_cc(raw_data_A()); dB <- clean_cc(raw_data_B())

            if (nrow(dA) < 20 || nrow(dB) < 20) {
              showNotification("Centrality comparison skipped — need ≥ 20 complete cases per group.", type = "error", duration = NULL)
            } else {
              measure_fn_std <- function(mat) {
                vals <- sapply(STANDARD_CENTRALITY_MEASURES, function(m) compute_centrality(mat, m))
                if (!is.matrix(vals)) vals <- matrix(vals, nrow = 1)
                dimnames(vals) <- list(colnames(mat), names(STANDARD_CENTRALITY_MEASURES))
                vals
              }

              incProgress(0.85, "Bootstrapping standard centrality (group A)…")
              bootA <- centrality_boot_group(dA, measure_fn_std, names(STANDARD_CENTRALITY_MEASURES), gamma, nboot, nc)
              incProgress(0.05, "Bootstrapping standard centrality (group B)…")
              bootB <- centrality_boot_group(dB, measure_fn_std, names(STANDARD_CENTRALITY_MEASURES), gamma, nboot, nc)

              if (is.null(bootA) || is.null(bootB)) {
                showNotification("Centrality comparison failed — could not estimate centrality for one or both groups. See the details panel below for likely reasons.", type = "error", duration = NULL)
                centrality_compare_error(diagnose_group_comparison_failure(dA, dB, label_A(), label_B(), bootA, bootB))
              } else {
                centrality_compare_error(NULL)
                incProgress(0.05, sprintf("Permutation test (%d shuffles)…", nperm))
                perm <- centrality_permutation_test(dA, dB, measure_fn_std, names(STANDARD_CENTRALITY_MEASURES), gamma, nperm, nc)

                nodes    <- rownames(bootA$point)
                measures <- colnames(bootA$point)
                obs_diff <- bootA$point - bootB$point   # nodes x measures

                if (!is.null(perm) && perm$n_ok >= 20) {
                  p_raw <- matrix(NA_real_, length(nodes), length(measures), dimnames = list(nodes, measures))
                  for (mi in seq_along(measures)) {
                    for (j in seq_along(nodes)) {
                      null_j <- perm$diffs[j, mi, ]
                      p_raw[j, mi] <- (1 + sum(abs(null_j) >= abs(obs_diff[j, mi]), na.rm = TRUE)) / (sum(!is.na(null_j)) + 1)
                    }
                  }
                  p_holm <- apply(p_raw, 2, p.adjust, method = "holm")
                  dimnames(p_holm) <- dimnames(p_raw)
                } else {
                  p_raw  <- matrix(NA_real_, length(nodes), length(measures), dimnames = list(nodes, measures))
                  p_holm <- p_raw
                  showNotification("Permutation test failed for most shuffles — centrality group-difference p-values unavailable (bootstrap CIs above are still valid).", type = "warning", duration = 10)
                }

                centrality_compare_res(list(
                  measures = measures, nodes = nodes,
                  labels   = get_net_labels(nodes),
                  A = bootA, B = bootB, diff = obs_diff,
                  p_raw = p_raw, p_holm = p_holm,
                  n_perm_ok = if (!is.null(perm)) perm$n_ok else 0L, n_perm = nperm,
                  labA = label_A(), labB = label_B()
                ))

                log_decision(
                  rv, step = "Network Comparison", decision = "Standard centrality difference test",
                  choice = sprintf("Bootstrap (%d resamples/group) + permutation test (%d shuffles) on Strength/Expected Influence/Betweenness/Closeness between %s and %s, Holm-corrected across %d nodes.",
                                    nboot, nperm, label_A(), label_B(), length(nodes)),
                  rationale = "Generalizes the bridge-centrality bootstrap + permutation-test machinery to standard centrality measures, giving a formal group-difference test beyond NCT's own global-strength/structure/edge tests.",
                  citation_keys = c("bringmann_centrality", "holm_correction")
                )
              }
            }
          }

          networks_ready(TRUE)
          incProgress(1, "Done")
          n_nets <- if (type == "multigroup") length(net_matrices_multi()) else 2
          showNotification(sprintf("Comparison complete — %d network(s) estimated.", n_nets), type = "message")

        }, error = function(e) {
          showNotification(paste("Comparison error:", e$message), type = "error", duration = NULL)
        })
      })
    })

    # ── Plot settings helper (shared card) ───────────────────────────────────
    network_settings_card <- function() {
      session$onFlushed(function() {
        vals <- isolate(rv$comparison_display_settings)$net
        if (!is.null(vals)) net_update_inputs(session, net_spec(vals, "network"))
      }, once = TRUE)
      card(
        class = "mb-3 border-0 bg-light",
        card_body(
          class = "p-2",
          tags$b("Figure style", class = "small d-block mb-2"),
          div(class = "small text-muted mb-2",
              "Every control applies to each panel. The exported canvas is (panels across \u00d7 width) by ",
              "(panels down \u00d7 height) using the Width/Height under \u201cCanvas\u201d, at the resolution ",
              "chosen in the top bar."),
          net_controls_ui(ns, "network")
        )
      )
    }

    centrality_settings_card <- function() {
      card(
        class = "mb-3 border-0 bg-light",
        card_body(
          class = "p-2",
          tags$b("Plot settings", class = "small d-block mb-2"),
          layout_columns(
            col_widths = c(3, 3, 3, 3),
            div(tags$label("Group A colour", class = "form-label small"),
                colourpicker::colourInput(ns("cent_col_a"), NULL, "#2980b9", showColour = "background")),
            div(tags$label("Group B colour", class = "form-label small"),
                colourpicker::colourInput(ns("cent_col_b"), NULL, "#e74c3c", showColour = "background")),
            sliderInput(ns("cent_font"), "Font size:", 6, 40, 12, 1),
            numericInput(ns("cent_export_w"), "Export width (in):", 10, 3, NA, 1)
          )
        )
      )
    }

    # ── Results panel ─────────────────────────────────────────────────────────
    output$results_ui <- renderUI({
      if (!networks_ready())
        return(div(class = "text-center text-muted p-5 border rounded",
                   bsicons::bs_icon("graph-up", size = "2em"), tags$br(),
                   tags$p("Define your comparison on the left and click ", tags$b("Run Comparison"), ".")))

      is_multi <- isolate(input$comp_type) == "multigroup"

      tagList(navset_card_tab(

        # ── Summary ───────────────────────────────────────────────────────────
        nav_panel("Summary", icon = bsicons::bs_icon("bar-chart"),
          div(class = "p-3", uiOutput(ns("summary_stats")))
        ),

        # ── Networks ──────────────────────────────────────────────────────────
        nav_panel("Networks", icon = bsicons::bs_icon("diagram-3"),
          div(class = "p-3",
            network_settings_card(),
            if (!is_multi) {
              tagList(
                div(class = "mb-2 d-flex gap-3 align-items-center flex-wrap",
                    checkboxInput(ns("same_scale"),    "Same edge weight scale for both", value = TRUE),
                    checkboxInput(ns("fixed_layout"),
                                  "Independent spring layouts (uncheck for a shared qgraph::averageLayout(), as used in the manuscript's Figure 6)",
                                  value = FALSE)),
                plotOutput(ns("side_by_side_plot"), height = "520px"),
                div(class = "mt-2", figure_download_ui(ns, "dl_comparison"))
              )
            } else {
              tagList(
                div(class = "mb-2 d-flex gap-3 align-items-center flex-wrap",
                    checkboxInput(ns("same_scale"), "Same edge weight scale across all groups", value = TRUE)),
                uiOutput(ns("multi_network_plot_ui")),
                div(class = "mt-2", figure_download_ui(ns, "dl_multi"))
              )
            }
          )
        ),

        # ── NCT (2-group only) ────────────────────────────────────────────────
        if (!is_multi)
          nav_panel("NCT", icon = bsicons::bs_icon("clipboard-data"),
            div(class = "p-3", uiOutput(ns("nct_results_ui")))
          ) else NULL,

        # ── Where do the groups differ? (interactive matrix) ─────────────────
        nav_panel("Difference matrix", icon = bsicons::bs_icon("grid-3x3"),
          div(class = "p-3", uiOutput(ns("gm_ui")))
        ),

        # ── Bridge comparison (2-group only) ──────────────────────────────────
        if (!is_multi)
          nav_panel("Bridge Comparison", icon = bsicons::bs_icon("diagram-2"),
            div(class = "p-3", uiOutput(ns("bridge_compare_ui")))
          ) else NULL,

        # ── Standard centrality difference test (2-group only) ────────────────
        if (!is_multi)
          nav_panel("Centrality Diff. Test", icon = bsicons::bs_icon("bar-chart-steps"),
            div(class = "p-3", uiOutput(ns("centrality_compare_ui")))
          ) else NULL,

        # ── Centrality ────────────────────────────────────────────────────────
        nav_panel("Centrality", icon = bsicons::bs_icon("star"),
          div(class = "p-3",
            centrality_settings_card(),
            div(class = "mb-3",
                selectInput(ns("cent_measure"), "Centrality measure:",
                            choices = c(
                              "Strength — sum of |edge weights|"               = "strength",
                              "Expected Influence — signed sum of edge weights" = "ei",
                              "Betweenness — graph-theoretic (use cautiously)"  = "betweenness",
                              "Closeness — graph-theoretic (use cautiously)"    = "closeness"
                            ), selected = "strength", width = "100%"),
                div(class = "small text-muted mt-1",
                    bsicons::bs_icon("exclamation-triangle"),
                    " Betweenness and closeness have poor stability. Prefer Strength or Expected Influence. See ",
                    tags$a("Bringmann et al. (2019)", href = REFS$bringmann_centrality[2], target = "_blank"), "."),
                checkboxInput(ns("cent_standardized"),
                              "Standardized (z-score) — supplementary companion to the raw comparison",
                              value = FALSE),
                div(class = "small text-muted",
                    "Raw values are the primary/main-text comparison. Burger et al. (2023) caution that ",
                    "z-scoring can inflate apparent differences between nodes — the standardized version is ",
                    "intended as a supplementary companion figure, not a replacement.")
            ),
            uiOutput(ns("centrality_header")),
            plotOutput(ns("centrality_comparison_plot"), height = "420px"),
            div(class = "mt-2 d-flex gap-2",
                figure_download_ui(ns, "dl_centrality", label = NULL),
                downloadButton(ns("dl_centrality_csv"), "CSV", class = "btn-sm btn-outline-secondary"))
          )
        ),

        # ── Bridge (multi-group only) ─────────────────────────────────────────
        if (is_multi)
          nav_panel("Bridge Centrality", icon = bsicons::bs_icon("diagram-2"),
            div(class = "p-3", uiOutput(ns("multi_bridge_ui")))
          ) else NULL,

        # ── All-Pairs NCT (multi-group only; k-group extension) ───────────────
        if (is_multi)
          nav_panel("All-Pairs NCT", icon = bsicons::bs_icon("clipboard-data"),
            div(class = "p-3", uiOutput(ns("multi_nct_ui")))
          ) else NULL

      )
      )
    })

    # ── Summary stats ─────────────────────────────────────────────────────────
    output$summary_stats <- renderUI({
      is_multi <- isolate(input$comp_type) == "multigroup"
      if (is_multi) {
        mats   <- net_matrices_multi()
        labels <- group_labels_multi()
        boxes  <- lapply(labels, function(nm) {
          mat <- mats[[nm]]
          upper <- mat[upper.tri(mat)]
          n_nodes <- ncol(mat)
          n_edges <- sum(abs(upper) > 1e-6)
          density <- round(n_edges / (n_nodes * (n_nodes-1)/2), 3)
          glob_str <- round(sum(abs(upper)), 3)
          div(class = "border rounded p-2 mb-2",
              tags$b(nm, class = "d-block mb-1 small"),
              div(class = "d-flex gap-3 justify-content-around small",
                  div(tags$span(class = "text-muted", "Nodes"), tags$b(n_nodes)),
                  div(tags$span(class = "text-muted", "Edges"), tags$b(n_edges)),
                  div(tags$span(class = "text-muted", "Density"), tags$b(density)),
                  div(tags$span(class = "text-muted", "Global str."), tags$b(glob_str))
              ))
        })
        div(boxes)
      } else {
        req(net_matrix_A(), net_matrix_B())
        nA <- net_matrix_A(); nB <- net_matrix_B()
        net_stats <- function(mat, lbl) {
          upper    <- mat[upper.tri(mat)]
          n_nodes  <- ncol(mat)
          n_edges  <- sum(abs(upper) > 1e-6)
          density  <- round(n_edges / (n_nodes * (n_nodes-1)/2), 3)
          glob_str <- round(sum(abs(upper)), 3)
          max_edge <- round(max(abs(upper), na.rm = TRUE), 3)
          n_pos    <- sum(upper >  1e-6)
          n_neg    <- sum(upper < -1e-6)
          div(class = "border rounded p-3",
              tags$b(lbl, class = "d-block mb-2"),
              layout_columns(col_widths = c(6, 6),
                div(class = "text-center border-end", div(class = "text-muted small", "Nodes"), div(class = "fw-bold fs-4", n_nodes)),
                div(class = "text-center",            div(class = "text-muted small", "Edges"), div(class = "fw-bold fs-4", n_edges))),
              tags$hr(class = "my-2"),
              layout_columns(col_widths = c(4, 4, 4),
                div(class = "text-center", div(class = "text-muted small", "Density"),        div(class = "fw-bold", density)),
                div(class = "text-center", div(class = "text-muted small", "Global strength"), div(class = "fw-bold", glob_str)),
                div(class = "text-center", div(class = "text-muted small", "Max |edge|"),      div(class = "fw-bold", max_edge))),
              div(class = "mt-2 d-flex gap-2 justify-content-center small",
                  span(class = "text-success", bsicons::bs_icon("circle-fill"), " Positive: ", n_pos),
                  span(class = "text-danger",  bsicons::bs_icon("circle-fill"), " Negative: ", n_neg)))
        }
        layout_columns(col_widths = c(6, 6),
                        net_stats(nA, label_A()),
                        net_stats(nB, label_B()))
      }
    })

    # ── Helpers ───────────────────────────────────────────────────────────────
    get_net_labels <- function(col_names) {
      raw  <- colnames(rv$weight_matrix)
      lbls <- rv$node_names
      if (!is.null(raw) && !is.null(lbls) && length(lbls) == length(raw)) {
        lmap <- setNames(lbls, raw)
        out  <- lmap[col_names]
        out[is.na(out)] <- col_names[is.na(out)]
        out
      } else col_names
    }

    get_node_colors <- function(col_names) {
      mem  <- rv$community_membership
      lbls <- rv$community_labels
      cols <- rv$community_colors
      raw  <- colnames(rv$weight_matrix)
      if (is.null(mem) || is.null(lbls) || is.null(cols) || is.null(raw)) return(NULL)
      if (!all(col_names %in% raw)) return(NULL)
      sapply(col_names, function(nm) {
        pos <- which(raw == nm)
        if (length(pos) == 0 || pos[1] > length(mem)) return("#D5D5D5")
        ci  <- mem[pos[1]]
        if (ci < 1 || ci > length(lbls)) return("#D5D5D5")
        cl  <- cols[[ lbls[ci] ]]
        if (is.null(cl) || is.na(cl)) "#D5D5D5" else cl
      }, USE.NAMES = FALSE)
    }

    # Maps Step 7's community membership (a vector aligned to rv$weight_matrix's
    # column order) onto an arbitrary set of node names by NAME, not position —
    # required so a fixed a priori partition stays correctly aligned across
    # differently-ordered/subsetted node sets (e.g. two group networks).
    # Returns NULL if Step 7 hasn't been run or node names don't all match.
    map_communities_to_nodes <- function(node_cols) {
      mem <- rv$community_membership
      raw <- colnames(rv$weight_matrix)
      if (is.null(mem) || is.null(raw) || length(mem) != length(raw)) return(NULL)
      if (!all(node_cols %in% raw)) return(NULL)
      unname(setNames(mem, raw)[node_cols])
    }

    # Download filenames below use plain_filename()/slugify() from
    # R/helpers/download_naming.R — descriptive names matching the KIND of
    # comparison shown (Network Comparison, NCT Summary, Centrality/Bridge
    # Comparison), with group labels embedded and a clear
    # "_Standardized_Supplementary" suffix on z-scored companion figures.
    # These are deliberately NOT given a "Figure_N_" prefix like the core
    # single-network pipeline's downloads (Steps 3-9/DAG): a Step 10
    # comparison can be re-run any number of times for different group
    # pairs, so there's no single stable "Figure N" position to assign it —
    # unlike the core pipeline, where each step has exactly one figure.
    # (slugify() used to be defined locally here; it's now the shared
    # slugify() so every download in the app uses identical slugging.)

    net_now <- reactive(net_input_spec(input, "network"))

    output$highlight_nodes_ui <- renderUI({
      selectizeInput(ns("highlight_nodes"), NULL,
                     choices = unname(as.character(rv$node_names %||% character(0))),
                     selected = isolate(input$highlight_nodes), multiple = TRUE,
                     options = list(placeholder = "None selected"))
    })
    net_controls_server(input, session, "network")

    # Mirrors every Plot settings control on this tab into rv so a saved
    # project/autosave can restore them.
    observe({
      rv$comparison_display_settings <- list(
        net           = net_now(),
        same_scale    = isTRUE(input$same_scale),
        fixed_layout  = isTRUE(input$fixed_layout),
        cent_col_a    = input$cent_col_a    %||% "#2980b9",
        cent_col_b    = input$cent_col_b    %||% "#e74c3c",
        cent_font     = input$cent_font     %||% 12,
        cent_export_w = input$cent_export_w %||% 10
      )
    })

    observeEvent(rv$ui_restore_token, {
      vals <- rv$comparison_display_settings
      req(vals)
      if (!is.null(vals$net)) net_update_inputs(session, net_spec(vals$net, "network"))
      restore_ui_state(session, ns, list(
        same_scale = vals$same_scale, fixed_layout = vals$fixed_layout,
        cent_col_a = vals$cent_col_a, cent_col_b = vals$cent_col_b,
        cent_font = vals$cent_font, cent_export_w = vals$cent_export_w
      ), list(
        same_scale = "checkbox", fixed_layout = "checkbox",
        cent_col_a = "colour", cent_col_b = "colour",
        cent_font = "slider", cent_export_w = "numeric"
      ))
    }, ignoreInit = TRUE)

    # ── Side-by-side network plot ─────────────────────────────────────────────
    # NOTE: when input$fixed_layout is FALSE (the default — matching the
    # manuscript), both panels share ONE node layout computed by
    # qgraph::averageLayout() across both matrices, so node positions are
    # directly comparable between groups (per Figure 6's caption: "plotted
    # with the same node layout (averageLayout)"). When TRUE, each panel
    # gets its own independent spring layout instead (useful when the two
    # networks are structurally very different and a shared layout would
    # look cramped/misleading).
    # Per-panel community colours: map Step 7 membership onto this network's
    # nodes BY NAME so an a priori partition stays aligned across subsets.
    panel_args <- function(mat) {
      cn <- colnames(mat)
      list(labels = get_net_labels(cn),
           node_fill = if (identical(net_now()$node_color_by, "uniform")) NULL else get_node_colors(cn))
    }

    draw_side_by_side <- function() {
      req(net_matrix_A(), net_matrix_B())
      nA <- net_matrix_A(); nB <- net_matrix_B()
      s  <- net_now()
      ref <- if (isTRUE(input$same_scale)) max(c(abs(nA), abs(nB)), na.rm = TRUE) else NULL

      shared_layout <- NULL
      if (!isTRUE(input$fixed_layout) && identical(colnames(nA), colnames(nB))) {
        shared_layout <- tryCatch(qgraph::averageLayout(nA, nB), error = function(e) NULL)
      }
      op <- par(mfrow = c(1, 2)); on.exit(par(op), add = TRUE)
      for (pn in list(list(m = nA, t = label_A()), list(m = nB, t = label_B()))) {
        a <- panel_args(pn$m)
        draw_network_panel(pn$m, a$labels, s, layout = shared_layout, title = pn$t,
                           edge_ref = ref, node_fill = a$node_fill)
      }
    }

    # ── Multi-group network plot ──────────────────────────────────────────────
    multi_dims <- function() {
      n <- length(net_matrices_multi()); s <- net_now()
      ncols <- if (n <= 4) min(2, max(1, n)) else 3
      list(ncols = ncols, nrows = ceiling(n / ncols),
           w = ncols * s$fig_width, h = ceiling(n / ncols) * s$fig_height)
    }

    draw_multi_networks <- function() {
      mats   <- net_matrices_multi()
      labels <- group_labels_multi()
      d      <- multi_dims()
      s      <- net_now()
      ref <- if (isTRUE(input$same_scale))
        max(sapply(mats, function(m) max(abs(m), na.rm = TRUE)), na.rm = TRUE) else NULL
      op <- par(mfrow = c(d$nrows, d$ncols)); on.exit(par(op), add = TRUE)
      for (nm in labels) {
        a <- panel_args(mats[[nm]])
        draw_network_panel(mats[[nm]], a$labels, s, title = nm, edge_ref = ref, node_fill = a$node_fill)
      }
    }

    output$multi_network_plot_ui <- renderUI({
      d <- multi_dims()
      plotOutput(ns("multi_network_plot"), height = paste0(d$nrows * 440, "px"))
    })

    output$multi_network_plot <- renderPlot({ req(networks_ready()); draw_multi_networks() }, res = 110)

    output$side_by_side_plot <- renderPlot({ req(networks_ready()); draw_side_by_side() }, res = 110)

    cmp_bg <- function() { s <- net_now(); if (isTRUE(s$bg_transparent)) "transparent" else s$bg_color }
    register_figure_downloads(
      output, "dl_comparison", rv,
      filename = function(ext) plain_filename(paste0("Network_Comparison_", slugify(label_A()), "_vs_", slugify(label_B())), ext),
      draw   = draw_side_by_side,
      width  = function() 2 * net_now()$fig_width,
      height = function() net_now()$fig_height,
      bg = cmp_bg, label = "Network comparison figure"
    )
    register_figure_downloads(
      output, "dl_multi", rv,
      filename = function(ext) plain_filename("Multi_Group_Network_Comparison", ext),
      draw   = draw_multi_networks,
      width  = function() multi_dims()$w,
      height = function() multi_dims()$h,
      bg = cmp_bg, label = "Multi-group network figure"
    )

    # ── Difference matrix: where do the groups differ? ────────────────────────
    # Two modes. "Edge weights" shows the two estimated networks and the permutation
    # test's edge-wise p-values (the right test for regularised partial correlations).
    # "Correlations" compares plain correlations between the raw variables with Fisher's z.
    gm_groups <- reactive({
      if (isolate(input$comp_type) == "multigroup") {
        nm <- group_labels_multi(); list(names = nm, data = raw_data_multi(), mats = net_matrices_multi())
      } else {
        list(names = c(label_A(), label_B()), data = stats::setNames(list(raw_data_A(), raw_data_B()), c(label_A(), label_B())),
             mats = stats::setNames(list(net_matrix_A(), net_matrix_B()), c(label_A(), label_B())))
      }
    })

    output$gm_ui <- renderUI({
      req(networks_ready())
      g <- gm_groups()
      multi <- isolate(input$comp_type) == "multigroup"
      can_edges <- !multi && !is.null(nct_res()) && !is.null(nct_res()$einv.pvals)
      tagList(
        info_panel("gm", plain = c("Instead of comparing two tables cell by cell, this matrix shades only the pairs of variables where the two groups really differ, so the differences stand out.",
                                   "Pick a view, click any cell to see both groups side by side, and use the list under the matrix to jump to the largest differences."),
                   technical = "Correlations: each group's correlation matrix and Fisher's z test for two independent correlations. Edge weights: the estimated network edge weights and the edge-wise p-values from the Network Comparison Test (Holm-corrected), because Fisher's z is not valid for regularised partial correlations.",
                   warning = "Dozens of comparisons are made at once. Use the correction selector, and treat a lone difference among many cells with care.",
                   ref_keys = c("van_borkulo_nct"), title = "About the difference matrix"),
        div(class = "d-flex gap-4 flex-wrap align-items-end mb-2",
            radioButtons(ns("gm_what"), "Compare:", inline = TRUE,
                         choices = c(if (can_edges) c("Network edge weights (permutation test)" = "edges"), "Correlations between variables" = "cor"),
                         selected = if (can_edges) "edges" else "cor"),
            conditionalPanel(sprintf("input['%s'] == 'cor'", ns("gm_what")),
                             radioButtons(ns("gm_method"), "Correlation:", inline = TRUE, choices = c("Pearson" = "pearson", "Spearman" = "spearman"))),
            conditionalPanel(sprintf("input['%s'] == 'cor'", ns("gm_what")),
                             radioButtons(ns("gm_adjust"), "Correction:", inline = TRUE, choices = c("None" = "none", "Holm" = "holm", "FDR" = "fdr"))),
            if (multi) selectInput(ns("gm_g1"), "Group 1:", choices = g$names, selected = g$names[1], width = "200px"),
            if (multi) selectInput(ns("gm_g2"), "Group 2:", choices = g$names, selected = g$names[min(2, length(g$names))], width = "200px")),
        uiOutput(ns("gm_widget"))
      )
    })

    output$gm_widget <- renderUI({
      req(networks_ready())
      g <- gm_groups()
      multi <- isolate(input$comp_type) == "multigroup"
      n1 <- if (multi) input$gm_g1 else g$names[1]; n2 <- if (multi) input$gm_g2 else g$names[2]
      req(n1, n2)
      if (identical(n1, n2)) return(div(class = "alert alert-warning small", "Pick two different groups."))
      lang <- rv$app_language %||% "en"
      if (identical(input$gm_what, "edges") && !multi) {
        w1 <- net_matrix_A(); w2 <- net_matrix_B(); res <- nct_res()
        req(w1, w2, res)
        lab <- get_net_labels(colnames(w1))
        x <- group_matrix_from_nct(w1, w2, res, c(n1, n2), labels = unname(lab))
        return(group_matrix_iframe(group_matrix_html(x, title = "Edge weights by group", lang = lang), ncol(w1)))
      }
      d1 <- g$data[[n1]]; d2 <- g$data[[n2]]
      req(d1, d2)
      vars <- intersect(colnames(d1), colnames(d2))
      vars <- vars[vapply(vars, function(v) is.numeric(d1[[v]]) && is.numeric(d2[[v]]), logical(1))]
      validate(need(length(vars) >= 2, "The two groups need at least two numeric variables in common."))
      df <- rbind(cbind(d1[, vars, drop = FALSE], .grp = n1), cbind(d2[, vars, drop = FALSE], .grp = n2))
      x <- tryCatch(group_matrix_data(df, vars, ".grp", labels = unname(get_net_labels(vars)), groups = c(n1, n2),
                                      method = input$gm_method %||% "pearson", adjust = input$gm_adjust %||% "none"),
                    error = function(e) NULL)
      req(x)
      group_matrix_iframe(group_matrix_html(x, title = "Correlations by group", lang = lang), length(vars))
    })

    # ── NCT results ───────────────────────────────────────────────────────────
    output$nct_results_ui <- renderUI({
      res <- nct_res()
      adj <- adj_cor_res()

      # Adjacency-matrix correlation is independent of NCT (it only needs the
      # two estimated networks), so it's shown here even if NCT itself wasn't
      # run — this box is built once and reused in both the "NCT not run" and
      # normal branches below.
      adj_box <- if (!is.null(adj))
        div(class = "alert alert-light border mb-3", style = "font-size:0.85rem;",
            tags$b("Adjacency matrix correlation (r): "),
            tags$span(class = if (!is.na(adj$r) && abs(adj$r) >= 0.70) "text-success fw-bold" else if (!is.na(adj$r) && abs(adj$r) >= 0.40) "text-warning fw-bold" else "text-danger fw-bold",
                      sprintf("%.3f", adj$r)),
            tags$span(class = "text-muted ms-1",
                      sprintf("— Pearson correlation of the %d raw edge weights (lower triangle) between the two networks, a direct network-replicability check. Complements, but is not a substitute for, the invariance tests below.", adj$n_edges))
        ) else NULL

      if (!requireNamespace("NetworkComparisonTest", quietly = TRUE))
        return(tagList(adj_box, div(class = "alert alert-warning",
                   "Install the ", tags$code("NetworkComparisonTest"), " package to run NCT.")))
      if (is.null(res))
        return(tagList(adj_box, div(class = "text-muted p-3",
                   "NCT was not run. Enable it in the Methods panel and re-run the comparison.")))

      tagList(
        adj_box,
        div(class = "alert alert-light border mb-3", style = "font-size:0.85rem;",
            tags$b("How to read: "), "Each row tests a different aspect of network invariance. ",
            "Significant p-value (< .05) = observed difference is larger than expected by chance under permutation. ",
            "Holm correction applied to edge-specific tests. ",
            tags$a("van Borkulo et al. (2022)", href = REFS$van_borkulo_nct[2], target = "_blank"), "."),
        layout_columns(col_widths = c(4, 4, 4),
          nct_box("Global Strength", res$glstrinv.real, res$glstrinv.pval,
                  "Difference in the sum of absolute edge weights between the two networks."),
          nct_box("Network Structure", res$nwinv.real, res$nwinv.pval,
                  "Omnibus test of whether the overall edge-weight pattern differs between networks."),
          value_box(title = "Permutations", value = format(length(res$glstrinv.perm), big.mark = ","),
                    showcase = bsicons::bs_icon("shuffle"), theme = "secondary")
        ),

        # ── Plain-language interpretation of the observed results ──────────────
        div(class = "mb-3", nct_interpretation_panel(res, label_A(), label_B())),

        if (!is.null(res$einv.pvals))
          card(class = "mt-3",
            card_header(div(class = "d-flex align-items-center justify-content-between",
                            tags$b("Edge-specific differences (Holm-corrected)"),
                            downloadButton(ns("dl_nct_csv"), "Download CSV",
                                           class = "btn-sm btn-outline-secondary"))),
            card_body(class = "p-0", DTOutput(ns("nct_edge_table")))),

        # ── Static interpretation guidance / common pitfalls ───────────────────
        accordion(
          class = "mt-3",
          open = FALSE,
          accordion_panel(
            "How to interpret these results", icon = bsicons::bs_icon("question-circle"),
            tags$ul(class = "small mb-2",
              tags$li(tags$b("Global Strength Invariance"), " — tests only whether ",
                      tags$em("total"), " connectivity (sum of |edge weights|) differs. Two networks can have ",
                      "identical global strength while having a completely different pattern of connections — ",
                      "always read this alongside Network Structure, not instead of it."),
              tags$li(tags$b("Network Structure Invariance"), " — an omnibus test on the maximum absolute ",
                      "edge-weight difference. A significant result tells you the networks differ ",
                      tags$em("somewhere"), ", but not ", tags$em("where"), " — that's what the edge-specific ",
                      "table is for."),
              tags$li(tags$b("Edge-specific tests"), " — each edge is tested individually and Holm-corrected ",
                      "for the number of edges tested. With sparse networks, many edges may be near-zero in ",
                      "both groups and produce large, uninformative p-values — focus on edges flagged ",
                      tags$code("Yes *"), "."),
              tags$li(tags$b("Non-significant ≠ \"networks are the same.\" "), "NCT (like all permutation/null-",
                      "hypothesis tests) cannot confirm the null — a non-significant p-value means the data ",
                      "don't provide strong evidence of a difference, which is not the same as proving invariance, ",
                      "especially at small/unequal sample sizes."),
              tags$li(tags$b("p-values are not effect sizes."), " The magnitude of ",
                      tags$code("Diff_obs"), " (or the Global Strength statistic) tells you ",
                      tags$em("how much"), " the networks differ; the p-value only tells you whether that ",
                      "difference exceeds what permutation would produce by chance. A tiny, trivial difference ",
                      "can be \"significant\" with a large enough sample."),
              tags$li(tags$b("Sample size asymmetry inflates false negatives/positives."), " Very unequal group ",
                      "sizes reduce power to detect real differences and can also destabilise the permutation ",
                      "null distribution — check the group-size indicators in the Design panel before trusting ",
                      "a null result.")
            ),
            div(class = "alert alert-warning small mb-0",
                bsicons::bs_icon("exclamation-triangle-fill"), " ",
                "NCT assumes the two networks were estimated from comparable samples on the same measured ",
                "variables. It cannot tell you whether an observed difference is clinically meaningful, only ",
                "whether it's statistically distinguishable from sampling noise under permutation.")
          )
        )
      )
    })

    # NCT()'s einv.pvals is a data.frame with columns Var1, Var2, "p-value",
    # "Test statistic E" — the edge diff already lives in that same
    # data.frame (there is no separate row-aligned source to pull it from;
    # res$einv.real is the full symmetric matrix, not row-matched to
    # einv.pvals, so it must not be used here).
    nct_edge_df <- function(res) {
      einv_pvals <- res$einv.pvals
      if (is.null(einv_pvals) || !is.data.frame(einv_pvals) || nrow(einv_pvals) == 0) return(NULL)

      raw_nodes <- colnames(rv$weight_matrix) %||% colnames(res$nw1)
      node_lbls <- get_net_labels(raw_nodes)
      name_map  <- setNames(node_lbls, raw_nodes)
      relabel   <- function(x) {
        x <- as.character(x)
        ifelse(x %in% names(name_map), name_map[x], x)
      }

      nms     <- names(einv_pvals)
      pcol    <- grep("^p", nms, ignore.case = TRUE, value = TRUE)
      pcol    <- if (length(pcol)) pcol[1] else nms[3]
      statcol <- grep("statistic", nms, ignore.case = TRUE, value = TRUE)
      statcol <- if (length(statcol)) statcol[1] else nms[length(nms)]

      data.frame(
        Edge        = paste0(relabel(einv_pvals[[nms[1]]]), " — ", relabel(einv_pvals[[nms[2]]])),
        Diff_obs    = round(as.numeric(einv_pvals[[statcol]]), 4),
        p_Holm      = round(as.numeric(einv_pvals[[pcol]]), 4),
        stringsAsFactors = FALSE
      )
    }

    output$nct_edge_table <- renderDT({
      res <- nct_res(); req(res)
      df  <- nct_edge_df(res)

      if (is.null(df) || nrow(df) == 0) {
        return(datatable(data.frame(Reason = c(
          "No edge-specific test results were returned by NCT.",
          "Why this happens — most common causes:",
          "1. test.edges was not enabled or produced no comparable edges.",
          "2. Both networks have no overlapping non-zero edges to compare.",
          "3. The installed NetworkComparisonTest version returns edge results under a different structure.",
          "Note: the Global Strength and Network Structure tests above are still valid and interpretable."
        )), rownames = FALSE, options = list(dom = "t", ordering = FALSE)))
      }

      df$Significant <- ifelse(is.na(df$p_Holm), "—", ifelse(df$p_Holm < 0.05, "Yes *", "No"))
      df <- df[order(df$p_Holm, na.last = TRUE), ]
      datatable(df, rownames = FALSE, class = "compact stripe hover",
                options = list(pageLength = 15, dom = "ftp"),
                colnames = c("Edge", "Observed diff.", "p (Holm)", "Significant?")) |>
        formatStyle("Significant", backgroundColor = styleEqual("Yes *", "#fef9e7"))
    })

    output$dl_nct_csv <- downloadHandler(
      filename = function() plain_filename(paste0("NCT_Summary_", slugify(label_A()), "_vs_", slugify(label_B())), "csv"),
      content  = function(file) {
        res <- nct_res(); req(res)
        summary_df <- data.frame(
          Edge   = c("(Global Strength Invariance)", "(Network Structure Invariance)"),
          Diff_obs = round(c(res$glstrinv.real, res$nwinv.real), 4),
          p_Holm = round(c(res$glstrinv.pval, res$nwinv.pval), 4),
          stringsAsFactors = FALSE
        )
        edge_df <- nct_edge_df(res)
        out <- if (!is.null(edge_df)) rbind(summary_df, edge_df) else summary_df
        write.csv(out, file, row.names = FALSE)
      }
    )

    # Keep the NCT result table on rv so Report & Export can offer it
    observeEvent(nct_res(), {
      res <- nct_res(); req(res)
      rv$export_nct <- tryCatch({
        summary_df <- data.frame(
          Edge   = c("(Global Strength Invariance)", "(Network Structure Invariance)"),
          Diff_obs = round(c(res$glstrinv.real, res$nwinv.real), 4),
          p_Holm = round(c(res$glstrinv.pval, res$nwinv.pval), 4),
          stringsAsFactors = FALSE)
        edge_df <- nct_edge_df(res)
        if (!is.null(edge_df)) rbind(summary_df, edge_df) else summary_df
      }, error = function(e) NULL)
    }, ignoreNULL = TRUE)

    # ── Centrality comparison ─────────────────────────────────────────────────
    output$centrality_header <- renderUI({
      is_multi <- isolate(input$comp_type) == "multigroup"
      if (is_multi) {
        mats    <- net_matrices_multi()
        labels  <- group_labels_multi()
        measure <- input$cent_measure %||% "strength"
        measure_lbl <- switch(measure, strength = "strength", ei = "expected influence",
                               betweenness = "betweenness", closeness = "closeness", "centrality")
        if (length(labels) >= 2) {
          pairs <- combn(labels, 2, simplify = FALSE)
          rho_lines <- lapply(pairs, function(pr) {
            cA <- compute_centrality(mats[[pr[1]]], measure)
            cB <- compute_centrality(mats[[pr[2]]], measure)
            rho <- round(cor(rank(cA), rank(cB), method = "spearman"), 3)
            div(class = "small",
                tags$b(sprintf("%s vs %s: ", pr[1], pr[2])),
                tags$span(class = if (abs(rho) >= 0.70) "text-success fw-bold" else if (abs(rho) >= 0.40) "text-warning fw-bold" else "text-danger fw-bold",
                          sprintf("ρ = %s", rho)),
                tags$span(class = "text-muted ms-1",
                          if (abs(rho) >= 0.70) "(consistent)" else if (abs(rho) >= 0.40) "(moderate)" else "(divergent)"))
          })
          div(class = "alert alert-light border mb-2", style = "font-size:0.85rem;",
              tags$b(sprintf("Spearman rank correlations of %s:", measure_lbl)),
              div(class = "mt-1", rho_lines))
        }
      } else {
        req(net_matrix_A(), net_matrix_B())
        measure <- input$cent_measure %||% "strength"
        measure_lbl <- switch(measure, strength = "strength centrality", ei = "expected influence",
                               betweenness = "betweenness centrality", closeness = "closeness centrality", "centrality")
        same_vars <- identical(colnames(net_matrix_A()), colnames(net_matrix_B()))
        if (same_vars) {
          cent_A <- compute_centrality(net_matrix_A(), measure)
          cent_B <- compute_centrality(net_matrix_B(), measure)
          rho    <- round(cor(rank(cent_A), rank(cent_B), method = "spearman"), 3)
          div(class = "alert alert-light border mb-2", style = "font-size:0.85rem;",
              tags$b(sprintf("Spearman rank correlation of %s: ", measure_lbl)),
              tags$span(class = if (abs(rho) >= 0.70) "text-success fw-bold" else if (abs(rho) >= 0.40) "text-warning fw-bold" else "text-danger fw-bold",
                        sprintf("ρ = %s", rho)),
              tags$span(class = "ms-2 text-muted",
                        if (abs(rho) >= 0.70) "(consistent rankings)" else if (abs(rho) >= 0.40) "(moderate agreement)" else "(divergent rankings)"),
              tags$br(),
              tags$small(class = "text-muted",
                         "Run bootstrap stability (Stability) before drawing conclusions. See ",
                         tags$a("Bringmann et al. (2019)", href = REFS$bringmann_centrality[2], target = "_blank"), "."))
        } else {
          div(class = "text-muted small mb-2", bsicons::bs_icon("info-circle"),
              " Variable sets differ — showing separate centrality plots for qualitative inspection only.")
        }
      }
    })

    multi_group_palette <- c("#2980b9", "#e74c3c", "#27ae60", "#f39c12",
                              "#8e44ad", "#16a085", "#d35400", "#c0392b", "#1abc9c", "#7f8c8d")

    draw_centrality_plot <- function() {
      is_multi <- isolate(input$comp_type) == "multigroup"
      measure  <- input$cent_measure %||% "strength"
      y_label  <- switch(measure, strength = "Strength (Σ|edges|)", ei = "Expected Influence (Σ edges)",
                         betweenness = "Betweenness (normalised)", closeness = "Closeness (normalised)", "Centrality")
      base_sz  <- input$cent_font %||% 12

      if (is_multi) {
        mats   <- net_matrices_multi()
        labels <- group_labels_multi()
        rows   <- do.call(rbind, lapply(seq_along(labels), function(i) {
          nm    <- labels[i]
          cents <- compute_centrality(mats[[nm]], measure)
          data.frame(Node = names(cents), Value = as.numeric(cents), Group = nm, stringsAsFactors = FALSE)
        }))
        palette <- multi_group_palette[seq_along(labels)]
        names(palette) <- labels
        if (length(labels) >= 1) palette[labels[1]] <- input$cent_col_a %||% palette[labels[1]]
        if (length(labels) >= 2) palette[labels[2]] <- input$cent_col_b %||% palette[labels[2]]

        ggplot(rows, aes(x = reorder(Node, Value), y = Value, fill = Group)) +
          geom_col(position = "dodge", alpha = 0.85, width = 0.7) +
          scale_fill_manual(values = palette) +
          coord_flip() +
          labs(x = NULL, y = y_label, title = paste0("Centrality — ", y_label), fill = NULL) +
          theme_minimal(base_size = base_sz) +
          theme(legend.position = "top", panel.grid.minor = element_blank())

      } else {
        req(net_matrix_A(), net_matrix_B())
        nA <- net_matrix_A(); nB <- net_matrix_B()
        same_vars <- identical(colnames(nA), colnames(nB))
        col_a <- input$cent_col_a %||% "#2980b9"
        col_b <- input$cent_col_b %||% "#e74c3c"
        cent_A <- compute_centrality(nA, measure)
        cent_B <- compute_centrality(nB, measure)
        if (same_vars) {
          # ── Dumbbell/slope comparison, matching the manuscript's Figure 7
          # ("Expected Influence Comparison, Clinical vs. Non-Clinical") —
          # circle/triangle points per group connected by a line per node,
          # faceted by community (if Step 7 community membership is
          # available), with a dashed reference line at zero. Standardized
          # (z-score) values are an optional supplementary companion
          # (input$cent_standardized), matching the manuscript's S2-style
          # relationship between a raw main-text figure and its z-scored
          # supplementary counterpart.
          nodes    <- colnames(nA)
          std_mode <- isTRUE(input$cent_standardized)
          valA <- if (std_mode) as.numeric(scale(cent_A)) else cent_A
          valB <- if (std_mode) as.numeric(scale(cent_B)) else cent_B

          comm_idx    <- map_communities_to_nodes(nodes)
          comm_labels <- rv$community_labels
          facet_lbl   <- if (!is.null(comm_idx) && !is.null(comm_labels)) {
            ifelse(comm_idx >= 1 & comm_idx <= length(comm_labels), comm_labels[comm_idx], "Ungrouped")
          } else rep("All nodes", length(nodes))

          ord_key <- (valA + valB) / 2
          node_lbls <- get_net_labels(nodes)

          df <- data.frame(
            Node = node_lbls, Community = facet_lbl,
            A = valA, B = valB, order_key = ord_key,
            stringsAsFactors = FALSE
          )
          # Order nodes within each community facet by their combined value,
          # matching the manuscript figures' within-community ordering.
          df <- df[order(df$Community, df$order_key), ]
          df$Node <- factor(df$Node, levels = unique(df$Node))

          df_long <- data.frame(
            Node      = rep(df$Node, 2),
            Community = rep(df$Community, 2),
            Group     = rep(c(label_A(), label_B()), each = nrow(df)),
            Value     = c(df$A, df$B)
          )
          seg_df <- data.frame(Node = df$Node, Community = df$Community, x = df$A, xend = df$B)

          x_lab <- if (std_mode) paste0(y_label, " (standardized, z-score)") else y_label
          title_lab <- if (std_mode)
            paste0(y_label, " Comparison (Standardized) — Supplementary companion")
          else
            paste0(y_label, " Comparison, ", label_A(), " vs. ", label_B())

          p <- ggplot() +
            geom_vline(xintercept = 0, linetype = "dashed", colour = "grey60") +
            geom_segment(data = seg_df, aes(x = x, xend = xend, y = Node, yend = Node),
                         colour = "grey70", linewidth = 0.6) +
            geom_point(data = df_long, aes(x = Value, y = Node, colour = Group, shape = Group), size = 2.6) +
            scale_colour_manual(values = setNames(c(col_a, col_b), c(label_A(), label_B()))) +
            scale_shape_manual(values = setNames(c(16, 17), c(label_A(), label_B()))) +
            labs(x = x_lab, y = NULL, colour = "Group", shape = "Group", title = title_lab) +
            theme_minimal(base_size = base_sz) +
            theme(legend.position = "top", panel.grid.minor = element_blank())

          if (length(unique(df$Community)) > 1)
            p <- p + facet_grid(rows = vars(Community), scales = "free_y", space = "free_y")
          p
        } else {
          pA <- ggplot(data.frame(Node = names(cent_A), Value = cent_A), aes(x = reorder(Node, Value), y = Value)) +
            geom_col(fill = col_a, alpha = 0.85) + coord_flip() +
            labs(x = NULL, y = y_label, title = label_A()) + theme_minimal(base_size = base_sz)
          pB <- ggplot(data.frame(Node = names(cent_B), Value = cent_B), aes(x = reorder(Node, Value), y = Value)) +
            geom_col(fill = col_b, alpha = 0.85) + coord_flip() +
            labs(x = NULL, y = y_label, title = label_B()) + theme_minimal(base_size = base_sz)
          patchwork::wrap_plots(pA, pB, ncol = 2)
        }
      }
    }

    output$centrality_comparison_plot <- renderPlot({ req(networks_ready()); draw_centrality_plot() })

    register_figure_downloads(
      output, "dl_centrality", rv,
      filename = function(ext) {
        std <- if (isTRUE(input$cent_standardized)) "_Standardized_Supplementary" else ""
        is_multi <- isolate(input$comp_type) == "multigroup"
        grp <- if (is_multi) "Multi_Group" else paste0(slugify(label_A()), "_vs_", slugify(label_B()))
        plain_filename(paste0("Centrality_Comparison_", slugify(input$cent_measure %||% "strength"), std, "_", grp), ext)
      },
      draw   = function() print(draw_centrality_plot()),
      width  = function() input$cent_export_w %||% 10,
      height = 6, label = "Centrality comparison figure"
    )
    output$dl_centrality_csv <- downloadHandler(
      filename = function() {
        is_multi <- isolate(input$comp_type) == "multigroup"
        grp <- if (is_multi) "Multi_Group" else paste0(slugify(label_A()), "_vs_", slugify(label_B()))
        plain_filename(paste0("Centrality_Comparison_", slugify(input$cent_measure %||% "strength"), "_", grp), "csv")
      },
      content  = function(file) {
        is_multi <- isolate(input$comp_type) == "multigroup"
        measure  <- input$cent_measure %||% "strength"
        if (is_multi) {
          mats   <- net_matrices_multi(); labels <- group_labels_multi()
          rows   <- do.call(rbind, lapply(labels, function(nm) {
            cents <- compute_centrality(mats[[nm]], measure)
            data.frame(Group = nm, Node = names(cents), Value = round(as.numeric(cents), 4))
          }))
          write.csv(rows, file, row.names = FALSE)
        } else {
          req(net_matrix_A(), net_matrix_B())
          cA <- compute_centrality(net_matrix_A(), measure)
          cB <- compute_centrality(net_matrix_B(), measure)
          write.csv(data.frame(Node = names(cA), A = round(cA, 4), B = round(cB, 4)), file, row.names = FALSE)
        }
      }
    )

    # ── Multi-group bridge tab ────────────────────────────────────────────────
    output$multi_bridge_ui <- renderUI({
      if (is.null(rv$community_membership)) {
        return(div(class = "alert alert-warning",
                   bsicons::bs_icon("exclamation-triangle"),
                   " Community detection (Communities) must be run first — bridge centrality requires community membership assignments.",
                   tags$br(),
                   tags$small(class = "text-muted mt-1 d-block",
                              "Run Communities, then return here and click Run Comparison again.")))
      }
      mats   <- net_matrices_multi()
      labels <- group_labels_multi()
      if (length(mats) == 0) return(div(class = "text-muted p-3", "Run the multi-group comparison first."))

      if (!requireNamespace("networktools", quietly = TRUE)) {
        return(div(class = "alert alert-warning",
                   "Install the ", tags$code("networktools"), " package to compute bridge centrality."))
      }

      tagList(
        div(class = "alert alert-light border mb-3 small",
            tags$b("Bridge centrality "), "measures how strongly each node connects to nodes outside its community. ",
            "Values are computed per group using the community structure from Communities. ",
            "Comparisons should be made cautiously — community membership may differ across groups in practice. ",
            tags$a("Jones, Ma & McNally (2021)", href = REFS$jones_bridge[2], target = "_blank"), "."),
        selectInput(ns("bridge_measure"), "Bridge measure:",
                    choices = BRIDGE_MEASURES,
                    selected = "Bridge Strength"),
        plotOutput(ns("multi_bridge_plot"), height = "400px"),
        div(class = "mt-2",
            figure_download_ui(ns, "dl_bridge"))
      )
    })

    draw_multi_bridge <- function() {
      req(rv$community_membership)
      mats   <- net_matrices_multi()
      labels <- group_labels_multi()
      measure <- input$bridge_measure %||% "Bridge Strength"
      comm   <- rv$community_membership

      rows <- do.call(rbind, lapply(labels, function(nm) {
        mat  <- mats[[nm]]
        nds  <- colnames(mat)
        comm_sub <- map_communities_to_nodes(nds) %||% comm[seq_len(min(length(comm), length(nds)))]
        br <- tryCatch(
          networktools::bridge(mat, communities = comm_sub, useCommunities = "all", directed = FALSE),
          error = function(e) NULL
        )
        if (is.null(br)) return(NULL)
        vals <- tryCatch(as.numeric(br[[measure]]), error = function(e) NULL)
        if (is.null(vals) || length(vals) != length(nds)) return(NULL)
        data.frame(Node = nds, Value = vals, Group = nm, stringsAsFactors = FALSE)
      }))

      if (is.null(rows) || nrow(rows) == 0) {
        plot.new(); text(0.5, 0.5, "Bridge centrality could not be computed.", cex = 1.2); return()
      }

      palette <- multi_group_palette[seq_along(labels)]
      names(palette) <- labels
      if (length(labels) >= 1) palette[labels[1]] <- input$cent_col_a %||% palette[labels[1]]
      if (length(labels) >= 2) palette[labels[2]] <- input$cent_col_b %||% palette[labels[2]]

      ggplot(rows, aes(x = reorder(Node, Value), y = Value, fill = Group)) +
        geom_col(position = "dodge", alpha = 0.85, width = 0.7) +
        scale_fill_manual(values = palette) +
        coord_flip() +
        labs(x = NULL, y = measure, title = paste0("Bridge Centrality — ", measure), fill = NULL) +
        theme_minimal(base_size = input$cent_font %||% 12) +
        theme(legend.position = "top", panel.grid.minor = element_blank())
    }

    output$multi_bridge_plot <- renderPlot({ req(networks_ready()); draw_multi_bridge() })

    register_figure_downloads(
      output, "dl_bridge", rv,
      filename = function(ext) plain_filename(paste0("Multi_Group_Bridge_Comparison_", slugify(input$bridge_measure %||% "Bridge_Strength")), ext),
      draw   = function() print(draw_multi_bridge()),
      width  = function() input$cent_export_w %||% 10,
      height = 6, label = "Bridge comparison figure"
    )

    # ── All-Pairs NCT (multi-group / k-group extension) ──────────────────────
    # NCT() itself only ever compares two networks — this runs it once for
    # every pair of the k groups defined in Step "Split data by group — all N
    # groups", then Holm-corrects each test family (global strength, network
    # structure) ACROSS ALL PAIRS, so a fixed alpha = .05 still controls the
    # overall false-positive rate instead of being applied C(k,2) separate
    # times as if each pairwise test were the only one being run.
    output$multi_nct_ui <- renderUI({
      mats <- net_matrices_multi(); labels <- group_labels_multi()
      if (length(mats) < 2) return(div(class = "text-muted p-3", "Run the multi-group comparison first."))

      if (!requireNamespace("NetworkComparisonTest", quietly = TRUE)) {
        return(div(class = "alert alert-warning",
                   "Install the ", tags$code("NetworkComparisonTest"),
                   " package to run pairwise NCTs across groups."))
      }

      n_pairs <- choose(length(labels), 2)

      tagList(
        div(class = "alert alert-light border mb-3 small",
            tags$b("All-Pairs NCT: "), "runs the Network Comparison Test (",
            tags$a("van Borkulo et al., 2022", href = REFS$van_borkulo_nct[2], target = "_blank"),
            ") once for every pair of your ", length(labels), " groups (",
            n_pairs, " pair", if (n_pairs != 1) "s" else "",
            "), then applies a Holm correction across ALL pairs tested for each of the two ",
            "test families (global strength invariance, network structure invariance) — controlling the ",
            "overall false-positive rate the same way as running ", n_pairs,
            " separate 2-group comparisons and correcting across them by hand, without the manual work."),
        div(class = "d-flex gap-3 align-items-center mb-2",
            numericInput(ns("multi_nct_it"), "Permutations per pair:", 1000, min = 100, max = 5000, step = 100),
            actionButton(ns("run_multi_nct"), "Run All-Pairs NCT",
                         class = "btn-primary", icon = icon("play"))
        ),
        uiOutput(ns("multi_nct_progress_ui")),
        uiOutput(ns("multi_nct_results_ui"))
      )
    })

    # Async (future/promises) — same pattern as mod_stability.R's bootstrap
    # handlers (FUTURE_PLANS.md: "extending the async pattern app-wide").
    # This loop runs NetworkComparisonTest::NCT() once per group pair, each
    # with `it` permutations — for more than a couple of groups this can
    # take minutes, during which the ENTIRE app used to be unresponsive
    # (this observer previously ran synchronously with no future() call at
    # all — the uiOutput("multi_nct_progress_ui") hook below existed in the
    # UI but had no matching renderUI, i.e. silently rendered nothing, since
    # there was never an async operation for it to report progress on).
    # Everything read from reactiveVals (mats/datas/labels/gamma/it/pairs) is
    # resolved to plain values BEFORE entering future({...}) — future's
    # worker process cannot see reactive state, only the plain R objects
    # captured in its closure. All reactiveVal WRITES (multi_nct_res(),
    # multi_nct_error(), notifications, log_decision()) happen in the
    # %...>%/%...!% continuations, which run back on the main process, never
    # inside future({...}) itself.
    observeEvent(input$run_multi_nct, {
      mats   <- net_matrices_multi()
      datas  <- raw_data_multi()
      labels <- group_labels_multi()
      req(length(labels) >= 2)
      gamma <- input$gamma %||% 0.5
      it    <- input$multi_nct_it %||% 1000

      pairs <- utils::combn(labels, 2, simplify = FALSE)

      multi_nct_running(TRUE)
      multi_nct_error(NULL)
      multi_nct_start_time(Sys.time())
      shinyjs::disable("run_multi_nct")
      showNotification(
        sprintf("Running NCT for %d pair(s) — this may take a while.", length(pairs)),
        id = "multi_nct_msg", duration = NULL, type = "message"
      )

      future({
        clean_nct <- function(df) {
          df <- df[complete.cases(df), , drop = FALSE]
          df[apply(df, 1, function(r) all(is.finite(r))), , drop = FALSE]
        }
        rows <- lapply(pairs, function(pr) {
          d1 <- clean_nct(datas[[pr[1]]]); d2 <- clean_nct(datas[[pr[2]]])
          if (nrow(d1) < 10 || nrow(d2) < 10) {
            stop(sprintf("Pair '%s' vs '%s': fewer than 10 complete cases in one or both groups.", pr[1], pr[2]))
          }
          res <- NetworkComparisonTest::NCT(
            d1, d2, gamma = gamma, it = it, binary.data = FALSE,
            test.edges = FALSE, progressbar = FALSE
          )
          data.frame(
            Group_1 = pr[1], Group_2 = pr[2],
            glstrinv_real = res$glstrinv.real, glstrinv_pval = res$glstrinv.pval,
            nwinv_real    = res$nwinv.real,    nwinv_pval    = res$nwinv.pval,
            stringsAsFactors = FALSE
          )
        })
        do.call(rbind, rows)
      }, seed = TRUE) %...>% (function(result) {
        removeNotification("multi_nct_msg")
        multi_nct_running(FALSE)
        multi_nct_start_time(NULL)
        shinyjs::enable("run_multi_nct")

        summary_df <- build_pairwise_nct_summary(
          result$Group_1, result$Group_2,
          result$glstrinv_real, result$glstrinv_pval,
          result$nwinv_real, result$nwinv_pval
        )
        multi_nct_res(summary_df)

        n_sig_gs <- sum(summary_df$Global_Strength_p_Holm < 0.05, na.rm = TRUE)
        n_sig_ns <- sum(summary_df$Network_Structure_p_Holm < 0.05, na.rm = TRUE)
        log_decision(
          rv, step = "Network Comparison", decision = "k-group comparison method",
          choice = sprintf(
            "All-pairs Network Comparison Test across %d groups (%d pairs, %d permutations each), Holm-corrected across all pairs within each test family.",
            length(labels), nrow(summary_df), it
          ),
          rationale = sprintf(
            "Extends NCT (inherently pairwise) to k groups by testing every pair and correcting across the whole family, rather than treating each pairwise test as if it were the only one run. %d/%d pairs significant for global strength, %d/%d for network structure after Holm correction.",
            n_sig_gs, nrow(summary_df), n_sig_ns, nrow(summary_df)
          ),
          citation_keys = c("van_borkulo_nct", "holm_correction")
        )
        showNotification("All-pairs NCT complete.", type = "message")
      }) %...!% (function(e) {
        removeNotification("multi_nct_msg")
        multi_nct_running(FALSE)
        multi_nct_start_time(NULL)
        shinyjs::enable("run_multi_nct")
        multi_nct_error(conditionMessage(e))
        showNotification(paste("All-pairs NCT error:", conditionMessage(e)), type = "error", duration = NULL)
      })
      NULL
    })

    multi_nct_timer <- reactiveTimer(1500)

    output$multi_nct_progress_ui <- renderUI({
      multi_nct_timer()
      if (!multi_nct_running()) return(NULL)
      t_start <- multi_nct_start_time()
      if (is.null(t_start)) return(NULL)
      elapsed <- round(as.numeric(difftime(Sys.time(), t_start, units = "secs")))
      div(
        class = "alert alert-info d-flex align-items-center gap-2 py-2 mt-2",
        tags$span(class = "spinner-border spinner-border-sm flex-shrink-0"),
        div(
          tags$b("All-pairs NCT running"),
          tags$span(class = "ms-2 text-muted small", sprintf("%ds elapsed", elapsed)),
          div(class = "progress mt-1", style = "height:3px;",
              div(class = "progress-bar progress-bar-striped progress-bar-animated bg-info",
                  role = "progressbar", style = "width:100%;"))
        )
      )
    })

    output$multi_nct_results_ui <- renderUI({
      err <- multi_nct_error()
      if (!is.null(err)) return(div(class = "alert alert-danger mt-2", tags$b("Error: "), err))
      df <- multi_nct_res()
      if (is.null(df)) return(NULL)

      tagList(
        DTOutput(ns("multi_nct_table")),
        div(class = "mt-2",
            downloadButton(ns("dl_multi_nct_csv"), "CSV", class = "btn-sm btn-outline-secondary")),
        div(class = "alert alert-light border small mt-3",
            "\"_p_Holm\" columns are corrected across ALL pairs shown, separately for each test family — ",
            "compare these (not the raw \"_p\" columns) against alpha = .05.")
      )
    })

    output$multi_nct_table <- renderDT({
      req(multi_nct_res())
      datatable(multi_nct_res(), rownames = FALSE, options = list(dom = "t", paging = FALSE))
    })

    output$dl_multi_nct_csv <- downloadHandler(
      filename = function() plain_filename("All_Pairs_NCT_Summary", "csv"),
      content  = function(file) write.csv(multi_nct_res(), file, row.names = FALSE)
    )

    # ── Bridge EI (or other measure) comparison, 2-group ─────────────────────
    output$bridge_compare_ui <- renderUI({
      res <- bridge_compare_res()
      if (!requireNamespace("networktools", quietly = TRUE))
        return(div(class = "alert alert-warning", "Install the ", tags$code("networktools"), " package to run this comparison."))
      if (is.null(rv$community_membership))
        return(div(class = "text-muted p-3", bsicons::bs_icon("info-circle"),
                   " Run Communities first to fix a partition, then enable Bridge Comparison in the Methods panel and re-run."))
      if (is.null(res)) {
        err <- bridge_compare_error()
        if (!is.null(err)) return(err)
        return(div(class = "text-muted p-3",
                   "Bridge comparison was not run. Check that \"Bridge centrality comparison…\" is ",
                   "checked in the Methods panel, then click \"Run Comparison\" again."))
      }

      measure_sel <- input$bc_view_measure %||% "Bridge Expected Influence (1-step)"
      if (!measure_sel %in% res$measures) measure_sel <- res$measures[1]
      n_sig <- sum(res$p_holm[, measure_sel] < 0.05, na.rm = TRUE)

      tagList(
        selectInput(ns("bc_view_measure"), "Measure to display:",
                    choices = res$measures, selected = measure_sel, width = "100%"),
        checkboxInput(ns("bc_standardized"),
                      "Standardized (z-score) — supplementary companion to the raw comparison",
                      value = FALSE),

        div(class = "alert alert-light border mb-3", style = "font-size:0.85rem;",
            tags$b("How to read: "), "Each row is one node's selected measure, computed relative to the fixed ",
            "community partition from Communities (same partition applied to both groups). ",
            "Points show the bootstrap estimate; bars are 95% bootstrap CIs (percentile method). ",
            tags$b("p (Holm)"), " is a permutation test on the group difference — labels shuffled ",
            format(res$n_perm, big.mark = ","), " times (", res$n_perm_ok, " succeeded), Holm-corrected across ",
            length(res$nodes), " nodes, computed separately for each measure. Strength, Betweenness, and both ",
            "Expected Influence variants (1-step and 2-step) were all computed in this one run — switch the ",
            "dropdown above to compare them without re-running. ",
            tags$a(REFS$jones_bridge[1], href = REFS$jones_bridge[2], target = "_blank"), "."),

        layout_columns(col_widths = c(4, 4, 4),
          value_box(title = sprintf("%s bootstrap", res$labA), value = sprintf("%d / %d OK", res$A$n_ok, res$A$n_boot),
                    showcase = bsicons::bs_icon("arrow-repeat"), theme = if (res$A$n_ok < res$A$n_boot * 0.75) "warning" else "secondary"),
          value_box(title = sprintf("%s bootstrap", res$labB), value = sprintf("%d / %d OK", res$B$n_ok, res$B$n_boot),
                    showcase = bsicons::bs_icon("arrow-repeat"), theme = if (res$B$n_ok < res$B$n_boot * 0.75) "warning" else "secondary"),
          value_box(title = "Nodes significant (Holm)", value = n_sig,
                    showcase = bsicons::bs_icon("exclamation-triangle-fill"), theme = if (n_sig > 0) "danger" else "secondary")
        ),

        if (res$A$n_ok < res$A$n_boot * 0.75 || res$B$n_ok < res$B$n_boot * 0.75)
          div(class = "alert alert-warning small", bsicons::bs_icon("exclamation-triangle"),
              " A large share of bootstrap resamples failed for one or both groups — that group's bridge centrality may not replicate reliably within its own resamples (a stability problem independent of the group comparison). Treat its CI/point estimate with caution, especially if it's the smaller group."),

        plotOutput(ns("bridge_compare_plot"), height = paste0(max(300, length(res$nodes) * 28), "px")),
        div(class = "mt-2 d-flex gap-2",
            figure_download_ui(ns, "dl_bridge_compare", label = NULL),
            downloadButton(ns("dl_bridge_compare_csv"), "CSV", class = "btn-sm btn-outline-secondary")),

        card(class = "mt-3", card_header(tags$b("Per-node results")),
             card_body(class = "p-0", DTOutput(ns("bridge_compare_table"))))
      )
    })

    # Slices bridge_compare_res()'s per-measure matrices down to plain
    # per-node vectors for whichever measure is currently selected.
    bridge_compare_slice <- function() {
      res <- bridge_compare_res(); req(res)
      m <- input$bc_view_measure %||% "Bridge Expected Influence (1-step)"
      if (!m %in% res$measures) m <- res$measures[1]
      list(
        measure = m, nodes = res$nodes, labels = res$labels,
        A_point = res$A$point[, m], A_lo = res$A$ci_lo[, m], A_hi = res$A$ci_hi[, m],
        A_n_ok = res$A$n_ok, A_n_boot = res$A$n_boot,
        B_point = res$B$point[, m], B_lo = res$B$ci_lo[, m], B_hi = res$B$ci_hi[, m],
        B_n_ok = res$B$n_ok, B_n_boot = res$B$n_boot,
        diff = res$diff[, m], p_raw = res$p_raw[, m], p_holm = res$p_holm[, m],
        n_perm = res$n_perm, n_perm_ok = res$n_perm_ok, labA = res$labA, labB = res$labB
      )
    }

    # NOTE: matches the manuscript's Figure 11 ("Bridge Expected Influence by
    # Group, with 95% Bootstrap Confidence Intervals") — point SHAPE encodes
    # GROUP (circle = A, triangle = B, matching Figure 11's legend), with
    # significance shown via an asterisk on the node label instead (so shape
    # is available to encode group, as in the manuscript, rather than
    # significance). Nodes are sorted by |diff| WITHIN each community first
    # (per Figure 11's caption: "sorted by the magnitude of the observed
    # between-group difference within each community"), not globally.
    # input$bc_standardized toggles a z-scored supplementary companion,
    # matching the manuscript's Figure 11 -> Supplementary Figure S4 relationship.
    draw_bridge_compare <- function() {
      s <- bridge_compare_slice()

      comm_idx    <- map_communities_to_nodes(s$nodes)
      comm_labels <- rv$community_labels
      community   <- if (!is.null(comm_idx) && !is.null(comm_labels)) {
        ifelse(comm_idx >= 1 & comm_idx <= length(comm_labels), comm_labels[comm_idx], "Ungrouped")
      } else rep("All nodes", length(s$nodes))

      std_mode <- isTRUE(input$bc_standardized)
      A_pt <- if (std_mode) as.numeric(scale(s$A_point)) else s$A_point
      B_pt <- if (std_mode) as.numeric(scale(s$B_point)) else s$B_point
      # CIs are not well-defined after standardizing to a different scale
      # per group — the standardized view is a point-estimate-only
      # supplementary companion, matching how the manuscript's S2-S4
      # standardized figures drop the raw-scale CI machinery.
      A_lo <- if (std_mode) NA_real_ else s$A_lo
      A_hi <- if (std_mode) NA_real_ else s$A_hi
      B_lo <- if (std_mode) NA_real_ else s$B_lo
      B_hi <- if (std_mode) NA_real_ else s$B_hi

      sig     <- !is.na(s$p_holm) & s$p_holm < 0.05
      node_lbl <- ifelse(sig, paste0(s$labels, " *"), s$labels)

      ord_df <- data.frame(Node = node_lbl, Community = community,
                            diff = abs(A_pt - B_pt), stringsAsFactors = FALSE)
      ord_df <- ord_df[order(ord_df$Community, ord_df$diff), ]
      node_levels <- unique(ord_df$Node)

      df <- data.frame(
        Node = factor(node_lbl, levels = node_levels), Community = community,
        A = A_pt, A_lo = A_lo, A_hi = A_hi,
        B = B_pt, B_lo = B_lo, B_hi = B_hi
      )
      df <- df[order(df$Node), ]

      seg_df  <- data.frame(Node = df$Node, Community = df$Community, x = df$A, xend = df$B)
      df_long <- data.frame(
        Node      = rep(df$Node, 2),
        Community = rep(df$Community, 2),
        Group     = rep(c(s$labA, s$labB), each = nrow(df)),
        Value     = c(df$A, df$B), Lo = c(df$A_lo, df$B_lo), Hi = c(df$A_hi, df$B_hi)
      )

      x_lab <- if (std_mode) paste0(s$measure, " (standardized, z-score)") else s$measure
      title_lab <- if (std_mode)
        paste0(s$measure, " by Group (Standardized) — Supplementary companion")
      else
        paste0(s$measure, " by Group, with 95% Bootstrap Confidence Intervals")

      p <- ggplot() +
        geom_segment(data = seg_df, aes(x = x, xend = xend, y = Node, yend = Node),
                     colour = "grey70", linewidth = 0.6) +
        {if (!std_mode) geom_errorbarh(data = df_long, aes(y = Node, xmin = Lo, xmax = Hi, colour = Group),
                                        height = 0.15, alpha = 0.5)} +
        geom_point(data = df_long, aes(x = Value, y = Node, colour = Group, shape = Group), size = 3) +
        scale_colour_manual(values = setNames(c(input$cent_col_a %||% "#2980b9", input$cent_col_b %||% "#e74c3c"),
                                              c(s$labA, s$labB))) +
        scale_shape_manual(values = setNames(c(16, 17), c(s$labA, s$labB))) +
        labs(x = x_lab, y = NULL, colour = "Group", shape = "Group",
             title = title_lab,
             subtitle = "* = Holm-significant group difference") +
        theme_minimal(base_size = input$cent_font %||% 12) +
        theme(legend.position = "top", panel.grid.minor = element_blank())

      if (length(unique(df$Community)) > 1)
        p <- p + facet_grid(rows = vars(Community), scales = "free_y", space = "free_y")
      p
    }

    output$bridge_compare_plot <- renderPlot({ req(bridge_compare_res()); draw_bridge_compare() })

    register_figure_downloads(
      output, "dl_bridge_compare", rv,
      filename = function(ext) {
        std <- if (isTRUE(input$bc_standardized)) "_Standardized_Supplementary" else ""
        m   <- slugify(input$bc_view_measure %||% "Bridge_EI")
        plain_filename(paste0("Bridge_Comparison_", m, std, "_", slugify(label_A()), "_vs_", slugify(label_B())), ext)
      },
      draw   = function() { req(bridge_compare_res()); print(draw_bridge_compare()) },
      width  = function() input$cent_export_w %||% 10,
      height = function() max(4, length(bridge_compare_res()$nodes) * 0.3),
      label  = "Bridge comparison figure"
    )

    output$bridge_compare_table <- renderDT({
      s <- bridge_compare_slice()
      df <- data.frame(
        Node = s$labels,
        A_est = round(s$A_point, 4), A_CI = sprintf("[%.3f, %.3f]", s$A_lo, s$A_hi),
        B_est = round(s$B_point, 4), B_CI = sprintf("[%.3f, %.3f]", s$B_lo, s$B_hi),
        Diff  = round(s$diff, 4),
        p_Holm = round(s$p_holm, 4),
        Significant = ifelse(is.na(s$p_holm), "—", ifelse(s$p_holm < 0.05, "Yes *", "No")),
        stringsAsFactors = FALSE
      )
      df <- df[order(df$p_Holm, na.last = TRUE), ]
      datatable(df, rownames = FALSE, class = "compact stripe hover",
                options = list(pageLength = 15, dom = "ftp"),
                colnames = c("Node", paste0(s$labA, " est."), paste0(s$labA, " 95% CI"),
                             paste0(s$labB, " est."), paste0(s$labB, " 95% CI"),
                             "Difference", "p (Holm)", "Significant?")) |>
        formatStyle("Significant", backgroundColor = styleEqual("Yes *", "#fef9e7"))
    })

    output$dl_bridge_compare_csv <- downloadHandler(
      filename = function() plain_filename(paste0("Bridge_Comparison_", slugify(label_A()), "_vs_", slugify(label_B())), "csv"),
      content  = function(file) {
        res <- bridge_compare_res(); req(res)
        # Long format across all measures (Strength, Betweenness, EI 1-step, EI 2-step)
        # so both Expected Influence variants are in the same file for direct comparison.
        rows <- do.call(rbind, lapply(res$measures, function(m) {
          data.frame(
            Measure = m, Node = res$labels,
            A_est = round(res$A$point[, m], 4), A_CI_lo = round(res$A$ci_lo[, m], 4), A_CI_hi = round(res$A$ci_hi[, m], 4),
            B_est = round(res$B$point[, m], 4), B_CI_lo = round(res$B$ci_lo[, m], 4), B_CI_hi = round(res$B$ci_hi[, m], 4),
            Diff = round(res$diff[, m], 4), p_raw = round(res$p_raw[, m], 4), p_Holm = round(res$p_holm[, m], 4),
            stringsAsFactors = FALSE
          )
        }))
        write.csv(rows, file, row.names = FALSE)
      }
    )

    # ── Standard centrality comparison (bootstrap + permutation), 2-group ────
    # Structurally identical to the bridge_compare_* block above — same
    # bootstrap-CI + Holm-corrected permutation-test presentation — just
    # backed by centrality_compare_res() instead of bridge_compare_res().
    output$centrality_compare_ui <- renderUI({
      res <- centrality_compare_res()
      if (is.null(res)) {
        err <- centrality_compare_error()
        if (!is.null(err)) return(err)
        return(div(class = "text-muted p-3",
                   "Standard centrality comparison was not run. Enable it in the Methods panel and re-run the comparison."))
      }

      measure_sel <- input$cc_view_measure %||% res$measures[1]
      if (!measure_sel %in% res$measures) measure_sel <- res$measures[1]
      n_sig <- sum(res$p_holm[, measure_sel] < 0.05, na.rm = TRUE)

      tagList(
        selectInput(ns("cc_view_measure"), "Measure to display:",
                    choices = res$measures, selected = measure_sel, width = "100%"),

        div(class = "alert alert-light border mb-3", style = "font-size:0.85rem;",
            tags$b("How to read: "), "Each row is one node's selected measure. ",
            "Points show the bootstrap estimate; bars are 95% bootstrap CIs (percentile method). ",
            tags$b("p (Holm)"), " is a permutation test on the group difference — labels shuffled ",
            format(res$n_perm, big.mark = ","), " times (", res$n_perm_ok, " succeeded), Holm-corrected across ",
            length(res$nodes), " nodes, computed separately for each measure. Strength, Expected Influence, ",
            "Betweenness, and Closeness were all computed in this one run — switch the dropdown above to compare ",
            "them without re-running. ",
            tags$a(REFS$bringmann_centrality[1], href = REFS$bringmann_centrality[2], target = "_blank"), "."),

        layout_columns(col_widths = c(4, 4, 4),
          value_box(title = sprintf("%s bootstrap", res$labA), value = sprintf("%d / %d OK", res$A$n_ok, res$A$n_boot),
                    showcase = bsicons::bs_icon("arrow-repeat"), theme = if (res$A$n_ok < res$A$n_boot * 0.75) "warning" else "secondary"),
          value_box(title = sprintf("%s bootstrap", res$labB), value = sprintf("%d / %d OK", res$B$n_ok, res$B$n_boot),
                    showcase = bsicons::bs_icon("arrow-repeat"), theme = if (res$B$n_ok < res$B$n_boot * 0.75) "warning" else "secondary"),
          value_box(title = "Nodes significant (Holm)", value = n_sig,
                    showcase = bsicons::bs_icon("exclamation-triangle-fill"), theme = if (n_sig > 0) "danger" else "secondary")
        ),

        if (res$A$n_ok < res$A$n_boot * 0.75 || res$B$n_ok < res$B$n_boot * 0.75)
          div(class = "alert alert-warning small", bsicons::bs_icon("exclamation-triangle"),
              " A large share of bootstrap resamples failed for one or both groups — that group's centrality may not replicate reliably within its own resamples. Treat its CI/point estimate with caution, especially if it's the smaller group."),

        plotOutput(ns("centrality_compare_plot"), height = paste0(max(300, length(res$nodes) * 28), "px")),
        div(class = "mt-2 d-flex gap-2",
            figure_download_ui(ns, "dl_centrality_compare", label = NULL),
            downloadButton(ns("dl_centrality_compare_csv"), "CSV", class = "btn-sm btn-outline-secondary")),

        card(class = "mt-3", card_header(tags$b("Per-node results")),
             card_body(class = "p-0", DTOutput(ns("centrality_compare_table"))))
      )
    })

    centrality_compare_slice <- function() {
      res <- centrality_compare_res(); req(res)
      m <- input$cc_view_measure %||% res$measures[1]
      if (!m %in% res$measures) m <- res$measures[1]
      list(
        measure = m, nodes = res$nodes, labels = res$labels,
        A_point = res$A$point[, m], A_lo = res$A$ci_lo[, m], A_hi = res$A$ci_hi[, m],
        A_n_ok = res$A$n_ok, A_n_boot = res$A$n_boot,
        B_point = res$B$point[, m], B_lo = res$B$ci_lo[, m], B_hi = res$B$ci_hi[, m],
        B_n_ok = res$B$n_ok, B_n_boot = res$B$n_boot,
        diff = res$diff[, m], p_raw = res$p_raw[, m], p_holm = res$p_holm[, m],
        n_perm = res$n_perm, n_perm_ok = res$n_perm_ok, labA = res$labA, labB = res$labB
      )
    }

    draw_centrality_compare <- function() {
      s <- centrality_compare_slice()
      ord       <- order(abs(s$diff))
      nodes_ord <- s$labels[ord]
      y_idx     <- seq_along(nodes_ord)

      df <- data.frame(
        y = y_idx, Node = nodes_ord,
        A = s$A_point[ord], A_lo = s$A_lo[ord], A_hi = s$A_hi[ord],
        B = s$B_point[ord], B_lo = s$B_lo[ord], B_hi = s$B_hi[ord],
        Sig = !is.na(s$p_holm[ord]) & s$p_holm[ord] < 0.05
      )
      seg_df  <- data.frame(y = df$y, x = df$A, xend = df$B)
      df_long <- data.frame(
        y     = rep(df$y, 2) + rep(c(-0.15, 0.15), each = nrow(df)),
        Group = rep(c(s$labA, s$labB), each = nrow(df)),
        Value = c(df$A, df$B), Lo = c(df$A_lo, df$B_lo), Hi = c(df$A_hi, df$B_hi),
        Sig   = rep(df$Sig, 2)
      )

      ggplot() +
        geom_segment(data = seg_df, aes(x = x, xend = xend, y = y, yend = y),
                     colour = "grey70", linewidth = 0.6) +
        geom_errorbarh(data = df_long, aes(y = y, xmin = Lo, xmax = Hi, colour = Group),
                       height = 0.15, alpha = 0.5) +
        geom_point(data = df_long, aes(x = Value, y = y, colour = Group, shape = Sig), size = 3) +
        scale_y_continuous(breaks = df$y, labels = df$Node, expand = expansion(add = 0.6)) +
        scale_colour_manual(values = setNames(c(input$cent_col_a %||% "#2980b9", input$cent_col_b %||% "#e74c3c"),
                                              c(s$labA, s$labB))) +
        scale_shape_manual(values = c("TRUE" = 17, "FALSE" = 16), guide = "none") +
        labs(x = s$measure, y = NULL, colour = NULL,
             title = paste0("Centrality comparison — ", s$measure),
             subtitle = "Triangles = Holm-significant group difference") +
        theme_minimal(base_size = input$cent_font %||% 12) +
        theme(legend.position = "top", panel.grid.minor = element_blank())
    }

    output$centrality_compare_plot <- renderPlot({ req(centrality_compare_res()); draw_centrality_compare() })

    register_figure_downloads(
      output, "dl_centrality_compare", rv,
      filename = function(ext) plain_filename(paste0("Centrality_Diff_Test_", slugify(label_A()), "_vs_", slugify(label_B())), ext),
      draw   = function() { req(centrality_compare_res()); print(draw_centrality_compare()) },
      width  = function() input$cent_export_w %||% 10,
      height = function() max(4, length(centrality_compare_res()$nodes) * 0.3),
      label  = "Centrality difference figure"
    )

    output$centrality_compare_table <- renderDT({
      s <- centrality_compare_slice()
      df <- data.frame(
        Node = s$labels,
        A_est = round(s$A_point, 4), A_CI = sprintf("[%.3f, %.3f]", s$A_lo, s$A_hi),
        B_est = round(s$B_point, 4), B_CI = sprintf("[%.3f, %.3f]", s$B_lo, s$B_hi),
        Diff  = round(s$diff, 4),
        p_Holm = round(s$p_holm, 4),
        Significant = ifelse(is.na(s$p_holm), "—", ifelse(s$p_holm < 0.05, "Yes *", "No")),
        stringsAsFactors = FALSE
      )
      df <- df[order(df$p_Holm, na.last = TRUE), ]
      datatable(df, rownames = FALSE, class = "compact stripe hover",
                options = list(pageLength = 15, dom = "ftp"),
                colnames = c("Node", paste0(s$labA, " est."), paste0(s$labA, " 95% CI"),
                             paste0(s$labB, " est."), paste0(s$labB, " 95% CI"),
                             "Difference", "p (Holm)", "Significant?")) |>
        formatStyle("Significant", backgroundColor = styleEqual("Yes *", "#fef9e7"))
    })

    output$dl_centrality_compare_csv <- downloadHandler(
      filename = function() plain_filename(paste0("Centrality_Diff_Test_", slugify(label_A()), "_vs_", slugify(label_B())), "csv"),
      content  = function(file) {
        res <- centrality_compare_res(); req(res)
        rows <- do.call(rbind, lapply(res$measures, function(m) {
          data.frame(
            Measure = m, Node = res$labels,
            A_est = round(res$A$point[, m], 4), A_CI_lo = round(res$A$ci_lo[, m], 4), A_CI_hi = round(res$A$ci_hi[, m], 4),
            B_est = round(res$B$point[, m], 4), B_CI_lo = round(res$B$ci_lo[, m], 4), B_CI_hi = round(res$B$ci_hi[, m], 4),
            Diff = round(res$diff[, m], 4), p_raw = round(res$p_raw[, m], 4), p_Holm = round(res$p_holm[, m], 4),
            stringsAsFactors = FALSE
          )
        }))
        write.csv(rows, file, row.names = FALSE)
      }
    )

    # ── Custom permutation test (ad hoc node-set hypothesis) ─────────────────
    output$custom_perm_ui <- renderUI({
      if (is.null(rv$weight_matrix)) {
        return(div(class = "alert alert-info small",
                   bsicons::bs_icon("info-circle"),
                   " Estimate a network in Estimate before running a custom permutation test."))
      }
      raw_nodes <- colnames(rv$weight_matrix)
      disp      <- get_net_labels(raw_nodes)
      choices   <- setNames(raw_nodes, disp)

      tagList(
        tags$p(class = "small text-muted mb-2",
               "Test an arbitrary hypothesis about edge weights within/between two node sets from the ",
               "currently estimated network (Estimate) — e.g. \"is the average edge weight within an anxiety-item ",
               "subset different from the average edge weight within a depression-item subset?\" Node-to-set ",
               "labels are randomly reshuffled (set sizes held fixed) to build a null distribution; this is a ",
               "bespoke, ad hoc test — not a substitute for NCT or the difference tests above."),
        layout_columns(col_widths = c(6, 6),
          pickerInput(ns("custom_set_a"), "Set A (nodes):", choices = choices,
                      multiple = TRUE, options = list(`live-search` = TRUE, `actions-box` = TRUE)),
          pickerInput(ns("custom_set_b"), "Set B (nodes):", choices = choices,
                      multiple = TRUE, options = list(`live-search` = TRUE, `actions-box` = TRUE))
        ),
        selectInput(ns("custom_stat"), "Statistic to compare:",
                    choices = c(
                      "Mean edge weight within set"                  = "within",
                      "Mean edge weight between sets"                = "between",
                      "Difference: within-Set-A minus within-Set-B"  = "diff_within"
                    ), selected = "diff_within", width = "100%"),
        uiOutput(ns("custom_within_set_ui")),
        numericInput(ns("custom_nperm"), "Number of permutations:", 1000, min = 100, max = 20000, step = 100),
        div(class = "d-grid mt-2",
            actionButton(ns("run_custom_perm"), "Run Test", class = "btn-outline-primary", icon = icon("play"))),
        uiOutput(ns("custom_perm_results_ui"))
      )
    })

    output$custom_within_set_ui <- renderUI({
      req(identical(input$custom_stat, "within"))
      radioButtons(ns("custom_within_set"), "\"Within set\" refers to:",
                   choices = c("Set A" = "A", "Set B" = "B"), selected = "A", inline = TRUE)
    })

    observeEvent(input$run_custom_perm, {
      req(rv$weight_matrix, input$custom_stat)
      set_a <- input$custom_set_a
      set_b <- input$custom_set_b

      if (length(set_a) == 0 || length(set_b) == 0) {
        showNotification("Select at least one node for both Set A and Set B.", type = "error", duration = NULL)
        return()
      }
      if (length(intersect(set_a, set_b)) > 0) {
        showNotification("Set A and Set B must not overlap — remove shared nodes from one set.", type = "error", duration = NULL)
        return()
      }
      needs_within <- input$custom_stat %in% c("within", "diff_within")
      if (needs_within && (length(set_a) < 2 || length(set_b) < 2)) {
        showNotification("Each set needs at least 2 nodes to compute a within-set mean edge weight.", type = "error", duration = NULL)
        return()
      }

      n_perm <- input$custom_nperm %||% 1000
      within_set <- input$custom_within_set %||% "A"

      withProgress(message = "Running custom permutation test…", value = 0.2, {
        mat <- as.matrix(rv$weight_matrix)
        res <- tryCatch(
          custom_permutation_test(mat, set_a, set_b, input$custom_stat, within_set, n_perm),
          error = function(e) { showNotification(paste("Permutation test error:", e$message), type = "error", duration = NULL); NULL }
        )
        incProgress(0.8, "Done")

        if (!is.null(res)) {
          custom_perm_res(res)
          log_decision(
            rv, step = "Network Comparison", decision = "Custom permutation test",
            choice = sprintf("Set A = {%s} vs Set B = {%s}; statistic = %s; %d permutations; observed = %.4f, p = %.4f",
                              paste(get_net_labels(set_a), collapse = ", "),
                              paste(get_net_labels(set_b), collapse = ", "),
                              custom_stat_label(input$custom_stat, within_set),
                              n_perm, res$observed, res$p_value),
            rationale = "Ad hoc permutation test for a user-defined hypothesis about edge-weight differences between two node sets, not covered by NCT or the standard centrality/bridge difference tests.",
            citation_keys = character(0)
          )
        }
      })
    })

    output$custom_perm_results_ui <- renderUI({
      res <- custom_perm_res()
      if (is.null(res)) return(NULL)
      sig <- !is.na(res$p_value) && res$p_value < 0.05
      tagList(
        tags$hr(),
        layout_columns(col_widths = c(6, 6),
          value_box(title = "Observed statistic", value = sprintf("%.4f", res$observed),
                    showcase = bsicons::bs_icon("calculator"), theme = "secondary"),
          value_box(title = "Permutation p-value", value = sprintf("p = %.4f", res$p_value),
                    showcase = bsicons::bs_icon(if (sig) "exclamation-triangle-fill" else "check-circle"),
                    theme = if (sig) "danger" else "secondary")
        ),
        plotOutput(ns("custom_perm_plot"), height = "320px"),
        div(class = "small text-muted mt-1",
            sprintf("Null distribution built from %d permutations of node-to-set labels (set sizes fixed at %d and %d nodes). Two-sided p-value = proportion of null-distribution values at least as extreme as the observed statistic (deviation from the null distribution's own mean).",
                    res$n_perm, res$nA, res$nB))
      )
    })

    output$custom_perm_plot <- renderPlot({
      res <- custom_perm_res(); req(res)
      df <- data.frame(Value = res$null_vals)
      ggplot(df, aes(x = Value)) +
        geom_histogram(bins = 40, fill = "#2980b9", alpha = 0.75, colour = "white") +
        geom_vline(xintercept = res$observed, colour = "#e74c3c", linewidth = 1, linetype = "dashed") +
        labs(x = res$stat_label, y = "Count",
             title = "Null distribution (permuted node-to-set labels)",
             subtitle = sprintf("Observed value = %.4f (dashed line), p = %.4f", res$observed, res$p_value)) +
        theme_bw(base_size = 12) +
        theme(panel.grid.minor = element_blank(), panel.grid.major = element_blank())
    })

  })
}

# ── Local helpers ─────────────────────────────────────────────────────────────

# The exact list keys networktools::bridge() returns for an undirected graph
# (verified against its source — case/spacing must match exactly or `[[`
# silently returns NULL rather than erroring). All are computed in a single
# bridge() call, so extracting all of them costs nothing extra per iteration.
BRIDGE_MEASURES <- c("Bridge Strength", "Bridge Betweenness",
                     "Bridge Expected Influence (1-step)", "Bridge Expected Influence (2-step)")

# Standard (non-bridge) centrality measures made available to the generalized
# difference-test machinery below. Names are display labels (used as column
# names / dropdown choices); values are the `measure` codes compute_centrality()
# understands.
STANDARD_CENTRALITY_MEASURES <- c(Strength = "strength", "Expected Influence" = "ei",
                                   Betweenness = "betweenness", Closeness = "closeness")

# ── Generalized bootstrap + permutation difference-test machinery ────────────
#
# The functions below were originally written as bridge_boot_group() /
# bridge_permutation_test(), hardcoded to BRIDGE_MEASURES via networktools::
# bridge(). They have been generalized to centrality_boot_group() /
# centrality_permutation_test(), which accept a `measure_fn(mat)` — any
# function that takes an estimated weight matrix and returns either a named
# numeric vector (one value per node) or a nodes x measures numeric matrix.
# bridge_boot_group() / bridge_permutation_test() are now thin wrappers that
# build a bridge-measure-extracting `measure_fn` closing over `comm` and
# BRIDGE_MEASURES, then delegate — the resampling/shuffling loop, CI method,
# and p-value calculation are byte-for-byte the same as before.

# Explains why bridge_boot_group()/centrality_boot_group() came back NULL for
# one or both groups (i.e. even the FULL-SAMPLE point estimate failed, not
# just some bootstrap resamples — a much harder failure than the "too few
# resamples converged" warning already shown elsewhere in this file). This is
# the two-group counterpart of mod_stability.R's diagnose_bootstrap_failure():
# same underlying causes (too few observations per node, missingness,
# zero/near-constant variables), but checked per-group and reported so the
# user knows WHICH group is the problem, since a comparison can fail even
# when one of the two groups would estimate perfectly well on its own.
diagnose_group_comparison_failure <- function(dA, dB, labA, labB, bootA, bootB) {
  check_one <- function(df, label) {
    if (is.null(df) || !is.data.frame(df) || nrow(df) == 0)
      return(sprintf("%s: no complete-case data available.", label))
    n <- nrow(df); p <- ncol(df)
    ratio <- if (p > 0) round(n / p, 1) else NA_real_
    zero_var <- names(df)[sapply(df, function(x) {
      v <- suppressWarnings(stats::var(x, na.rm = TRUE))
      is.na(v) || v < 1e-8
    })]
    near_const <- setdiff(names(df)[sapply(df, function(x) {
      x <- stats::na.omit(x)
      length(x) > 0 && (max(table(x)) / length(x)) > 0.95
    })], zero_var)

    reasons <- character(0)
    if (!is.na(ratio) && ratio < 5)
      reasons <- c(reasons, sprintf("low observations-per-node ratio (N = %d, %d nodes → %.1f obs/node; aim for ≥ 10×)", n, p, ratio))
    if (length(zero_var) > 0)
      reasons <- c(reasons, sprintf("zero/near-zero variance variable(s): %s", paste(zero_var, collapse = ", ")))
    if (length(near_const) > 0)
      reasons <- c(reasons, sprintf("highly skewed/near-constant variable(s) (>95%% one value): %s", paste(near_const, collapse = ", ")))
    if (length(reasons) == 0)
      reasons <- "no obvious data issue detected — this may be a borderline case where EBICglasso failed to converge on the full sample for this specific gamma/tuning value; try a larger gamma (more regularisation) in Estimate."

    sprintf("%s (n = %d): %s", label, n, paste(reasons, collapse = "; "))
  }

  lines <- character(0)
  if (is.null(bootA)) lines <- c(lines, check_one(dA, labA))
  if (is.null(bootB)) lines <- c(lines, check_one(dB, labB))
  if (length(lines) == 0) return(NULL)

  div(
    class = "alert alert-danger mt-2", style = "font-size:0.85rem;",
    tags$b(bsicons::bs_icon("exclamation-triangle-fill"), " Bootstrap failed for one or both groups: "),
    tags$hr(class = "my-2"),
    tags$p(class = "mb-1",
      tags$b("What this means: "),
      "The full-sample network/measure estimate itself failed for at least one group ",
      "(not just some individual bootstrap resamples) — a harder failure than low-precision CIs. ",
      "This reflects a property of that group's data, not an app error."),
    tags$ul(class = "mb-1", lapply(lines, tags$li)),
    tags$p(class = "mb-0 small text-muted",
      "General remedies: increase that group's sample size, apply multiple imputation instead of pairwise/listwise deletion (Import), ",
      "exclude near-constant/rare variables (Import → Variable Setup), or increase EBIC gamma (Estimate) for a sparser, more stable model.")
  )
}

# Bootstraps ONE group's data: computes the point-estimate measure(s) (via
# `measure_fn`) on the full sample, then case-resamples (with replacement)
# n_boot times, re-estimating the EBICglasso network and `measure_fn` on each
# resample to build a 95% percentile CI per node per measure. Returns
# matrices shaped nodes x measures.
centrality_boot_group <- function(data, measure_fn, measure_names, gamma, n_boot, n_cores) {
  net0 <- tryCatch(bootnet::estimateNetwork(data, default = "EBICglasso", tuning = gamma, verbose = FALSE),
                   error = function(e) NULL)
  if (is.null(net0)) return(NULL)
  mat0  <- as.matrix(net0$graph)
  point <- tryCatch(measure_fn(mat0), error = function(e) NULL)
  if (is.null(point)) return(NULL)
  if (!is.matrix(point)) point <- matrix(point, nrow = 1)  # guard against single-node edge case
  dimnames(point) <- list(colnames(mat0), measure_names)

  n <- nrow(data)
  run_one <- function(i) {
    idx <- sample.int(n, n, replace = TRUE)
    d_b <- data[idx, , drop = FALSE]
    tryCatch({
      net_b <- bootnet::estimateNetwork(d_b, default = "EBICglasso", tuning = gamma, verbose = FALSE)
      out   <- measure_fn(as.matrix(net_b$graph))
      if (!is.matrix(out)) out <- matrix(out, nrow = 1)
      out
    }, error = function(e) NULL)
  }

  results <- if (n_cores > 1L && requireNamespace("parallel", quietly = TRUE)) {
    cl <- parallel::makeCluster(n_cores)
    on.exit(parallel::stopCluster(cl), add = TRUE)
    parallel::clusterEvalQ(cl, { library(bootnet) })
    parallel::clusterExport(cl, c("data", "gamma", "n", "measure_fn"), envir = environment())
    parallel::parLapply(cl, seq_len(n_boot), run_one)
  } else {
    lapply(seq_len(n_boot), run_one)
  }

  ok   <- Filter(function(x) !is.null(x) && all(dim(x) == dim(point)), results)
  n_ok <- length(ok)
  if (n_ok < 10) {
    na_mat <- matrix(NA_real_, nrow(point), ncol(point), dimnames = dimnames(point))
    return(list(point = point, ci_lo = na_mat, ci_hi = na_mat,
                n_ok = n_ok, n_boot = n_boot, nodes = rownames(point)))
  }
  arr   <- array(unlist(ok), dim = c(nrow(point), ncol(point), n_ok))
  ci_lo <- apply(arr, c(1, 2), stats::quantile, probs = 0.025, na.rm = TRUE)
  ci_hi <- apply(arr, c(1, 2), stats::quantile, probs = 0.975, na.rm = TRUE)
  dimnames(ci_lo) <- dimnames(point); dimnames(ci_hi) <- dimnames(point)
  list(point = point, ci_lo = ci_lo, ci_hi = ci_hi,
       n_ok = n_ok, n_boot = n_boot, nodes = rownames(point))
}

# Bridge-specific wrapper — preserves the exact original call site
# (bridge_boot_group(data, comm, gamma, n_boot, n_cores)) and behaviour.
# `comm` and `BRIDGE_MEASURES` are captured as local bindings (not looked up
# in the global environment) so the measure_fn closure serializes correctly
# to parallel workers.
bridge_boot_group <- function(data, comm, gamma, n_boot, n_cores) {
  measures <- BRIDGE_MEASURES
  measure_fn <- function(mat) {
    br <- tryCatch(networktools::bridge(mat, communities = comm, useCommunities = "all", directed = FALSE),
                   error = function(e) NULL)
    if (is.null(br)) return(NULL)
    point <- sapply(measures, function(m) as.numeric(br[[m]]))
    if (!is.matrix(point)) point <- matrix(point, nrow = 1)
    dimnames(point) <- list(colnames(mat), measures)
    point
  }
  centrality_boot_group(data, measure_fn, measures, gamma, n_boot, n_cores)
}

# Permutation test for the group difference in ANY named numeric
# vector-per-node measure computed by `measure_fn`: pools both groups' raw
# data, shuffles the group assignment (preserving each group's original N)
# n_perm times, re-estimates an EBICglasso network per shuffle, and
# recomputes `measure_fn`'s per-node differences under each shuffle to build
# a per-node, per-measure null distribution — parallel to how NCT permutes
# labels for its own global-strength / structure / edge tests. `measure_fn(mat)`
# must return either a named numeric vector (single measure) or a nodes x
# measures numeric matrix. Returns $diffs as an array shaped
# [node, measure, permutation].
centrality_permutation_test <- function(dataA, dataB, measure_fn, measure_names, gamma, n_perm, n_cores) {
  nA <- nrow(dataA); nB <- nrow(dataB)
  common_cols <- intersect(colnames(dataA), colnames(dataB))
  dataA  <- dataA[, common_cols, drop = FALSE]
  dataB  <- dataB[, common_cols, drop = FALSE]
  pooled <- rbind(dataA, dataB)
  ntot   <- nA + nB
  p      <- length(common_cols)
  n_meas <- length(measure_names)

  run_one <- function(i) {
    perm_idx <- sample.int(ntot, ntot)
    dA <- pooled[perm_idx[seq_len(nA)], , drop = FALSE]
    dB <- pooled[perm_idx[(nA + 1):ntot], , drop = FALSE]
    tryCatch({
      netA <- bootnet::estimateNetwork(dA, default = "EBICglasso", tuning = gamma, verbose = FALSE)
      netB <- bootnet::estimateNetwork(dB, default = "EBICglasso", tuning = gamma, verbose = FALSE)
      mA <- measure_fn(as.matrix(netA$graph))
      mB <- measure_fn(as.matrix(netB$graph))
      if (!is.matrix(mA)) mA <- matrix(mA, ncol = 1)
      if (!is.matrix(mB)) mB <- matrix(mB, ncol = 1)
      mA - mB
    }, error = function(e) NULL)
  }

  results <- if (n_cores > 1L && requireNamespace("parallel", quietly = TRUE)) {
    cl <- parallel::makeCluster(n_cores)
    on.exit(parallel::stopCluster(cl), add = TRUE)
    parallel::clusterEvalQ(cl, { library(bootnet) })
    parallel::clusterExport(cl, c("pooled", "nA", "ntot", "gamma", "measure_fn"), envir = environment())
    parallel::parLapply(cl, seq_len(n_perm), run_one)
  } else {
    lapply(seq_len(n_perm), run_one)
  }

  ok <- Filter(function(x) !is.null(x) && is.matrix(x) && nrow(x) == p && ncol(x) == n_meas, results)
  if (length(ok) == 0) return(list(diffs = array(dim = c(p, n_meas, 0)), n_ok = 0L))
  arr <- array(unlist(ok), dim = c(p, n_meas, length(ok)))
  list(diffs = arr, n_ok = length(ok))
}

# Bridge-specific wrapper — preserves the exact original call site
# (bridge_permutation_test(dataA, dataB, comm, gamma, n_perm, n_cores)) and
# behaviour (all BRIDGE_MEASURES computed together per shuffle, identical
# pooled/shuffle/recompute logic and p-value calculation as before).
bridge_permutation_test <- function(dataA, dataB, comm, gamma, n_perm, n_cores) {
  measures <- BRIDGE_MEASURES
  measure_fn <- function(mat) {
    br  <- networktools::bridge(mat, communities = comm, useCommunities = "all", directed = FALSE)
    out <- sapply(measures, function(m) as.numeric(br[[m]]))
    if (!is.matrix(out)) out <- matrix(out, nrow = 1)
    dimnames(out) <- list(colnames(mat), measures)
    out
  }
  centrality_permutation_test(dataA, dataB, measure_fn, measures, gamma, n_perm, n_cores)
}

nct_box <- function(title, stat, p, description) {
  p_val  <- round(p, 4); stat_r <- round(stat, 3)
  sig    <- !is.na(p_val) && p_val < 0.05
  p_text <- if (is.na(p_val)) "—" else if (p_val < 0.0001) "< .0001" else sprintf("%.4f", p_val)

  value_box(
    title = title,
    value = tags$div(
      style = "font-size:1.05rem; line-height:1.6; white-space:normal; overflow:visible;",
      tags$div(tags$span(class = "small text-uppercase text-muted", "Statistic "), tags$b(stat_r)),
      tags$div(
        tags$span(class = "small text-uppercase text-muted", "p-value "),
        tags$b(paste0("p = ", p_text)),
        tags$span(class = if (sig) "badge bg-danger ms-1" else "badge bg-secondary ms-1",
                  if (sig) "Significant" else "n.s.")
      )
    ),
    showcase = bsicons::bs_icon(if (sig) "exclamation-triangle-fill" else "check-circle", size = "1.5em"),
    p(class = "small text-muted mb-0 mt-1", description),
    theme = if (sig) "danger" else "secondary"
  )
}

# Plain-language summary of the two headline NCT tests, worded around the
# actual observed p-values/statistics rather than a generic explanation.
nct_interpretation_panel <- function(res, lbl_a, lbl_b) {
  gs_p  <- round(res$glstrinv.pval, 4); gs_sig <- !is.na(gs_p) && gs_p < 0.05
  ns_p  <- round(res$nwinv.pval,   4); ns_sig <- !is.na(ns_p) && ns_p < 0.05

  gs_txt <- if (gs_sig)
    sprintf("Overall connectivity differs significantly between %s and %s (p = %s) — one network has reliably more/less total edge weight than the other.", lbl_a, lbl_b, gs_p)
  else
    sprintf("No evidence that overall connectivity differs between %s and %s (p = %s).", lbl_a, lbl_b, gs_p)

  ns_txt <- if (ns_sig)
    sprintf("The overall pattern of edge weights differs significantly between the two networks (p = %s). Check the edge-specific table below to see which connections are driving this.", ns_p)
  else
    sprintf("No evidence that the overall pattern of edge weights differs between the two networks (p = %s).", ns_p)

  n_sig_edges <- tryCatch({
    pv <- res$einv.pvals
    if (is.data.frame(pv)) {
      pcol <- grep("p", names(pv), ignore.case = TRUE, value = TRUE)
      pcol <- if (length(pcol)) pcol[1] else names(pv)[ncol(pv)]
      sum(pv[[pcol]] < 0.05, na.rm = TRUE)
    } else if (is.atomic(pv)) sum(as.numeric(pv) < 0.05, na.rm = TRUE) else NA_integer_
  }, error = function(e) NA_integer_)

  div(class = "alert alert-light border", style = "font-size:0.85rem;",
      tags$b("In plain language:"),
      tags$ul(class = "mb-1 mt-1",
        tags$li(gs_txt),
        tags$li(ns_txt),
        if (!is.na(n_sig_edges))
          tags$li(if (n_sig_edges > 0)
            sprintf("%d individual edge(s) differ significantly between groups after Holm correction — see the table below.", n_sig_edges)
          else
            "No individual edges differ significantly between groups after Holm correction.")
      ))
}

n_size_class <- function(n) {
  if (n < 100) "text-danger" else if (n < 250) "text-warning" else "text-success"
}

n_size_label <- function(n) {
  if (n < 100) "Very small" else if (n < 250) "Moderate" else "Adequate"
}

compute_centrality <- function(mat, measure = "strength") {
  switch(measure,
    strength    = colSums(abs(mat), na.rm = TRUE),
    ei          = colSums(mat, na.rm = TRUE),
    betweenness = { g <- igraph::graph_from_adjacency_matrix(abs(mat), mode = "undirected", weighted = TRUE, diag = FALSE); igraph::betweenness(g, normalized = TRUE) },
    closeness   = { g <- igraph::graph_from_adjacency_matrix(abs(mat), mode = "undirected", weighted = TRUE, diag = FALSE); igraph::closeness(g, normalized = TRUE) },
    colSums(abs(mat), na.rm = TRUE)
  )
}

# ── Custom permutation test (ad hoc node-set hypothesis) ──────────────────────
#
# A minimal, generic permutation-test framework for arbitrary user-defined
# hypotheses about edge weights between two node sets in the currently
# estimated network (e.g. "is the average within-set edge weight in an
# anxiety-item subset different from a depression-item subset?"). This is
# deliberately separate from the two-network comparison machinery above (NCT,
# bridge/centrality difference tests) — it operates on a single network
# (rv$weight_matrix) and one user-chosen partition of its nodes into two
# (non-overlapping, not necessarily exhaustive) sets.

# Computes one of the three fixed summary statistics for a given node-index
# partition of `mat` (a square node x node weight matrix):
#   "within"      — mean |edge weight| among all pairs within `within_set`
#                    ("A" or "B", selecting idx_a or idx_b)
#   "between"     — mean |edge weight| of edges connecting a Set-A node to a
#                    Set-B node
#   "diff_within" — (mean within-Set-A) minus (mean within-Set-B)
compute_custom_stat <- function(mat, idx_a, idx_b, stat, within_set = "A") {
  within_mean <- function(idx) {
    if (length(idx) < 2) return(NA_real_)
    sub  <- abs(mat[idx, idx, drop = FALSE])
    vals <- sub[upper.tri(sub)]
    if (length(vals) == 0) return(NA_real_)
    mean(vals, na.rm = TRUE)
  }
  between_mean <- function(idx1, idx2) {
    if (length(idx1) == 0 || length(idx2) == 0) return(NA_real_)
    mean(as.vector(abs(mat[idx1, idx2, drop = FALSE])), na.rm = TRUE)
  }
  switch(stat,
    within      = if (identical(within_set, "B")) within_mean(idx_b) else within_mean(idx_a),
    between     = between_mean(idx_a, idx_b),
    diff_within = within_mean(idx_a) - within_mean(idx_b),
    NA_real_
  )
}

# Human-readable label for the chosen statistic, used both in the decision
# log entry and as the plot x-axis title.
custom_stat_label <- function(stat, within_set = "A") {
  switch(stat,
    within      = sprintf("Mean edge weight within Set %s", if (identical(within_set, "B")) "B" else "A"),
    between     = "Mean edge weight between Set A and Set B",
    diff_within = "Difference: within-Set-A minus within-Set-B",
    "Custom statistic"
  )
}

# Builds the permutation null distribution for compute_custom_stat(): pools
# the node indices belonging to Set A and Set B (nA + nB nodes total),
# reshuffles which pooled nodes are labelled "A" vs "B" (set sizes held
# fixed) n_perm times, and recomputes the chosen statistic on the *same*
# observed weight matrix under each relabelling — nodes outside both sets are
# irrelevant to every statistic offered here and so are left out of the pool
# entirely. Returns observed stat, null distribution, and a two-sided
# permutation p-value (proportion of null values whose deviation from the
# null distribution's own mean is at least as large as the observed
# deviation — appropriate here because none of the three statistics is
# naturally centred on zero for the "within" / "between" choices).
custom_permutation_test <- function(mat, nodes_a, nodes_b, stat, within_set = "A", n_perm = 1000) {
  all_nodes <- colnames(mat)
  nodes_a <- intersect(nodes_a, all_nodes)
  nodes_b <- intersect(nodes_b, all_nodes)
  nA <- length(nodes_a); nB <- length(nodes_b)

  idx_a_obs <- match(nodes_a, all_nodes)
  idx_b_obs <- match(nodes_b, all_nodes)
  observed  <- compute_custom_stat(mat, idx_a_obs, idx_b_obs, stat, within_set)

  pool_idx  <- c(idx_a_obs, idx_b_obs)
  null_vals <- vapply(seq_len(n_perm), function(i) {
    shuffled <- sample(pool_idx)
    idx_a_p  <- shuffled[seq_len(nA)]
    idx_b_p  <- shuffled[(nA + 1):(nA + nB)]
    compute_custom_stat(mat, idx_a_p, idx_b_p, stat, within_set)
  }, numeric(1))

  null_center <- mean(null_vals, na.rm = TRUE)
  dev_obs     <- abs(observed - null_center)
  dev_null    <- abs(null_vals - null_center)
  p_value     <- (1 + sum(dev_null >= dev_obs, na.rm = TRUE)) / (sum(!is.na(dev_null)) + 1)

  list(
    observed = observed, p_value = p_value, null_vals = null_vals,
    stat = stat, within_set = within_set, stat_label = custom_stat_label(stat, within_set),
    n_perm = n_perm, nA = nA, nB = nB
  )
}

