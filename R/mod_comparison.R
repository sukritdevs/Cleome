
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

        # ── NCT (2-group only) ────────────────────────────────────────────────
        if (!is_multi)
          nav_panel("NCT", icon = bsicons::bs_icon("clipboard-data"),
            div(class = "p-3", uiOutput(ns("nct_results_ui")))
          ) else NULL,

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

    output$highlight_nodes_ui <- renderUI({
      selectizeInput(ns("highlight_nodes"), NULL,
                     choices = unname(as.character(rv$node_names %||% character(0))),
                     selected = isolate(input$highlight_nodes), multiple = TRUE,
                     options = list(placeholder = "None selected"))
    })
        }
        )
      }
      )
    }
    )
  }
  )
}
