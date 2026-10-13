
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
  }
  )
}
