# ── Empirical importance ranking for the APA report ───────────────────────────
#
# Grounds the APA docx export's 3-section structure (Main Text / Supplementary
# Materials / Other Results) in what the network-analysis reporting-standards
# literature actually recommends belongs in a manuscript's main body versus its
# appendix, rather than an arbitrary or purely pipeline-order arrangement.
#
# Primary source: Burger, Isvoranu, Lunansky, Haslbeck, Epskamp, Hoekstra,
# Fried, Borsboom & Blanken (2023), "Reporting standards for psychological
# network analyses in cross-sectional data", Psychological Methods, 28(4),
# 806-824 (https://doi.org/10.1037/met0000471) — the field's own reporting
# checklist, which repeatedly draws the same distinction this file encodes:
# a compact, in-text SUMMARY STATISTIC (density, CS-coefficient, mean
# predictability, mean CI width, etc.) belongs in the main Results text
# regardless of study focus, while the full supporting table/figure behind
# that statistic is routinely relegated to supplementary/appendix material in
# published psychopathology network papers. Secondary sources are the same
# ones already cited throughout this app for each individual result (Epskamp
# et al., 2018 on bootstrapping/stability; Haslbeck & Fried, 2017 on
# predictability; Jones et al., 2019 on bridge centrality; Robinaugh et al./
# Bringmann et al. on centrality/EI; Ryan, Bringmann & Schuurman, 2022 on the
# limits of causal claims from cross-sectional DAGs).
#
# Design:
#   - Every entry keys on the SAME "key" strings already used throughout the
#     app as the single source of truth for figure/table numbering
#     (R/helpers/download_naming.R's FIGURE_KEYS/TABLE_KEYS, reused verbatim
#     here so the importance ranking, the download filenames, and the docx
#     table-of-contents order can never drift apart).
#   - `tier`: 1 = belongs in the manuscript's main Results text/figures for a
#     typical single-network psychopathology analysis; 2 = standard
#     supplementary material in this literature; 3 = everything else,
#     ordered most-to-least commonly reported.
#   - `main_text_stat`: for Tier 1 items whose FULL table/figure is more
#     appropriately supplementary, a function(rv) returning a short character
#     string reporting the one summary number Burger et al. (2023) and the
#     wider literature treat as non-negotiable for the main text (e.g. mean
#     bootstrap CI width, CS-coefficient, mean R², network density). NULL
#     when the item's own figure/table (e.g. the network plot, the
#     centrality plot) IS the main-text content with nothing to summarise
#     further.
#   - `no_precedent_note`: for Tier 3 items with no standard reporting
#     convention in the empirical literature (i.e. nothing in Burger et al.,
#     2023 or the field's common practice specifically calls for this
#     figure/table), a short explanatory note included alongside it so the
#     researcher understands why it's placed here rather than assuming an
#     oversight.
#
# IMPORTANT CAVEAT: this is a SENSIBLE DEFAULT for a general single-network
# analysis, not a substitute for judgment. If bridge centrality, network
# comparison (NCT), or DAG estimation IS the study's central research
# question, that result belongs in Tier 1/the main text regardless of this
# file's default tier — the researcher should reorder accordingly.

RESULT_IMPORTANCE <- list(

  # ── Tier 1 — main text ───────────────────────────────────────────────────
  network = list(
    tier = 1L, main_text_stat = NULL,
    note = "The estimated network plot is the field's standard main-text figure (Epskamp et al., 2018; Burger et al., 2023)."
  ),
  centrality = list(
    tier = 1L, main_text_stat = NULL,
    note = "Centrality indices (Strength/Expected Influence) are near-universally reported in the main text alongside the network plot (Bringmann et al.; Robinaugh et al. on EI scaling)."
  ),
  weight_matrix = list(
    tier = 1L,
    main_text_stat = function(rv) {
      wm <- rv$weight_matrix
      if (is.null(wm)) return(NULL)
      n <- ncol(wm)
      offdiag <- wm[lower.tri(wm)]
      n_edges <- sum(abs(offdiag) > 1e-8, na.rm = TRUE)
      n_possible <- length(offdiag)
      density <- if (n_possible > 0) n_edges / n_possible else NA_real_
      rng <- suppressWarnings(range(offdiag[abs(offdiag) > 1e-8], na.rm = TRUE))
      sprintf(
        "The estimated network retained %d of %d possible edges (density = %s), with non-zero edge weights ranging from %s to %s.",
        n_edges, n_possible,
        if (is.na(density)) "NA" else apa_num_noz(round(density, 2), 2),
        if (all(is.na(rng))) "NA" else apa_num_noz(round(rng[1], 2), 2),
        if (all(is.na(rng))) "NA" else apa_num_noz(round(rng[2], 2), 2)
      )
    },
    note = "Burger et al. (2023) recommend reporting network density and the edge-weight range in text; the full edge-weight matrix is standard supplementary material, not a main-text table."
  ),
  edge_accuracy = list(
    tier = 1L,
    main_text_stat = function(rv) {
      df <- build_bootstrap_summary_apa_df(rv$boot_accuracy)
      if (is.null(df)) return(NULL)
      w <- df$Value[df$Statistic == "Mean 95% CI width"]
      b <- df$Value[df$Statistic == "Bootstrap resamples (B)"]
      if (length(w) == 0) return(NULL)
      sprintf("Bootstrapped edge-weight accuracy (B = %s resamples) yielded a mean 95%% CI width of %s.",
              if (length(b)) b else "NA", w)
    },
    note = "Epskamp et al. (2018) and Burger et al. (2023) treat the bootstrapped accuracy check as mandatory, but conventionally as a one-line summary statistic in text; the full edge-by-edge CI ladder plot/table is supplementary."
  ),
  stability = list(
    tier = 1L,
    main_text_stat = function(rv) {
      df <- build_stability_cs_apa_df(rv$cs_coefficients)
      if (is.null(df)) return(NULL)
      parts <- sprintf("%s CS = %s (%s)", df$Measure, df$CS_Coefficient, df$Interpretation)
      paste0("Centrality stability, assessed via case-dropping subset bootstrapping, yielded: ",
             paste(parts, collapse = "; "), ".")
    },
    note = "Epskamp et al. (2018) single out the CS-coefficient as the one stability number that MUST appear in the main text regardless of study focus; the full stability plot is supplementary."
  ),
  predictability = list(
    tier = 1L,
    main_text_stat = function(rv) {
      r2 <- rv$r2_values
      if (is.null(r2) || length(r2) == 0) return(NULL)
      vals <- as.numeric(r2)
      sprintf("Average node predictability was R² = %s (range: %s–%s), indicating the mean proportion of each node's variance explained by its neighbours in the network.",
              apa_num_noz(round(mean(vals, na.rm = TRUE), 2), 2),
              apa_num_noz(round(min(vals, na.rm = TRUE), 2), 2),
              apa_num_noz(round(max(vals, na.rm = TRUE), 2), 2))
    },
    note = "Haslbeck & Fried (2017) frame mean predictability as a headline summary of how self-contained the network is; the full per-node table is supplementary."
  ),

  # ── Tier 2 — standard supplementary material ────────────────────────────
  communities = list(
    tier = 2L, main_text_stat = NULL,
    note = "Community membership is typically described briefly in the Method (algorithm/a priori source) with the full membership table in supplementary material."
  ),
  bridge = list(
    tier = 2L, main_text_stat = NULL,
    note = "Bridge centrality (Jones et al., 2019) is standard supplementary material UNLESS comorbidity/bridge symptoms are the study's specific research question, in which case it belongs in Tier 1 — move it manually if so."
  ),

  # ── Tier 3 — other results, most to least commonly reported ─────────────
  edge_difference = list(
    tier = 3L, main_text_stat = NULL,
    no_precedent_note = "Pairwise edge-weight difference testing is a useful diagnostic but is not a named element of Burger et al. (2023)'s checklist or common published practice — include only if a specific edge comparison is substantively relevant."
  ),
  dag_bic = list(
    tier = 3, main_text_stat = NULL,
    no_precedent_note = "Directed-graph (DAG) estimation from cross-sectional data is exploratory; Ryan, Bringmann & Schuurman (2022) caution against causal interpretation without longitudinal/experimental data, so this is not standard main-text or even supplementary material unless the DAG is a stated, secondary/exploratory aim of the study."
  ),
  dag_direction = list(
    tier = 3, main_text_stat = NULL,
    no_precedent_note = "See the Arc Importance (BIC) figure's note — the same causal-interpretation caveat applies to the directional-probability figure."
  ),
  dag = list(
    tier = 3, main_text_stat = NULL,
    no_precedent_note = "Directed-graph (DAG) estimation from cross-sectional data is exploratory (Ryan, Bringmann & Schuurman, 2022) and is not part of standard reporting checklists for a symptom network analysis unless DAG estimation is itself a stated aim."
  )
)

RESULT_IMPORTANCE <- RESULT_IMPORTANCE_BURGER2023

#' Look up an item's importance entry, defaulting to Tier 3 with no
#' main-text statistic and a generic caveat for any key not explicitly
#' classified above (defensive default — should not normally be hit since
#' every FIGURE_KEYS/TABLE_KEYS entry has a corresponding classification).
#'
#' @param key       One of FIGURE_KEYS/TABLE_KEYS's result keys.
#' @param overrides Optional named list (e.g. rv$importance_tier_overrides),
#'   one entry per key the user has manually reclassified. Each entry may be
#'   a bare tier number (`list(bridge = 1)`) or a partial/full list matching
#'   RESULT_IMPORTANCE_BURGER2023's own shape (`list(bridge = list(tier = 1L,
#'   note = "..."))`) — any field NOT supplied in the override falls back to
#'   the default Burger et al. (2023) entry for that key (or the generic
#'   Tier-3 fallback if the key isn't classified there either), so a user
#'   only overriding `tier` still gets a sensible note/main_text_stat rather
#'   than losing them.
result_importance_for <- function(key, overrides = NULL) {
  base <- RESULT_IMPORTANCE_BURGER2023[[key]] %||% list(
    tier = 3L, main_text_stat = NULL,
    no_precedent_note = "Not classified against a specific reporting-standards recommendation — reviewed on a case-by-case basis."
  )
  ov <- overrides[[key]]
  if (is.null(ov)) return(base)
  # A bare number (e.g. from a simple "Tier: [1/2/3]" dropdown) is shorthand
  # for overriding just the tier and keeping everything else from `base`.
  if (is.numeric(ov)) ov <- list(tier = as.integer(ov))
  utils::modifyList(base, ov)
}
