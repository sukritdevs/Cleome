#' @include helpers_download_naming.R
NULL

#' Root nodes (zero in-degree, i.e. nothing points TO them, but at least one
#' edge points FROM them) and terminal nodes (zero out-degree, at least one
#' edge points TO them) in a DAG adjacency matrix. Requiring the "at least
#' one edge in the other direction" half excludes a fully isolated node
#' (no edges at all) from being misreported as both root AND terminal. A
#' node whose only edge is a PC "Undirected (ambiguous)" pair — which sets
#' BOTH adj[i,j] and adj[j,i] to 1 — correctly ends up with in-degree >= 1
#' AND out-degree >= 1 from that single pair, so it is never classified as
#' either root or terminal from an edge whose direction isn't actually known.
#'
#' @return NULL if `adj` is missing/empty, otherwise
#'   list(root = character vector of labels, terminal = character vector of
#'   labels) — either may be length-0 (e.g. a DAG with no genuine sources
#'   or sinks, which can happen in a dense/highly cyclic-looking bootstrap-
#'   averaged network).
.dag_root_terminal_nodes <- function(adj, labels = NULL) {
  if (is.null(adj) || nrow(adj) == 0) return(NULL)
  nodes <- colnames(adj) %||% rownames(adj)
  lbl   <- labels %||% setNames(nodes, nodes)
  adjm  <- as.matrix(adj); diag(adjm) <- 0
  indeg  <- colSums(adjm != 0)
  outdeg <- rowSums(adjm != 0)
  root_idx     <- which(indeg == 0 & outdeg > 0)
  terminal_idx <- which(outdeg == 0 & indeg > 0)
  list(root = unname(lbl[nodes[root_idx]]), terminal = unname(lbl[nodes[terminal_idx]]))
}

#' Directed vs. undirected/ambiguous arc counts — the SAME tally
#' mod_dag.R's finalize_dag_result() already computes for its own status
#' banner/decision-log text (`n_directed <- sum(adj==1 & t(adj)==0)`;
#' `n_undirected <- sum(adj==1 & t(adj)==1)/2`), duplicated here rather than
#' shared across files since it's a two-line, no-dependency computation and
#' this file is meant to stay independently sourceable (see its own header
#' comment's design principles).
.dag_arc_counts <- function(adj) {
  if (is.null(adj) || nrow(adj) == 0) return(NULL)
  adjm <- as.matrix(adj); diag(adjm) <- 0
  list(n_directed = sum(adjm == 1 & t(adjm) == 0), n_undirected = sum(adjm == 1 & t(adjm) == 1) / 2)
}

# Named RESULT_IMPORTANCE_BURGER2023 (rather than just RESULT_IMPORTANCE) so
# it reads as ONE named profile rather than the only possible one — per
# FUTURE_PLANS.md's "Configurable importance tiers" item, a sub-discipline or
# specific journal may reasonably want a different tiering scheme than Burger
# et al. (2023)'s. `RESULT_IMPORTANCE` is kept as a plain alias pointing at
# this same list so every pre-existing reference to the old name (including
# tests/testthat/test-result_importance.R) keeps working unchanged; new code
# should prefer calling result_importance_for(key, overrides) with a
# per-session override list (see rv$importance_tier_overrides, set from the
# Step 11 "Customise importance tiers" UI in mod_reporting.R) rather than
# editing this list directly.
RESULT_IMPORTANCE_BURGER2023 <- list(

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

