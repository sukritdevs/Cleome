#' @include helpers_download_naming.R
NULL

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
# predictability; Jones et al., 2021 on bridge centrality; Robinaugh et al./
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

# ── DAG main-text narrative helpers (shared by dag / dag_bic / dag_direction) ──
#
# All three use the SAME adjacency convention as mod_dag.R's
# build_dag_edge_list()/build_dag_igraph(): adj[i, j] == 1 (with
# adj[j, i] == 0) means a directed arc FROM row i TO column j. Verified
# directly against build_dag_edge_list()'s own `from <- nodes[i]; to <-
# nodes[j]` assignment.

#' "A, B, and C" / "A and B" / "A" list joining, for naming one or more
#' root/terminal nodes in a sentence.
.dag_join_names <- function(x) {
  x <- as.character(x)
  if (length(x) == 0) return("")
  if (length(x) == 1) return(x)
  if (length(x) == 2) return(paste(x, collapse = " and "))
  paste0(paste(x[-length(x)], collapse = ", "), ", and ", x[length(x)])
}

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

#' Turns .dag_root_terminal_nodes()'s output into one sentence naming
#' whichever of root/terminal are non-empty, following the literature's own
#' phrasing convention (e.g. He et al., 2025: "Irritability emerges as the
#' initial node..."; Yu et al., 2025: "...are considered outcome symptoms").
#' Returns NULL if neither root nor terminal nodes were found (nothing to
#' say — e.g. a very dense bootstrap-averaged DAG with no true sources/sinks).
.dag_root_terminal_sentence <- function(rt) {
  if (is.null(rt)) return(NULL)
  parts <- character(0)
  if (length(rt$root) > 0)
    parts <- c(parts, sprintf("%s had no incoming edges and can be considered the DAG's root/upstream node%s",
                               .dag_join_names(rt$root), if (length(rt$root) == 1) "" else "s"))
  if (length(rt$terminal) > 0)
    parts <- c(parts, sprintf("%s had no outgoing edges and can be considered terminal/outcome node%s",
                               .dag_join_names(rt$terminal), if (length(rt$terminal) == 1) "" else "s"))
  if (length(parts) == 0) return(NULL)
  paste0(paste(parts, collapse = "; "), ".")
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
      sprintf("Edge-weight accuracy was assessed with a nonparametric bootstrap (B = %s); the 95%% confidence intervals of the edge weights had a mean width of %s.",
              if (length(b)) b else "NA", w)
    },
    note = "Epskamp et al. (2018) and Burger et al. (2023) treat the bootstrapped accuracy check as mandatory, but conventionally as a one-line summary statistic in text; the full edge-by-edge CI ladder plot/table is supplementary."
  ),
  stability = list(
    tier = 1L,
    main_text_stat = function(rv) {
      df <- build_stability_cs_apa_df(rv$cs_coefficients)
      if (is.null(df)) return(NULL)
      vals <- unlist(rv$cs_coefficients)
      parts <- sprintf("%s for %s", df$CS_Coefficient, tolower(df$Measure))
      verdict <- if (all(vals >= .5)) ", meeting the recommended minimum of .50"
                 else if (any(vals < .25)) "; values below .25 indicate that the order of the centrality estimates should not be interpreted"
                 else ", above the minimum of .25 but below the preferred .50"
      paste0("Case-dropping subset bootstrapping gave correlation-stability coefficients of ",
             if (length(parts) > 1) paste0(paste(utils::head(parts, -1), collapse = ", "), " and ", utils::tail(parts, 1)) else parts,
             verdict, " (Epskamp et al., 2018).")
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
    note = "Bridge centrality (Jones et al., 2021) is standard supplementary material UNLESS comorbidity/bridge symptoms are the study's specific research question, in which case it belongs in Tier 1 — move it manually if so."
  ),

  # ── Tier 3 — other results, most to least commonly reported ─────────────
  edge_difference = list(
    tier = 3L, main_text_stat = NULL,
    no_precedent_note = "Pairwise edge-weight difference testing is a useful diagnostic but is not a named element of Burger et al. (2023)'s checklist or common published practice — include only if a specific edge comparison is substantively relevant."
  ),
  dag_bic = list(
    tier = 3L,
    main_text_stat = function(rv) {
      adj <- rv$dag_adjacency
      if (is.null(adj) || !isTRUE(rv$dag_hc_bootstrap)) return(NULL)
      counts <- .dag_arc_counts(adj); rt <- .dag_root_terminal_nodes(adj, rv$dag_node_names)
      edges  <- tryCatch(build_dag_edge_list(adj, rv$dag_node_names, arc_str = rv$dag_arc_strength,
                                              boot_strength = rv$dag_boot_strength), error = function(e) NULL)
      if (is.null(counts) || is.null(rt) || is.null(edges)) return(NULL)
      n_arcs <- counts$n_directed + counts$n_undirected
      s1 <- sprintf(
        "The bootstrap-averaged hill-climbing DAG%s retained %d arc%s among %d nodes.",
        if (!is.null(rv$dag_n_boot)) sprintf(" (B = %d resamples)", rv$dag_n_boot) else "",
        n_arcs, if (n_arcs == 1) "" else "s", ncol(adj)
      )
      s2 <- .dag_root_terminal_sentence(rt)
      bic_vals <- edges$BIC[!is.na(edges$BIC)]
      s3 <- NULL
      if (length(bic_vals) > 0) {
        top <- edges[which.max(edges$BIC), ]
        s3 <- sprintf(
          paste0("Arc-strength (BIC-drop-if-removed) importance ranged from %s to %s (M = %s) across the ",
                 "retained arcs, with %s → %s contributing most to overall model fit (BIC = %s)."),
          apa_num(round(min(bic_vals), 2), 2), apa_num(round(max(bic_vals), 2), 2),
          apa_num(round(mean(bic_vals), 2), 2), top$From, top$To, apa_num(round(top$BIC, 2), 2)
        )
      }
      paste(c(s1, s2, s3), collapse = " ")
    },
    no_precedent_note = "Directed-graph (DAG) estimation from cross-sectional data is exploratory; Ryan, Bringmann & Schuurman (2022) caution against causal interpretation without longitudinal/experimental data, so this is not standard main-text or even supplementary material unless the DAG is a stated, secondary/exploratory aim of the study."
  ),
  dag_direction = list(
    tier = 3L,
    main_text_stat = function(rv) {
      adj <- rv$dag_adjacency
      if (is.null(adj) || !isTRUE(rv$dag_hc_bootstrap)) return(NULL)
      counts <- .dag_arc_counts(adj); rt <- .dag_root_terminal_nodes(adj, rv$dag_node_names)
      edges  <- tryCatch(build_dag_edge_list(adj, rv$dag_node_names, arc_str = rv$dag_arc_strength,
                                              boot_strength = rv$dag_boot_strength), error = function(e) NULL)
      if (is.null(counts) || is.null(rt) || is.null(edges)) return(NULL)
      n_arcs <- counts$n_directed + counts$n_undirected
      s1 <- sprintf(
        "The bootstrap-averaged hill-climbing DAG%s retained %d arc%s among %d nodes.",
        if (!is.null(rv$dag_n_boot)) sprintf(" (B = %d resamples)", rv$dag_n_boot) else "",
        n_arcs, if (n_arcs == 1) "" else "s", ncol(adj)
      )
      s2 <- .dag_root_terminal_sentence(rt)
      dirp_vals <- edges[["Directional Probability"]][!is.na(edges[["Directional Probability"]])]
      s3 <- NULL
      if (length(dirp_vals) > 0) {
        top <- edges[which.max(edges[["Directional Probability"]]), ]
        s3 <- sprintf(
          paste0("Bootstrap-estimated directional probabilities for the retained arcs ranged from %s%% to ",
                 "%s%% (M = %s%%), with the direction of %s → %s most strongly supported (%s%% of ",
                 "bootstrap resamples)."),
          apa_num(round(min(dirp_vals) * 100, 1), 1), apa_num(round(max(dirp_vals) * 100, 1), 1),
          apa_num(round(mean(dirp_vals) * 100, 1), 1), top$From, top$To,
          apa_num(round(top[["Directional Probability"]] * 100, 1), 1)
        )
      }
      paste(c(s1, s2, s3), collapse = " ")
    },
    no_precedent_note = "See the Arc Importance (BIC) figure's note — the same causal-interpretation caveat applies to the directional-probability figure."
  ),
  dag = list(
    tier = 3L,
    main_text_stat = function(rv) {
      adj <- rv$dag_adjacency
      if (is.null(adj)) return(NULL)
      counts <- .dag_arc_counts(adj); rt <- .dag_root_terminal_nodes(adj, rv$dag_node_names)
      if (is.null(counts) || is.null(rt)) return(NULL)
      is_pc   <- identical(rv$dag_method, "pc")
      n       <- ncol(adj)
      n_total <- counts$n_directed + counts$n_undirected
      s1 <- if (is_pc && counts$n_undirected > 0) {
        sprintf(
          paste0("The PC algorithm retained %d arc%s among %d nodes: %d %s fully directed and %d edge%s ",
                 "direction could not be determined from the data (Kalisch & Bühlmann, 2007)."),
          n_total, if (n_total == 1) "" else "s", n, counts$n_directed,
          if (counts$n_directed == 1) "was" else "were", counts$n_undirected,
          if (counts$n_undirected == 1) "'s" else "s'"
        )
      } else if (is_pc) {
        sprintf("The PC algorithm retained %d fully directed arc%s among %d nodes, with no direction left ambiguous.",
                counts$n_directed, if (counts$n_directed == 1) "" else "s", n)
      } else {
        sprintf("A single hill-climbing structure search retained %d directed arc%s among %d nodes.",
                counts$n_directed, if (counts$n_directed == 1) "" else "s", n)
      }
      s2 <- .dag_root_terminal_sentence(rt)
      paste(c(s1, s2), collapse = " ")
    },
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
