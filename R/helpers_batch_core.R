#' @include helpers_network_estimation_core.R
NULL

# Pure computation and plotting helpers shared by Batch Networks and Compare
# Groups: DAG estimation, Network Comparison Test (NCT) preparation / tables /
# plots, and centrality by measure. No Shiny reactivity in here, so everything
# is unit-testable.

# ── Centrality by measure ────────────────────────────────────────────────────

BATCH_CENTRALITY_MEASURES <- c(
  "Strength"                    = "Strength",
  "Expected Influence (1-step)" = "ExpectedInfluence",
  "Expected Influence (2-step)" = "ExpectedInfluence2step",
  "Betweenness"                 = "Betweenness",
  "Closeness"                   = "Closeness"
)

#' Node centrality data frame (Node + one column per measure) from a weight matrix.
compute_batch_centrality <- function(wm, nodes = colnames(wm)) {
  cen <- tryCatch(qgraph::centrality_auto(wm), error = function(e) NULL)
  if (is.null(cen)) return(NULL)
  nc <- cen$node.centrality
  get_col <- function(...) {
    col <- intersect(names(nc), c(...))[1]
    if (length(col) == 1 && !is.na(col)) nc[[col]] else rep(NA_real_, length(nodes))
  }
  df <- data.frame(
    Node              = nodes,
    Strength          = get_col("Strength", "strength"),
    ExpectedInfluence = get_col("OutExpectedInfluence", "ExpectedInfluence", "expectedInfluence"),
    Betweenness       = get_col("Betweenness", "betweenness"),
    Closeness         = get_col("Closeness", "closeness"),
    stringsAsFactors  = FALSE
  )
  ei1 <- df$ExpectedInfluence
  df$ExpectedInfluence2step <- if (nrow(wm) == length(nodes) && !all(is.na(ei1)))
    as.numeric(wm %*% matrix(ei1, ncol = 1)) else rep(NA_real_, length(nodes))
  rownames(df) <- NULL
  df
}

#' Variables x presets table of one centrality measure. `results` is a named list
#' of entries with `weight_matrix` and `node_names` (named: raw -> label).
batch_centrality_table <- function(results, measure = "Strength", scale = c("raw", "z")) {
  scale <- match.arg(scale)
  presets  <- names(results)
  all_vars <- unique(unlist(lapply(results, function(r) names(r$node_names))))
  label_of <- setNames(all_vars, all_vars)
  for (v in all_vars) for (pn in presets) {
    nn <- results[[pn]]$node_names
    if (v %in% names(nn)) { label_of[v] <- as.character(nn[[v]]); break }
  }
  mat <- matrix(NA_real_, length(all_vars), length(presets), dimnames = list(all_vars, presets))
  for (pn in presets) {
    r  <- results[[pn]]
    df <- compute_batch_centrality(r$weight_matrix, names(r$node_names))
    if (is.null(df) || !(measure %in% colnames(df))) next
    vals <- setNames(df[[measure]], df$Node)
    if (scale == "z" && sum(!is.na(vals)) > 1 && stats::sd(vals, na.rm = TRUE) > 0)
      vals <- (vals - mean(vals, na.rm = TRUE)) / stats::sd(vals, na.rm = TRUE)
    common <- intersect(names(vals), all_vars)
    mat[common, pn] <- vals[common]
  }
  out <- data.frame(Variable = unname(label_of[all_vars]), round(mat, 3), check.names = FALSE, stringsAsFactors = FALSE)
  rownames(out) <- NULL
  out
}

# ── DAG estimation ───────────────────────────────────────────────────────────

#' Estimate a DAG on a data frame. Returns list(adj, fit, type, boot, arc_str,
#' hc_bootstrap, ...) or list(error = "...").
estimate_dag_core <- function(df, method = c("hc", "pc"), npn = FALSE, seed = 42L, pc_alpha = 0.05,
                              score = "bic-g", restart = 50, perturb = 100,
                              hc_mode = c("bootstrap", "single"), n_boot = 500,
                              threshold_mode = c("auto", "manual"), threshold = 0.85, n_cores = 1L) {
  method <- match.arg(method); hc_mode <- match.arg(hc_mode); threshold_mode <- match.arg(threshold_mode)
  df <- df[, vapply(df, is.numeric, logical(1)), drop = FALSE]
  if (ncol(df) < 3) return(list(error = "Need at least 3 numeric variables to estimate a DAG."))
  n_before <- nrow(df)
  df <- df[complete.cases(df), , drop = FALSE]
  if (nrow(df) < ncol(df) + 2) return(list(error = "Too few complete observations relative to the number of variables."))

  npn_applied <- FALSE
  if (isTRUE(npn) && requireNamespace("huge", quietly = TRUE)) {
    nm <- colnames(df)
    d2 <- tryCatch(as.data.frame(huge::huge.npn(as.matrix(df), verbose = FALSE)), error = function(e) NULL)
    if (!is.null(d2)) { colnames(d2) <- nm; df <- d2; npn_applied <- TRUE }
  }
  seed <- suppressWarnings(as.integer(seed)); if (length(seed) != 1 || is.na(seed)) seed <- 42L
  labels <- colnames(df)

  if (method == "pc") {
    if (!requireNamespace("pcalg", quietly = TRUE)) return(list(error = "The PC algorithm needs the 'pcalg' package (Bioconductor), which is not installed."))
    set.seed(seed)
    fit <- pcalg::pc(suffStat = list(C = qgraph::cor_auto(df, verbose = FALSE), n = nrow(df)),
                     indepTest = pcalg::gaussCItest, alpha = pc_alpha, labels = labels, verbose = FALSE)
    return(list(adj = extract_pc_adjacency(fit, labels), fit = fit, type = "pc", hc_bootstrap = FALSE,
                seed = seed, n = nrow(df), n_dropped = n_before - nrow(df), npn = npn_applied, pc_alpha = pc_alpha))
  }

  if (!requireNamespace("bnlearn", quietly = TRUE)) return(list(error = "Hill-climbing needs the 'bnlearn' package, which is not installed."))
  restart <- max(0, round(restart)); perturb <- max(0, round(perturb))
  if (hc_mode == "single") {
    set.seed(seed)
    fit <- bnlearn::hc(df, score = score, restart = restart, perturb = perturb)
    return(list(adj = extract_hc_adjacency(fit, labels), fit = fit, type = "hc", hc_bootstrap = FALSE, seed = seed,
                n = nrow(df), n_dropped = n_before - nrow(df), npn = npn_applied, score = score, restart = restart, perturb = perturb))
  }

  n_boot <- max(100, min(10000, round(n_boot)))
  cl <- NULL
  if (n_cores > 1) {
    cl <- tryCatch(parallel::makeCluster(n_cores), error = function(e) NULL)
    if (!is.null(cl)) tryCatch(parallel::clusterSetRNGStream(cl, seed), error = function(e) NULL)
  }
  if (is.null(cl)) set.seed(seed) else on.exit(parallel::stopCluster(cl), add = TRUE)
  boot <- bnlearn::boot.strength(data = df, R = n_boot, algorithm = "hc",
                                 algorithm.args = list(score = score, restart = restart, perturb = perturb), cluster = cl)
  thr <- min(1, max(0.5, threshold))
  avg <- if (threshold_mode == "manual") bnlearn::averaged.network(strength = boot, threshold = thr) else bnlearn::averaged.network(strength = boot)
  thr_value <- if (threshold_mode == "manual") thr else tryCatch(bnlearn::inclusion.threshold(boot), error = function(e) NA_real_)
  arc <- tryCatch(bnlearn::arc.strength(avg, df, criterion = "bic-g"), error = function(e) NULL)
  list(adj = extract_hc_adjacency(avg, labels), fit = avg, type = "hc_boot", hc_bootstrap = TRUE, boot = boot, arc_str = arc,
       n_boot = n_boot, threshold_mode = threshold_mode, threshold_value = thr_value, seed = seed,
       n = nrow(df), n_dropped = n_before - nrow(df), npn = npn_applied, score = score, restart = restart, perturb = perturb, n_cores = n_cores)
}

# ── NCT ──────────────────────────────────────────────────────────────────────

nct_clean <- function(df) {
  df <- df[complete.cases(df), , drop = FALSE]
  df[apply(df, 1, function(r) all(is.finite(r))), , drop = FALSE]
}

#' Split a data frame into two groups for NCT.
#'   mode "random": random split-half (a robustness / replicability check, see note below)
#'   mode "column": rows split by `group_vec` (same length as df); `level_a`/`level_b`
#'                  choose the two levels, defaulting to the two most frequent.
#' Returns list(d1, d2, label1, label2, n1, n2) or list(error = "...").
nct_prepare_groups <- function(df, mode = c("random", "column"), group_vec = NULL,
                               level_a = NULL, level_b = NULL, seed = NULL) {
  mode <- match.arg(mode)
  if (mode == "random") {
    df <- nct_clean(df)
    if (nrow(df) < 20) return(list(error = "Fewer than 20 complete cases are available for a random split-half."))
    if (!is.null(seed)) set.seed(seed)
    idx  <- sample(seq_len(nrow(df)))
    half <- floor(nrow(df) / 2)
    d1 <- df[idx[seq_len(half)], , drop = FALSE]
    d2 <- df[idx[(half + 1):nrow(df)], , drop = FALSE]
    return(list(d1 = d1, d2 = d2, label1 = "Random half 1", label2 = "Random half 2", n1 = nrow(d1), n2 = nrow(d2)))
  }
  if (is.null(group_vec) || length(group_vec) != nrow(df))
    return(list(error = "The grouping column does not match this data (different number of rows)."))
  ok  <- complete.cases(df) & !is.na(group_vec)
  d   <- df[ok, , drop = FALSE]; g <- as.character(group_vec[ok])
  fin <- apply(d, 1, function(r) all(is.finite(r)))
  d <- d[fin, , drop = FALSE]; g <- g[fin]
  tab <- sort(table(g), decreasing = TRUE)
  if (length(tab) < 2) return(list(error = sprintf("The grouping column has only %d level among complete cases (need 2).", length(tab))))
  lv <- c(level_a, level_b)
  if (length(lv) != 2 || !all(lv %in% names(tab)) || lv[1] == lv[2]) lv <- names(tab)[1:2]
  d1 <- d[g == lv[1], , drop = FALSE]; d2 <- d[g == lv[2], , drop = FALSE]
  if (nrow(d1) < 10 || nrow(d2) < 10)
    return(list(error = sprintf("Fewer than 10 complete cases in a group ('%s': n = %d, '%s': n = %d).", lv[1], nrow(d1), lv[2], nrow(d2))))
  list(d1 = d1, d2 = d2, label1 = lv[1], label2 = lv[2], n1 = nrow(d1), n2 = nrow(d2))
}

#' Run NetworkComparisonTest::NCT with the options exposed in the app.
run_nct <- function(d1, d2, iterations = 1000, test_edges = TRUE, test_centrality = FALSE,
                    centrality = c("strength", "expectedInfluence"), gamma = 0.5, p_adjust = "holm",
                    binary = FALSE) {
  if (!requireNamespace("NetworkComparisonTest", quietly = TRUE))
    return(list(result = NULL, error = "The NetworkComparisonTest package is not installed."))
  res <- tryCatch(
    NetworkComparisonTest::NCT(
      d1, d2, gamma = gamma, it = iterations, binary.data = binary,
      test.edges = isTRUE(test_edges), edges = "all", p.adjust.methods = p_adjust,
      test.centrality = isTRUE(test_centrality), centrality = centrality, nodes = "all",
      progressbar = FALSE
    ),
    error = function(e) structure(list(msg = conditionMessage(e)), class = "nct_error")
  )
  if (inherits(res, "nct_error")) return(list(result = NULL, error = paste("NCT failed:", res$msg)))
  list(result = res, error = NULL)
}

#' Headline NCT results as a table.
nct_summary_table <- function(res) {
  fmt_p <- function(p) if (is.null(p) || length(p) == 0 || is.na(p)) NA_character_ else if (p < 0.0001) "< .0001" else sprintf("%.4f", p)
  rows <- list(
    data.frame(Test = "Network structure invariance (maximum edge difference, M)",
               Statistic = round(as.numeric(res$nwinv.real)[1], 4), p = fmt_p(as.numeric(res$nwinv.pval)[1]), stringsAsFactors = FALSE),
    data.frame(Test = "Global strength invariance (difference in overall connectivity, S)",
               Statistic = round(as.numeric(res$glstrinv.real)[1], 4), p = fmt_p(as.numeric(res$glstrinv.pval)[1]), stringsAsFactors = FALSE)
  )
  if (!is.null(res$glstrinv.sep) && length(res$glstrinv.sep) == 2) {
    rows[[3]] <- data.frame(Test = "Global strength of each network", Statistic = NA_real_,
                            p = sprintf("%.3f vs %.3f", res$glstrinv.sep[1], res$glstrinv.sep[2]), stringsAsFactors = FALSE)
  }
  do.call(rbind, rows)
}

#' Edge-level NCT results (Holm-adjusted p by default).
nct_edge_table <- function(res, labels = NULL) {
  ep <- res$einv.pvals
  if (is.null(ep) || !is.data.frame(ep) || nrow(ep) == 0) return(NULL)
  relabel <- function(x) { x <- as.character(x); if (is.null(labels)) x else ifelse(x %in% names(labels), unname(labels[x]), x) }
  nms <- names(ep)
  pcol <- grep("^p", nms, ignore.case = TRUE, value = TRUE); pcol <- if (length(pcol)) pcol[1] else nms[3]
  scol <- grep("statistic", nms, ignore.case = TRUE, value = TRUE); scol <- if (length(scol)) scol[1] else nms[length(nms)]
  out <- data.frame(Edge = paste0(relabel(ep[[nms[1]]]), " — ", relabel(ep[[nms[2]]])),
                    Difference = round(as.numeric(ep[[scol]]), 4), p_adjusted = round(as.numeric(ep[[pcol]]), 4),
                    stringsAsFactors = FALSE)
  out$Significant <- ifelse(is.na(out$p_adjusted), "—", ifelse(out$p_adjusted < 0.05, "Yes", "No"))
  out[order(out$p_adjusted, na.last = TRUE), ]
}

#' Node-level centrality invariance results, when test.centrality was requested.
nct_centrality_table <- function(res, labels = NULL) {
  if (is.null(res$diffcen.real)) return(NULL)
  real <- as.data.frame(res$diffcen.real); pv <- as.data.frame(res$diffcen.pval)
  nodes <- rownames(real) %||% seq_len(nrow(real))
  if (!is.null(labels)) nodes <- ifelse(nodes %in% names(labels), unname(labels[nodes]), nodes)
  out <- data.frame(Node = nodes, stringsAsFactors = FALSE)
  for (m in colnames(real)) {
    out[[paste0(m, " difference")]] <- round(real[[m]], 3)
    if (m %in% colnames(pv)) out[[paste0(m, " p")]] <- round(pv[[m]], 4)
  }
  out
}

#' Permutation distributions with the observed statistic marked.
plot_nct_permutations <- function(res) {
  op <- graphics::par(mfrow = c(1, 2), mar = c(4.5, 4, 3, 1)); on.exit(graphics::par(op))
  one <- function(perm, real, title, xlab) {
    perm <- as.numeric(perm)
    if (length(perm) == 0 || all(is.na(perm))) { graphics::plot.new(); graphics::text(0.5, 0.5, "No permutation data"); return(invisible()) }
    graphics::hist(perm, breaks = 30, col = "#c9d6e2", border = "white", main = title, xlab = xlab)
    graphics::abline(v = as.numeric(real)[1], col = "#c0392b", lwd = 2)
    graphics::legend("topright", legend = "observed", col = "#c0392b", lwd = 2, bty = "n", cex = 0.85)
  }
  one(res$nwinv.perm, res$nwinv.real, "Network structure invariance", "Max edge difference (M) under permutation")
  one(res$glstrinv.perm, res$glstrinv.real, "Global strength invariance", "Strength difference (S) under permutation")
}

#' The two estimated networks side by side with a shared layout and scale.
plot_nct_networks <- function(res, labels = NULL, titles = c("Group 1", "Group 2"), settings = list()) {
  n1 <- res$nw1; n2 <- res$nw2
  if (is.null(n1) || is.null(n2)) { graphics::plot.new(); graphics::text(0.5, 0.5, "Networks not available"); return(invisible()) }
  if (!is.null(labels) && !is.null(colnames(n1))) {
    nm <- ifelse(colnames(n1) %in% names(labels), unname(labels[colnames(n1)]), colnames(n1))
    dimnames(n1) <- list(nm, nm); dimnames(n2) <- list(nm, nm)
  }
  lay <- tryCatch(qgraph::averageLayout(n1, n2), error = function(e) NULL)
  mx  <- max(abs(c(n1, n2)), 1e-6)
  sp  <- batch_net_spec(settings)
  op <- graphics::par(mfrow = c(1, 2)); on.exit(graphics::par(op))
  for (i in 1:2) {
    draw_network_panel(list(n1, n2)[[i]], colnames(n1), sp, layout = lay, title = titles[i], edge_ref = mx)
  }
}

# ── Network plot settings shared by every batch/NCT network figure ───────────

BATCH_NETWORK_DEFAULTS <- list(
  layout = "spring", vsize = 8, label_cex = 0.85, esize = 8, minimum = 0, alpha = 0.9,
  pos_col = "#0072B2", neg_col = "#D55E00", node_col = "#ffffff", edge_labels = FALSE
)

#' Translate the app's plot-setting list into qgraph() arguments.
batch_qgraph_args <- function(s = list()) {
  s <- utils::modifyList(BATCH_NETWORK_DEFAULTS, s[!vapply(s, is.null, logical(1))])
  list(vsize = s$vsize, label.cex = s$label_cex, esize = s$esize, minimum = s$minimum, color = s$node_col,
       posCol = grDevices::adjustcolor(s$pos_col, alpha.f = s$alpha), negCol = grDevices::adjustcolor(s$neg_col, alpha.f = s$alpha),
       edge.labels = isTRUE(s$edge_labels), fade = FALSE)
}

#' The batch page's own plot settings expressed as a shared figure spec.
batch_net_spec <- function(s = list()) {
  s <- utils::modifyList(BATCH_NETWORK_DEFAULTS, s[!vapply(s, is.null, logical(1))])
  net_spec(list(
    layout_algo = if (s$layout %in% c("circle", "spring")) s$layout else "spring",
    node_size = s$vsize / 0.28, label_size = s$label_cex * 14, edge_max_width = s$esize,
    edge_threshold = s$minimum, edge_opacity = s$alpha, pos_color = s$pos_col, neg_color = s$neg_col,
    node_color = s$node_col, show_edge_labels = isTRUE(s$edge_labels), node_border = "#2E4057"
  ), "network")
}

#' One batch network figure.
draw_batch_network <- function(wm, labels, title = NULL, settings = list()) {
  draw_network_panel(wm, labels, batch_net_spec(settings), title = title)
}

# ── Plain-language NCT notes ─────────────────────────────────────────────────

NCT_RANDOM_SPLIT_NOTE <- paste(
  "A random split-half comparison is of limited use as a hypothesis test: because the two groups are drawn from the same sample,",
  "the true difference is zero by construction, so a significant result is only expected at the nominal error rate.",
  "It is best treated as a replicability or internal-consistency check (do the networks estimated on two halves of the sample agree?),",
  "or as a sanity check that NCT does not flag differences where none exist. It cannot tell you whether two real groups differ;",
  "for that, compare genuine groups (for example by gender or clinical status)."
)
