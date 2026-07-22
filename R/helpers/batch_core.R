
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
