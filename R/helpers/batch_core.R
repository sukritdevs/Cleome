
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
