
# ── Choices ───────────────────────────────────────────────────────────────────
NET_SHAPES <- c(Circle = "circle", Square = "square", Diamond = "diamond",
                Triangle = "triangle", Hexagon = "hexagon", Ellipse = "ellipse")

# ── Node metrics, groups, colours ─────────────────────────────────────────────
#' Per-node value used to size nodes. Falls back to computing from the weight
#' matrix, so "size by strength" no longer silently needs Centrality run first.
net_node_metric <- function(metric, nodes, wm = NULL, centrality_df = NULL, r2_values = NULL,
                            raw_names = NULL) {
  p <- length(nodes)
  from_df <- function(col) {
    if (is.null(centrality_df) || !col %in% colnames(centrality_df)) return(NULL)
    v <- as.numeric(centrality_df[[col]])
    if (!is.null(centrality_df$Node)) {
      i <- match(nodes, centrality_df$Node)
      if (anyNA(i) && !is.null(raw_names)) i <- match(raw_names, centrality_df$Node)
      if (!anyNA(i)) return(v[i])
    }
    if (length(v) == p) v else NULL
  }
  v <- switch(metric,
    strength  = from_df("Strength") %||% if (!is.null(wm)) rowSums(abs(wm) * (1 - diag(nrow(wm)))) else NULL,
    ei        = from_df("ExpectedInfluence") %||% if (!is.null(wm)) rowSums(wm * (1 - diag(nrow(wm)))) else NULL,
    closeness = from_df("Closeness"),
    betweenness = from_df("Betweenness"),
    r2 = {
      if (is.null(r2_values)) NULL else {
        i <- match(nodes, names(r2_values))
        if (anyNA(i) && !is.null(raw_names)) i <- match(raw_names, names(r2_values))
        if (!anyNA(i)) as.numeric(r2_values)[i] else if (length(r2_values) == p) as.numeric(r2_values) else NULL
      }
    },
    degree = if (!is.null(wm)) { a <- (wm != 0) | (t(wm) != 0); diag(a) <- FALSE; rowSums(a) } else NULL,
    indegree  = if (!is.null(wm)) { a <- (wm != 0) & (t(wm) == 0); colSums(a) + rowSums((wm != 0) & (t(wm) != 0)) } else NULL,
    outdegree = if (!is.null(wm)) { a <- (wm != 0) & (t(wm) == 0); rowSums(a) + rowSums((wm != 0) & (t(wm) != 0)) } else NULL,
    NULL
  )
  if (is.null(v) || length(v) != p || all(!is.finite(v))) return(NULL)
  as.numeric(v)
}
