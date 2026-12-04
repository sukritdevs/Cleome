#' @include helpers_figure_export.R
NULL

# Network figure core — ONE description of a network picture, drawn the same
# way everywhere.
#
# The problem this file fixes: the Visualise page used to have two unrelated
# renderers (visNetwork on screen, qgraph for every download), each honouring a
# different subset of the sidebar controls and each computing its own node
# positions. The DAG page had a third (igraph) whose report copy ignored the
# user's layout. Result: a saved figure never matched the edited one.
#
# Now every network-like picture in the app is described by
#   1. a figure SPEC  (net_spec(): every visual setting, one defaults table),
#   2. node POSITIONS (compute_net_layout(): computed once, cached on rv,
#      shared by the interactive view, the preview, downloads and reports),
# and drawn by net_prepare() + net_render() (base graphics, so the on-screen
# preview, PNG/TIFF, SVG and PDF are literally the same drawing calls) or
# net_vis_data() (the interactive view, built from the same prepared pieces).
# Sizes, line widths and fonts all scale with the canvas, so a figure looks
# identical at any export size or resolution.

# ── Palette helpers (kept here so every renderer shares them) ─────────────────
# Resolve n distinguishable colours for community/group colouring. "okabe_ito"
# is the genuinely colour-blind-safe palette (CB_SAFE_PALETTE, R/utils.R); any
# other value is an RColorBrewer palette name.
resolve_group_colors <- function(pal_name, n) {
  pal_name <- pal_name %||% "Pastel1"
  if (identical(pal_name, "okabe_ito")) {
    return(rep(unname(CB_SAFE_PALETTE), length.out = n))
  }
  tryCatch(
    RColorBrewer::brewer.pal(max(3, n), pal_name)[seq_len(n)],
    error = function(e) RColorBrewer::brewer.pal(max(3, n), "Pastel1")[seq_len(n)]
  )
}

# Positive/negative edge colours. The Okabe-Ito palette overrides the pickers
# with its blue/orange pair so edge colouring is colour-blind-safe too.
resolve_edge_colors <- function(pal_name, pos_picker, neg_picker) {
  if (identical(pal_name %||% "Pastel1", "okabe_ito")) {
    list(pos = unname(CB_SAFE_PALETTE["blue"]), neg = unname(CB_SAFE_PALETTE["orange"]))
  } else {
    list(pos = pos_picker %||% "#2ecc71", neg = neg_picker %||% "#e74c3c")
  }
}

# ── Choices ───────────────────────────────────────────────────────────────────
NET_SHAPES <- c(Circle = "circle", Square = "square", Diamond = "diamond",
                Triangle = "triangle", Hexagon = "hexagon", Ellipse = "ellipse")

NET_LAYOUT_CHOICES <- c(
  "Spring — Fruchterman-Reingold (qgraph)" = "spring",
  "Force-directed (igraph FR)"                 = "fr",
  "Kamada-Kawai"                               = "kk",
  "Multidimensional scaling (distance-based)"  = "mds",
  "Circle"                                     = "circle",
  "Circle grouped by colour groups"            = "circle_grouped",
  "Grid"                                       = "grid",
  "Random (seeded)"                            = "random",
  "Manual (drag nodes in Interactive view)"    = "manual"
)

NET_DAG_LAYOUT_CHOICES <- c(
  "Hierarchical — Sugiyama (recommended)" = "sugiyama",
  "Tree (roots on top)"                        = "tree",
  "Force-directed (igraph FR)"                 = "fr",
  "Kamada-Kawai"                               = "kk",
  "Multidimensional scaling"                   = "mds",
  "Circle"                                     = "circle",
  "Grid"                                       = "grid",
  "Random (seeded)"                            = "random",
  "Manual (drag nodes in Interactive view)"    = "manual"
)

NET_PRESETS <- c(
  "— none —"                   = "none",
  "APA publication (grayscale-safe)"     = "apa",
  "Black & white print"                  = "bw",
  "Colour-blind safe (Okabe-Ito)"        = "cb",
  "Dark poster"                          = "dark",
  "High contrast"                        = "hc",
  "Large-label talk slide"               = "talk"
)

# ── Spec ──────────────────────────────────────────────────────────────────────
NET_SPEC_DEFAULTS <- list(
  # layout
  layout_algo = "spring", layout_seed = 42, layout_fill = TRUE,
  # nodes
  node_color_by = "uniform", palette = "Pastel1",
  node_color = "#5B9BD5", node_border = "#2E4057", node_alpha = 1,
  node_shape = "circle", shape_by = "none",
  node_size = 30, node_size_by = "none", node_size_max = 60,
  border_width = 1.5,
  # labels
  label_size = 12, label_color = "#111111", label_pos = "center", label_dist = 4,
  label_fit = TRUE, label_wrap = 0, label_font = "sans", label_bold = FALSE,
  # edges
  edge_threshold = 0, edge_top_n = 0,
  edge_min_width = 1, edge_max_width = 8, edge_width_mode = "proportional",
  edge_opacity = 0.8, edge_curve = 0,
  pos_color = "#2ecc71", neg_color = "#e74c3c", neg_dashed = FALSE,
  edge_color = "#1D2530", undirected_color = "#1D2530",
  arrow_size = 1, arrow_width = 1, arrow_type = "filled",
  show_edge_labels = FALSE, edge_label_digits = 2, edge_label_size = 9,
  # highlight
  highlight_nodes = character(0), highlight_color = "#e74c3c", highlight_width = 4,
  # canvas
  bg_color = "#FFFFFF", bg_transparent = FALSE, title = "",
  legend_pos = "right", show_edge_legend = FALSE,
  fig_width = 8, fig_height = 7,
  high_contrast = FALSE
)

# Defaults that differ for the DAG pages (a directed figure reads best with
# white oval nodes, black arrows and a hierarchical layout — the style of the
# published psychopathology DAGs this app's DAG step replicates).
NET_DAG_OVERRIDES <- list(
  layout_algo = "sugiyama", node_color = "#FFFFFF", node_border = "#1D2530",
  node_shape = "ellipse", node_size = 38, border_width = 1.5, label_size = 11,
  edge_curve = 0.1, edge_min_width = 1, edge_max_width = 8, edge_width_mode = "range",
  edge_opacity = 1, fig_width = 10, fig_height = 8
)

#' @param base Optional named list overriding individual defaults (used by pages
#'   whose sensible starting point differs, e.g. a circular layout).
net_default_spec <- function(kind = c("network", "dag"), base = NULL) {
  kind <- match.arg(kind)
  d <- NET_SPEC_DEFAULTS
  if (kind == "dag") d[names(NET_DAG_OVERRIDES)] <- NET_DAG_OVERRIDES
  if (length(base) > 0) {
    k <- intersect(names(base), names(d))
    d[k] <- base[k]
  }
  d
}

# Soft limits used by the sliders. These are guidance for the UI, NOT clamps:
# net_spec() only rejects values that are impossible (negative sizes, NA...),
# so a value typed into a numeric box or restored from a project can exceed
# the slider range and still draw.
NET_LIMITS <- list(
  node_size = c(1, 400), node_size_max = c(1, 600), border_width = c(0, 40),
  label_size = c(1, 120), label_dist = c(0, 200),
  edge_threshold = c(0, 10), edge_min_width = c(0, 100), edge_max_width = c(0.1, 200),
  edge_opacity = c(0, 1), edge_curve = c(-2, 2), arrow_size = c(0, 20), arrow_width = c(0.1, 10),
  edge_label_size = c(1, 80), highlight_width = c(0, 60),
  fig_width = c(2, 60), fig_height = c(2, 60), node_alpha = c(0, 1)
)

#' Fill a (possibly partial / legacy) settings list out to a complete spec.
#'
#' Reads with exact `[[` matching only — `$` partial-matches ("node_color" would
#' silently resolve to "node_color_by"), which previously crashed the plot.
net_spec <- function(settings = NULL, kind = c("network", "dag"), base = NULL) {
  kind <- match.arg(kind)
  d <- net_default_spec(kind, base)
  s <- as.list(settings %||% list())

  # Legacy keys from saved projects made before the shared spec existed.
  if (is.null(s[["node_size_max"]]) && !is.null(s[["node_scale"]]) && !is.null(s[["node_size"]])) {
    s[["node_size_max"]] <- as.numeric(s[["node_size"]]) * (1 + as.numeric(s[["node_scale"]]))
  }
  if (!is.null(s[["vertex_size_scale"]]) && is.null(s[["node_size"]])) {
    s[["node_size"]] <- as.numeric(s[["vertex_size_scale"]]) * NET_DAG_OVERRIDES$node_size
  }
  if (!is.null(s[["vertex_fill"]]) && is.null(s[["node_color"]])) s[["node_color"]] <- s[["vertex_fill"]]
  if (!is.null(s[["node_fill"]]) && is.null(s[["node_color"]])) s[["node_color"]] <- s[["node_fill"]]
  if (!is.null(s[["border_color"]]) && is.null(s[["node_border"]])) s[["node_border"]] <- s[["border_color"]]
  if (!is.null(s[["vertex_label_cex"]]) && is.null(s[["label_size"]])) s[["label_size"]] <- as.numeric(s[["vertex_label_cex"]]) * 14
  if (!is.null(s[["edge_curved"]]) && is.null(s[["edge_curve"]])) s[["edge_curve"]] <- s[["edge_curved"]]
  if (!is.null(s[["edge_arrow_size"]]) && is.null(s[["arrow_size"]])) s[["arrow_size"]] <- s[["edge_arrow_size"]]
  if (!is.null(s[["edge_arrow_width"]]) && is.null(s[["arrow_width"]])) s[["arrow_width"]] <- s[["edge_arrow_width"]]
  if (!is.null(s[["edge_width_range"]]) && length(s[["edge_width_range"]]) == 2) {
    if (is.null(s[["edge_min_width"]])) s[["edge_min_width"]] <- s[["edge_width_range"]][1]
    if (is.null(s[["edge_max_width"]])) s[["edge_max_width"]] <- s[["edge_width_range"]][2]
  }

  out <- d
  for (k in names(d)) {
    v <- s[[k]]
    if (is.null(v) || length(v) == 0 && !is.character(d[[k]])) next
    out[[k]] <- v
  }
  out$kind <- kind

  num <- function(k, lo = -Inf, hi = Inf) {
    v <- suppressWarnings(as.numeric(out[[k]])[1])
    if (is.na(v)) v <- as.numeric(d[[k]])
    out[[k]] <<- min(hi, max(lo, v))
  }
  num("layout_seed"); num("node_size", 0.5); num("node_size_max", 0.5); num("node_alpha", 0, 1)
  num("border_width", 0); num("label_size", 0.5); num("label_dist", 0); num("label_wrap", 0)
  num("edge_threshold", 0); num("edge_top_n", 0); num("edge_min_width", 0); num("edge_max_width", 0.1)
  num("edge_opacity", 0, 1); num("edge_curve"); num("arrow_size", 0); num("arrow_width", 0.05)
  num("edge_label_digits", 0, 6); num("edge_label_size", 0.5); num("highlight_width", 0)
  num("fig_width", 1); num("fig_height", 1)
  if (out$edge_max_width < out$edge_min_width) out$edge_max_width <- out$edge_min_width
  if (out$node_size_max < out$node_size) out$node_size_max <- out$node_size
  for (k in c("label_fit", "label_bold", "neg_dashed", "show_edge_labels", "bg_transparent",
              "layout_fill", "show_edge_legend", "high_contrast")) {
    out[[k]] <- isTRUE(as.logical(out[[k]])[1])
  }
  out$highlight_nodes <- as.character(out$highlight_nodes %||% character(0))
  out$title <- as.character(out$title %||% "")[1]
  if (is.na(out$title)) out$title <- ""
  out
}

#' Apply "High-contrast mode" to a spec (done at draw time, so toggling it off
#' restores the user's own colours untouched).
net_resolve_spec <- function(spec) {
  s <- spec
  if (isTRUE(s$high_contrast)) {
    s$node_border   <- "#000000"
    s$border_width  <- max(s$border_width, 2.5)
    s$label_color   <- "#000000"
    s$label_bold    <- TRUE
    s$edge_opacity  <- 1
    s$edge_min_width <- max(s$edge_min_width, 1.5)
    s$node_alpha    <- 1
    s$neg_dashed    <- TRUE
    if (identical(s$kind, "dag")) {
      s$edge_color <- "#000000"; s$undirected_color <- "#000000"
    } else {
      s$pos_color <- "#0033CC"; s$neg_color <- "#CC0000"
    }
  }
  s
}

# ── Style presets (full, real bundles — none is a "dead" toggle) ──────────────
net_preset_spec <- function(name, kind = "network") {
  dag <- identical(kind, "dag")
  switch(name,
    apa = c(list(
      node_color = "#E8E8E8", node_border = "#333333", border_width = 2,
      label_color = "#000000", bg_color = "#FFFFFF", bg_transparent = FALSE,
      edge_opacity = 1, node_size = 26, label_size = 11, edge_max_width = 6, edge_min_width = 1,
      node_color_by = "uniform"),
      if (dag) list(edge_color = "#222222", undirected_color = "#555555")
      else list(pos_color = "#2C3E50", neg_color = "#7F7F7F", neg_dashed = TRUE)),
    bw = c(list(
      node_color = "#FFFFFF", node_border = "#000000", border_width = 1.8,
      label_color = "#000000", bg_color = "#FFFFFF", bg_transparent = FALSE,
      edge_opacity = 1, node_color_by = "uniform", palette = "Pastel1", shape_by = "none"),
      if (dag) list(edge_color = "#000000", undirected_color = "#555555")
      else list(pos_color = "#000000", neg_color = "#555555", neg_dashed = TRUE)),
    cb = c(list(palette = "okabe_ito", node_border = "#222222", edge_opacity = 0.9),
           if (dag) list(edge_color = "#222222", undirected_color = "#56B4E9")
           else list(pos_color = unname(CB_SAFE_PALETTE["blue"]), neg_color = unname(CB_SAFE_PALETTE["orange"]))),
    dark = c(list(
      bg_color = "#1A1A2E", bg_transparent = FALSE, node_color = "#E94560", node_border = "#FFFFFF",
      label_color = "#FFFFFF", edge_opacity = 0.9),
      if (dag) list(node_color = "#16213E", edge_color = "#E8E8E8", undirected_color = "#9AA5B1")
      else list(pos_color = "#00B4D8", neg_color = "#FF6B6B")),
    hc = list(high_contrast = TRUE, bg_color = "#FFFFFF", bg_transparent = FALSE, edge_opacity = 1),
    talk = list(label_size = 18, node_size = 44, edge_max_width = 12, border_width = 3,
                fig_width = 13.33, fig_height = 7.5, label_bold = TRUE),
    list()
  )
}

# ── Edge tables ───────────────────────────────────────────────────────────────
#' Edge table from a weight matrix (undirected: upper triangle; directed: all
#' off-diagonal non-zero cells).
net_edges_from_matrix <- function(wm, directed = FALSE) {
  wm <- as.matrix(wm)
  p  <- nrow(wm)
  empty <- data.frame(from = integer(0), to = integer(0), weight = numeric(0),
                      directed = logical(0), type = character(0), stringsAsFactors = FALSE)
  if (p < 2) return(empty)
  idx <- if (directed) which(row(wm) != col(wm), arr.ind = TRUE)
         else which(upper.tri(wm), arr.ind = TRUE)
  if (nrow(idx) == 0) return(empty)
  w <- wm[idx]
  keep <- !is.na(w) & w != 0
  if (!any(keep)) return(empty)
  idx <- idx[keep, , drop = FALSE]; w <- w[keep]
  o <- order(idx[, 1], idx[, 2])
  data.frame(from = idx[o, 1], to = idx[o, 2], weight = w[o],
             directed = rep(isTRUE(directed), length(w)),
             type = ifelse(w[o] > 0, "pos", "neg"), stringsAsFactors = FALSE)
}

#' Edge table from a DAG adjacency (adj[i,j] == 1: i -> j; both directions 1:
#' an unoriented/ambiguous edge, emitted once). Row order is identical to
#' build_dag_edge_list()/build_dag_igraph() so a per-edge metric derived from
#' either lines up row for row.
net_edges_from_adjacency <- function(adj, metric = NULL) {
  p <- nrow(adj)
  from <- integer(0); to <- integer(0); dir <- logical(0)
  for (i in seq_len(p)) for (j in seq_len(p)) {
    if (i == j || adj[i, j] != 1) next
    if (adj[j, i] == 1) {
      if (i < j) { from <- c(from, i); to <- c(to, j); dir <- c(dir, FALSE) }
    } else {
      from <- c(from, i); to <- c(to, j); dir <- c(dir, TRUE)
    }
  }
  n <- length(from)
  w <- rep(1, n)
  if (!is.null(metric) && length(metric) == n) w <- as.numeric(metric)
  data.frame(from = from, to = to, weight = w, directed = dir,
             type = ifelse(dir, "directed", "undirected"), stringsAsFactors = FALSE)
}

# ── Layout ────────────────────────────────────────────────────────────────────
.net_with_null_device <- function(expr) {
  prev <- grDevices::dev.cur()
  grDevices::pdf(NULL)
  new <- grDevices::dev.cur()
  on.exit({
    if (new %in% grDevices::dev.list()) { grDevices::dev.set(new); grDevices::dev.off() }
    if (prev > 1 && prev %in% grDevices::dev.list()) grDevices::dev.set(prev)
  }, add = TRUE)
  force(expr)
}

.net_with_seed <- function(seed, expr) {
  # Seed the RNG for `expr` only; the caller's RNG stream is restored after.
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = globalenv()) else NULL
  on.exit({
    if (had) assign(".Random.seed", old, envir = globalenv())
    else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE))
      rm(".Random.seed", envir = globalenv())
  }, add = TRUE)
  set.seed(seed)
  force(expr)
}

.net_circle_layout <- function(p, order = seq_len(p)) {
  ang <- seq(0, 2 * pi, length.out = p + 1)[-(p + 1)] + pi / 2
  out <- matrix(0, p, 2)
  out[order, 1] <- cos(ang); out[order, 2] <- sin(ang)
  out
}

.net_igraph <- function(W, directed = FALSE) {
  W <- abs(as.matrix(W)); W[is.na(W)] <- 0; diag(W) <- 0
  igraph::graph_from_adjacency_matrix(W, mode = if (directed) "directed" else "max",
                                      weighted = TRUE, diag = FALSE)
}

#' Rescale positions to centre 0 with the larger extent spanning [-1, 1].
net_normalize_layout <- function(lay) {
  lay <- as.matrix(lay)
  if (nrow(lay) == 0) return(lay)
  lay[!is.finite(lay)] <- 0
  lay <- sweep(lay, 2, (apply(lay, 2, max) + apply(lay, 2, min)) / 2)
  m <- max(abs(lay))
  if (!is.finite(m) || m < 1e-9) return(lay)
  lay / m
}

#' Node positions for a network. Pure function of its inputs — callers cache
#' the result (rv$viz_layout / rv$dag_layout_pos) so a figure is drawn from the
#' same coordinates on screen, in downloads and in reports.
#'
#' @param W Square weight matrix (undirected) or 0/1 adjacency (DAG).
#' @param algo One of NET_LAYOUT_CHOICES / NET_DAG_LAYOUT_CHOICES.
#' @param groups Optional factor/character vector; used by "circle_grouped".
#' @param manual Optional p x 2 matrix used by algo = "manual".
#' @return p x 2 matrix, y up, normalised to max |coordinate| = 1.
compute_net_layout <- function(W, algo = "spring", seed = 42, groups = NULL,
                               manual = NULL, directed = FALSE) {
  W <- as.matrix(W)
  p <- nrow(W)
  if (p == 0) return(matrix(0, 0, 2))
  if (p == 1) return(matrix(0, 1, 2))
  A <- abs(W); A[is.na(A)] <- 0; diag(A) <- 0
  A <- pmax(A, t(A))                       # layouts work on the skeleton
  n_edges <- sum(A[upper.tri(A)] > 0)
  seed <- suppressWarnings(as.integer(seed)); if (is.na(seed)) seed <- 42L

  if (identical(algo, "manual")) {
    if (is.matrix(manual) && nrow(manual) == p && ncol(manual) == 2 && all(is.finite(manual)))
      return(manual)        # hand-placed positions are kept exactly as dropped
    algo <- if (directed) "sugiyama" else "spring"
  }

  lay <- tryCatch(.net_with_seed(seed, {
    switch(algo,
      circle = .net_circle_layout(p),
      circle_grouped = {
        g <- if (is.null(groups)) rep(1L, p) else as.integer(factor(groups, levels = unique(groups)))
        .net_circle_layout(p, order = order(g, seq_len(p)))
      },
      grid = {
        cols <- ceiling(sqrt(p))
        cbind(((seq_len(p) - 1) %% cols), -((seq_len(p) - 1) %/% cols))
      },
      random = cbind(stats::runif(p, -1, 1), stats::runif(p, -1, 1)),
      mds = {
        if (n_edges == 0) .net_circle_layout(p) else {
          d <- 1 / (A / max(A) + 0.05); diag(d) <- 0
          m <- stats::cmdscale(stats::as.dist(d), k = 2)
          if (ncol(m) < 2) cbind(m[, 1], 0) else m
        }
      },
      kk = {
        if (n_edges == 0) .net_circle_layout(p) else
          igraph::layout_with_kk(.net_igraph(A), weights = 1 / igraph::E(.net_igraph(A))$weight)
      },
      fr = {
        if (n_edges == 0) .net_circle_layout(p) else
          igraph::layout_with_fr(.net_igraph(A), weights = igraph::E(.net_igraph(A))$weight, niter = 2000)
      },
      sugiyama = {
        g <- .net_igraph(if (directed) W else A, directed = directed)
        lay <- igraph::layout_with_sugiyama(g)
        lay <- if (is.list(lay)) lay$layout else lay
        lay[seq_len(p), 1:2, drop = FALSE]        # igraph already puts the first layer (roots) on top
      },
      tree = {
        g <- .net_igraph(if (directed) W else A, directed = directed)
        igraph::layout_as_tree(g, mode = if (directed) "out" else "all", flip.y = TRUE)
      },
      spring = {
        if (n_edges == 0) .net_circle_layout(p) else
          .net_with_null_device(qgraph::qgraph(A, layout = "spring", DoNotPlot = TRUE)$layout)
      },
      .net_circle_layout(p)
    )
  }), error = function(e) .net_circle_layout(p))

  lay <- as.matrix(lay)
  if (nrow(lay) != p || ncol(lay) != 2) lay <- .net_circle_layout(p)
  net_normalize_layout(lay)
}

#' Cache key for a layout: changes whenever anything that would move nodes
#' changes — and nothing else (a threshold or colour change must not).
net_layout_signature <- function(W, algo, seed, nodes = NULL, groups = NULL) {
  W <- as.matrix(W)
  paste(algo, seed, nrow(W),
        format(sum(abs(W), na.rm = TRUE), digits = 10),
        format(sum(abs(W) * seq_along(W), na.rm = TRUE), digits = 10),
        paste(nodes, collapse = "|"),
        if (!is.null(groups)) paste(as.character(groups), collapse = "|") else "",
        sep = "#")
}

#' Fetch positions from the cache `store` ({sig, positions}) or compute them.
#' Returns list(positions, store) — callers write `store` back to rv.
net_layout_cached <- function(store, W, algo, seed, nodes = NULL, groups = NULL,
                              manual = NULL, directed = FALSE) {
  sig <- net_layout_signature(W, algo, seed, nodes, if (identical(algo, "circle_grouped")) groups else NULL)
  if (identical(algo, "manual") && is.matrix(manual)) {
    sig <- paste(sig, "manual", paste(round(manual, 4), collapse = ","))
  }
  if (!is.null(store) && identical(store$sig, sig) && is.matrix(store$positions) &&
      nrow(store$positions) == nrow(as.matrix(W))) {
    return(list(positions = store$positions, store = store))
  }
  pos <- compute_net_layout(W, algo, seed, groups = groups, manual = manual, directed = directed)
  list(positions = pos, store = list(sig = sig, positions = pos))
}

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

#' Which colour group each node belongs to (communities or Step-1 variable
#' groups) and the colour of each group. Returns list(groups, colors) with
#' both NULL for uniform colouring.
net_group_info <- function(spec, nodes, raw_names = NULL, community_membership = NULL,
                           community_labels = NULL, community_colors = NULL,
                           var_manifest = NULL, group_defs = NULL) {
  by <- spec$node_color_by %||% "uniform"
  p  <- length(nodes)
  if (identical(by, "community") && !is.null(community_membership) && length(community_membership) == p) {
    lbl <- community_labels %||% paste0("Community ", seq_len(max(community_membership, na.rm = TRUE)))
    grp <- factor(lbl[community_membership], levels = unique(lbl))
    cols <- if (!is.null(community_colors) && !is.null(community_labels) &&
                all(levels(grp) %in% names(community_colors))) {
      community_colors[levels(grp)]
    } else {
      stats::setNames(resolve_group_colors(spec$palette, nlevels(grp)), levels(grp))
    }
    return(list(groups = grp, colors = cols))
  }
  if (identical(by, "group") && !is.null(var_manifest)) {
    keys <- raw_names %||% nodes
    grp_of <- function(v) {
      g <- var_manifest[[v]]$group
      if (is.null(g) || !nzchar(trimws(g))) "Ungrouped" else g
    }
    lbls <- vapply(keys, grp_of, character(1))
    lv <- unique(lbls)
    lv <- c(setdiff(lv, "Ungrouped"), intersect(lv, "Ungrouped"))
    grp <- factor(lbls, levels = lv)
    gd <- group_defs %||% list()
    defined <- if (length(gd) > 0)
      stats::setNames(vapply(gd, function(x) x$color %||% NA_character_, character(1)),
                      vapply(gd, function(x) x$name  %||% NA_character_, character(1)))
    else character(0)
    fallback <- stats::setNames(resolve_group_colors(spec$palette, length(lv)), lv)
    cols <- vapply(lv, function(l) if (!is.na(defined[l])) defined[[l]] else fallback[[l]], character(1))
    return(list(groups = grp, colors = stats::setNames(cols, lv)))
  }
  list(groups = NULL, colors = NULL)
}

# ── Prepare: everything a renderer needs, no drawing ──────────────────────────
#' @param nodes Display labels (length p).
#' @param pos p x 2 layout (from compute_net_layout()).
#' @param edges Edge table (net_edges_from_matrix()/net_edges_from_adjacency()).
#' @param size_values Optional numeric vector (length p) driving node size.
#' @param edge_ref Optional reference weight so several networks share a scale.
net_prepare <- function(nodes, pos, edges, spec, groups = NULL, group_colors = NULL,
                        size_values = NULL, edge_ref = NULL, edge_labels = NULL,
                        directed = FALSE, title = NULL, node_fill = NULL) {
  s <- net_resolve_spec(spec)
  p <- length(nodes)
  pos <- as.matrix(pos)

  # fit layered/grid layouts to the canvas aspect when asked (they are
  # naturally very wide or very tall and would otherwise leave the canvas
  # mostly empty)
  if (isTRUE(s$layout_fill) && p > 1 && s$layout_algo %in% c("sugiyama", "tree", "grid")) {
    ar <- min(2.5, max(0.4, s$fig_width / s$fig_height))
    rx <- diff(range(pos[, 1])); ry <- diff(range(pos[, 2]))
    if (rx > 1e-9 && ry > 1e-9) {
      cur <- rx / ry
      if (cur < ar) pos[, 1] <- pos[, 1] * min(3, ar / cur)
      else          pos[, 2] <- pos[, 2] * min(3, cur / ar)
      pos <- pos / max(abs(pos))
    }
  }

  # node fill
  fill <- rep(s$node_color, p)
  if (!is.null(groups) && !is.null(group_colors)) fill <- unname(group_colors[as.character(groups)])
  if (!is.null(node_fill) && length(node_fill) == p) fill <- as.character(node_fill)
  fill[is.na(fill)] <- s$node_color

  # node shape
  shape <- rep(s$node_shape, p)
  if (!identical(s$shape_by, "none") && !is.null(groups)) {
    cyc <- c("circle", "square", "diamond", "triangle", "hexagon", "ellipse")
    shape <- cyc[(as.integer(groups) - 1L) %% length(cyc) + 1L]
  }

  # node size
  size <- rep(s$node_size, p)
  if (!is.null(size_values) && !identical(s$node_size_by, "none")) {
    v <- size_values
    rng <- range(v[is.finite(v)])
    nrm <- if (diff(rng) > 0) (v - rng[1]) / diff(rng) else rep(0.5, p)
    nrm[!is.finite(nrm)] <- 0
    size <- s$node_size + nrm * (s$node_size_max - s$node_size)
  }

  # border (highlight replaces colour + width on the chosen nodes)
  border   <- rep(s$node_border, p)
  border_w <- rep(s$border_width, p)
  hl <- nodes %in% s$highlight_nodes
  if (any(hl)) {
    border[hl]   <- s$highlight_color
    border_w[hl] <- max(s$highlight_width, s$border_width)
  }
  node_df <- data.frame(
    label = nodes, x = pos[, 1], y = pos[, 2], fill = fill, border = border,
    border_w = border_w, size = size, shape = shape, highlight = hl,
    stringsAsFactors = FALSE
  )

  # edges
  e <- edges
  if (nrow(e) > 0) {
    # A missing per-edge metric (e.g. no BIC for an unoriented DAG edge) must
    # not delete the edge — draw it at the weakest finite width instead.
    bad <- !is.finite(e$weight)
    if (any(bad)) e$weight[bad] <- if (any(!bad)) min(abs(e$weight[!bad])) else 1
    e <- e[abs(e$weight) > s$edge_threshold, , drop = FALSE]
  }
  if (nrow(e) > 0 && s$edge_top_n > 0 && nrow(e) > s$edge_top_n) {
    e <- e[order(-abs(e$weight))[seq_len(s$edge_top_n)], , drop = FALSE]
    e <- e[order(e$from, e$to), , drop = FALSE]
  }
  if (nrow(e) > 0) {
    a <- abs(e$weight)
    if (identical(s$edge_width_mode, "range")) {
      rng <- range(a)
      f <- if (diff(rng) > 1e-12) (a - rng[1]) / diff(rng) else rep(0.5, length(a))
    } else {
      ref <- edge_ref %||% max(a)
      f <- if (ref > 0) a / ref else rep(0, length(a))
    }
    e$width <- s$edge_min_width + pmin(1, f) * (s$edge_max_width - s$edge_min_width)
    ec <- resolve_edge_colors(s$palette, s$pos_color, s$neg_color)
    e$color <- ifelse(e$type == "pos", ec$pos,
               ifelse(e$type == "neg", ec$neg,
               ifelse(e$type == "directed", s$edge_color, s$undirected_color)))
    e$lty <- ifelse(e$type == "neg" & s$neg_dashed, 2L, 1L)
    e$label <- if (!is.null(edge_labels) && length(edge_labels) == nrow(edges)) {
      edge_labels[match(rownames(e), rownames(edges))]
    } else formatC(e$weight, digits = s$edge_label_digits, format = "f")
  } else {
    e$width <- numeric(0); e$color <- character(0); e$lty <- integer(0); e$label <- character(0)
  }

  legend <- NULL
  if (!is.null(groups) && !is.null(group_colors) && !identical(s$legend_pos, "none")) {
    lv <- levels(groups)
    first_shape <- vapply(lv, function(l) shape[which(as.character(groups) == l)[1]], character(1))
    legend <- data.frame(label = lv, fill = unname(group_colors[lv]),
                         shape = unname(first_shape), stringsAsFactors = FALSE)
  }

  structure(list(nodes = node_df, edges = e, spec = s, legend = legend,
                 directed = isTRUE(directed) || any(e$directed %in% TRUE),
                 title = title %||% (if (nzchar(s$title)) s$title else NULL)),
            class = "cleome_net")
}

# ── Base-graphics renderer ────────────────────────────────────────────────────
.net_poly <- function(shape, cx, cy, r) {
  th <- seq(0, 2 * pi, length.out = 73)[-73]
  switch(shape,
    square   = { h <- r * 0.92; list(x = cx + c(-h, h, h, -h), y = cy + c(-h, -h, h, h)) },
    diamond  = { h <- r * 1.25; list(x = cx + c(0, h, 0, -h), y = cy + c(h, 0, -h, 0)) },
    triangle = { h <- r * 1.2;  a <- pi / 2 + c(0, 2 * pi / 3, 4 * pi / 3)
                 list(x = cx + h * cos(a), y = cy + h * sin(a) - h * 0.15) },
    hexagon  = { a <- seq(0, 2 * pi, length.out = 7)[-7]
                 list(x = cx + r * 1.08 * cos(a), y = cy + r * 1.08 * sin(a)) },
    ellipse  = list(x = cx + r * 1.5 * cos(th), y = cy + r * 0.85 * sin(th)),
    list(x = cx + r * cos(th), y = cy + r * sin(th))
  )
}

.net_half_width <- function(shape, r) switch(shape, ellipse = r * 1.5, diamond = r * 1.25,
                                             triangle = r * 1.0, square = r * 0.92, r)

#' TRUE where (x, y) lies inside the node drawn at (cx, cy) with radius r.
.net_inside <- function(shape, cx, cy, r, x, y) {
  dx <- x - cx; dy <- y - cy
  switch(shape,
    ellipse = (dx / (r * 1.5))^2 + (dy / (r * 0.85))^2 <= 1,
    square  = pmax(abs(dx), abs(dy)) <= r * 0.92,
    diamond = abs(dx) + abs(dy) <= r * 1.25,
    dx^2 + dy^2 <= (r * 1.1)^2
  )
}

.net_edge_path <- function(a, b, curve, n = 40) {
  if (abs(curve) < 1e-6) return(list(x = seq(a[1], b[1], length.out = n), y = seq(a[2], b[2], length.out = n)))
  d <- b - a; len <- sqrt(sum(d^2)); if (len < 1e-9) return(list(x = a[1], y = a[2]))
  perp <- c(-d[2], d[1]) / len
  ctrl <- (a + b) / 2 + perp * curve * len * 0.5
  t <- seq(0, 1, length.out = n)
  list(x = (1 - t)^2 * a[1] + 2 * (1 - t) * t * ctrl[1] + t^2 * b[1],
       y = (1 - t)^2 * a[2] + 2 * (1 - t) * t * ctrl[2] + t^2 * b[2])
}

#' Draw a prepared network on the CURRENT device. Everything is proportional to
#' the canvas (node radius, fonts, line widths), so the picture is the same
#' whether it is a 5-inch preview or a 14-inch, 1200-dpi export.
net_render <- function(prep) {
  s <- prep$spec; nd <- prep$nodes; ed <- prep$edges
  p <- nrow(nd)
  # figure-region size (not the device's), so this also works as one panel of
  # a par(mfrow = ...) grid
  fin <- graphics::par("fin")
  W <- fin[1]; H <- fin[2]
  bg <- if (isTRUE(s$bg_transparent)) NA else s$bg_color
  fam <- switch(s$label_font, serif = "serif", mono = "mono", "sans")
  title <- prep$title
  m <- max(0.12, 0.035 * min(W, H))
  op <- graphics::par(mai = c(m, m, m + if (!is.null(title)) 0.07 * H else 0, m),
                      xaxs = "i", yaxs = "i", bg = if (is.na(bg)) "transparent" else bg,
                      family = fam, xpd = NA)
  on.exit(graphics::par(op), add = TRUE)
  graphics::plot.new()
  pin <- graphics::par("pin")
  REF <- 2.8                       # inches per layout unit at the design size

  r <- nd$size / 300               # node radius in layout units
  pad_x <- max(r * 1.5) + if (s$label_pos %in% c("right", "left")) 0.3 else 0
  pad_y <- max(r) + if (s$label_pos %in% c("below", "above")) 0.14 else 0
  xr <- range(nd$x); yr <- range(nd$y)
  # never let a tightly-packed (hand-dragged) layout inflate the scale: the
  # design extent is [-1, 1], so fonts/lines/legend stay at their intended size
  bw <- max(diff(xr) + 2 * pad_x, 2.2); bh <- max(diff(yr) + 2 * pad_y, 2.2)

  # legend footprint
  leg <- prep$legend
  leg_w_in <- 0; leg_h_in <- 0
  if (!is.null(leg) && nrow(leg) > 0) {
    cx_leg <- (s$label_size / 12) * 0.85
    txt_w <- max(graphics::strwidth(leg$label, units = "inches", cex = cx_leg * min(W, H) / 7))
    if (identical(s$legend_pos, "bottom")) leg_h_in <- 0.35 * min(W, H) / 7 + 0.1
    else leg_w_in <- txt_w + 0.55
  }
  ipu <- min((pin[1] - leg_w_in) / bw, (pin[2] - leg_h_in) / bh)
  if (!is.finite(ipu) || ipu <= 0) ipu <- REF
  k <- ipu / REF
  cx <- mean(xr); cy <- mean(yr)
  x0 <- cx - ((pin[1] - leg_w_in) / ipu) / 2
  y0 <- cy - ((pin[2] - leg_h_in) / ipu) / 2 - leg_h_in / ipu
  graphics::plot.window(xlim = c(x0, x0 + pin[1] / ipu), ylim = c(y0, y0 + pin[2] / ipu), asp = NA)
  usr <- graphics::par("usr")
  if (!is.na(bg)) graphics::rect(usr[1] - 5, usr[3] - 5, usr[2] + 5, usr[4] + 5, col = bg, border = NA)

  lab_cex <- (s$label_size / 12) * k
  font    <- if (isTRUE(s$label_bold)) 2L else 1L
  lw      <- function(w) w * k * 0.75   # slider px -> R lwd (1 lwd = 1/96 in)

  # ── edges ──
  if (nrow(ed) > 0) {
    ord <- order(abs(ed$weight))
    for (i in ord) {
      f <- ed$from[i]; t <- ed$to[i]
      a <- c(nd$x[f], nd$y[f]); b <- c(nd$x[t], nd$y[t])
      path <- .net_edge_path(a, b, s$edge_curve)
      col <- grDevices::adjustcolor(ed$color[i], alpha.f = s$edge_opacity)
      x <- path$x; y <- path$y
      if (isTRUE(ed$directed[i])) {
        outside <- !.net_inside(nd$shape[f], a[1], a[2], r[f] * 1.04, x, y) &
                   !.net_inside(nd$shape[t], b[1], b[2], r[t] * 1.04, x, y)
        keep <- which(outside)
        if (length(keep) >= 2) { x <- x[keep]; y <- y[keep] }
        n <- length(x)
        if (n >= 2 && s$arrow_type != "none") {
          al <- (0.05 * s$arrow_size + 0.004 * ed$width[i]) * 1
          dx <- x[n] - x[n - 1]; dy <- y[n] - y[n - 1]; dl <- sqrt(dx^2 + dy^2)
          if (dl > 1e-12) {
            ux <- dx / dl; uy <- dy / dl
            hw <- al * 0.42 * s$arrow_width
            bxp <- x[n] - ux * al; byp <- y[n] - uy * al
            if (s$arrow_type == "open") {
              graphics::lines(x, y, col = col, lwd = lw(ed$width[i]), lty = ed$lty[i], lend = 1)
              graphics::lines(c(bxp - uy * hw, x[n], bxp + uy * hw), c(byp + ux * hw, y[n], byp - ux * hw),
                              col = col, lwd = lw(max(ed$width[i], 1.2)), lend = 1, ljoin = 1)
            } else {
              xe <- x; ye <- y; xe[n] <- bxp + ux * al * 0.2; ye[n] <- byp + uy * al * 0.2
              graphics::lines(xe, ye, col = col, lwd = lw(ed$width[i]), lty = ed$lty[i], lend = 1)
              graphics::polygon(c(x[n], bxp - uy * hw, bxp + uy * hw), c(y[n], byp + ux * hw, byp - ux * hw),
                                col = col, border = col, lwd = 0.5)
            }
          } else graphics::lines(x, y, col = col, lwd = lw(ed$width[i]), lty = ed$lty[i], lend = 1)
        } else graphics::lines(x, y, col = col, lwd = lw(ed$width[i]), lty = ed$lty[i], lend = 1)
      } else {
        graphics::lines(x, y, col = col, lwd = lw(ed$width[i]), lty = ed$lty[i], lend = 1)
      }
    }
  }

  # ── nodes ──
  for (i in seq_len(p)) {
    poly <- .net_poly(nd$shape[i], nd$x[i], nd$y[i], r[i])
    graphics::polygon(poly$x, poly$y, col = grDevices::adjustcolor(nd$fill[i], alpha.f = s$node_alpha),
                      border = nd$border[i], lwd = lw(nd$border_w[i]))
  }

  # ── edge labels ──
  if (isTRUE(s$show_edge_labels) && nrow(ed) > 0) {
    ec <- (s$edge_label_size / 12) * k
    for (i in seq_len(nrow(ed))) {
      a <- c(nd$x[ed$from[i]], nd$y[ed$from[i]]); b <- c(nd$x[ed$to[i]], nd$y[ed$to[i]])
      pt <- .net_edge_path(a, b, s$edge_curve, n = 3)
      mx <- pt$x[2]; my <- pt$y[2]
      lb <- as.character(ed$label[i])
      sw <- graphics::strwidth(lb, cex = ec) * 0.6; sh <- graphics::strheight(lb, cex = ec) * 0.8
      if (!is.na(bg)) graphics::rect(mx - sw, my - sh, mx + sw, my + sh, col = grDevices::adjustcolor(bg, 0.85), border = NA)
      graphics::text(mx, my, lb, cex = ec, col = s$label_color, family = fam)
    }
  }

  # ── node labels ──
  lbls <- nd$label
  if (s$label_wrap > 0) lbls <- vapply(lbls, function(l) paste(strwrap(l, s$label_wrap), collapse = "\n"), character(1))
  gap <- s$label_dist / 300
  for (i in seq_len(p)) {
    cex_i <- lab_cex
    if (identical(s$label_pos, "center")) {
      if (isTRUE(s$label_fit)) {
        avail <- 2 * .net_half_width(nd$shape[i], r[i]) * 0.86
        sw <- graphics::strwidth(lbls[i], cex = 1, family = fam, font = font)
        if (sw > 0) cex_i <- min(lab_cex, avail / sw)
      }
      graphics::text(nd$x[i], nd$y[i], lbls[i], cex = cex_i, col = s$label_color, family = fam, font = font)
    } else {
      hw <- .net_half_width(nd$shape[i], r[i])
      switch(s$label_pos,
        below = graphics::text(nd$x[i], nd$y[i] - r[i] * 1.1 - gap, lbls[i], adj = c(0.5, 1), cex = cex_i,
                               col = s$label_color, family = fam, font = font),
        above = graphics::text(nd$x[i], nd$y[i] + r[i] * 1.1 + gap, lbls[i], adj = c(0.5, 0), cex = cex_i,
                               col = s$label_color, family = fam, font = font),
        right = graphics::text(nd$x[i] + hw + gap, nd$y[i], lbls[i], adj = c(0, 0.5), cex = cex_i,
                               col = s$label_color, family = fam, font = font),
        left  = graphics::text(nd$x[i] - hw - gap, nd$y[i], lbls[i], adj = c(1, 0.5), cex = cex_i,
                               col = s$label_color, family = fam, font = font),
        graphics::text(nd$x[i], nd$y[i], lbls[i], cex = cex_i, col = s$label_color, family = fam, font = font))
    }
  }

  # ── legend ──
  if (!is.null(leg) && nrow(leg) > 0) {
    pch <- c(circle = 21, square = 22, diamond = 23, triangle = 24, hexagon = 21, ellipse = 21)[leg$shape]
    lc <- (s$label_size / 12) * 0.85 * k
    if (identical(s$legend_pos, "bottom")) {
      graphics::legend(x = (usr[1] + usr[2]) / 2, y = usr[3] + 0.02 * (usr[4] - usr[3]) + leg_h_in / ipu * 0.9,
                       legend = leg$label, pch = pch, pt.bg = leg$fill, col = s$node_border, pt.cex = 1.6 * k,
                       cex = lc, ncol = min(nrow(leg), 4), bty = "n", xjust = 0.5, yjust = 0,
                       text.col = s$label_color)
    } else {
      graphics::legend(x = x0 + (pin[1] - leg_w_in) / ipu + 0.03, y = (usr[3] + usr[4]) / 2,
                       legend = leg$label, pch = pch, pt.bg = leg$fill, col = s$node_border, pt.cex = 1.6 * k,
                       cex = lc, bty = "n", xjust = 0, yjust = 0.5, text.col = s$label_color)
    }
  }
  if (isTRUE(s$show_edge_legend) && !prep$directed) {
    ec <- resolve_edge_colors(s$palette, s$pos_color, s$neg_color)
    graphics::legend("topleft", legend = c("Positive edge", "Negative edge"),
                     col = c(ec$pos, ec$neg), lwd = lw(3), lty = c(1, if (s$neg_dashed) 2 else 1),
                     bty = "n", cex = 0.8 * k, text.col = s$label_color)
  }

  if (!is.null(title)) {
    graphics::mtext(title, side = 3, line = 0.2, font = 2, cex = 1.15 * k, col = s$label_color, family = fam)
  }
  invisible(prep)
}

# ── Interactive (visNetwork) data from the same prepared object ──────────────
NET_VIS_SCALE <- 300   # layout unit -> canvas px; node size px == slider value

#' Node/edge data frames for visNetwork, built from net_prepare()'s output so
#' the interactive view and the static figure cannot disagree.
net_vis_data <- function(prep) {
  s <- prep$spec; nd <- prep$nodes; ed <- prep$edges
  p <- nrow(nd)
  inside <- identical(s$label_pos, "center")
  vis_shape <- function(sh) {
    if (inside) switch(sh, circle = "circle", square = "box", ellipse = "ellipse", "ellipse")
    else switch(sh, circle = "dot", square = "square", diamond = "diamond",
                triangle = "triangle", hexagon = "hexagon", ellipse = "dot", "dot")
  }
  nodes <- data.frame(
    id = seq_len(p), label = nd$label,
    title = nd$label, shape = vapply(nd$shape, vis_shape, character(1)),
    size = nd$size, x = nd$x * NET_VIS_SCALE, y = -nd$y * NET_VIS_SCALE,
    color.background = grDevices::adjustcolor(nd$fill, alpha.f = s$node_alpha),
    color.border = nd$border, color.highlight.background = nd$fill, color.highlight.border = nd$border,
    borderWidth = pmax(0.5, nd$border_w), borderWidthSelected = nd$border_w + 1.5,
    font.size = s$label_size, font.color = s$label_color,
    stringsAsFactors = FALSE
  )
  if (inside) {
    d <- 2 * nd$size
    wmult <- ifelse(nd$shape == "ellipse", 1.5, 1)
    nodes$widthConstraint <- d * wmult
    nodes$heightConstraint <- d
    nodes$font.size <- pmin(s$label_size, pmax(5, d * wmult / (nchar(nd$label) * 0.62 + 0.5)))
  }

  edges <- data.frame(from = integer(0), to = integer(0))
  if (nrow(ed) > 0) {
    edges <- data.frame(
      from = ed$from, to = ed$to, width = pmax(0.3, ed$width),
      title = paste0(nd$label[ed$from], if (prep$directed) " → " else " — ", nd$label[ed$to],
                     ": ", ed$label),
      label = if (isTRUE(s$show_edge_labels)) as.character(ed$label) else NA_character_,
      dashes = ed$lty == 2L,
      arrows = ifelse(ed$directed & s$arrow_type != "none", "to", ""),
      stringsAsFactors = FALSE
    )
    edges$color <- lapply(seq_len(nrow(ed)), function(i)
      list(color = ed$color[i], highlight = ed$color[i], opacity = s$edge_opacity))
    if (all(is.na(edges$label))) edges$label <- NULL
  }
  list(nodes = nodes, edges = edges)
}

# ── One call: spec + data -> drawn figure (used by report/tests/downloads) ───
#' Draw a network figure end to end on the current device.
#'
#' @param wm Weight matrix (undirected) — or NULL when `edges` is given.
#' @param nodes Display labels.
#' @param layout Cached p x 2 positions; computed (and returned) when NULL.
#' @param settings Raw spec list (or an already-complete net_spec()).
draw_network_plot <- function(wm = NULL, nodes = NULL, layout = NULL, settings = list(),
                              community_membership = NULL, community_labels = NULL,
                              community_colors = NULL, var_manifest = NULL, group_defs = NULL,
                              centrality_df = NULL, r2_values = NULL, raw_names = NULL,
                              edges = NULL, directed = FALSE, title = NULL, edge_ref = NULL,
                              kind = "network") {
  spec <- net_spec(settings, kind = kind)
  if (is.null(nodes)) nodes <- colnames(wm)
  nodes <- as.character(unname(nodes))
  gi <- net_group_info(spec, nodes, raw_names, community_membership, community_labels,
                       community_colors, var_manifest, group_defs)
  if (is.null(layout)) {
    layout <- compute_net_layout(wm, spec$layout_algo, spec$layout_seed, groups = gi$groups,
                                 directed = directed)
  }
  if (is.null(edges)) edges <- net_edges_from_matrix(wm, directed = directed)
  size_values <- if (!identical(spec$node_size_by, "none"))
    net_node_metric(spec$node_size_by, nodes, wm, centrality_df, r2_values, raw_names) else NULL
  prep <- net_prepare(nodes, layout, edges, spec, groups = gi$groups, group_colors = gi$colors,
                      size_values = size_values, edge_ref = edge_ref, directed = directed, title = title)
  net_render(prep)
  invisible(prep)
}

#' The interactive visNetwork widget for a prepared network.
#'
#' @param drag_input Full (namespaced) Shiny input id that receives
#'   `network.getPositions()` after every drag, or NULL for a static widget
#'   (e.g. the standalone HTML export).
net_build_vis <- function(prep, drag_input = NULL) {
  vd <- net_vis_data(prep)
  s  <- prep$spec
  w <- visNetwork::visNetwork(vd$nodes, vd$edges) |>
    visNetwork::visOptions(highlightNearest = list(enabled = TRUE, degree = 1, hover = FALSE),
                           nodesIdSelection = FALSE) |>
    visNetwork::visPhysics(enabled = FALSE) |>
    visNetwork::visEdges(smooth = list(enabled = abs(s$edge_curve) > 1e-6,
                                       type = if (s$edge_curve >= 0) "curvedCW" else "curvedCCW",
                                       roundness = min(1, abs(s$edge_curve)))) |>
    visNetwork::visInteraction(dragNodes = TRUE, dragView = TRUE, zoomView = TRUE, hover = TRUE,
                               tooltipDelay = 80, navigationButtons = FALSE) |>
    visNetwork::visLayout(randomSeed = as.integer(s$layout_seed)) |>
    visNetwork::visExport(type = "png", name = "network", label = "Save view as PNG")
  if (!is.null(drag_input)) {
    w <- visNetwork::visEvents(w, dragEnd = sprintf(
      "function(params) { if (params.nodes && params.nodes.length) { Shiny.setInputValue('%s', this.getPositions(), {priority: 'event'}); } }",
      drag_input))
  }
  bgc <- if (isTRUE(s$bg_transparent)) "transparent" else s$bg_color
  htmlwidgets::onRender(w, sprintf("function(el, x) { el.style.background = '%s'; }", bgc))
}

#' Draw one network matrix as a panel on the current figure region (use inside
#' par(mfrow = ...) for side-by-side comparisons).
#'
#' @param membership Optional integer community membership (aligned to wm) for
#'   `node_color_by = "community"`; `node_fill` overrides colours per node.
draw_network_panel <- function(wm, labels, spec, layout = NULL, title = NULL, edge_ref = NULL,
                               node_fill = NULL, membership = NULL, community_labels = NULL,
                               community_colors = NULL, directed = FALSE, groups = NULL,
                               group_colors = NULL, size_values = NULL, kind = "network") {
  s <- net_spec(spec, kind)
  wm <- as.matrix(wm)
  labels <- as.character(unname(labels))
  if (length(labels) != nrow(wm)) labels <- colnames(wm) %||% paste0("V", seq_len(nrow(wm)))
  if (is.null(layout)) {
    layout <- compute_net_layout(wm, s$layout_algo, s$layout_seed, groups = groups, directed = directed)
  } else {
    layout <- net_normalize_layout(layout)
  }
  if (is.null(groups) && !is.null(membership) && identical(s$node_color_by, "community")) {
    gi <- net_group_info(s, labels, community_membership = membership, community_labels = community_labels,
                         community_colors = community_colors)
    groups <- gi$groups; group_colors <- gi$colors
  }
  prep <- net_prepare(labels, layout, net_edges_from_matrix(wm, directed = directed), s,
                      groups = groups, group_colors = group_colors, size_values = size_values,
                      edge_ref = edge_ref, directed = directed, title = title, node_fill = node_fill)
  net_render(prep)
  invisible(prep)
}
