# The shared network-figure core (R/helpers_network_figure.R) is the single
# description + renderer behind the interactive view, the preview, every
# download and the report figure. A bug here silently produces a wrong picture
# in all of those places at once, so each guarantee is pinned here.

make_wm <- function(p = 5, seed = 1) {
  set.seed(seed)
  m <- matrix(runif(p * p, -1, 1), p, p)
  m[lower.tri(m)] <- t(m)[lower.tri(m)]
  diag(m) <- 0
  dimnames(m) <- list(paste0("N", seq_len(p)), paste0("N", seq_len(p)))
  m
}

with_null_dev <- function(code) {
  grDevices::pdf(nullfile(), width = 8, height = 7)
  on.exit(grDevices::dev.off(), add = TRUE)
  force(code)
}

# ── palette helpers ──────────────────────────────────────────────────────────
test_that("resolve_group_colors() returns the colorblind-safe Okabe-Ito palette on request, recycled to length n", {
  cols <- resolve_group_colors("okabe_ito", 10)
  expect_length(cols, 10)
  expect_equal(cols[1:8], unname(CB_SAFE_PALETTE))
  expect_equal(cols[9:10], unname(CB_SAFE_PALETTE)[1:2])
})

test_that("resolve_group_colors() falls back to Pastel1 for an unknown palette name instead of erroring", {
  cols <- resolve_group_colors("not_a_real_brewer_palette", 4)
  expect_length(cols, 4)
  expect_true(all(grepl("^#[0-9A-Fa-f]{6}$", cols)))
})

test_that("resolve_edge_colors() honours Okabe-Ito, the pickers, and the green/red defaults", {
  ok <- resolve_edge_colors("okabe_ito", "#123456", "#abcdef")
  expect_equal(ok$pos, unname(CB_SAFE_PALETTE["blue"]))
  expect_equal(ok$neg, unname(CB_SAFE_PALETTE["orange"]))
  own <- resolve_edge_colors("Set1", "#123456", "#abcdef")
  expect_equal(own$pos, "#123456"); expect_equal(own$neg, "#abcdef")
  dflt <- resolve_edge_colors("Set1", NULL, NULL)
  expect_equal(dflt$pos, "#2ecc71"); expect_equal(dflt$neg, "#e74c3c")
})

# ── spec ─────────────────────────────────────────────────────────────────────
test_that("net_spec() fills a sparse list from defaults and never partial-matches ('node_color' vs 'node_color_by')", {
  s <- net_spec(list(node_color_by = "community"))
  expect_equal(s$node_color_by, "community")
  expect_equal(s$node_color, NET_SPEC_DEFAULTS$node_color)   # not "community"
})

test_that("net_spec() does NOT clamp values outside the slider ranges (no arbitrary limits)", {
  s <- net_spec(list(node_size = 500, edge_max_width = 150, label_size = 90, edge_threshold = 2, fig_width = 40))
  expect_equal(s$node_size, 500)
  expect_equal(s$edge_max_width, 150)
  expect_equal(s$label_size, 90)
  expect_equal(s$edge_threshold, 2)
  expect_equal(s$fig_width, 40)
})

test_that("net_spec() rejects only impossible values and maps legacy saved keys", {
  expect_equal(net_spec(list(edge_opacity = 7))$edge_opacity, 1)
  expect_equal(net_spec(list(node_size = NA))$node_size, NET_SPEC_DEFAULTS$node_size)
  legacy <- net_spec(list(node_size = 30, node_scale = 2, vertex_label_cex = 1, edge_curved = 0.3,
                          node_fill = "#112233"), "dag")
  expect_equal(legacy$node_size_max, 90)
  expect_equal(legacy$label_size, 14)
  expect_equal(legacy$edge_curve, 0.3)
  expect_equal(legacy$node_color, "#112233")
})

test_that("high-contrast mode only changes the resolved spec, not the user's own settings", {
  s <- net_spec(list(high_contrast = TRUE, node_border = "#abcdef"))
  r <- net_resolve_spec(s)
  expect_equal(r$node_border, "#000000")
  expect_equal(s$node_border, "#abcdef")
})

# ── layout ───────────────────────────────────────────────────────────────────
test_that("compute_net_layout() returns a p x 2 matrix for every algorithm, and is deterministic for a seed", {
  wm <- make_wm(8)
  for (a in c("spring", "fr", "kk", "mds", "circle", "circle_grouped", "grid", "random", "manual")) {
    l1 <- compute_net_layout(wm, a, seed = 7, groups = rep(1:2, 4))
    l2 <- compute_net_layout(wm, a, seed = 7, groups = rep(1:2, 4))
    expect_equal(dim(l1), c(8L, 2L), info = a)
    expect_true(all(is.finite(l1)), info = a)
    expect_equal(l1, l2, info = a)
  }
})

test_that("compute_net_layout() keeps hand-placed (manual) positions exactly as given", {
  wm <- make_wm(4)
  man <- cbind(c(0.1, 5, -3, 2), c(1, 2, 3, 4))
  expect_equal(compute_net_layout(wm, "manual", manual = man), man)
})

test_that("a layout is cached by a signature that ignores styling-only changes", {
  wm <- make_wm(6)
  a <- net_layout_cached(NULL, wm, "spring", 42, nodes = colnames(wm))
  b <- net_layout_cached(a$store, wm, "spring", 42, nodes = colnames(wm))
  expect_identical(a$store$sig, b$store$sig)
  expect_equal(a$positions, b$positions)
  c2 <- net_layout_cached(a$store, wm, "circle", 42, nodes = colnames(wm))
  expect_false(identical(a$store$sig, c2$store$sig))
})

# ── prepare / render ─────────────────────────────────────────────────────────
test_that("net_prepare() thresholds edges without moving nodes", {
  wm <- make_wm(); wm[1, 2] <- wm[2, 1] <- 0.05
  lay <- compute_net_layout(wm, "circle")
  e <- net_edges_from_matrix(wm)
  p0 <- net_prepare(colnames(wm), lay, e, net_spec(list(edge_threshold = 0)))
  p1 <- net_prepare(colnames(wm), lay, e, net_spec(list(edge_threshold = 0.1)))
  expect_lt(nrow(p1$edges), nrow(p0$edges))
  expect_equal(p0$nodes$x, p1$nodes$x)
  expect_false(any(p1$edges$from == 1 & p1$edges$to == 2))
})

test_that("net_prepare() sizes nodes by a metric between node_size and node_size_max", {
  wm <- make_wm(); lay <- compute_net_layout(wm, "circle")
  sv <- net_node_metric("strength", colnames(wm), wm)
  pr <- net_prepare(colnames(wm), lay, net_edges_from_matrix(wm),
                    net_spec(list(node_size = 10, node_size_max = 50, node_size_by = "strength")), size_values = sv)
  expect_equal(range(pr$nodes$size), c(10, 50))
})

test_that("net_prepare() applies opacity, min/max width and dashed negatives", {
  wm <- make_wm()
  pr <- net_prepare(colnames(wm), compute_net_layout(wm, "circle"), net_edges_from_matrix(wm),
                    net_spec(list(edge_min_width = 2, edge_max_width = 9, neg_dashed = TRUE)))
  expect_gte(min(pr$edges$width), 2)
  expect_lte(max(pr$edges$width), 9)
  expect_true(all(pr$edges$lty[pr$edges$type == "neg"] == 2L))
})

test_that("draw_network_plot() renders for uniform, community and variable-group colouring", {
  wm <- make_wm()
  with_null_dev({
    expect_no_error(draw_network_plot(wm, colnames(wm), settings = list(node_color_by = "uniform")))
    expect_no_error(draw_network_plot(
      wm, colnames(wm), community_membership = c(1, 1, 2, 2, 2), community_labels = c("A", "B"),
      settings = list(node_color_by = "community", palette = "Set1")))
    pr <- draw_network_plot(
      wm, colnames(wm),
      var_manifest = list(N1 = list(group = "Dep"), N2 = list(group = "Dep"), N3 = list(group = "Anx"),
                          N4 = list(group = ""), N5 = list(group = NULL)),
      group_defs = list(list(name = "Dep", color = "#111111"), list(name = "Anx", color = "#222222")),
      settings = list(node_color_by = "group"))
    expect_equal(tail(pr$legend$label, 1), "Ungrouped")
    expect_equal(pr$nodes$fill[1], "#111111")
  })
})

test_that("the same spec drawn on different canvas sizes gives the same prepared figure", {
  wm <- make_wm(); lay <- compute_net_layout(wm, "spring")
  s <- net_spec(list(node_color_by = "uniform"))
  a <- net_prepare(colnames(wm), lay, net_edges_from_matrix(wm), s)
  grDevices::pdf(nullfile(), width = 5, height = 5); net_render(a); grDevices::dev.off()
  grDevices::pdf(nullfile(), width = 14, height = 9); net_render(a); grDevices::dev.off()
  expect_equal(a$nodes$x, lay[, 1])
})

test_that("directed edges and unoriented edges render with arrowheads on the right ones", {
  adj <- matrix(0, 4, 4, dimnames = list(LETTERS[1:4], LETTERS[1:4]))
  adj["A", "B"] <- adj["B", "C"] <- 1
  adj["C", "D"] <- adj["D", "C"] <- 1
  e <- net_edges_from_adjacency(adj)
  expect_equal(e$directed, c(TRUE, TRUE, FALSE))
  lay <- compute_net_layout(adj, "sugiyama", directed = TRUE)
  # roots end up above the things they point to
  expect_gt(lay[1, 2], lay[2, 2])
  with_null_dev(expect_no_error(draw_network_plot(NULL, LETTERS[1:4], layout = lay, edges = e,
                                                  directed = TRUE, kind = "dag")))
})

test_that("a missing per-edge metric keeps the edge (drawn at the weakest width) instead of dropping it", {
  adj <- matrix(0, 3, 3, dimnames = list(LETTERS[1:3], LETTERS[1:3]))
  adj["A", "B"] <- 1; adj["B", "C"] <- adj["C", "B"] <- 1
  e <- net_edges_from_adjacency(adj, metric = c(5, NA))
  pr <- net_prepare(LETTERS[1:3], compute_net_layout(adj, "circle", directed = TRUE), e,
                    net_spec(list(), "dag"), directed = TRUE)
  expect_equal(nrow(pr$edges), 2)
})

# ── interactive data comes from the same prepared object ────────────────────
test_that("net_vis_data() reproduces the prepared positions, sizes and colours", {
  wm <- make_wm()
  pr <- net_prepare(colnames(wm), compute_net_layout(wm, "spring"), net_edges_from_matrix(wm),
                    net_spec(list(node_size = 22)))
  vd <- net_vis_data(pr)
  expect_equal(vd$nodes$x, pr$nodes$x * NET_VIS_SCALE)
  expect_equal(vd$nodes$y, -pr$nodes$y * NET_VIS_SCALE)
  expect_true(all(vd$nodes$size == 22))
  expect_equal(nrow(vd$edges), nrow(pr$edges))
})

# ── export ───────────────────────────────────────────────────────────────────
test_that("save_figure() writes every format, and caps pixels so 1200 dpi cannot exhaust memory", {
  wm <- make_wm()
  for (f in c("png", "svg", "pdf", "tiff")) {
    out <- tempfile(fileext = paste0(".", f))
    save_figure(out, function() draw_network_plot(wm, colnames(wm)), width = 5, height = 4, fmt = f, dpi = 150)
    expect_true(file.exists(out) && file.size(out) > 500, info = f)
    unlink(out)
  }
  expect_equal(fig_effective_dpi(10, 8, 1200), 1200L)
  expect_lt(fig_effective_dpi(30, 30, 1200), 1200L)
})

test_that("a higher dpi produces a proportionally larger PNG", {
  skip_if_not_installed("png")
  wm <- make_wm()
  dims <- function(dpi) {
    f <- tempfile(fileext = ".png"); on.exit(unlink(f))
    save_figure(f, function() draw_network_plot(wm, colnames(wm)), width = 4, height = 3, fmt = "png", dpi = dpi)
    dim(png::readPNG(f))[1:2]
  }
  expect_equal(dims(200)[1] * 2, dims(400)[1])
})

test_that("export_dpi() defaults to 600 and accepts 1200", {
  expect_equal(export_dpi(list()), 600L)
  expect_equal(export_dpi(list(export_dpi = 1200)), 1200L)
  expect_equal(export_dpi(list(export_dpi = "garbage")), 600L)
})
