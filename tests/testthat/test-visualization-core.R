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

test_that("export_dpi() defaults to 600 and accepts 1200", {
  expect_equal(export_dpi(list()), 600L)
  expect_equal(export_dpi(list(export_dpi = 1200)), 1200L)
  expect_equal(export_dpi(list(export_dpi = "garbage")), 600L)
})

