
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

test_that("export_dpi() defaults to 600 and accepts 1200", {
  expect_equal(export_dpi(list()), 600L)
  expect_equal(export_dpi(list(export_dpi = 1200)), 1200L)
  expect_equal(export_dpi(list(export_dpi = "garbage")), 600L)
})

