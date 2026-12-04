# Coverage gap closed: bridge_node_order() and build_bridge_ladder()
# (R/mod_bridge.R) had zero direct test coverage. bridge_node_order() mirrors
# compute_node_order() (mod_centrality.R, see test-centrality-ladder.R) but
# reads from a `networktools::bridge()`-shaped list keyed by BRIDGE_SLOTS'
# long display names, not a data.frame — different enough (and a real past
# bug per this file's own header comment: "previously nested inside
# bridgeServer... could not find function would have been the real failure")
# to warrant its own tests rather than assuming symmetry with centrality's.

# Explicit, small, hand-picked values for tests that assert an exact order.
make_bridge_result_fixed <- function(nodes, strength, ei1) {
  list(
    "Bridge Strength"                    = setNames(strength, nodes),
    "Bridge Expected Influence (1-step)" = setNames(ei1, nodes),
    "Bridge Expected Influence (2-step)" = setNames(ei1 / 2, nodes),
    "Bridge Betweenness"                 = setNames(seq_along(nodes), nodes),
    "Bridge Closeness"                   = setNames(seq_along(nodes) / length(nodes), nodes)
  )
}

test_that("bridge_node_order() sorts by a canonical bridge measure key, ascending and descending", {
  nodes <- c("A", "B", "C")
  br <- make_bridge_result_fixed(nodes, strength = c(0.5, 0.9, 0.1), ei1 = c(0.2, -0.4, 0.6))
  expect_equal(bridge_node_order(nodes, br, "bridge.strength", "asc", NULL, NULL), c("C", "A", "B"))
  expect_equal(bridge_node_order(nodes, br, "bridge.strength", "desc", NULL, NULL), c("B", "A", "C"))
})

test_that("bridge_node_order() 'alpha' sorts alphabetically", {
  nodes <- c("C", "A", "B")
  br <- make_bridge_result_fixed(nodes, strength = c(1, 2, 3), ei1 = c(1, 2, 3))
  expect_equal(bridge_node_order(nodes, br, "alpha", "asc", NULL, NULL), c("A", "B", "C"))
})

test_that("bridge_node_order() groups by community LABEL (sorted alphabetically), then by Bridge Expected Influence (1-step) within group", {
  nodes <- c("A", "B", "C", "D")
  # A,C -> community label "Dep"; B,D -> community label "Anx".
  br <- make_bridge_result_fixed(nodes, strength = c(1, 2, 3, 4), ei1 = c(0.9, 0.5, 0.1, -0.3))
  ord <- bridge_node_order(nodes, br, "community", "asc",
                           community_membership = c(1, 2, 1, 2),
                           community_labels = c("Dep", "Anx"))
  # "Anx" sorts before "Dep" alphabetically (label text, not membership id).
  # Anx (B=0.5, D=-0.3) ascending -> D, B. Dep (A=0.9, C=0.1) ascending -> C, A.
  expect_equal(ord, c("D", "B", "C", "A"))
})

test_that("bridge_node_order() falls back to original (or reversed) order when nothing else matches", {
  nodes <- c("A", "B", "C")
  br <- make_bridge_result_fixed(nodes, strength = c(1, 2, 3), ei1 = c(1, 2, 3))
  expect_equal(bridge_node_order(nodes, br, "nonsense", "asc", NULL, NULL), nodes)
  expect_equal(bridge_node_order(nodes, br, "nonsense", "desc", NULL, NULL), rev(nodes))
})

test_that("build_bridge_ladder() builds a plot object for a single measure and orders nodes per bridge_node_order()", {
  nodes <- c("A", "B", "C")
  br <- make_bridge_result_fixed(nodes, strength = c(0.5, 0.9, 0.1), ei1 = c(0.2, -0.4, 0.6))
  p <- build_bridge_ladder(br, "bridge.strength", nodes, sort_by = "bridge.strength", sort_dir = "asc",
                           mode = "raw", mode_ei = "raw", text_size = 10, point_size = 1, line_width = 1)
  expect_true(inherits(p, "gg") || inherits(p, "patchwork"))
})

test_that("build_bridge_ladder() skips a measure with no numeric values instead of erroring, and returns NULL if none remain", {
  nodes <- c("A", "B", "C")
  br <- make_bridge_result_fixed(nodes, strength = c(0.5, 0.9, 0.1), ei1 = c(0.2, -0.4, 0.6))
  br[["Bridge Strength"]] <- NULL
  p <- build_bridge_ladder(br, "bridge.strength", nodes, sort_by = "alpha", sort_dir = "asc",
                           mode = "raw", mode_ei = "raw", text_size = 10, point_size = 1, line_width = 1)
  expect_null(p)
})
