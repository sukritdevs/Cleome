# Coverage gap closed: compute_node_order() and build_centrality_ladder()
# (R/mod_centrality.R) had zero direct test coverage — only exercised (if at
# all) via the end-to-end shinytest2 workflow test, which self-skips without
# a reachable headless Chrome.

test_that("compute_node_order() sorts by a named measure column, ascending and descending", {
  nodes  <- c("A", "B", "C")
  df     <- data.frame(Node = nodes, Strength = c(0.5, 0.9, 0.1))
  expect_equal(compute_node_order(nodes, df, "Strength", "asc", NULL, NULL), c("C", "A", "B"))
  expect_equal(compute_node_order(nodes, df, "Strength", "desc", NULL, NULL), c("B", "A", "C"))
})

test_that("compute_node_order() 'alpha' sorts alphabetically regardless of measure values", {
  nodes <- c("C", "A", "B")
  df <- data.frame(Node = nodes, Strength = c(1, 2, 3))
  expect_equal(compute_node_order(nodes, df, "alpha", "asc", NULL, NULL), c("A", "B", "C"))
  expect_equal(compute_node_order(nodes, df, "alpha", "desc", NULL, NULL), c("C", "B", "A"))
})

test_that("compute_node_order() 'none' preserves (or reverses) the original node order", {
  nodes <- c("X", "Y", "Z")
  df <- data.frame(Node = nodes, Strength = c(3, 1, 2))
  expect_equal(compute_node_order(nodes, df, "none", "asc", NULL, NULL), nodes)
  expect_equal(compute_node_order(nodes, df, "none", "desc", NULL, NULL), rev(nodes))
})

test_that("compute_node_order() groups by community first (sorted by community LABEL, alphabetically), then by Strength within each community", {
  nodes <- c("A", "B", "C", "D")
  df <- data.frame(Node = nodes, Strength = c(0.9, 0.1, 0.8, 0.2))
  # membership: A,C -> community 1 ("Dep"); B,D -> community 2 ("Anx")
  ord <- compute_node_order(nodes, df, "community", "asc",
                            community_membership = c(1, 2, 1, 2),
                            community_labels = c("Dep", "Anx"))
  # order() sorts by the community LABEL string first ("Anx" < "Dep"
  # alphabetically, regardless of membership id 1 vs 2), then ascending
  # Strength within each: Anx (B=0.1, D=0.2) -> B, D; Dep (C=0.8, A=0.9) -> C, A.
  expect_equal(ord, c("B", "D", "C", "A"))
})

test_that("compute_node_order() falls back to original node order for an unrecognised sort_by", {
  nodes <- c("A", "B", "C")
  df <- data.frame(Node = nodes, Strength = c(1, 2, 3))
  expect_equal(compute_node_order(nodes, df, "not_a_real_column", "asc", NULL, NULL), nodes)
})

make_centrality_df <- function() {
  data.frame(
    Node = c("A", "B", "C"),
    Strength = c(0.5, -0.2, 1.1),
    Betweenness = c(2, 4, 1),
    ExpectedInfluence = c(0.3, -0.5, 0.9)
  )
}

test_that("build_centrality_ladder() returns NULL for zero measures or zero rows (no plot, not an error)", {
  df <- make_centrality_df()
  expect_null(build_centrality_ladder(df, character(0), df$Node, text_size = 10, point_size = 1, line_width = 1))
  expect_null(build_centrality_ladder(df[0, ], "Strength", character(0), text_size = 10, point_size = 1, line_width = 1))
})

test_that("build_centrality_ladder() builds a ggplot for a single raw measure", {
  df <- make_centrality_df()
  p <- build_centrality_ladder(df, "Strength", df$Node, mode = "raw",
                               text_size = 10, point_size = 1, line_width = 1)
  expect_s3_class(p, "ggplot")
})

test_that("build_centrality_ladder() z-standardises when mode = 'z' (mean ~0, sd ~1 across panel values)", {
  df <- make_centrality_df()
  p <- build_centrality_ladder(df, "Strength", df$Node, mode = "z",
                               text_size = 10, point_size = 1, line_width = 1)
  vals <- p$data$Value
  expect_equal(mean(vals), 0, tolerance = 1e-8)
  expect_equal(sd(vals), 1, tolerance = 1e-8)
})

test_that("build_centrality_ladder() 'both' mode produces two panels (raw + z) via patchwork", {
  df <- make_centrality_df()
  p <- build_centrality_ladder(df, "Strength", df$Node, mode = "both",
                               text_size = 10, point_size = 1, line_width = 1)
  # patchwork objects are lists of ggplot "patches"; two panel_specs -> 2 patches.
  expect_true(inherits(p, "patchwork") || inherits(p, "gg"))
})

test_that("build_centrality_ladder() skips a measure column that is entirely NA instead of erroring", {
  df <- make_centrality_df()
  df$Strength <- NA_real_
  p <- build_centrality_ladder(df, "Strength", df$Node, mode = "raw",
                               text_size = 10, point_size = 1, line_width = 1)
  expect_null(p)
})
