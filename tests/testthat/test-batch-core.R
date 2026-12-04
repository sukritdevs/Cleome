# Coverage gap closed: compute_batch_centrality(), batch_centrality_table(),
# batch_qgraph_args(), and draw_batch_network() (R/helpers_batch_core.R) had
# zero direct test coverage (only the NCT-adjacent build_pairwise_nct_summary()
# in mod_comparison.R was tested — a different function).

make_wm <- function(p = 5, seed = 1) {
  set.seed(seed)
  m <- matrix(runif(p * p, -1, 1), p, p)
  m[lower.tri(m)] <- t(m)[lower.tri(m)]
  diag(m) <- 0
  dimnames(m) <- list(paste0("N", seq_len(p)), paste0("N", seq_len(p)))
  m
}

test_that("compute_batch_centrality() returns one row per node with Strength/EI/Betweenness/Closeness columns", {
  wm <- make_wm()
  df <- compute_batch_centrality(wm, colnames(wm))
  expect_equal(nrow(df), 5)
  expect_true(all(c("Node", "Strength", "ExpectedInfluence", "Betweenness", "Closeness", "ExpectedInfluence2step") %in% colnames(df)))
  expect_equal(df$Node, colnames(wm))
})

test_that("compute_batch_centrality() computes ExpectedInfluence2step as wm %*% ExpectedInfluence", {
  wm <- make_wm()
  df <- compute_batch_centrality(wm, colnames(wm))
  expected_ei2 <- as.numeric(wm %*% matrix(df$ExpectedInfluence, ncol = 1))
  expect_equal(df$ExpectedInfluence2step, expected_ei2, tolerance = 1e-8)
})

test_that("batch_centrality_table() builds a variables-by-presets matrix, aligning by raw variable name", {
  wm1 <- make_wm(seed = 1); wm2 <- make_wm(seed = 2)
  results <- list(
    presetA = list(weight_matrix = wm1, node_names = setNames(colnames(wm1), colnames(wm1))),
    presetB = list(weight_matrix = wm2, node_names = setNames(colnames(wm2), colnames(wm2)))
  )
  out <- batch_centrality_table(results, measure = "Strength", scale = "raw")
  expect_equal(colnames(out), c("Variable", "presetA", "presetB"))
  expect_equal(nrow(out), 5)
  expect_true(all(!is.na(out$presetA)))
})

test_that("batch_centrality_table() z-scales within each preset's column when scale = 'z'", {
  wm1 <- make_wm(seed = 1)
  results <- list(presetA = list(weight_matrix = wm1, node_names = setNames(colnames(wm1), colnames(wm1))))
  out <- batch_centrality_table(results, measure = "Strength", scale = "z")
  # The table rounds to 3 decimals (round(mat, 3)) before this assertion, so
  # mean/sd of the rounded values land close to but not exactly 0/1.
  expect_equal(mean(out$presetA), 0, tolerance = 1e-2)
  expect_equal(sd(out$presetA), 1, tolerance = 1e-2)
})

test_that("batch_centrality_table() leaves a variable NA for a preset that doesn't include it", {
  wm1 <- make_wm(p = 5, seed = 1)
  wm2 <- wm1[1:3, 1:3]  # a preset with only 3 of the 5 variables
  results <- list(
    presetA = list(weight_matrix = wm1, node_names = setNames(colnames(wm1), colnames(wm1))),
    presetB = list(weight_matrix = wm2, node_names = setNames(colnames(wm2), colnames(wm2)))
  )
  out <- batch_centrality_table(results, measure = "Strength", scale = "raw")
  missing_vars <- setdiff(colnames(wm1), colnames(wm2))
  expect_true(all(is.na(out$presetB[out$Variable %in% missing_vars])))
})

test_that("batch_qgraph_args() applies defaults and lets settings override them, converting colors via adjustcolor", {
  args_default <- batch_qgraph_args()
  expect_equal(args_default$vsize, 8)
  expect_equal(args_default$esize, 8)
  expect_false(args_default$edge.labels)

  args_custom <- batch_qgraph_args(list(vsize = 12, edge_labels = TRUE, node_col = NULL))
  expect_equal(args_custom$vsize, 12)
  expect_true(args_custom$edge.labels)
  expect_equal(args_custom$color, "#ffffff")  # NULL setting falls back to the default, not NULL
})

test_that("draw_batch_network() renders without error for a small weight matrix", {
  wm <- make_wm()
  pdf(nullfile())
  on.exit(dev.off(), add = TRUE)
  g <- draw_batch_network(wm, colnames(wm), title = "Test preset")
  expect_s3_class(g, "cleome_net")
  expect_equal(nrow(g$nodes), nrow(wm))
})

test_that("batch_net_spec() carries the batch page's own plot settings into the shared figure spec", {
  s <- batch_net_spec(list(vsize = 14, esize = 5, minimum = 0.1, alpha = 0.5, pos_col = "#111111"))
  expect_equal(s$edge_max_width, 5)
  expect_equal(s$edge_threshold, 0.1)
  expect_equal(s$edge_opacity, 0.5)
  expect_equal(s$pos_color, "#111111")
  expect_equal(s$node_size, 14 / 0.28)
})
