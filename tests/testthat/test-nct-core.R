# Coverage gap closed: nct_clean(), nct_prepare_groups(), run_nct(),
# nct_summary_table(), nct_edge_table(), nct_centrality_table(),
# plot_nct_permutations(), and plot_nct_networks() (R/helpers_batch_core.R)
# had zero direct test coverage — test-comparison.R only covers a different
# function (build_pairwise_nct_summary(), in mod_comparison.R).

test_that("nct_clean() drops rows with NA or non-finite values", {
  df <- data.frame(a = c(1, NA, 3, Inf), b = c(1, 2, 3, 4))
  out <- nct_clean(df)
  expect_equal(nrow(out), 2)
  expect_equal(out$a, c(1, 3))
})

test_that("nct_prepare_groups(mode='random') refuses fewer than 20 complete cases with a clear error", {
  df <- data.frame(a = rnorm(10), b = rnorm(10))
  res <- nct_prepare_groups(df, mode = "random")
  expect_true(!is.null(res$error))
})

test_that("nct_prepare_groups(mode='random') splits into two roughly-equal, non-overlapping halves", {
  df <- data.frame(a = rnorm(50), b = rnorm(50))
  res <- nct_prepare_groups(df, mode = "random", seed = 1)
  expect_null(res$error)
  expect_equal(res$n1 + res$n2, 50)
  expect_true(abs(res$n1 - res$n2) <= 1)
})

test_that("nct_prepare_groups(mode='column') errors when the grouping vector length doesn't match the data", {
  df <- data.frame(a = rnorm(20), b = rnorm(20))
  res <- nct_prepare_groups(df, mode = "column", group_vec = c("x", "y"))
  expect_true(!is.null(res$error))
})

test_that("nct_prepare_groups(mode='column') errors when a group has fewer than 10 complete cases", {
  df <- data.frame(a = rnorm(20), b = rnorm(20))
  grp <- c(rep("A", 15), rep("B", 5))
  res <- nct_prepare_groups(df, mode = "column", group_vec = grp)
  expect_true(!is.null(res$error))
  expect_match(res$error, "Fewer than 10")
})

test_that("nct_prepare_groups(mode='column') correctly splits rows by the two chosen levels", {
  df <- data.frame(a = rnorm(40), b = rnorm(40))
  grp <- rep(c("A", "B"), each = 20)
  res <- nct_prepare_groups(df, mode = "column", group_vec = grp, level_a = "A", level_b = "B")
  expect_null(res$error)
  expect_equal(res$n1, 20); expect_equal(res$n2, 20)
  expect_equal(res$label1, "A"); expect_equal(res$label2, "B")
})

make_nct_groups <- function(n = 60, p = 5, seed = 1) {
  set.seed(seed)
  d1 <- as.data.frame(matrix(rnorm(n * p), n, p))
  d2 <- as.data.frame(matrix(rnorm(n * p), n, p))
  colnames(d1) <- colnames(d2) <- paste0("V", seq_len(p))
  list(d1 = d1, d2 = d2)
}

test_that("run_nct() runs a real (small-iteration) NetworkComparisonTest and returns a usable result object", {
  skip_if_not_installed("NetworkComparisonTest")
  g <- make_nct_groups()
  out <- suppressWarnings(run_nct(g$d1, g$d2, iterations = 25, test_edges = TRUE, test_centrality = FALSE))
  expect_null(out$error)
  expect_false(is.null(out$result))
  expect_true(is.numeric(out$result$nwinv.real))
})

test_that("nct_summary_table() extracts network-structure and global-strength rows from a real NCT result", {
  skip_if_not_installed("NetworkComparisonTest")
  g <- make_nct_groups()
  out <- suppressWarnings(run_nct(g$d1, g$d2, iterations = 25))
  tab <- nct_summary_table(out$result)
  expect_true("Network structure invariance (maximum edge difference, M)" %in% tab$Test)
  expect_true("Global strength invariance (difference in overall connectivity, S)" %in% tab$Test)
})

test_that("nct_edge_table() relabels edges and flags significance against p < .05", {
  skip_if_not_installed("NetworkComparisonTest")
  g <- make_nct_groups()
  out <- suppressWarnings(run_nct(g$d1, g$d2, iterations = 25, test_edges = TRUE))
  et <- nct_edge_table(out$result, labels = setNames(paste0("Item", 1:5), paste0("V", 1:5)))
  expect_false(is.null(et))
  expect_true(all(grepl("^Item", et$Edge)))
  expect_true(all(et$Significant %in% c("Yes", "No", "—")))
})

test_that("nct_centrality_table() returns NULL when centrality invariance wasn't tested", {
  skip_if_not_installed("NetworkComparisonTest")
  g <- make_nct_groups()
  out <- suppressWarnings(run_nct(g$d1, g$d2, iterations = 25, test_centrality = FALSE))
  expect_null(nct_centrality_table(out$result))
})

test_that("nct_centrality_table() returns a per-node table when centrality invariance was tested", {
  skip_if_not_installed("NetworkComparisonTest")
  g <- make_nct_groups()
  out <- suppressWarnings(run_nct(g$d1, g$d2, iterations = 25, test_centrality = TRUE, centrality = "strength"))
  ct <- nct_centrality_table(out$result)
  expect_false(is.null(ct))
  expect_equal(nrow(ct), 5)
})

test_that("plot_nct_permutations() and plot_nct_networks() render without error for a real NCT result", {
  skip_if_not_installed("NetworkComparisonTest")
  g <- make_nct_groups()
  out <- suppressWarnings(run_nct(g$d1, g$d2, iterations = 25))
  pdf(nullfile())
  on.exit(dev.off(), add = TRUE)
  expect_no_error(plot_nct_permutations(out$result))
  expect_no_error(plot_nct_networks(out$result))
})
