# Coverage gap closed: estimate_dag_core() (R/helpers_batch_core.R) and
# extract_pc_adjacency()/extract_hc_adjacency()/build_dag_igraph()/plot_dag()/
# plot_dag_publication() (R/mod_dag.R) had zero direct test coverage — only
# build_dag_node_structure() and compare_dag_undirected_edges() (a couple of
# the ~13 top-level functions in mod_dag.R) had tests. This exercises the
# real pcalg PC-algorithm and real bnlearn hill-climbing fits (both packages
# are installed here), not just their pure post-processing.

make_dag_df <- function(n = 300, seed = 1) {
  set.seed(seed)
  x1 <- rnorm(n)
  x2 <- 0.6 * x1 + rnorm(n, sd = 0.7)
  x3 <- 0.5 * x2 + rnorm(n, sd = 0.8)
  x4 <- rnorm(n)  # independent — should end up with few/no edges to x1-x3
  data.frame(x1 = x1, x2 = x2, x3 = x3, x4 = x4)
}

test_that("estimate_dag_core() rejects fewer than 3 numeric variables with a clear error, not a crash", {
  res <- estimate_dag_core(data.frame(a = rnorm(50), b = rnorm(50)), method = "hc")
  expect_true(!is.null(res$error))
  expect_match(res$error, "3 numeric")
})

test_that("estimate_dag_core() rejects too-few complete observations relative to variable count", {
  df <- make_dag_df(n = 4)  # 4 rows, 4 variables — below the nrow >= ncol+2 floor
  res <- estimate_dag_core(df, method = "hc")
  expect_true(!is.null(res$error))
})

test_that("estimate_dag_core(method='pc') fits via pcalg and returns a valid 0/1 adjacency matrix", {
  skip_if_not_installed("pcalg")
  df <- make_dag_df()
  res <- estimate_dag_core(df, method = "pc", seed = 42, pc_alpha = 0.05)
  expect_null(res$error)
  expect_equal(res$type, "pc")
  expect_equal(dim(res$adj), c(4, 4))
  expect_true(all(res$adj %in% c(0, 1)))
  expect_equal(unname(diag(res$adj)), c(0, 0, 0, 0))
  # extract_pc_adjacency() on the raw fit must reproduce the same adjacency
  # estimate_dag_core() already returned (it's the same call internally).
  adj2 <- extract_pc_adjacency(res$fit, colnames(df))
  expect_equal(unname(res$adj), unname(adj2))
})

test_that("estimate_dag_core(method='hc', hc_mode='single') fits a single hill-climbing DAG via bnlearn", {
  skip_if_not_installed("bnlearn")
  df <- make_dag_df()
  res <- estimate_dag_core(df, method = "hc", hc_mode = "single", seed = 42)
  expect_null(res$error)
  expect_equal(res$type, "hc")
  expect_false(res$hc_bootstrap)
  expect_equal(dim(res$adj), c(4, 4))
  expect_true(all(res$adj %in% c(0, 1)))
  adj2 <- extract_hc_adjacency(res$fit, colnames(df))
  expect_equal(unname(res$adj), unname(adj2))
})

test_that("estimate_dag_core(method='hc', hc_mode='bootstrap') runs boot.strength and returns an averaged network", {
  skip_if_not_installed("bnlearn")
  df <- make_dag_df()
  # Small n_boot — this is a real (if light) bootstrap, keep the test fast.
  res <- estimate_dag_core(df, method = "hc", hc_mode = "bootstrap", n_boot = 100, seed = 42)
  expect_null(res$error)
  expect_equal(res$type, "hc_boot")
  expect_true(res$hc_bootstrap)
  expect_false(is.null(res$boot))
  expect_equal(dim(res$adj), c(4, 4))
})

test_that("estimate_dag_core() is deterministic for a given seed (same adjacency on repeat)", {
  skip_if_not_installed("bnlearn")
  df <- make_dag_df()
  res1 <- estimate_dag_core(df, method = "hc", hc_mode = "single", seed = 7)
  res2 <- estimate_dag_core(df, method = "hc", hc_mode = "single", seed = 7)
  expect_equal(res1$adj, res2$adj)
})

test_that("build_dag_edge_list() classifies directed vs undirected(ambiguous) edges and never double-counts an undirected pair", {
  adj <- matrix(0, 3, 3, dimnames = list(c("A", "B", "C"), c("A", "B", "C")))
  adj["A", "B"] <- 1; adj["B", "A"] <- 1   # undirected (ambiguous)
  adj["B", "C"] <- 1                        # directed B -> C
  el <- build_dag_edge_list(adj)
  expect_equal(nrow(el), 2)
  expect_equal(sum(el$Type == "Undirected (ambiguous)"), 1)
  expect_equal(sum(el$Type == "Directed"), 1)
  directed_row <- el[el$Type == "Directed", ]
  expect_equal(directed_row$From, "B"); expect_equal(directed_row$To, "C")
})

test_that("build_dag_edge_list() attaches BIC/direction values from arc_str/boot_strength when supplied", {
  adj <- matrix(0, 2, 2, dimnames = list(c("A", "B"), c("A", "B")))
  adj["A", "B"] <- 1
  arc_str <- data.frame(from = "A", to = "B", strength = -12.34)
  boot_strength <- data.frame(from = "A", to = "B", direction = 0.87)
  el <- build_dag_edge_list(adj, arc_str = arc_str, boot_strength = boot_strength)
  expect_equal(el$BIC, -12.34)
  expect_equal(el$`Directional Probability`, 0.87)
})

test_that("build_dag_igraph() creates one vertex per node and correctly counts directed vs undirected edges", {
  adj <- matrix(0, 3, 3, dimnames = list(c("A", "B", "C"), c("A", "B", "C")))
  adj["A", "B"] <- 1; adj["B", "A"] <- 1
  adj["B", "C"] <- 1
  g <- build_dag_igraph(adj)
  expect_equal(igraph::vcount(g), 3)
  expect_equal(igraph::ecount(g), 2)
  expect_true(igraph::is_directed(g))
})

test_that("plot_dag() and plot_dag_publication() render without error for a small real DAG fit", {
  skip_if_not_installed("bnlearn")
  df <- make_dag_df()
  res <- estimate_dag_core(df, method = "hc", hc_mode = "single", seed = 42)
  pdf(nullfile())
  on.exit(dev.off(), add = TRUE)
  expect_no_error(plot_dag(res$adj))
  expect_no_error(plot_dag_publication(res$adj))
})
