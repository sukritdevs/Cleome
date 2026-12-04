test_that("slugify() converts underscores to spaces and strips illegal characters", {
  expect_equal(slugify("Weight_Matrix"), "Weight Matrix")
  expect_equal(slugify("Network Comparison - Group 1 vs Group 2"), "Network Comparison - Group 1 vs Group 2")
  expect_equal(slugify('bad<>:"/\\|?*chars'), "badchars")
  expect_equal(slugify(""), "Untitled")
  expect_equal(slugify(NULL), "Untitled")
})

test_that("slugify() is idempotent", {
  once <- slugify("Bridge_Centrality Group A_vs_Group B")
  twice <- slugify(once)
  expect_equal(once, twice)
})

test_that("fig_filename()/table_filename()/plain_filename() produce the documented format", {
  rv <- list(weight_matrix = matrix(1, 2, 2))

  fn <- fig_filename(rv, "network", "Estimated Network", "png")
  expect_match(fn, "^Figure 1 - Estimated Network \\(\\d{4}-\\d{2}-\\d{2}\\)\\.png$")

  fn2 <- table_filename(rv, "weight_matrix", "Weight Matrix", "csv")
  expect_match(fn2, "^Table 1 - Weight Matrix \\(\\d{4}-\\d{2}-\\d{2}\\)\\.csv$")

  fn3 <- plain_filename("Decision Log", "csv")
  expect_match(fn3, "^Decision Log \\(\\d{4}-\\d{2}-\\d{2}\\)\\.csv$")
})

test_that("fig_filename() omits the number prefix when the key isn't available yet", {
  rv <- list()  # nothing computed
  fn <- fig_filename(rv, "network", "Estimated Network", "png")
  expect_false(grepl("^Figure", fn))
  expect_match(fn, "^Estimated Network \\(\\d{4}-\\d{2}-\\d{2}\\)\\.png$")
})

test_that("fig_number_for_key() is gap-free among currently available figures", {
  # Only "network" and "predictability" are available (positions 1 and 7 in
  # FIGURE_KEYS) - numbering among available figures should still be 1, 2.
  rv <- list(
    weight_matrix = matrix(1, 2, 2),     # makes "network" available
    r2_values     = c(a = 0.5, b = 0.6)  # makes "predictability" available
  )
  expect_equal(fig_number_for_key(rv, "network"), 1)
  expect_equal(fig_number_for_key(rv, "predictability"), 2)
  expect_true(is.na(fig_number_for_key(rv, "centrality")))
})

test_that("dag vs. dag_bic/dag_direction are mutually exclusive by construction", {
  rv_boot <- list(dag_adjacency = matrix(0, 2, 2), dag_hc_bootstrap = TRUE)
  expect_true(FIGURE_AVAILABLE$dag_bic(rv_boot))
  expect_true(FIGURE_AVAILABLE$dag_direction(rv_boot))
  expect_false(FIGURE_AVAILABLE$dag(rv_boot))

  rv_single <- list(dag_adjacency = matrix(0, 2, 2), dag_hc_bootstrap = FALSE)
  expect_true(FIGURE_AVAILABLE$dag(rv_single))
  expect_false(FIGURE_AVAILABLE$dag_bic(rv_single))
  expect_false(FIGURE_AVAILABLE$dag_direction(rv_single))
})

test_that("table_number_for_key() uses TABLE_KEYS, independently of FIGURE_KEYS numbering", {
  rv <- list(weight_matrix = matrix(1, 2, 2), community_membership = c(a = 1, b = 2))
  expect_equal(table_number_for_key(rv, "weight_matrix"), 1)
  expect_equal(table_number_for_key(rv, "communities"), 2)
  expect_true(is.na(table_number_for_key(rv, "bridge")))
})
