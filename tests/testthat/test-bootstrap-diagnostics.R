# diagnose_bootstrap_failure() (mod_stability.R) and
# diagnose_group_comparison_failure() (mod_comparison.R) both return shiny
# UI (a div()), so these tests render it to a character string and check for
# the expected diagnostic text rather than comparing R objects directly.

test_that("diagnose_bootstrap_failure() falls back to a plain message when no data is available", {
  net_obj <- list(data = NULL)
  result <- diagnose_bootstrap_failure(net_obj, "some low-level bootnet error")
  html <- paste(as.character(result), collapse = "")
  expect_match(html, "Bootstrap failed")
  expect_match(html, "some low-level bootnet error", fixed = TRUE)
  expect_false(grepl("Likely cause", html))
})

test_that("diagnose_bootstrap_failure() flags a low observations-per-node ratio", {
  set.seed(1)
  df <- as.data.frame(matrix(rnorm(20 * 10), nrow = 20, ncol = 10))  # 20 obs, 10 nodes -> ratio 2
  result <- diagnose_bootstrap_failure(list(data = df), "err")
  html <- paste(as.character(result), collapse = "")
  expect_match(html, "Low observations-per-node ratio")
})

test_that("diagnose_bootstrap_failure() flags zero-variance columns", {
  set.seed(1)
  df <- as.data.frame(matrix(rnorm(200 * 5), nrow = 200, ncol = 5))
  df$V1 <- 3  # constant column
  result <- diagnose_bootstrap_failure(list(data = df), "err")
  html <- paste(as.character(result), collapse = "")
  expect_match(html, "Zero/near-zero variance")
})

test_that("diagnose_bootstrap_failure() flags near-constant (but not literally constant) columns", {
  set.seed(1)
  df <- as.data.frame(matrix(rnorm(200 * 5), nrow = 200, ncol = 5))
  df$V1 <- c(rep(1, 195), rnorm(5))  # > 95% one value, not perfectly constant
  result <- diagnose_bootstrap_failure(list(data = df), "err")
  html <- paste(as.character(result), collapse = "")
  expect_match(html, "near-constant")
})

test_that("diagnose_bootstrap_failure() reports no obvious issue for clean, adequate data", {
  set.seed(1)
  df <- as.data.frame(matrix(rnorm(500 * 5), nrow = 500, ncol = 5))
  result <- diagnose_bootstrap_failure(list(data = df), "err")
  html <- paste(as.character(result), collapse = "")
  expect_match(html, "No obvious data issue detected")
})

test_that("diagnose_bootstrap_failure() no longer blocks MGM (it is a bootnetResult now)", {
  # MGM is routed through bootnet::estimateNetwork(default = "mgm") and so
  # carries $data — it must fall through to the data-based diagnosis, not the
  # "Bootstrap not supported for this network type" alert.
  result <- diagnose_bootstrap_failure(list(data = NULL), "low-level mgm error", method = "mgm")
  html <- paste(as.character(result), collapse = "")
  expect_false(grepl("Bootstrap not supported", html))
  expect_match(html, "Bootstrap failed")
})

test_that("diagnose_bootstrap_failure() still blocks Ising and BGGM", {
  for (m in c("ising", "bggm")) {
    result <- diagnose_bootstrap_failure(list(data = NULL), NULL, method = m)
    html <- paste(as.character(result), collapse = "")
    expect_match(html, "Bootstrap not supported for this network type")
  }
})

test_that("diagnose_group_comparison_failure() returns NULL when both groups succeeded", {
  df <- as.data.frame(matrix(rnorm(100 * 5), 100, 5))
  result <- diagnose_group_comparison_failure(df, df, "Group A", "Group B", bootA = list(), bootB = list())
  expect_null(result)
})

test_that("diagnose_group_comparison_failure() identifies only the group that actually failed", {
  set.seed(1)
  good <- as.data.frame(matrix(rnorm(200 * 5), 200, 5))
  bad  <- as.data.frame(matrix(rnorm(10 * 5), 10, 5))  # 10 obs / 5 nodes -> ratio 2

  result <- diagnose_group_comparison_failure(good, bad, "Clinical", "Control", bootA = list(), bootB = NULL)
  html <- paste(as.character(result), collapse = "")

  expect_match(html, "Control")
  expect_match(html, "low observations-per-node ratio")
  expect_false(grepl("Clinical \\(n = 200\\)", html))
})

test_that("diagnose_group_comparison_failure() reports both groups when both failed", {
  set.seed(1)
  bad_a <- as.data.frame(matrix(rnorm(8 * 5), 8, 5))
  bad_b <- as.data.frame(matrix(rnorm(6 * 5), 6, 5))

  result <- diagnose_group_comparison_failure(bad_a, bad_b, "Clinical", "Control", bootA = NULL, bootB = NULL)
  html <- paste(as.character(result), collapse = "")

  expect_match(html, "Clinical")
  expect_match(html, "Control")
})
