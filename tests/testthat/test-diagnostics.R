test_that("compute_dist_stats() reports near-zero skew for an approximately normal variable", {
  set.seed(42)
  x <- rnorm(2000, mean = 10, sd = 2)
  res <- compute_dist_stats(x)
  expect_lt(abs(res$skew), 0.3)
  expect_equal(res$n, 2000)
  expect_equal(res$mean, mean(x))
  expect_equal(res$sd, sd(x))
})

test_that("compute_dist_stats() detects heavy right skew", {
  set.seed(42)
  x <- rexp(2000, rate = 1)  # exponential: population skew = 2
  res <- compute_dist_stats(x)
  expect_gt(res$skew, 1)
})

test_that("compute_dist_stats() drops NAs before computing n and moments", {
  x <- c(1, 2, 3, NA, 4, 5, NA)
  res <- compute_dist_stats(x)
  expect_equal(res$n, 5)
  expect_equal(res$mean, mean(x, na.rm = TRUE))
})

test_that("compute_dist_stats() returns NA moments (not an error) for a constant column", {
  x <- rep(5, 50)
  res <- compute_dist_stats(x)
  expect_true(is.na(res$skew))
  expect_true(is.na(res$kurt))
  expect_equal(res$floor_pct, 100)
  expect_equal(res$ceiling_pct, 100)
})

test_that("compute_dist_stats() returns all documented fields", {
  res <- compute_dist_stats(rnorm(100))
  expect_named(
    res,
    c("mean", "sd", "skew", "kurt", "floor_pct", "ceiling_pct", "sw_p", "ks_p", "ad_p", "n"),
    ignore.order = TRUE
  )
})
