# Unit tests for the pure helper in R/modules/mod_relimp.R (Relative
# Importance Network tab). The actual bootnet::estimateNetwork(default =
# "relimp") / relaimpo::calc.relimp() calls in relimpServer()'s run_relimp
# observer need those packages and real data and are not tested here - same
# reasoning as other optional/heavy package calls elsewhere in this suite.

test_that("relimp_orient_strengths() detects row-orientation when row sums match R2", {
  nodes <- c("A", "B", "C")
  # Constructed so rowSums == c(0.4, 0.6, 0.2) exactly, colSums differ.
  wm <- matrix(c(
    0,   0.1, 0.3,
    0.2, 0,   0.4,
    0.1, 0.1, 0
  ), nrow = 3, byrow = TRUE, dimnames = list(nodes, nodes))
  r2 <- c(A = 0.4, B = 0.6, C = 0.2)

  res <- relimp_orient_strengths(wm, r2)
  expect_equal(res$orientation, "row")
  expect_equal(res$table$Row_Sum, rowSums(abs(wm)), ignore_attr = TRUE)
})

test_that("relimp_orient_strengths() detects col-orientation when column sums match R2", {
  nodes <- c("A", "B", "C")
  wm <- matrix(c(
    0,   0.1, 0.3,
    0.2, 0,   0.4,
    0.1, 0.1, 0
  ), nrow = 3, byrow = TRUE, dimnames = list(nodes, nodes))
  col_sums <- colSums(abs(wm))
  r2 <- setNames(col_sums, nodes)

  res <- relimp_orient_strengths(wm, r2)
  expect_equal(res$orientation, "col")
})

test_that("relimp_orient_strengths() returns 'unknown' orientation when no R2 is supplied", {
  nodes <- c("A", "B")
  wm <- matrix(c(0, 0.3, 0.5, 0), nrow = 2, dimnames = list(nodes, nodes))
  res <- relimp_orient_strengths(wm, r2 = NULL)
  expect_equal(res$orientation, "unknown")
  expect_equal(nrow(res$table), 2)
})

test_that("relimp_orient_strengths() falls back to 'unknown' when R2 doesn't cover all nodes", {
  nodes <- c("A", "B", "C")
  wm <- matrix(0, nrow = 3, ncol = 3, dimnames = list(nodes, nodes))
  wm[1, 2] <- 0.3
  # r2 is missing node "C" entirely.
  r2 <- c(A = 0.3, B = 0.1)
  res <- relimp_orient_strengths(wm, r2)
  expect_equal(res$orientation, "unknown")
})

test_that("relimp_orient_strengths() returns NULL for empty input", {
  expect_null(relimp_orient_strengths(NULL))
  expect_null(relimp_orient_strengths(matrix(nrow = 0, ncol = 0)))
})
