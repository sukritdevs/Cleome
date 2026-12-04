# Unit tests for capture_estimation_snapshot()/restore_estimation_snapshot()
# in R/modules/mod_estimation.R — the "Undo Last Estimation" feature
# (FUTURE_PLANS.md: "Undo/redo for destructive actions ... beyond the
# existing stale-result warnings").
#
# These functions mutate `rv` by reference (rv$field <- value), which is
# how a real reactiveValues object behaves but NOT how a plain list behaves
# (list mutation inside a function is local and would not propagate back to
# the caller). An environment has the same reference semantics as
# reactiveValues for this purpose, so it's used here as the test double
# instead of a plain list — this is a deliberate, correct choice, not an
# oversight; see the comment on restore_estimation_snapshot() in
# mod_estimation.R for the same point made at the definition site.

make_rv_env <- function(...) {
  e <- new.env()
  fields <- list(...)
  for (nm in names(fields)) assign(nm, fields[[nm]], envir = e)
  e
}

test_that("capture_estimation_snapshot() returns NULL when nothing has been estimated yet", {
  rv <- make_rv_env(network_object = NULL)
  expect_null(capture_estimation_snapshot(rv))
})

test_that("capture_estimation_snapshot() captures all Step-3-owned fields", {
  rv <- make_rv_env(
    analysis_data     = data.frame(A = 1:3, B = 4:6),
    network_object    = list(graph = matrix(1)),
    weight_matrix     = matrix(c(0, 0.5, 0.5, 0), 2, 2),
    node_names        = c("A", "B"),
    network_method    = "ebicglasso",
    estimation_params = list(method = "ebicglasso", n = 3, p = 2),
    estimation_id     = 1L,
    mi_pooled_sd      = NULL
  )
  snap <- capture_estimation_snapshot(rv)
  expect_false(is.null(snap))
  expect_equal(snap$network_method, "ebicglasso")
  expect_equal(snap$estimation_id, 1L)
  expect_equal(snap$node_names, c("A", "B"))
})

test_that("restore_estimation_snapshot() reverts rv to the snapshotted state after a destructive re-estimation", {
  rv <- make_rv_env(
    analysis_data     = data.frame(A = 1:3, B = 4:6),
    network_object    = list(graph = matrix(1)),
    weight_matrix     = matrix(c(0, 0.5, 0.5, 0), 2, 2, dimnames = list(c("A", "B"), c("A", "B"))),
    node_names        = c("A", "B"),
    network_method    = "ebicglasso",
    estimation_params = list(method = "ebicglasso", n = 3, p = 2),
    estimation_id     = 1L,
    mi_pooled_sd      = NULL
  )
  snap1 <- capture_estimation_snapshot(rv)

  # Simulate a second, destructive re-estimation overwriting rv in place —
  # mirrors what run_estimation_body() does to the real rv.
  rv$analysis_data     <- data.frame(A = 1:3, C = 7:9)
  rv$network_object    <- list(graph = matrix(2))
  rv$weight_matrix     <- matrix(c(0, 0.9, 0.9, 0), 2, 2, dimnames = list(c("A", "C"), c("A", "C")))
  rv$node_names        <- c("A", "C")
  rv$network_method    <- "pcor"
  rv$estimation_params <- list(method = "pcor", n = 3, p = 2)
  rv$estimation_id     <- 2L

  ret <- restore_estimation_snapshot(rv, snap1)

  expect_true(ret)
  expect_equal(rv$network_method, "ebicglasso")
  expect_equal(rv$estimation_id, 1L)
  expect_equal(rv$node_names, c("A", "B"))
  expect_equal(rv$estimation_params$method, "ebicglasso")
})

test_that("restore_estimation_snapshot() is a documented no-op when snapshot is NULL", {
  rv <- make_rv_env(network_method = "ebicglasso")
  ret <- restore_estimation_snapshot(rv, NULL)
  expect_false(ret)
  expect_equal(rv$network_method, "ebicglasso")  # unchanged
})
