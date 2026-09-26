# Coverage gap closed: build_predictability_ladder() (R/mod_predictability.R)
# had zero direct test coverage.

test_that("build_predictability_ladder() returns NULL for NULL or empty input", {
  expect_null(build_predictability_ladder(NULL))
  expect_null(build_predictability_ladder(numeric(0)))
})

test_that("build_predictability_ladder() 'value' sort (default) orders nodes ascending by R^2", {
  r2 <- c(A = 0.5, B = 0.9, C = 0.1)
  p <- build_predictability_ladder(r2, sort_by = "value", sort_dir = "asc")
  expect_s3_class(p, "ggplot")
  expect_equal(levels(p$data$Node), c("C", "A", "B"))
})

test_that("build_predictability_ladder() 'value' sort descending reverses the order", {
  r2 <- c(A = 0.5, B = 0.9, C = 0.1)
  p <- build_predictability_ladder(r2, sort_by = "value", sort_dir = "desc")
  expect_equal(levels(p$data$Node), c("B", "A", "C"))
})

test_that("build_predictability_ladder() 'alpha' sort orders nodes alphabetically regardless of value", {
  r2 <- c(C = 0.9, A = 0.1, B = 0.5)
  p <- build_predictability_ladder(r2, sort_by = "alpha")
  expect_equal(levels(p$data$Node), c("A", "B", "C"))
})

test_that("build_predictability_ladder() 'original' sort uses the supplied node_order when all nodes are present", {
  r2 <- c(A = 0.5, B = 0.9, C = 0.1)
  p <- build_predictability_ladder(r2, sort_by = "original", node_order = c("B", "C", "A"))
  expect_equal(levels(p$data$Node), c("B", "C", "A"))
})

test_that("build_predictability_ladder() 'original' sort falls back to value order when node_order doesn't cover all nodes", {
  r2 <- c(A = 0.5, B = 0.9, C = 0.1)
  p <- build_predictability_ladder(r2, sort_by = "original", node_order = c("A", "B"))  # missing C
  expect_equal(levels(p$data$Node), c("C", "A", "B"))  # falls back to ascending value order
})
