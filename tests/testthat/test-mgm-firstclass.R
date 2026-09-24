# MGM as a first-class method: estimate_network_core() now routes MGM through
# bootnet::estimateNetwork(default = "mgm"), so the result is a bootnetResult
# that Step 5's bootnet::bootnet() / corStability() can resample, and the
# weight matrix keeps edge signs where mgm defines them.
#
# estimate_network_core() calls shiny::incProgress() for the Step 3 progress
# bar; outside a running Shiny session that errors ("'session' is not a
# ShinySession object"), so every test that calls estimate_network_core()
# stubs it out first via stub_incprogress().
stub_incprogress <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(
    incProgress = function(...) invisible(NULL),
    .package = "shiny",
    .env = env
  )
}

make_mixed_df <- function(n = 400, seed = 42) {
  set.seed(seed)
  g1 <- rnorm(n)
  g2 <- -0.7 * g1 + rnorm(n, sd = 0.5)        # strong NEGATIVE g1<->g2 association
  g3 <- 0.5 * g1 + rnorm(n, sd = 0.7)
  bin <- as.integer(plogis(0.8 * g3) > runif(n))            # 0/1
  cat3 <- as.integer(cut(g1 + rnorm(n), breaks = 3)) - 1L   # 0,1,2
  data.frame(g1 = g1, g2 = g2, g3 = g3, bin = bin, cat3 = cat3)
}

mixed_manifest <- list(
  g1   = list(type = "continuous"),
  g2   = list(type = "continuous"),
  g3   = list(type = "ordinal"),
  bin  = list(type = "binary"),
  cat3 = list(type = "categorical")
)

test_that("mgm_type_level() maps manifest types to mgm codes (binary -> 'c'/2, not 'b')", {
  df <- make_mixed_df()
  tl <- mgm_type_level(df, mixed_manifest)

  expect_equal(tl$type,  c("g", "g", "g", "c", "c"))
  expect_equal(tl$level, c(1L, 1L, 1L, 2L, 3L))
  expect_equal(tl$n_multilevel_cat, 1L)   # only cat3 has >2 levels
})

test_that("mgm_type_level() defaults to Gaussian when no manifest is supplied", {
  df <- make_mixed_df()
  tl <- mgm_type_level(df, NULL)
  expect_true(all(tl$type == "g"))
  expect_true(all(tl$level == 1L))
})

test_that("estimate_network_core('mgm') returns a bootnetResult carrying data", {
  skip_if_not_installed("mgm")
  skip_if_not_installed("bootnet")
  stub_incprogress()

  df <- make_mixed_df()
  fit <- suppressWarnings(estimate_network_core(
    df, "mgm",
    list(var_manifest = mixed_manifest, mgm_k = 2, mgm_rule = "AND",
         mgm_criterion = "EBIC", mgm_tuning = 0.25)
  ))

  expect_s3_class(fit, "bootnetResult")
  expect_false(is.null(fit$graph))
  expect_false(is.null(fit$data))
  # symmetric weighted adjacency
  g <- as.matrix(fit$graph)
  expect_equal(nrow(g), ncol(g))
  expect_equal(g, t(g), tolerance = 1e-8)
})

test_that("MGM weight matrix keeps a negative sign for the g1<->g2 edge", {
  skip_if_not_installed("mgm")
  stub_incprogress()

  df <- make_mixed_df()
  fit <- suppressWarnings(estimate_network_core(
    df, "mgm", list(var_manifest = mixed_manifest, mgm_k = 2)
  ))
  wm <- extract_weight_matrix(fit, "mgm")

  expect_equal(as.matrix(fit$graph), wm, tolerance = 1e-8, ignore_attr = TRUE)
  expect_lt(wm[1, 2], 0)             # g1<->g2 sign recovered, not absolute
  expect_true(any(wm < 0))
})

test_that("a bad categorical coding is rejected with a clear message", {
  skip_if_not_installed("mgm")
  stub_incprogress()

  df <- make_mixed_df()
  df$cat3 <- df$cat3 + 1L               # now 1,2,3 — not 0-based
  expect_error(
    suppressWarnings(estimate_network_core(
      df, "mgm", list(var_manifest = mixed_manifest, mgm_k = 2)
    )),
    "integer-coded"
  )
})

test_that("bootnet::bootnet() and corStability() run on an mgm-backed bootnetResult", {
  skip_if_not_installed("mgm")
  skip_if_not_installed("bootnet")
  stub_incprogress()

  df <- make_mixed_df(n = 250)
  fit <- suppressWarnings(estimate_network_core(
    df, "mgm", list(var_manifest = mixed_manifest, mgm_k = 2)
  ))

  acc <- suppressWarnings(bootnet::bootnet(
    fit, nBoots = 3, type = "nonparametric",
    statistics = c("edge", "strength"), verbose = FALSE
  ))
  s <- summary(acc)
  expect_true("type" %in% colnames(s))
  expect_true(any(s$type == "edge"))

  cs_boot <- suppressWarnings(bootnet::bootnet(
    fit, nBoots = 3, type = "case",
    statistics = c("strength"), verbose = FALSE
  ))
  cs <- suppressWarnings(bootnet::corStability(cs_boot, verbose = FALSE))
  expect_true(is.numeric(unlist(cs)))
})
