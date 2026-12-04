# Coverage gap closed: estimate_network_core() (R/helpers_network_estimation_core.R)
# previously had a direct unit test ONLY for the "mgm" branch
# (test-mgm-firstclass.R). The app's actual DEFAULT method (ebicglasso) and
# every other branch (pcor, ising, cor, bggm) had zero direct test coverage.
# extract_weight_matrix() (R/mod_estimation.R), which every method's result
# passes through before reaching the UI/plots, is tested here for the first
# time too.
#
# incProgress()/showNotification() are stubbed exactly like
# test-mgm-firstclass.R's stub_incprogress(). The call sites must be
# shiny::-qualified for the mock to actually reach them (an unqualified call
# resolves through the package's imports environment, which the mock can't
# patch); both estimate_network_core() and extract_weight_matrix()'s bggm
# branch already are, following that fix.
stub_shiny_notifications <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(
    incProgress = function(...) invisible(NULL),
    showNotification = function(...) invisible(NULL),
    .package = "shiny",
    .env = env
  )
}

make_continuous_df <- function(n = 300, p = 6, seed = 1) {
  set.seed(seed)
  # A few genuine partial-correlation edges so EBICglasso/pcor don't just
  # return an empty (all-zero) graph, which would make several assertions
  # below vacuously true rather than real checks.
  x1 <- rnorm(n)
  x2 <- 0.5 * x1 + rnorm(n, sd = 0.85)
  x3 <- 0.4 * x2 + rnorm(n, sd = 0.9)
  rest <- replicate(p - 3, rnorm(n))
  df <- as.data.frame(cbind(x1, x2, x3, rest))
  colnames(df) <- paste0("V", seq_len(p))
  df
}

make_binary_df <- function(n = 300, p = 6, seed = 2) {
  set.seed(seed)
  df <- as.data.frame(matrix(sample(0:1, n * p, replace = TRUE), nrow = n))
  colnames(df) <- paste0("V", seq_len(p))
  df
}

test_that("estimate_network_core('ebicglasso') — the app's default method — fits and its weight matrix is symmetric", {
  stub_shiny_notifications()
  df <- make_continuous_df()
  fit <- suppressWarnings(estimate_network_core(
    df, "ebicglasso",
    list(cor_type_ebic = "cor", gamma = 0.5, nlambda = 50, missing_arg = "pairwise")
  ))
  expect_s3_class(fit, "bootnetResult")
  wm <- extract_weight_matrix(fit, "ebicglasso")
  expect_equal(dim(wm), c(ncol(df), ncol(df)))
  expect_equal(wm, t(wm), tolerance = 1e-8)
  expect_equal(unname(diag(wm)), rep(0, ncol(df)))
})

test_that("estimate_network_core('pcor') fits significance-thresholded partial correlations, matching the UI's own promised behavior", {
  stub_shiny_notifications()
  df <- make_continuous_df()
  # Bug fixed during this test pass: the pcor branch used to pass
  # params$alpha_pcor into bootnet's `threshold` (a magnitude cutoff) with
  # `alpha` left unset — so the UI's "Edges with p > α are set to zero"
  # claim was never actually true. Now threshold = "sig" + alpha =
  # params$alpha_pcor, so a STRICTER (smaller) alpha must retain no more
  # edges than a looser one, on the same data.
  fit_strict <- suppressWarnings(estimate_network_core(df, "pcor", list(alpha_pcor = 0.001, missing_arg = "pairwise")))
  fit_loose  <- suppressWarnings(estimate_network_core(df, "pcor", list(alpha_pcor = 0.10,  missing_arg = "pairwise")))
  wm_strict <- extract_weight_matrix(fit_strict, "pcor")
  wm_loose  <- extract_weight_matrix(fit_loose, "pcor")
  expect_lte(sum(wm_strict != 0), sum(wm_loose != 0))
  expect_equal(wm_loose, t(wm_loose), tolerance = 1e-8)
})

test_that("estimate_network_core('cor') returns the plain correlation matrix as the network", {
  stub_shiny_notifications()
  df <- make_continuous_df()
  fit <- suppressWarnings(estimate_network_core(df, "cor", list()))
  wm <- extract_weight_matrix(fit, "cor")
  expect_equal(unname(round(diag(wm), 6)), rep(0, ncol(df)))
  # Off-diagonal should match cor() (bootnet's "cor" default just wraps it).
  expect_equal(unname(wm["V1", "V2"]), unname(cor(df$V1, df$V2)), tolerance = 1e-6)
})

test_that("estimate_network_core('ising') fits a binary network and extract_weight_matrix returns a square matrix", {
  skip_if_not_installed("IsingFit")
  stub_shiny_notifications()
  df <- make_binary_df()
  fit <- suppressWarnings(estimate_network_core(df, "ising", list(ising_rule = "AND", missing_method = NULL)))
  wm <- extract_weight_matrix(fit, "ising")
  expect_equal(dim(wm), c(ncol(df), ncol(df)))
  expect_equal(wm, t(wm), tolerance = 1e-8)
})

test_that("estimate_network_core('ising') listwise-deletes missing rows instead of erroring", {
  skip_if_not_installed("IsingFit")
  stub_shiny_notifications()
  df <- make_binary_df()
  df[1:5, 1] <- NA
  fit <- suppressWarnings(estimate_network_core(df, "ising", list(ising_rule = "AND", missing_method = NULL)))
  wm <- extract_weight_matrix(fit, "ising")
  expect_equal(dim(wm), c(ncol(df), ncol(df)))
})

test_that("estimate_network_core('bggm') fits a Bayesian GGM and extract_weight_matrix returns a partial-correlation matrix", {
  skip_if_not_installed("BGGM")
  stub_shiny_notifications()
  df <- make_continuous_df(n = 150, p = 5)  # keep iterations light — this is a real MCMC fit
  fit <- suppressWarnings(estimate_network_core(df, "bggm", list(bggm_iter = 250)))
  wm <- extract_weight_matrix(fit, "bggm")
  expect_equal(dim(wm), c(ncol(df), ncol(df)))
  expect_equal(unname(diag(wm)), rep(0, ncol(df)))
})

test_that("estimate_network_core('bggm') errors with a clear, actionable message when BGGM truly isn't installed", {
  stub_shiny_notifications()
  testthat::local_mocked_bindings(
    requireNamespace = function(package, ...) if (identical(package, "BGGM")) FALSE else TRUE,
    .package = "base"
  )
  expect_error(
    estimate_network_core(make_continuous_df(), "bggm", list(bggm_iter = 100)),
    "BGGM"
  )
})

test_that("extract_weight_matrix() degrades gracefully (a zero matrix, not an error) on a malformed result", {
  expect_equal(extract_weight_matrix(list(), "ebicglasso"), matrix(0))
  expect_equal(extract_weight_matrix(NULL, "mgm"), matrix(0))
  expect_equal(extract_weight_matrix(NULL, "cor"), matrix(0))
})

test_that("mgm_type_level() n_multilevel_cat correctly flags >2-level categoricals as sign-undefined", {
  df <- data.frame(a = rnorm(10), b = c(0, 1, 2, 0, 1, 2, 0, 1, 2, 0))
  manifest <- list(a = list(type = "continuous"), b = list(type = "categorical"))
  tl <- mgm_type_level(df, manifest)
  expect_equal(tl$n_multilevel_cat, 1L)
  # A binary ("c", level 2) column must NOT be flagged multilevel.
  df2 <- data.frame(a = rnorm(10), b = c(0, 1, 0, 1, 0, 1, 0, 1, 0, 1))
  manifest2 <- list(a = list(type = "continuous"), b = list(type = "binary"))
  expect_equal(mgm_type_level(df2, manifest2)$n_multilevel_cat, 0L)
})
