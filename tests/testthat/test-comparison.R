# Unit tests for the pure/deterministic helper in R/modules/mod_comparison.R
# supporting the k-group ("All-Pairs NCT") extension. Only
# build_pairwise_nct_summary() is tested here: it is a plain formatting +
# stats::p.adjust() wrapper with no Shiny or NetworkComparisonTest dependency.
# The actual per-pair NetworkComparisonTest::NCT() calls (in
# comparisonServer()'s run_multi_nct observer) are a thin loop forwarding
# each pair's raw data to that optional package and are not testable in
# isolation, the same reasoning already applied to bootnet/mgm/powerly calls
# elsewhere in this test suite.

test_that("build_pairwise_nct_summary() Holm-corrects each test family across ALL pairs", {
  g1 <- c("A", "A", "B")
  g2 <- c("B", "C", "C")
  gs_real <- c(0.5, 0.3, 0.1); gs_p <- c(0.01, 0.04, 0.20)
  ns_real <- c(1.2, 0.8, 0.2); ns_p <- c(0.02, 0.30, 0.50)

  df <- build_pairwise_nct_summary(g1, g2, gs_real, gs_p, ns_real, ns_p)

  expect_equal(nrow(df), 3)
  expect_equal(df$Group_1, g1)
  expect_equal(df$Group_2, g2)
  expect_equal(df$Global_Strength_Diff, gs_real)
  expect_equal(df$Global_Strength_p, gs_p)
  # The correction must match base R's own p.adjust() on the SAME vector —
  # i.e. across all 3 pairs together, not per-pair (which would be a no-op).
  expect_equal(df$Global_Strength_p_Holm, round(p.adjust(gs_p, method = "holm"), 4))
  expect_equal(df$Network_Structure_p_Holm, round(p.adjust(ns_p, method = "holm"), 4))
})

test_that("build_pairwise_nct_summary() correction is strictly more conservative than the raw p-values", {
  # With 3+ comparisons, Holm-corrected p-values should never be smaller than
  # the raw p-values (Holm can only inflate, never deflate).
  gs_p <- c(0.01, 0.02, 0.03, 0.04)
  df <- build_pairwise_nct_summary(
    c("A","A","A","B"), c("B","C","D","C"),
    rep(0.3, 4), gs_p, rep(0.5, 4), gs_p
  )
  expect_true(all(df$Global_Strength_p_Holm >= df$Global_Strength_p))
})

test_that("build_pairwise_nct_summary() returns NULL for zero pairs", {
  expect_null(build_pairwise_nct_summary(
    character(0), character(0), numeric(0), numeric(0), numeric(0), numeric(0)
  ))
})

test_that("build_pairwise_nct_summary() errors on mismatched vector lengths", {
  expect_error(build_pairwise_nct_summary(
    c("A", "B"), c("C"), c(0.1, 0.2), c(0.01, 0.02), c(0.1, 0.2), c(0.01, 0.02)
  ))
})

test_that("build_pairwise_nct_summary() handles a single pair (k = 2) as a no-op correction", {
  # With only one pair, Holm correction should equal the raw p-value exactly
  # (nothing to correct for) — this is what running the existing 2-group
  # "within" NCT mode once already gives, so k = 2 must reduce to that.
  df <- build_pairwise_nct_summary("A", "B", 0.4, 0.03, 0.9, 0.06)
  expect_equal(df$Global_Strength_p_Holm, df$Global_Strength_p)
  expect_equal(df$Network_Structure_p_Holm, df$Network_Structure_p)
})
