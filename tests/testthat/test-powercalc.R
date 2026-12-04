# Unit tests for the pure/deterministic helper functions in
# R/modules/mod_powercalc.R (Power Check tab). These three functions are
# tested in isolation because they contain the tab's only non-trivial logic
# that doesn't require Shiny reactivity or the optional 'powerly' package to
# be installed — the actual powerly::powerly() call itself is a thin,
# untestable-in-isolation wrapper forwarding validated UI inputs to an
# external package (same reasoning as build_bootstrap_summary_apa_df()'s
# treatment of bootnet in test-apa-export.R).

test_that("power_calc_default_range() scales with node count and has sane floors", {
  expect_equal(power_calc_default_range(15), c(lower = 50L, upper = 300L))
  expect_equal(power_calc_default_range(8),  c(lower = 50L, upper = 160L))
  expect_equal(power_calc_default_range(50), c(lower = 150L, upper = 1000L))
  # Very small p: lower floor of 50 still applies, and upper is always at
  # least lower + 100 even if 20*p would otherwise be smaller.
  expect_equal(power_calc_default_range(2), c(lower = 50L, upper = 150L))
})

test_that("power_calc_default_range() falls back to a fixed default for missing/invalid input", {
  expect_equal(power_calc_default_range(NULL), c(lower = 100L, upper = 500L))
  expect_equal(power_calc_default_range(NA),   c(lower = 100L, upper = 500L))
  expect_equal(power_calc_default_range(1),    c(lower = 100L, upper = 500L))
})

test_that("power_calc_preset_settings() maps presets to the documented Monte Carlo settings", {
  quick <- power_calc_preset_settings("quick")
  expect_equal(quick[c("samples", "replications", "boots", "iterations")],
               list(samples = 10, replications = 10, boots = 1000, iterations = 5))

  standard <- power_calc_preset_settings("standard")
  expect_equal(standard[c("samples", "replications", "boots", "iterations")],
               list(samples = 20, replications = 20, boots = 5000, iterations = 8))

  thorough <- power_calc_preset_settings("thorough")
  # "Thorough" intentionally restores powerly's own package defaults.
  expect_equal(thorough[c("samples", "replications", "boots", "iterations")],
               list(samples = 30, replications = 30, boots = 10000, iterations = 10))
})

test_that("power_calc_preset_settings() defaults to 'quick' when called with no argument", {
  expect_equal(power_calc_preset_settings(), power_calc_preset_settings("quick"))
})

test_that("power_calc_preset_settings() rejects an unrecognised preset", {
  expect_error(power_calc_preset_settings("bogus"))
})

test_that("power_calc_interpret_recommendation() flags a recommendation at the lower edge", {
  res <- power_calc_interpret_recommendation(300, range_lower = 300, range_upper = 1000)
  expect_equal(res$n, 300L)
  expect_true(res$boundary_warning)
  expect_match(res$note, "LOWER edge")
})

test_that("power_calc_interpret_recommendation() flags a recommendation at the upper edge", {
  res <- power_calc_interpret_recommendation(1000, range_lower = 300, range_upper = 1000)
  expect_equal(res$n, 1000L)
  expect_true(res$boundary_warning)
  expect_match(res$note, "UPPER edge")
})

test_that("power_calc_interpret_recommendation() reports a clean interior recommendation without warning", {
  res <- power_calc_interpret_recommendation(650, range_lower = 300, range_upper = 1000)
  expect_equal(res$n, 650L)
  expect_false(res$boundary_warning)
  expect_match(res$note, "^Recommended sample size: N = 650")
})

test_that("power_calc_interpret_recommendation() handles a NULL/empty/NA recommendation gracefully", {
  expect_true(is.na(power_calc_interpret_recommendation(NULL, 300, 1000)$n))
  expect_true(is.na(power_calc_interpret_recommendation(numeric(0), 300, 1000)$n))
  expect_true(is.na(power_calc_interpret_recommendation(NA, 300, 1000)$n))
  expect_false(power_calc_interpret_recommendation(NULL, 300, 1000)$boundary_warning)
})

test_that("power_calc_interpret_recommendation() normalises a list-wrapped or named-vector recommendation", {
  # Defends against powerly's $recommendation field turning out to be a
  # length-1 list or a named numeric rather than a bare numeric — the
  # package's own documentation does not pin down the exact type.
  res_list  <- power_calc_interpret_recommendation(list(650), 300, 1000)
  res_named <- power_calc_interpret_recommendation(c(N = 650), 300, 1000)
  expect_equal(res_list$n, 650L)
  expect_equal(res_named$n, 650L)
})
