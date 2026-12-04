# Auto-sourced by testthat::test_dir()/test_file() before any test-*.R file
# runs (testthat convention: every helper*.R in tests/testthat/ loads first).
#
# Cleome is now a real package (golem structure), loaded via
# pkgload::load_all()/devtools::test() before this test suite runs — every
# internal function (module UI/Server pairs, and the helper functions used
# across modules) is already visible to test files with no sourcing step and
# no `:::`, because testthat runs inside the package's own namespace.
#
# Note for anyone adding a new local_mocked_bindings(fn = ..., .package =
# "shiny") stub: it only reaches Cleome's own call site if that call site
# uses shiny::fn(...) (qualified). A plain unqualified call resolves through
# Cleome's own imports environment (populated once, from the blanket
# `@import shiny` in R/globals.R, when the namespace loads) and testthat's
# mock has no hook into that copy — only `::`'s live per-call namespace
# lookup sees the patched binding. See helpers_network_estimation_core.R's
# shiny::incProgress() and helpers_ui_state.R's shiny::updateSliderInput()
# for the pattern this fixes.

# Available to every test file: the package SOURCE root (the folder
# containing DESCRIPTION and R/mod_*.R). Deliberately NOT
# system.file(package = "Cleome") — under pkgload::load_all()'s dev shim
# that resolves to inst/ (correctly mirroring what system.file() means for
# an installed package, which has no R/ or tests/ next to it), but the two
# callers here (test-tooltips.R's static module scan, and
# test-shinytest2-workflow.R's setwd()-and-run-app.R launch) both need the
# actual source tree, which only exists in dev/source mode — the mode this
# project always runs test in (see plan: dev-style load_all(), never a full
# install). Search upward from getwd() for the marker (DESCRIPTION), the
# same robust approach v3 used (there, searching for app.R instead).
project_root <- function() {
  dir <- getwd()
  for (i in 1:10) {
    if (file.exists(file.path(dir, "DESCRIPTION"))) return(dir)
    parent <- dirname(dir)
    if (parent == dir) break
    dir <- parent
  }
  stop(
    "Could not find the project root (a folder containing DESCRIPTION) by ",
    "searching upward from getwd() = '", getwd(), "'. Run tests via ",
    "`Rscript tests/testthat.R` from the project root."
  )
}
