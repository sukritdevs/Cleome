# Run the full test suite:
#
#   Rscript tests/testthat.R
#
# ...from the PROJECT ROOT (the folder containing app.R) — same convention as
# install_packages.R and the "Setup and Run Cleome" launcher scripts. Running
# it from inside tests/ or tests/testthat/ will fail the working-directory
# check in helper-setup.R.
#
# Cleome is a golem-structured R package. This driver dev-loads it with
# pkgload::load_all() (not a full install) before test_dir() runs, so every
# internal function (module UI/Server pairs, shared helpers) is visible to
# every test file exactly as it behaves inside the real app, with no `:::`
# and no manual re-sourcing.

if (!requireNamespace("testthat", quietly = TRUE)) {
  stop("Package 'testthat' is required to run tests. Install it with: install.packages(\"testthat\")")
}
if (!requireNamespace("pkgload", quietly = TRUE)) {
  stop("Package 'pkgload' is required to run tests. Install it with: install.packages(\"pkgload\")")
}

library(testthat)
pkgload::load_all(".", quiet = TRUE)

# Mirror all console output (including the pass/fail summary and any error
# messages) to tests/last_test_run.log, in addition to printing it as usual.
# This lets a collaborator who doesn't have an R console open (e.g. reading
# this project's files, not running R directly) read back exactly what
# happened on the machine that ran the suite, just by opening that file.
.log_path <- file.path("tests", "last_test_run.log")
.log_con <- file(.log_path, open = "wt")
sink(.log_con, split = TRUE)
sink(.log_con, type = "message", append = TRUE)
cat("Test run started:", format(Sys.time()), "\n")
cat("R version:", R.version.string, "\n\n")

cat("Each line below is one test FILE; each '.' is one PASSING test in that\n")
cat("file (this is testthat's standard \"summary\" reporter output — it's\n")
cat("meant to be this terse when everything passes). A readable pass/fail\n")
cat("tally follows once every file has finished.\n")

.test_ok <- TRUE
.test_results <- tryCatch({
  test_dir("tests/testthat", reporter = "summary")
}, error = function(e) {
  .test_ok <<- FALSE
  cat("\n", strrep("=", 70), "\n", sep = "")
  cat("RESULT: TEST RUN ERRORED (did not finish — see below)\n")
  cat(strrep("=", 70), "\n", sep = "")
  print(e)
  NULL
})

# ── Human-readable summary banner ─────────────────────────────────────────
# test_dir()'s default reporter ("summary") only ever prints one line per
# test FILE (a run of "." characters, one per passing test) — genuinely
# terse, and easy to mistake for "barely anything happened" if you're not
# an R programmer reading testthat's own output conventions. Reaching this
# point at all means test_dir() did NOT throw (stop_on_failure = TRUE would
# have sent execution to the error handler above instead), so a clean
# .test_results here always means every test in every file passed — but the
# actual counts are still worth spelling out explicitly rather than making
# someone count dots by eye. Wrapped defensively: if a future testthat
# version changes the exact shape of test_dir()'s return value, this block
# degrades to skipping the count breakdown rather than erroring the whole
# script (the dots above and the pass/fail exit code below are unaffected
# either way).
if (!is.null(.test_results)) {
  .df <- tryCatch(as.data.frame(.test_results), error = function(e) NULL)
  cat("\n", strrep("=", 70), "\n", sep = "")
  if (!is.null(.df) && nrow(.df) > 0) {
    .n_files  <- length(unique(.df$file))
    .n_tests  <- nrow(.df)
    .n_failed <- if ("failed" %in% names(.df)) sum(.df$failed, na.rm = TRUE) else NA_integer_
    .n_error  <- if ("error"  %in% names(.df)) sum(as.integer(.df$error),  na.rm = TRUE) else NA_integer_
    .n_skip   <- if ("skipped" %in% names(.df)) sum(as.integer(.df$skipped), na.rm = TRUE) else NA_integer_
    .n_warn   <- if ("warning" %in% names(.df)) sum(.df$warning, na.rm = TRUE) else NA_integer_
    .n_expect <- if ("nb" %in% names(.df)) sum(.df$nb, na.rm = TRUE) else NA_integer_

    if ((!is.na(.n_failed) && .n_failed > 0) || (!is.na(.n_error) && .n_error > 0)) {
      .test_ok <- FALSE
      cat("RESULT: TESTS FAILED\n")
    } else {
      cat("RESULT: ALL TESTS PASSED\n")
    }
    cat(sprintf("  %d test file(s), %d test(s)", .n_files, .n_tests))
    if (!is.na(.n_expect)) cat(sprintf(", %d expectation(s) checked", .n_expect))
    cat("\n")
    if (!is.na(.n_failed)) cat(sprintf("  Failed:   %d\n", .n_failed))
    if (!is.na(.n_error))  cat(sprintf("  Errors:   %d\n", .n_error))
    if (!is.na(.n_skip))   cat(sprintf("  Skipped:  %d  (expected — see README.md/CONTRIBUTING.md on optional packages)\n", .n_skip))
    if (!is.na(.n_warn) && .n_warn > 0) cat(sprintf("  Warnings: %d\n", .n_warn))
  } else {
    cat("RESULT: ALL TESTS PASSED (detailed counts unavailable this run — see the dots above for per-file detail)\n")
  }
  cat(strrep("=", 70), "\n", sep = "")
}

cat("\nTest run finished:", format(Sys.time()), "\n")
sink(type = "message")
sink()
close(.log_con)
cat("Full log written to:", normalizePath(.log_path), "\n")

# ── Process exit code ─────────────────────────────────────────────────────
# test_dir()'s own `stop_on_failure = TRUE` default means a failing test
# throws an R error, which the tryCatch() above catches and sets
# .test_ok <- FALSE for — but until this point nothing actually propagated
# that as the Rscript PROCESS's exit code, so `Rscript tests/testthat.R`
# previously always exited 0 (success) even when tests genuinely failed.
# This went unnoticed for interactive use (a human reads the printed FAIL
# lines / last_test_run.log directly), but silently defeats the purpose of
# any automated caller that checks the exit code instead of the log text —
# specifically the Windows/Mac "Run Tests" launcher scripts (which capture
# $LASTEXITCODE / $testExit only to decide how to word the pause message,
# so this was low-stakes there) and, critically, any CI workflow (see
# .github/workflows/r-tests.yml), where a nonzero exit code is the ONLY
# signal GitHub Actions uses to mark a run red vs. green.
if (!.test_ok) quit(status = 1, save = "no")
