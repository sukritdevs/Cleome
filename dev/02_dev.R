# Cleome — the day-to-day dev loop.
#
# Run these lines interactively (not as a script) while working on the app.

# Dev-load every R/ file (mirrors what the launcher scripts and app.R's
# root shim do — never a full install; see plan/README for why).
pkgload::load_all(".", quiet = TRUE)

# Regenerate NAMESPACE/man/ from the @include and @export/@importFrom
# roxygen tags after adding or moving any function. Required whenever you
# add a new R/ file, since the @include chain drives DESCRIPTION's Collate
# field (see R/*.R files' own @include tags for the load-order chain that
# keeps REFS -> CITATION_INDEX, NAV_GROUPS -> NAV_ITEMS, TOOLTIPS, and the
# i18n string registries working).
devtools::document(".")

# Full test suite — this project's actual 24 test files (tests/testthat/),
# not a placeholder. Compare pass/fail/skip counts against the v3 baseline
# (147 tests, 488 expectations, 0 failed, 5 skipped) captured during the
# v3 -> v4 migration.
devtools::test(".")

# Launch for interactive manual QA against the real 19-page app.
run_app()

# R CMD check — expect real NOTEs given the large Suggests list of optional
# stats/DAG packages (NetworkComparisonTest, BGGM, pcalg, bnlearn, huge,
# powerly, relaimpo, pagedown, threejs, plotly, DiagrammeR) and the fact
# that almost nothing is exported/documented besides run_app() (everything
# else is @noRd by design — this is an application, not a library). Review
# the output; do not chase it to a clean check.
devtools::check(".")
