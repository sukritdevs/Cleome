# Contributing to Cleome

This guide is for anyone extending or maintaining the codebase — it assumes you've already read the README's "Architecture" and "Key design patterns" sections, and focuses on the practical mechanics of making a change: what a new module looks like, what checklist to run through before opening a PR, and which mistakes have actually happened before.

## Before you start

Read, in this order:
1. README.md's "Architecture" section (module system, `rv` contract, helpers).
2. README.md's "Key design patterns" section (gate pattern, info panels, display-settings mirroring, lexical scoping/promotion, optional packages, stale-result tracking, decision log).
3. README.md's "Known past bugs worth knowing about" — these are not hypothetical; each one shipped once and was fixed after the fact.

Everything below assumes that context rather than repeating it.

## Adding a new module

A new analysis step or supporting tab is a new file `R/mod_<name>.R` (Cleome is a golem-structured package — every `R/` file is flat, no subfolders), defining exactly two functions: `<name>UI(id)` and `<name>Server(id, rv)`. Add a `#' @include <previous-file>.R` roxygen tag at the top pointing at whichever existing file should load right before it (mirrors the old `source()` order — see any existing module file for the pattern), then run `devtools::document()` to regenerate `NAMESPACE`/`DESCRIPTION`'s `Collate:` field. Concretely:

1. **Decide where it lives in the sidebar.** Pages are grouped by what the user is doing (Data / Network / Analyse / More models / Compare & Report / Learn) in `R/helpers/nav_config.R`. Core-pipeline pages gate on each other; "More models" pages (DAG, Batch, Moderated, Relative Importance) run parallel and typically gate only on `rv$data`. Recent examples of each: `mod_relimp.R` and `mod_moderation.R` are both parallel tabs gated only on `rv$data`, deliberately not wired into the symmetric-matrix-assuming Visualise/Stability/Centrality/Communities/Bridge/Predictability pages.
2. **Write pure functions first, at the top level of the file, outside `moduleServer`.** Anything that's a deterministic transformation of already-computed data (a summary table, an orientation check, a p-value correction) belongs in a plain function you can unit-test without touching Shiny at all. `relimp_orient_strengths()`, `build_pairwise_nct_summary()`, and `moderator_condition_grid()` are recent examples — each has a matching `tests/testthat/test-*.R` file that calls the function directly with hand-built matrices, no reactive context involved.
3. **Gate the UI/server on `req(rv$<dependency>)`.** Show an info banner (not a blank page) when the dependency is missing — copy the phrasing style of an existing module's gate (e.g. "Please estimate a network on the Estimate page before visualising.").
4. **Explain the feature in place.** Add an `info_panel(...)` (plain-language text, optional collapsible technical details, references) and, for analyses, an `interpret_note(...)` describing how the result is interpreted and reported. There are no accordion/tab boxes any more. Pull citation keys from `R/helpers/citations.R`'s `REFS` list; add a new entry there if the method isn't already cited, and double-check the DOI against the publisher's page rather than trusting a remembered string — a wrong DOI in a citation is worse than no citation, and this has happened before (an incorrect Fried & Cramer 2017 DOI was caught this way during the Power Check tab's development).
5. **If the module has user-adjustable plot styling**, mirror `input$...` values into `rv$<module>_display_settings` via an `observe({...})` block, and make both the module's own PNG download and the Report & Export page read from that mirror rather than hardcoding parameters. Skipping this is the single most common source of "the report doesn't match what's on screen" bugs.
6. **If the module uses an optional package** (see `DESCRIPTION`'s `Suggests:` and `install_packages.R`'s comments for the current list), guard every code path with `requireNamespace("pkg", quietly = TRUE)` and grey out / explain-and-disable the relevant UI rather than letting it error. Don't add a new hard dependency without discussing it first — every package in `Imports:` is one more thing that must install cleanly on a non-technical user's machine via the one-click launcher scripts.
7. **Log methodologically consequential choices** via `log_decision()` (`R/helpers/decision_log.R`), with `citation_keys` pointing at the relevant `REFS` entries. Re-log on any input change that affects what the user is actually looking at, not just on a single compute-button click — see the Decision Log staleness bug in the README for why.
8. **Wire it into the shell**: an entry in `NAV_GROUPS` (`R/helpers_nav_config.R`: `value`, `label`, `icon`, `needs`, one-sentence `desc`), an entry in `page_ui()` (`R/app_ui.R`), the `<name>Server(id, rv)` call in `app_server()` (`R/app_server.R`), and — if it has a Run button that belongs in the standard analysis — a step in `PIPELINE_STEPS` (`R/mod_pipeline.R`). Start the module UI with `page_header("<value>")` instead of a hand-written heading.
9. **Add a tooltip for every control.** Add one line per input/button/download to `TOOLTIPS` in `R/helpers_tooltips.R` (or rely on a `TOOLTIP_PATTERNS` rule). `tests/testthat/test-tooltips.R` scans every `R/mod_*.R` file and fails if a control is missing one; in the browser, `cleomeMissingTips()` lists anything still untooltipped, including dynamically generated controls. Use `ns("id")` for input IDs so the scan can see them.
10. **No `helper-setup.R` step needed anymore.** Since the golem migration, `tests/testthat/helper-setup.R` no longer manually sources files — `devtools::test()`/`pkgload::load_all()` loads the whole package (in the order your `@include` tags establish) before any test runs, so every function you defined is already visible with no `:::` and no extra wiring. If a new top-level global (like `REFS`/`NAV_ITEMS`) needs something defined earlier, express that with `@include`, not a test-helper edit.
11. **Write `tests/testthat/test-<module>.R`** for every pure function you wrote in step 2. Test the boundary cases explicitly: empty/NULL input, single-row/single-node input, and (where relevant) the exact identity or invariant the function is supposed to preserve — e.g. `test-comparison.R`'s Holm-correction test checks monotonicity of the adjusted p-values, not just that a number comes out.

## The `rv` contract

`rv` is a single shared `reactiveValues()` object; modules never call each other directly. When you add a field:
- Prefix it clearly enough that its owning module is obvious from the name alone (`rv$relimp_*`, `rv$moderation_*`), unless it's a genuinely cross-cutting field like `rv$n_cores` or `rv$decision_log`.
- Initialise it in `app.R`'s `reactiveValues()` block, even if the initial value is `NULL` or `list()` — downstream `req()` gates and default-argument logic both depend on the field existing (as `NULL`) rather than being entirely absent.
- If it's the kind of result that can go stale (recomputed elsewhere invalidates it), add a matching `_est_id` counter and check it the way `rv$centrality_est_id` and friends are checked elsewhere.
- Document it in README.md's "Shared reactive state" table if it's likely to matter to the next person tracing a cross-step bug — this table is the map everyone follows, and letting it drift out of date makes every future debugging session slower.

## Running tests locally

```
Rscript tests/testthat.R
```

...from the project root (same convention as `install_packages.R`). This requires `testthat` and every package in `tests/testthat/helper-setup.R`'s `.required_pkgs` list to be installed — run `Rscript install_packages.R` first if you haven't already. On Windows/Mac you can instead double-click `Run Tests (Windows).bat` / `Run Tests (Mac).command`, which do the same thing and leave a readable summary in the terminal window plus a full log at `tests/last_test_run.log`.

A failing test suite now exits the `Rscript` process with a nonzero status code (this didn't used to be true — see the comment block at the bottom of `tests/testthat.R` if you're wondering why that matters). The GitHub Actions workflow at `.github/workflows/r-tests.yml` runs the same command on every push/PR and relies on that exit code to mark the run red or green.

Not everything is testable in this suite. Anything that calls into a heavy statistical package with real data (`bootnet::estimateNetwork()`, `mgm::mgm()`, `NetworkComparisonTest::NCT()`, etc.) is exercised only by manual testing — run the app, feed it the bundled example data (`R/data/`), and check the output by eye. Don't try to mock these calls; a mocked bootnet result tells you nothing about whether the real integration works, and the pure-function extraction pattern in step 2 above exists specifically so the *logic around* these calls is unit-testable even though the calls themselves aren't.

`tests/testthat/test-shinytest2-workflow.R` is a different category: end-to-end browser-driven UI tests (`shinytest2`), which need a headless Chrome/Chromium via `chromote` in addition to the package itself. `install_packages.R` installs `shinytest2` unconditionally (it's a normal CRAN install, no compilation), so on a machine that's run that script these tests run for real rather than skipping. The test file still calls `skip_if_not_installed("shinytest2")` and skips gracefully if it's somehow missing or a Chrome/Edge/Chromium binary isn't found — so it never breaks the rest of the suite for someone running an older library or a machine with no browser installed. The first time you do run it, expect a one-time snapshot-baseline generation step under `tests/testthat/_snaps/` that you should review before committing — see shinytest2's own "Getting started" documentation for what that looks like.

## Before opening a PR

- Run the full test suite and confirm it's green (or that any new failures are ones you introduced deliberately and are fixing).
- If you touched a shared helper (`download_naming.R`, `result_importance.R`, `apa_export.R`, `network_estimation_core.R`, `citations.R`), grep for every module that sources or calls into it and manually sanity-check each one — these files are relied on app-wide and a change that looks local rarely is.
- If you added a citation, double check the DOI resolves and the citation text (authors/year) matches what the DOI page actually says.
- If you added an `rv` field, confirm it's initialised in `app.R` and documented in the README table.
- If your module has any user-facing plot customisation, confirm the Report & Export report and the module's own PNG download both reflect a changed setting — not just the on-screen render.
- Update `FUTURE_PLANS.md` if you've implemented something listed there, so the list doesn't silently drift out of sync with reality.
- If the module produces a table, add it to `EXPORT_TABLE_SPECS` (`R/helpers/export_tables.R`) and, if it has settings, call `record_analysis()` so the replication script includes it.
- Check both themes: use `var(--cl-*)` CSS tokens, never hard-coded `#fff`/`bg-white` styles.

## Internationalising a module

The app has i18n groundwork (`R/helpers/i18n.R`, `R/i18n/strings_en.R`, `R/i18n/strings_es.R`) but only one module (`mod_powercalc.R`) has actually been migrated to use it — this is deliberate: translating all ~11 modules' worth of inline UI text in one pass would be a large, error-prone undertaking, and the FUTURE_PLANS.md entry this addresses explicitly frames full translation as a bigger structural change than the groundwork itself. If you're migrating another module, follow `mod_powercalc.R` as the worked example:

1. Add every user-facing string the module needs as a new key in `R/i18n/strings_en.R` (and, optionally, `strings_es.R` or a new language file), following the existing `module_key_name` naming convention so keys stay traceable to their source module.
2. Inside the module's server function, create a translator once per render with `t_ <- translator(rv)`, then replace hardcoded strings with `t_("your_key")` calls. Do this at the top of every `renderUI()`/`renderPlot()` etc. that needs translated text — `t_` reads `rv$app_language` fresh each time it's called, so recreating it per-render (not once at module-server startup) is what makes a language switch actually take effect without a page reload.
3. Watch for static UI. A module's `<name>UI(id)` function runs once at app startup, before any session (and therefore `rv`) exists — it cannot read `rv$app_language` and so cannot contain translatable text directly. Any text that currently lives there (a static `h4()` title is the common case) needs to move into a `uiOutput()`/`renderUI()` pair inside the server function instead, exactly like `mod_powercalc.R`'s `pc_title` output. This is a real structural constraint of how Shiny modules work, not a workaround to avoid.
4. Don't feel obligated to translate every sentence of a module's info panels in one pass — translating the title, primary action buttons, and the first sentence or two of the Plain Language tab (as `mod_powercalc.R` does) is enough to prove the language switch works for that module; the rest can follow incrementally.
5. If you add a new target language, review any machine/placeholder translation with a fluent speaker before treating it as production-ready — the bundled `strings_es.R` is explicitly marked as an unreviewed proof of concept, not a finished translation.

## Style notes

- No linter or formatter is enforced; match the surrounding file's spacing and naming conventions rather than introducing a new style within a single file.
- Prefer explicit `package::function()` calls for anything from an optional package (so a missing package produces a clear "object not found"-adjacent error at the `requireNamespace` guard rather than a confusing failure elsewhere), and for any function whose name might otherwise shadow a base R or Shiny function.
- Keep info-panel prose readable by a psychology researcher with no programming background — that's the entire audience this app is designed for. If you're not sure whether a sentence in the "Plain Language" tab is clear enough, it probably needs another pass.
