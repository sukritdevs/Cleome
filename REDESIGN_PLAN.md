# Cleome v3 — UX Redesign Plan

Status: Phase 1 (shell redesign) and Phase 2 (refinement) both delivered; see "Delivered" and "Phase 2".

## 1. Diagnosis of the current app

| Problem | Evidence | Consequence |
|---|---|---|
| 20 top-level tabs in one navbar; overflows at 1440px ("References" clipped) | screenshot of v3 home | Users can't see where they are or what comes next |
| Confusing numbering: 1, 2, *Power Check*, 3, *DAG, Batch, Moderated, RelImp*, 4 … 11 | `app.R` nav order | Numbered "steps" are interleaved with un-numbered alternates |
| 249 hard-coded "Step N" strings in copy | `grep "Step [0-9]"` | Any reordering leaves stale instructions |
| No landing page; first screen is a bare upload card | screenshot | Beginners don't know what the app does or what to do first |
| No global sense of state (dataset, network, stale results) | each module re-implements banners | Running several analyses = hunting through tabs to see what is current |
| Tooltips exist on ~24 elements (`tip_icon`) out of ~350 controls | `[data-bs-toggle=tooltip]` count | Most controls unexplained |
| Every analysis is a manual click chain across 6 tabs | run buttons live inside modules | Re-running on a new dataset/preset is tedious |
| Language selector ("Español (proof of concept)") and GitHub link (`https://github.com`) in the navbar | `app.R` | Half-finished features in primary chrome |
| Diagnostics "Recommended next" button targets `"estimate"`; real tab id is `"estimation"` | `mod_diagnostics.R:46` vs `app.R` | **Dead button** |
| Project delete uses raw `confirm()`; project/autosave restore modal fires for empty sessions | `app.R` | Rough edges |

## 2. Information architecture

Left sidebar, grouped by *what the user is trying to do*, not by module history. Existing tab `value`s are
preserved so every module and test keeps working.

```
HOME            Home (new)               start here, project status, goal cards
DATA            Import  ·  Check Data  ·  Power & Sample Size
NETWORK         Estimate  ·  Visualise  ·  Stability
ANALYSE         Centrality  ·  Communities  ·  Bridge  ·  Predictability
MORE MODELS     Directed (DAG)  ·  Moderated  ·  Relative Importance  ·  Batch
COMPARE/REPORT  Compare Groups  ·  Report & Export  ·  Decision Log
LEARN           Glossary  ·  References
```

* Each item shows a status dot: grey = not started, blue = available, green = done, amber = stale, lock = needs upstream.
* Items that need upstream output are dimmed with a tooltip that says what to do first (gate pattern is unchanged inside modules).
* Numbering removed from labels; copy says "Estimate", not "Step 3".

## 3. Global interaction design

1. **Context bar** (above every page): dataset name · N × p · network method · stability (CS) badge · stale warning · project name with Save.
2. **Home page**: three big goal cards (Explore my data / Build & interpret a network / Compare groups), the workflow checklist with live status, one-click example datasets, saved projects.
3. **Run standard analysis** (multi-analysis accelerator): one button on Home and in the context bar walks Estimate → Centrality → Communities → Bridge → Predictability (optionally Stability), navigating each tab so users see progress, with a progress panel and Cancel.
4. **Projects**: current project name is always visible; Ctrl/Cmd+S saves; unsaved indicator; startup restore prompt only when a *non-empty* autosave exists.
5. **Command search** (Ctrl/Cmd+K): jump to any page by name.
6. **Keyboard/accessibility**: focus-visible rings, tooltips on focus, sidebar is a real `<nav>` with `aria-current`.
7. **Dark mode** as first-class theme (CSS variables), not an override list.

## 4. Visual design system

* Single token set in `:root` / `[data-theme=dark]`: 4/8px spacing scale, 8/12px radii, soft shadows, one accent (#2F6FED-ish blue kept close to the existing brand `#3498db` family), semantic status colours.
* Page header component (`page_header()`): title, one-sentence purpose, "what you need first" chips. Replaces the numbered `h4`.
* Cards: quieter borders, sticky action bars for primary "Run" buttons, consistent spacing.
* Type: Inter, 14px base, clear scale.

## 5. Tooltip system ("a tooltip for every single thing")

* `R/helpers/tooltips.R`: one dictionary keyed by `module-id` (exact) plus regex fallbacks (`dl_*_png`, `*_colour`, sizes…).
* `www/js/tooltips.js`: after any render, finds every input label / button / download link / nav item / tab and attaches an ⓘ (labels) or native Bootstrap tooltip (buttons/links). Keyboard-focusable.
* Dev check: `window.cleomeMissingTips()` lists controls with no tooltip; a headless crawl asserts the list is empty for every page.

## 6. Functionality audit → fixes

Method: (a) run the existing testthat suite for a baseline; (b) headless-browser crawl of every page with the bundled example data, capturing server-log errors and console errors; (c) targeted code review of navigation, projects/autosave, and cross-module state. Findings and fixes are recorded in "Delivered".

## 7. Execution order

1. Baseline tests + crawl.  2. Design tokens + shell (sidebar, context bar, Home).  3. Tooltip system + dictionary.
4. Copy pass ("Step N" → names) and page headers.  5. Pipeline runner.  6. Bug fixes from audit.  7. Re-run tests + crawl, screenshots, update docs.

---

## Delivered

**Shell & IA** — left sidebar in six intent-based groups; Home page (example datasets, goal cards, live workflow list, recent projects); context bar (dataset, network, CS badge, stale warning); status dots with lock hints; Ctrl/Cmd+K page search; Ctrl/Cmd+S save; light/dark theme (follows OS, remembered); collapsible rail; mobile drawer. Page ids are unchanged. Numbered "Step N" copy (≈120 strings) now names the page.

**Tooltips** — 330 dictionary entries + pattern rules; every input label gets an ⓘ, every button/download/inner tab a hover+focus tooltip; unit test scans all modules and fails on a missing one; `cleomeMissingTips()` covers dynamic controls (verified 0 missing on every page).

**Multi-analysis workflow** — "Run standard analysis" (Estimate → Centrality → Communities → Bridge → Predictability, optional bootstrap steps) with live progress and cancel; numeric non-ID variables are now included by default on load/upload (previously 0 variables were included, so nothing could run until users ticked and saved); projects: current name always visible, unsaved indicator, one-key save, confirm-before-delete dialog.

**Bugs found and fixed**

| # | Bug | Effect | Fix |
|---|---|---|---|
| 1 | Diagnostics "Recommended next" targeted `"estimate"` (real id `"estimation"`) | dead button | id fixed + alias table + test that every `next_step_card()` target is real |
| 2 | Report → Centrality CSV/Excel/LaTeX and "Download all (.zip)" called `round()` on a data frame with a character `Node` column (also bridge table in the zip) | HTTP 500 / no file | `round_numeric_cols()` |
| 3 | `restore_ui_state()` passed `ns(id)` to `update*Input()` inside a module | project/autosave restore never restored plot settings in DAG, Centrality, Bridge, Predictability, Visualise, Compare (silent) | pass un-prefixed id (verified 11 → 15 round trip) |
| 4 | Autosave was one shared file in `tempdir()` | on a shared server one user could be offered another user's data; on desktop it only survived within one R process | per-browser private file in the project store; prompt only when it contains data |
| 5 | `layout_columns(tagList(...))` flattened into several grid cells | large blank gaps on Import/Estimate and other pages | `layout_compat.R` wrapper |
| 6 | Wide DataTables forced the page wider than the viewport | horizontal page scroll | grid tracks may shrink |
| 7 | Failed/empty downloads gave a blank or 500 page | silent failure | `safe_download()` reports the error / "nothing to download yet" |
| 8 | Full report defaulted to omitting communities/bridge even when computed | thinner default report | sections auto-tick when their results exist |
| 9 | Half-finished chrome in the primary nav: "Español (proof of concept)" selector and a placeholder `https://github.com` link | confusing | removed from the shell (i18n code remains) |
| 10 | The shinytest2 workflow tests had never executed (self-skipped) and would have failed: set `main_nav` instead of navigating; used screenshots without a `variant`; pkgload stalled estimation | no real E2E coverage | rewritten; 5 E2E tests now pass, including the pipeline |

**Verification** — 138 unit tests + 5 headless-browser E2E tests pass; crawl of all 20 pages: 0 JS errors, 0 server errors, 0 missing tooltips.

**Known limitations / suggestions**
- The project store is per machine. On a shared multi-user server all users would see the same saved-project list; add per-user namespacing before multi-tenant deployment.
- "Full report (PDF)" needs a Chrome/Edge install (pagedown) and was not verified end to end here.
- Comparison, Batch and Moderated pages were only smoke-tested (they render and gate correctly; not driven through a full run).
- Estimation-time module UIs are still numerous; a future pass could fold rarely used plot-style controls into "Advanced" accordions.


---

# Phase 2 — Refinement pass (delivered)

Focus: remove friction found in daily use, make every claim citable, and make outputs publication-ready.

## Shell and theming
- Sidebar follows the light theme (theme-aware CSS variables) and is no longer clipped: the footer (Projects / Save / Theme / Collapse) used to be squashed by flex shrinking at 900 px height and is now always fully visible.
- Dark-mode audit: hard-coded white/grey inline styles (variable rows, batch group assignment, community picker) now use `--cl-*` tokens; `bg-light` / `bg-white` / inline `background:#fff` have dark overrides. Every page was screenshot-checked in both themes.
- "Recommended next" cards removed (the sidebar and Home show what comes next).
- Green sidebar dot: a page is green when its result exists, or (review-only pages such as Check Data, Power, Decision Log) once it has been visited (`rv$visited`).
- Top bar "Save project" clarified; variable setup and manual community assignment now apply automatically (no Save buttons), using shape/epoch counters so widgets do not re-render while typing.
- Check Data: previous/next stepper with arrow keys.

## Explanations, citations and interpretation
- Accordion "Plain Language / Technical Details / References" boxes replaced by flat in-page text (`info_panel()`), plus `interpret_note()` blocks describing how each analysis is interpreted and reported (edge accuracy: mean CI width and range, CS-coefficients, centrality, bridge, predictability, moderation, relative importance, batch).
- Citation infrastructure: `REFS` registry with Crossref-verified DOIs (several previously wrong DOIs were corrected), `linkify_citations()` and a JS auto-linker so any "Author (year)" text becomes a link; popovers with references on claims in tooltips (Power page simulation check, search range, "suggest a range").
- Raw centrality is the default view, with a cited recommendation to report raw alongside standardised scores (Burger et al., 2023); 2-step expected influence cited.
- Removed an unverifiable predictability threshold claim.

## Per-page changes
- Stability: publication-ready APA tables with copy buttons; plain publication-style HTML report.
- Communities: explicit "Create a new community" panel. Predictability: highest/lowest R² use chosen labels.
- DAG: node-structure and comparison-to-undirected content integrated; CSV button placement fixed.
- Moderated Networks: renamed; `dimnames` error fixed (`mgm::condition()` returns an unnamed array); content integrated.
- Relative Importance: full plot options restored, labels instead of raw names, usage/interpretation/reference content, download button no longer overlaps the table footer.
- Batch: rebuilt around `batch_core.R` — preset picker no longer clipped, NCT by data column or random split-half with the Compare page's test options, full DAG option set, any centrality measure raw/z, undistorted result images, full plot options.
- Compare Groups (NCT): renamed; random split-half option with a limited-use notice.
- Decision Log tab order: Flow Chart, Reporting-Standards Compliance, Decision Log.

## Reports and export
- Methods paragraph rebuilt section by section from what was run, with hyperlinked citations.
- Replication script is generated from `rv$analysis_params` (exact UI values, including plot and DAG options; only analyses that were run). A bug where a missing missing-data method broke script generation (and therefore the zip) was found and fixed in testing.
- Export tables: registry of 19 tables (CSV / Excel / LaTeX), including moderated, relative importance and NCT results; bridge centrality exports beyond LaTeX.
- Full analysis report (HTML/PDF) restructured with methods, APA tables, figures and references; zip and bundle include every available table and figure.
- Projects: shown storage location; download a project as a `.cleome` file and open it again by upload.

## Verification
- The whole suite passes (511 expectations, including the 5 browser workflow tests); full page crawl in both themes; Batch (centrality, bridge, DAG, NCT), Compare random split-half, Moderated network and all Report & Export downloads exercised in a real browser session.
