# Cleome — A Network Analysis Tool

A single-file-entry, module-based R Shiny application for psychological network analysis. It wraps the standard R network-analysis ecosystem (`qgraph`, `bootnet`, `EGAnet`, `networktools`, `bnlearn`, `mgm`, `IsingFit`, and related packages) in a guided, educational, point-and-click interface aimed at psychology researchers who don't write R code themselves, while still producing analyses and manuscript exports that hold up to methodological scrutiny (Epskamp et al., 2018; Burger et al., 2023).

There is no build step and no separate frontend process. The whole app is R + Shiny, launched from one entry point, `app.R`.

## Quick start

### One-click setup and launch (recommended for non-R-users)

Two double-clickable launcher scripts live in the project root, one per platform:

- **Windows**: `Setup and Run Cleome (Windows).bat` (needs `setup_and_run.ps1` sitting next to it — both files must stay together).
- **macOS**: `Setup and Run Cleome (Mac).command`.

Double-click the one for your platform. It will: find R on the computer, or offer to download and install it automatically if it isn't there (via the official CRAN installer on Windows, or Homebrew/CRAN on macOS); install every package the app needs (`install_packages.R` — safe and fast to re-run, since it skips anything already installed); then launch the app and open it in the default browser. Keep the window open while using the app; closing it stops the app. Re-running the script later just re-checks packages (fast) and relaunches.

On macOS, the first double-click may be blocked by Gatekeeper ("cannot be opened because it is from an unidentified developer") — right-click (Control-click) the file, choose **Open**, then confirm **Open** in the dialog. This is only needed once.

### Manual setup (if you already work in R/RStudio)

```r
# First-time setup — installs every required/optional package (run once)
source("install_packages.R")

# Launch the app
shiny::runApp("app.R")
```

`R/setup/packages.R` is auto-sourced at the top of `app.R` and will install any missing *required* packages on startup, so the app can also self-bootstrap on a fresh machine (optional packages — see below — are not force-installed this way).

## What the app does, end to end

### The app shell

Navigation is a left sidebar grouped by intent (**Data** · **Network** · **Analyse** · **More models** · **Compare & Report** · **Learn**), plus a **Home** page with example datasets, goal cards and live workflow progress. Each sidebar entry has a status dot: grey ring = not started, blue = ready, **green = done**, amber = out of date, dashed = needs an earlier step. A page turns green when its result exists (network estimated, centrality computed, ...) or, for review-only pages such as Check Data, once you have opened it. A context bar above every page shows the loaded dataset, the fitted network and the CS-coefficient.

- **Run standard analysis** (Home / top bar) runs Estimate → Centrality → Communities → Bridge → Predictability (optionally the bootstrap steps) in one click (`R/modules/mod_pipeline.R`).
- **Tooltips**: every input, button, download link and inner tab has a plain-language tooltip (`R/helpers/tooltips.R`, `www/js/tooltips.js`); claims that rest on literature carry a hyperlinked citation popover. A unit test fails when a control is added without a tooltip.
- **Explanations live in the page**, not in accordion boxes: each analysis has a short "About" text, a "How it is interpreted / reported" block (`interpret_note()`, based on the reporting guidance in Burger et al., 2023 and Epskamp et al., 2018) and a linked reference list.
- **Ctrl/Cmd + K** jumps to any page; **Ctrl/Cmd + S** saves the project. Light and dark themes follow the OS by default and can be toggled in the sidebar.
- Page ids are stable (`import`, `estimation`, `visualize`, ...); the sidebar and its order live in `R/helpers/nav_config.R`.

### Saving and loading projects

Everything you have imported, set up and computed can be kept in three ways:

1. **Autosave** — a private per-browser copy is kept every few minutes and offered again on the next launch.
2. **Projects (in the app's own folder)** — the **Projects** / **Save** buttons store named projects under `tools::R_user_dir("Cleome", "data")` on the computer running the app (the Projects window shows the exact folder).
3. **Project files** — in the Projects window, **Download current project (.cleome)** saves a single file you can back up, move to another computer or share; **Open a project file…** loads it again. Each stored project also has a **File** button to download it.

Variable setup (types, groups, labels, inclusion) and manual community assignment are applied automatically as you edit — there is no separate save step for them.

### The analysis pages

1. **Import** — load a dataset (CSV/XLSX/SPSS/Stata/RDS via `rio`), set each variable's type, group, label and inclusion, and choose how to handle missing data. Named variable presets can be saved for Batch and Compare.
2. **Check Data** — per-variable distribution checks, a step-through variable viewer (arrow buttons / arrow keys), redundancy check (`networktools::goldbricker`) and a summary table.
3. **Power & Sample Size** — N:p heuristics and a simulation-based check (`powerly`) with cited guidance on performance measures.
4. **Estimate** — EBICglasso, unregularised partial correlations, Ising, MGM, correlation and BGGM networks.
5. **Visualise** — publication-style network plots with full styling control.
6. **Stability** — bootstrapped edge accuracy and case-dropping centrality stability (CS-coefficients), with publication-ready APA tables (click-to-copy) and a plain publication-style HTML report.
7. **Centrality** — strength, betweenness, closeness, expected influence (1- and 2-step); raw values are the default view and standardised scores are optional, following the recommendation to report raw centrality alongside z-scores (Burger et al., 2023).
8. **Communities** — walktrap, spinglass, Louvain, Leiden, Infomap, EGA or manual assignment; "Create a new community" is a separate, explicit panel.
9. **Bridge** — bridge centrality (`networktools::bridge`), exportable as CSV/Excel/LaTeX.
10. **Predictability** — node R² via `mgm`, shown with the node labels you chose.
11. **Directed (DAG)** — `bnlearn` hill-climbing (single or bootstrap-averaged) and PC (`pcalg`), with node-structure table and comparison to the undirected network.
12. **Moderated Networks** — `mgm` moderated network models (networks conditioned on −1 SD / mean / +1 SD of a moderator).
13. **Relative Importance** — LMG-based directed-strength networks with the same plot options as the other network pages.
14. **Batch** — one network per saved variable preset, with optional centrality (any measure, raw or z), bridge, predictability, stability, a full DAG option set and NCT (split by a data column or random split-half), each with the same options as the single-analysis pages.
15. **Compare Groups (NCT)** — Network Comparison Test for a two-group split, a **random split-half** (replicability check, with a notice about its limited use), all-pairs multi-group, cross-dataset and sub-network comparisons, plus bridge/standard centrality comparisons.
16. **Report & Export** — methods paragraph draft, dynamic R replication script, export tables, full HTML/PDF/Word reports, the download-everything zip and the reproducibility bundle (see below).
17. **Decision Log** — three tabs: Decision Flow Chart, Reporting-Standards Compliance, Decision Log.
18. **Glossary** / **References** — plain-language definitions and a DOI-linked bibliography.

### Reporting and export (Report & Export)

- **Methods paragraph** — assembled section by section from what was actually run (`R/helpers/methods_text.R`: sample and variables, missing data, estimation, visualisation, centrality, communities, bridge, predictability, stability, DAG, comparison, moderation, software), with hyperlinked citations and a reference list.
- **R replication script** — `build_replication_script(rv)` (`R/helpers/replication_script.R`). Each page records its exact settings with `record_analysis(rv, key, params)` into `rv$analysis_params`; the script includes only analyses that were run, with the same values as the UI, including plot and DAG options.
- **Export tables** — every table is defined once in `EXPORT_TABLE_SPECS` (`R/helpers/export_tables.R`) and offered as CSV, Excel and LaTeX: variable setup, descriptives, weight matrix, edge list, node summary, centrality, communities, bridge, predictability, edge accuracy (+ summary), CS-coefficients, DAG edges and node structure, moderated edge changes, relative importance, NCT results, batch summary and the decision log.
- **Full analysis report** — a structured HTML report (and PDF via `pagedown`) built by `build_full_report_html()` (`R/helpers/full_report.R`) with the methods text, APA-style tables, embedded figures and references; section selection is driven by `REPORT_SECTION_CHOICES`.
- **Download all (.zip)** — figures, every available table, reports, replication script, session info and a README. The **Reproducibility bundle** additionally contains the session `.rds`.

## Architecture

### Module system

Every page is a self-contained Shiny module in `R/modules/` defining `<name>UI(id)` and `<name>Server(id, rv)`. All files are `source()`-d once into the global environment from `app.R` and wired together in the server function.

| Page | Module file | Server ID |
|------|------------|-----------|
| Home | `mod_home.R` | `"home"` |
| Import | `mod_import.R` | `"import"` |
| Check Data | `mod_diagnostics.R` | `"diag"` |
| Power & Sample Size | `mod_powercalc.R` | `"powercalc"` |
| Estimate | `mod_estimation.R` | `"est"` |
| Directed (DAG) | `mod_dag.R` | `"dag"` |
| Batch | `mod_batch.R` | `"batch"` |
| Moderated Networks | `mod_moderation.R` | `"moderation"` |
| Relative Importance | `mod_relimp.R` | `"relimp"` |
| Visualise | `mod_visualization.R` | `"viz"` |
| Centrality | `mod_centrality.R` | `"cen"` |
| Stability | `mod_stability.R` | `"stab"` |
| Communities | `mod_communities.R` | `"comm"` |
| Bridge | `mod_bridge.R` | `"bridge"` |
| Predictability | `mod_predictability.R` | `"pred"` |
| Compare Groups (NCT) | `mod_comparison.R` | `"comp"` |
| Report & Export | `mod_reporting.R` | `"rep"` |
| Decision Log | `mod_decisionlog.R` | `"decisionlog"` |
| Standard analysis pipeline | `mod_pipeline.R` | `"pipeline"` |

### Shared reactive state (`rv`)

All modules communicate exclusively through one `reactiveValues` object, `rv`, created in `app.R` (`server` function) and passed into every module server. Modules never talk to each other directly — they read and write fields on `rv`. This keeps each module independently understandable, at the cost of `rv` being the one place you must check when tracing a cross-step bug.

Key fields, grouped by pipeline stage:

- **Data**: `rv$data` (raw import) → `rv$data_processed` (after missing-data handling) → `rv$analysis_data` (final analysis-ready frame); `rv$var_manifest` (per-variable type/group metadata); `rv$missing_method`, `rv$mice_*` (multiple-imputation state).
- **Network (main pipeline)**: `rv$network_object`, `rv$weight_matrix`, `rv$node_names`, `rv$network_method`, `rv$estimation_params`. Every downstream module gates its UI/server on `req(rv$network_object)` (or `rv$weight_matrix`).
- **DAG (separate pipeline)**: `rv$dag_object`, `rv$dag_adjacency`, `rv$dag_node_names`, `rv$dag_hc_bootstrap` (flags whether the two-figure bootstrap-averaged presentation or the single-fit presentation is active), `rv$dag_boot_strength`/`rv$dag_arc_strength`, `rv$dag_display_settings` (mirrors the live plot-customization sliders so reports match the screen exactly).
- **Batch Networks**: `rv$batch_networks` — a list of independently-estimated networks, one per variable preset.
- **Centrality / Bootstrap / Communities / Bridge / Predictability**: `rv$centrality_df`, `rv$r2_values`, `rv$boot_accuracy`, `rv$boot_stability`, `rv$cs_coefficients`, `rv$community_membership`/`rv$community_labels`/`rv$community_colors`, `rv$bridge_result`, `rv$goldbricker`.
- **Comparison**: uses the group columns defined by `rv$group_defs` (set in Step 1).
- **Cross-cutting**: `rv$n_cores` (parallel worker count, detected at startup — always use this, never a hardcoded number, in any `bootnet`/`EGAnet` call that accepts `ncores`), `rv$decision_log` (append-only methodological trail), `rv$*_display_settings` (per-module mirrors of live plot styling so Step 11's report and every standalone download reproduce exactly what's on screen), `rv$*_est_id` counters (used to detect and flag stale results after upstream inputs change).

### Helpers (`R/helpers/`)

| File | Purpose |
|------|---------|
| `info_panels.R` | `info_panel(id, plain, technical, references, warning, debate)` — the triple-layer (Plain Language / Technical Details / References) accordion card shown on every feature throughout the app. |
| `citations.R` | Central `REFS` list of citation strings/DOIs, reused by `info_panel()` calls and the Decision Log/References tab. |
| `misconceptions.R` | Renders misconception-warning banners triggered by specific user actions (e.g. interpreting network edges causally). |
| `decision_log.R` | `log_decision()` and related helpers — appends a timestamped, cited entry to `rv$decision_log`. |
| `network_estimation_core.R` | Shared estimation logic used by both the main Estimate step and Batch Networks, so the two pipelines can't silently drift apart. |
| `variable_presets.R` | Save/recall named variable-subset presets (used by Batch Networks and elsewhere). |
| `download_naming.R` | The shared filename convention for every download in the app — see below. |
| `result_importance.R` | Classifies every reportable result into a 3-tier importance ranking (main text / supplementary / other) for the APA export, grounded in Burger et al. (2023) and the app's existing citation base. |
| `apa_export.R` | Builds the full APA 7 Word document (`officer`/`flextable`), including the 3-tier Results-section structure and explicit A4 page-geometry/width enforcement. |
| `ux_helpers.R` | Misc small UI helper functions shared across modules. |

`R/utils.R` (sourced before every helper/module) defines the `%||%`/`%||ne%` null-coalescing operators and the app's shared colour palettes (`APP_PALETTE`, colourblind-safe `CB_SAFE_PALETTE`).

### Static assets (`www/`)

- `custom.css` — app-wide styling (Bootstrap 5 / bootswatch "flatly" theme overrides), including the `.vcl-wrap`/`.vcl-item` bulk variable-checklist widget reused by Step 1 (group assignment) and Step 7 (community assignment).
- `js/ui_helpers.js` — checklist select-all/select-none and other shared UI behaviours.
- `js/picker_shiftclick.js` / `js/switch_shiftclick.js` — shift-click multi-select for colour pickers and toggle switches.
- `js/app_ux.js` — misc UI/UX utilities (autosave indicator, etc.).
- `js/var_search.js` — variable-list search/filter box behaviour.

### Example data (`R/data/`)

`phq9_example.rds`, `gad7_example.rds`, `combined_example.rds`, `synthetic_example.rds`; `generate_examples.R` regenerates them.

## Key design patterns

**Gate pattern.** Every module that depends on upstream output guards its entire UI/server with `req(rv$<dependency>)` and shows an explanatory info banner when the dependency is absent (e.g. "Please estimate a network in Step 3 before visualising."). New features must preserve this — don't let a module render into a broken/half-initialised state.

**Triple-layer info panel.** Every feature includes an `info_panel(...)` call with three tabs: Plain Language, Technical Details, References (optionally `warning=`/`debate=` for known controversies or common misinterpretations). This is the app's core "educational GUI" mechanism and should be treated as mandatory for new features, not optional polish.

**Display-settings mirroring.** Any module with user-adjustable plot styling (Visualise, Centrality, Bridge, Predictability, DAG) mirrors its live `input$...` values into a corresponding `rv$<module>_display_settings` list via an `observe({...})` block. Step 11's report and every module's own PNG download read from this mirror (falling back to sane defaults if absent) instead of hardcoding plot parameters — this is what makes "what you see on screen" and "what ends up in the exported figure" guaranteed to match.

**Lexical scoping / top-level promotion.** Functions defined at a module file's top level (outside any `moduleServer` call) are visible to every other module in the app, since all files share one global environment. Functions nested inside `moduleServer` are private to that module instance. When a piece of drawing/computation logic needs to be reused by a different module (most commonly: Step 11's report reusing a plotting function originally written only for its own module's screen render), it must be promoted to the top level rather than duplicated. Current examples: `draw_static_network_plot()` (mod_visualization.R), `plot_dag()`/`plot_dag_publication()`/`build_dag_edge_list()` (mod_dag.R), `log_centrality_scaling_choice()` (mod_centrality.R), `diagnose_bootstrap_failure()`/`diagnose_group_comparison_failure()` (mod_stability.R / mod_comparison.R), `compute_dist_stats()` (mod_diagnostics.R).

**Optional packages.** `NetworkComparisonTest`, `BGGM`, `leiden`, `threejs`, `plotly`, `DiagrammeR`, `pcalg`, `bnlearn`, and `huge` are all optional (see `DESCRIPTION`'s `Suggests:` list). Any code path using one of them must check `requireNamespace("pkg", quietly = TRUE)` first and grey out / explain-and-disable the relevant UI when the package isn't installed, rather than crashing.

**Stale-result tracking.** Each pipeline stage keeps an `_est_id` counter (e.g. `rv$centrality_est_id`) that increments whenever its inputs change. Downstream displays compare their own cached ID against the current one to warn the user their view no longer reflects the current data/settings, instead of silently showing outdated results.

**Decision log as a first-class citizen.** Nearly every consequential methodological choice (missing-data method, network-estimation method and tuning parameter, centrality-scaling choice, bootstrap seed and iteration count, DAG algorithm and score function) is logged via `log_decision()` at the moment it's made — not just once, but re-logged whenever the user changes a relevant display/input afterward, so the log never goes stale relative to what was actually examined in the session (a past bug — see below).

## Filename and reporting conventions

### Download filenames

All ~60 download buttons across the app share one convention (`R/helpers/download_naming.R`), in three tiers:

- `fig_filename(rv, key, desc, ext)` → `"Figure <n> - <Description> (<date>).<ext>"` for the app's core, fixed-position manuscript figures (network plot, centrality, edge accuracy, edge difference, stability, bridge, predictability, DAG). `<n>` is computed by `fig_number_for_key()`, which is gap-free (a not-yet-computed earlier figure doesn't leave a hole) and uses the *exact same* gating logic as the Report & Export figure bundle, so a figure downloaded standalone from its own step and the same figure downloaded again inside the Report & Export bundle always carry the identical "Figure N".
- `table_filename(rv, key, desc, ext)` → `"Table <n> - <Description> (<date>).<ext>"`, same idea for the app's numbered tables (weight matrix, centrality, bridge, communities, etc.).
- `plain_filename(desc, ext)` → `"<Description> (<date>).<ext>"` for anything without one fixed manuscript slot (Compare Groups outputs, which vary by which two groups were compared; Batch Networks/Full Analysis per-preset outputs; decision logs; the bundle/report files themselves).

All three route through `slugify()`, which produces plain, legible, natural-language filenames (ordinary spaces, not `Title_Case_With_Underscores`) while still stripping characters illegal on Windows/macOS.

### APA 7 export structure

The Report & Export page's Word document (`build_apa_report_docx()` in `apa_export.R`) enforces A4 page geometry and content-width capping (via `flextable::fit_to_width()`) so no table or figure ever overflows the page, and organises the Results section into three importance-ranked parts (`R/helpers/result_importance.R`), grounded in Burger et al. (2023) "Reporting standards for psychological network analyses in cross-sectional data" (*Psychological Methods*, 28(4), 806-824) plus the app's existing citation base:

1. **Main Text — Essential Results**: everything that must appear in the body of a manuscript. For results whose *full* table/figure more properly belongs in supplementary materials but whose *summary statistic* must still be reported in-text (e.g. mean bootstrap CI width, CS-coefficients, mean/range of R²), only that summary sentence is printed here, with a pointer to the corresponding supplementary item.
2. **Supplementary Materials**: full tables/figures for results that are expected/recommended supporting material but not required in the main body.
3. **Other Results**: everything else, in descending order of importance, each with a plain-language note — including an explicit "not typically reported in the literature" caveat where applicable — rather than silently omitting or silently over-elevating a result with no clear precedent.

Figure/table numbering in the docx is looked up via the same `fig_number_for_key()`/`table_number_for_key()` used for standalone downloads, so numbering never diverges between "download this figure directly" and "this figure inside the generated report," regardless of which of the three sections it ends up in.

## Known past bugs worth knowing about (fixed, but instructive)

- A network with many edges silently overrode the bootstrap-CI plot's "text size" slider via a hardcoded `min(text_size, auto_cap)` clamp — fixed by making the auto-adjustment a one-time slider *default* set only when new results load, never a per-render clamp. If a slider "stops working" only for certain data, suspect a runtime clamp like this one.
- The Decision Log's Expected-Influence-scaling compliance check reads log entries written only at compute-button-click time; toggling the raw/z/both display afterward without recomputing left the log stale. Fixed by adding a dedicated `observeEvent` on the display toggle itself. Generalise this: any log/report that summarises "what the user viewed" must be re-triggered by every input that changes what's viewed, not just the compute button.
- The APA report's DAG section and the network/DAG plot download paths originally called their plotting functions with hardcoded defaults instead of the user's live styling choices, because those choices existed only as private `input$...` values inside their own module. This is the motivating case for the "display-settings mirroring" pattern described above.

## Testing and development

- No build step: edit a file and restart the app.
- `tests/testthat/` holds unit tests for pure helpers plus browser (shinytest2) workflow tests. Run everything with `Run Tests (Windows).bat` / `Run Tests (Mac).command`, or `testthat::test_dir("tests/testthat")`. Browser tests need Chrome or Edge (`CHROMOTE_CHROME`) and `NOT_CRAN=true`.
- The tooltip-coverage test fails when a module adds a control without a tooltip; the citation and export tests guard the registries.
- See `CONTRIBUTING.md` for the checklist when adding a feature, `REDESIGN_PLAN.md` for the design record and what changed in each overhaul, `WALKTHROUGH.md` for a worked example, `DEPLOYMENT.md` for hosting and `FUTURE_PLANS.md` for open ideas.
