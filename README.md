# Cleome — A Network Analysis Tool

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25456346.svg)](https://doi.org/10.5281/zenodo.25456346)

**Try it in your browser, with nothing to install:** <https://sukritdevs.github.io/cleome-lite/>. The browser version runs entirely on your own computer, so your data never leaves it. It is slower (one thread, so bootstraps take longer) and leaves out the few methods whose packages do not run in the browser (Bayesian networks via bnlearn, huge and BGGM). For those, or for large datasets, install the desktop version below.

## TL;DR — how to start (Windows)

No programming or R knowledge needed. You only need an internet connection.

1. **Download** — on this page, click the green **Code** button → **Download ZIP**.

   ![Step 1a: the green Code button at the top right of the file list](docs/screenshots/step1a-code-button.png)

   ![Step 1b: Download ZIP at the bottom of the Code menu](docs/screenshots/step1b-download-zip.png)

2. **Unzip** — in your Downloads folder, right-click the ZIP → **Extract All…** → **Extract**.
   (Don't run anything from inside the ZIP itself; it won't work.)
3. **Start** — open the extracted folder and double-click **`Setup and Run Cleome (Windows)`**.
   - If a blue *"Windows protected your PC"* box appears: click **More info** → **Run anyway**.
   - If it asks *"Download and install R automatically now?"*: press **Enter**.
   - If Windows asks *"Do you want to allow this app to make changes?"* (for R): click **Yes**.
4. **Wait** — the **first** start installs everything and takes about **5–15 minutes**. It may look stuck for a few minutes at a time; that's normal. Leave the black window open.
5. **Use it** — Cleome opens in your web browser by itself. Click **Try an example dataset** to explore.

   ![Step 5: Cleome's home page, with the Try an example dataset button](docs/screenshots/step5-cleome-opens.png)

Next time, just double-click the same file again — it starts in under a minute. Closing the black window closes Cleome.

On a Mac, use `Setup and Run Cleome (Mac).command` instead (see *Quick start* below).

---

A single-file-entry, module-based R Shiny application for psychological network analysis. It wraps the standard R network-analysis ecosystem (`qgraph`, `bootnet`, `EGAnet`, `networktools`, `bnlearn`, `mgm`, `IsingFit`, and related packages) in a guided, educational, point-and-click interface aimed at psychology researchers who don't write R code themselves, while still producing analyses and manuscript exports that hold up to methodological scrutiny (Epskamp et al., 2018; Burger et al., 2023).

There is no build step and no separate frontend process. The whole app is R + Shiny, packaged as a [golem](https://github.com/ThinkR-open/golem)-structured R package (`Cleome`) and launched via `run_app()`.

Note on paths below: this README predates the golem migration in some of its inline path references. Where you see `R/helpers/foo.R` or `R/modules/mod_bar.R`, the actual file is now `R/helpers_foo.R` or `R/mod_bar.R` — golem requires a flat `R/` directory (no subfolders), so every helper/module file was renamed with a prefix instead of living in a subfolder. The content and purpose described are unchanged.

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

# Launch the app (dev-style: no full package install needed)
pkgload::load_all(".")
run_app()
```

## What the app does, end to end

### The app shell

Navigation is a left sidebar grouped by intent (**Data** · **Network** · **Analyse** · **More models** · **Compare & Report** · **Learn**), plus a **Home** page with example datasets, goal cards and live workflow progress. Each sidebar entry has a status dot: grey ring = not started, blue = ready, **green = done**, amber = out of date, dashed = needs an earlier step. A page turns green when its result exists (network estimated, centrality computed, ...) or, for review-only pages such as Check Data, once you have opened it. A context bar above every page shows the loaded dataset, the fitted network and the CS-coefficient.

- **Run standard analysis** (Home / top bar) runs Estimate → Centrality → Communities → Bridge → Predictability (optionally the bootstrap steps) in one click (`R/modules/mod_pipeline.R`).
- **Tooltips**: every input, button, download link and inner tab has a plain-language tooltip (`R/helpers/tooltips.R`, `www/js/tooltips.js`); claims that rest on literature carry a hyperlinked citation popover. A unit test fails when a control is added without a tooltip.
- **Explanations live in the page**, not in accordion boxes: each analysis has a short "About" text, a "How it is interpreted / reported" block (`interpret_note()`, based on the reporting guidance in Burger et al., 2023 and Epskamp et al., 2018) and a linked reference list.
- **Ctrl/Cmd + K** jumps to any page; **Ctrl/Cmd + S** saves the project. Cleome opens in light mode; switch to dark with the **Theme** button in the sidebar (your choice is remembered).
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
5. **Visualise** — interactive and publication-preview network figures from one shared style spec: drag nodes, any value in every size/width box, presets, and exports (PNG/TIFF up to 1200 dpi, SVG, PDF) that always match the preview.
6. **Stability** — bootstrapped edge accuracy and case-dropping centrality stability (CS-coefficients), with publication-ready APA tables (click-to-copy) and a plain publication-style HTML report.
7. **Centrality** — strength, betweenness, closeness, expected influence (1- and 2-step); raw values are the default view and standardised scores are optional, following the recommendation to report raw centrality alongside z-scores (Burger et al., 2023).
8. **Communities** — walktrap, spinglass, Louvain, Leiden, Infomap, EGA or manual assignment; "Create a new community" is a separate, explicit panel.
9. **Bridge** — bridge centrality (`networktools::bridge`), exportable as CSV/Excel/LaTeX.
10. **Predictability** — node R² via `mgm`, shown with the node labels you chose.
11. **Directed (DAG)** — `bnlearn` hill-climbing (single or bootstrap-averaged) and PC (`pcalg`), with node-structure table and comparison to the undirected network.
12. **Moderated Networks** — `mgm` moderated network models (networks conditioned on −1 SD / mean / +1 SD of a moderator).
13. **Relative Importance** — LMG-based directed-strength networks with the same plot options as the other network pages.
14. **Batch** — one network per saved variable preset, with optional centrality (any measure, raw or z), bridge, predictability, stability, a full DAG option set and NCT (split by a data column or random split-half), each with the same options as the single-analysis pages.
15. **Compare Groups (NCT)** — Network Comparison Test for a two-group split, a **random split-half** (replicability check, with a notice about its limited use), all-pairs multi-group, cross-dataset and sub-network comparisons, plus bridge/standard centrality comparisons. A **Difference matrix** tab shades only the variable pairs (or network edges) where two groups really differ: click a cell to see both groups side by side. Correlations use Fisher's z (with optional Holm/FDR correction); network edges use the permutation test's edge-wise p-values.
16. **EGA pipeline** — the Anyan et al. (2026) workflow for a questionnaire: split the sample in three, exploratory factor analysis (`psych`: WLS, polychoric, promax, parallel analysis), exploratory graph analysis (`EGAnet`: EBICglasso + Walktrap, parametric or resampling bootstrap, item stability, structural consistency, network loadings, TMFG + Louvain sensitivity), a final structure from both (optionally also testing an expected structure, taken from your Import groups or typed in on the page, as an extra confirmatory model), confirmatory factor analysis with WLSMV (`lavaan`), reliability (alpha, composite reliability, AVE, MSV), validity correlations and incremental validity, measurement invariance for ordinal items (Wu & Estabrook, via `semTools`), group differences, and a draft Methods/Results text, Excel tables and a standalone R script. The structure can be edited by hand and the confirmatory steps re-run, and a **stability check** repeats the split, EFA and EGA under many random seeds to show how often each item is flagged (an item flagged in about half the splits is a coin flip). Needs `psych`, `lavaan` and `semTools`.
17. **Report & Export** — methods paragraph draft, dynamic R replication script, export tables, full HTML/PDF/Word reports, the download-everything zip and the reproducibility bundle (see below).
18. **Decision Log** — three tabs: Decision Flow Chart, Reporting-Standards Compliance, Decision Log.
19. **Glossary** / **References** — plain-language definitions and a DOI-linked bibliography.

### Reporting and export (Report & Export)

- **Methods paragraph** — assembled section by section from what was actually run (`R/helpers/methods_text.R`: sample and variables, missing data, estimation, visualisation, centrality, communities, bridge, predictability, stability, DAG, comparison, moderation, software), with hyperlinked citations and a reference list.
- **R replication script** — `build_replication_script(rv)` (`R/helpers/replication_script.R`). Each page records its exact settings with `record_analysis(rv, key, params)` into `rv$analysis_params`; the script includes only analyses that were run, with the same values as the UI, including plot and DAG options.
- **Export tables** — every table is defined once in `EXPORT_TABLE_SPECS` (`R/helpers/export_tables.R`) and offered as CSV, Excel and LaTeX: variable setup, descriptives, weight matrix, edge list, node summary, centrality, communities, bridge, predictability, edge accuracy (+ summary), CS-coefficients, DAG edges and node structure, moderated edge changes, relative importance, NCT results, batch summary and the decision log.
- **Full analysis report** — a structured HTML report (and PDF via `pagedown`) built by `build_full_report_html()` (`R/helpers/full_report.R`) with the methods text, APA-style tables, embedded figures and references; section selection is driven by `REPORT_SECTION_CHOICES`.
- **Download all (.zip)** — figures, every available table, reports, replication script, session info and a README. The **Reproducibility bundle** additionally contains the session `.rds`.

## Architecture

### Module system

Every page is a self-contained Shiny module — `R/mod_<name>.R`, defining `<name>UI(id)` and `<name>Server(id, rv)`. As a golem package, every `R/` file is collated (in a fixed order pinned by roxygen `@include` tags, matching the original load order exactly) and loaded once as part of the `Cleome` namespace, rather than `source()`-d into the global environment. `R/app_server.R`'s `app_server()` wires every module together, and `R/app_ui.R`'s `app_ui()` assembles their UIs into the sidebar shell.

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

All modules communicate only through one `reactiveValues`, `rv`, created in `app.R`. Key fields:

- **Data**: `rv$data` → `rv$data_processed` → `rv$analysis_data`; `rv$var_manifest` (type/group/label/include per variable); `rv$missing_method`, `rv$mice_*`; `rv$variable_presets`.
- **Network**: `rv$network_object`, `rv$weight_matrix`, `rv$node_names`, `rv$network_method`, `rv$estimation_params`. Downstream modules gate on `req(rv$network_object)`.
- **Results**: `rv$centrality_df`, `rv$r2_values`, `rv$boot_accuracy`, `rv$boot_stability`, `rv$cs_coefficients`, `rv$community_membership`/`labels`/`colors`, `rv$bridge_result`, `rv$dag_*`, `rv$batch_networks`, and the table mirrors `rv$export_moderation`, `rv$export_relimp`, `rv$export_nct` used by Export tables.
- **Reproducibility**: `rv$analysis_params` (settings per analysis, feeds the replication script and methods text), `rv$decision_log`, `rv$*_display_settings` (mirrors of live plot styling so reports match the screen).
- **Shell**: `rv$visited` (pages opened, drives the done dots), `rv$n_cores` (always use this for `ncores` arguments), `rv$project_name`.

### Helpers (`R/helpers/`)

| File | Purpose |
|------|---------|
| `nav_config.R` | Sidebar groups, page labels/icons, dependencies, status-dot logic. |
| `tooltips.R` | The tooltip dictionary (`TOOLTIPS`, `TOOLTIP_PATTERNS`, `TAB_TIPS`, `TOOLTIP_REFS`) sent to `www/js/tooltips.js`. |
| `info_panels.R` | `info_panel()` (flat "About this analysis" block: plain text, collapsible technical details, warning/debate, linked references) and `interpret_note()` (how the result is interpreted and reported). |
| `citations.R` | The `REFS` registry (DOIs verified against Crossref) used everywhere. |
| `citation_links.R` | `CITATION_INDEX` and `linkify_citations()` — turns "Author (year)" text into DOI links; a JS pass does the same for rendered text. |
| `report_html.R` | APA-style HTML tables (`apa_table_string()`), embedded figures, reference lists and the report document shell. |
| `methods_text.R` | Structured methods paragraph (`methods_sections()`). |
| `replication_script.R` | `record_analysis()` and `build_replication_script()`. |
| `export_tables.R` | The export-table registry and writers. |
| `full_report.R` | The full HTML report. |
| `batch_core.R` | Estimation/centrality/DAG/NCT logic shared by Batch. |
| `network_estimation_core.R` | Estimation logic shared by Estimate and Batch. |
| `project_store.R` | Named project storage and `.cleome` project-file read/write. |
| `decision_log.R`, `misconceptions.R`, `variable_presets.R`, `download_naming.R`, `result_importance.R`, `apa_export.R`, `ux_helpers.R`, `ui_state.R`, `layout_compat.R`, `learn_pages.R`, `i18n.R` | Decision log, misconception banners, presets, filenames, result-importance tiers, the Word report, UI helpers, UI-state restore, `layout_columns` wrapper, Glossary/References pages, i18n groundwork. |
| `utils.R` | `%||%`, palettes, `round_numeric_cols`, `safe_download`, `node_label_map` / `relabel_nodes` (always display the user's labels, not raw column names). |

### Static assets (`www/`)

`custom.css` (design tokens for light/dark themes, sidebar, tables, popovers; use `var(--cl-*)` tokens, never hard-coded colours), `js/app_ux.js` (navigation, palette, copy-to-clipboard, stepper), `js/tooltips.js`, `js/ui_helpers.js`, `js/picker_shiftclick.js`, `js/switch_shiftclick.js`, `js/var_search.js`.

### Example data (`R/data/`)

`phq9_example.rds`, `gad7_example.rds`, `combined_example.rds`, `synthetic_example.rds`; `generate_examples.R` regenerates them.

## Key design patterns

**Gate pattern.** Modules that depend on upstream output guard their UI/server with `req(rv$<dependency>)` and show an explanatory banner otherwise.

**Explain in place.** Every feature needs a plain-language "About", a "How it is interpreted / reported" note with references, and tooltips on every control. Cite through the `REFS` registry so links stay correct; verify any new DOI against Crossref before adding it.

**Auto-applied editing.** Editors that used to need a Save button (variable setup, manual communities) keep their widgets stable through `reactiveVal` shape/epoch counters, debounce input changes and write to `rv` automatically.

**Display-settings mirroring.** Modules with plot styling mirror live inputs to `rv$<module>_display_settings`; reports and downloads read the mirror so exports match the screen.

**Lexical scoping / top-level promotion.** Functions defined at a module file's top level are visible app-wide; anything reused by another module (report builders, plot functions, table builders) lives at the top level or in a helper.

**Optional packages.** `NetworkComparisonTest`, `BGGM`, `leiden`, `pcalg`, `bnlearn`, `powerly`, `missForest` and others are optional; check `requireNamespace()` and disable the UI when missing.

**Stale-result tracking.** `_est_id` counters flag results that no longer match upstream inputs.

**Decision log.** Consequential choices are logged with `log_decision()` and re-logged whenever the relevant input changes.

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

## License and citation

Copyright (C) 2026 [sukritdevs](https://github.com/sukritdevs). Cleome is free software licensed under the [GNU Affero General Public License v3.0 or later](LICENSE) (AGPL-3.0-or-later), with an additional attribution term described in [NOTICE](NOTICE).

In short: you may use, study, modify and share Cleome, but any modified version you distribute **or run for others over a network** must also be released under the AGPL with its source code, and must keep crediting the original as "Cleome by sukritdevs" with a link to this repository.

If you use Cleome in research, please cite it — GitHub's **"Cite this repository"** button (from [`CITATION.cff`](CITATION.cff)) gives a ready-made reference.


SHINYoauth
