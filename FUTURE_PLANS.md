# Future Plans

Potential future enhancements for Cleome, organised by area. None of this is committed or scheduled — it's a running list of ideas worth considering, based on gaps observed during development and features common in comparable tools/literature.

## Testing and reliability

- **Automated test suite.** The app currently has no automated tests; every change is validated manually by running the app and exercising the affected step. Adding `testthat` unit tests for pure helper functions (`R/helpers/*.R` — `slugify()`, `fig_number_for_key()`, `result_importance_for()`, `diagnose_bootstrap_failure()`, etc.) would catch regressions in isolation, without needing a running Shiny session.
- **End-to-end UI tests.** `shinytest2` could drive a handful of full workflows (import example data → estimate → visualise → export APA doc) and snapshot-compare outputs, catching the class of "button does nothing" / "blank tab" bugs that have historically required manual reproduction.
- **Continuous integration.** Even a lightweight GitHub Actions workflow that runs `R CMD check`-style package installation and the `testthat` suite on push would catch missing-package and syntax issues before they reach a user session.
- **Golden-file regression tests for the APA export.** Since `apa_export.R` is one of the most complex and highest-stakes files (final deliverable to a researcher), snapshotting a rendered `.docx`'s extracted text/table structure against a known-good version would catch silent formatting regressions.

## Statistical/methodological coverage

- **Longitudinal and time-series networks.** The app currently only supports cross-sectional data. Adding `graphicalVAR`/`mlVAR`-based temporal, contemporaneous, and between-subjects network estimation (for ESM/EMA/panel data) would be a substantial but high-value extension, following the same module pattern.
- **Moderated networks.** Support for `mgm`'s moderated network models (interaction effects on edges) is partially implied by the existing `mgm` dependency but not yet exposed in the UI.
- **More community-detection algorithms.** Currently walktrap/spinglass/Louvain/Leiden (optional)/EGA/manual. Could add Infomap or hierarchical/consensus clustering across bootstrap replicates.
- **Relative importance / alternative estimation methods.** Beyond EBICglasso and Ising/mixed-graphical models, could add relative importance networks (`qgraph::pcor2` or dedicated packages) as an alternative to regularised partial correlation, useful when justifying edge existence rather than just weight.
- **More than two-group comparison.** Step 10 (Compare) currently supports pairwise (two-group) NCT and centrality/bridge comparison. A k-group extension (with appropriate multiple-comparison correction) would remove the need to run several pairwise comparisons manually.
- **Power/sample-size guidance.** A pre-analysis calculator (e.g. based on Constantin et al.'s simulation-based network power analysis) could help researchers judge whether their sample size is adequate before running (or at least interpreting) the network, addressing a common reviewer concern.
- **DAG ↔ undirected network integration.** DAG estimation currently lives in a fully separate pipeline (`rv$dag_*`) from the main network pipeline (`rv$network_object`/`rv$weight_matrix`) and isn't cross-referenced anywhere in the UI or the APA report. A "how does the DAG's implied structure compare to the undirected network's edges?" summary could be a valuable addition once both are available in the same session.

## Reporting and export

- **Journal/style-guide variants beyond APA 7.** The Word export is currently APA-7-only. Supporting alternate house styles (e.g. a generic manuscript style, or specific journal templates) would broaden applicability outside psychology-specific outlets.
- **LaTeX/Overleaf export.** For users who typeset in LaTeX rather than Word, a parallel export path producing a `.tex` file (or a ready-to-upload Overleaf project bundle) referencing the same figures/tables would avoid a manual reformatting step.
- **PDF export of the full report**, independent of Word, for users who just want a shareable, non-editable summary.
- **Configurable importance tiers.** `RESULT_IMPORTANCE` (in `result_importance.R`) currently hardcodes a single tiering scheme derived from Burger et al. (2023). Some fields (sub-discipline, specific journal norms) may warrant a different tiering; exposing this as an editable/alternate profile rather than a single fixed list would generalise the "importance-ranked results" idea beyond one convention.
- **Manuscript methods-paragraph auto-draft.** The Decision Log already captures every methodological choice with citations; a natural extension is auto-drafting the actual Methods-section prose paragraph (not just a checklist) from the log, which the user could then edit rather than write from scratch.

## Usability and UX

- **Session/project management.** Currently there is a single autosave slot (one `.rds` in `tempdir()`, restorable on next launch). Supporting multiple named saved projects, each independently restorable, would help users working on more than one dataset/manuscript at a time.
- **Undo/redo** for destructive actions (e.g. re-running an estimation that discards downstream results) beyond the existing stale-result warnings.
- **Accessibility audit.** A pass for screen-reader compatibility and colour-contrast compliance (WCAG) across the custom CSS/JS widgets (`.vcl-wrap` checklists, colour pickers, custom sliders) has not been done.
- **Mobile/narrow-viewport layout.** The app assumes a desktop-width browser window; tables and multi-column plot-customisation panels would need responsive treatment for tablet/phone use.
- **Internationalisation.** All UI text, info panels, and generated report prose are English-only. A translation layer would require externalising strings, which is a larger structural change given how much text currently lives inline in each module's UI function.

## Deployment and scale

- **Formal deployment guide.** Currently the app is launched via `shiny::runApp()` for local/interactive use. A documented path for Shiny Server, ShinyProxy, or shinyapps.io deployment (including guidance on the optional-package `Suggests:` list, which won't auto-install in a locked-down server environment) would help teams wanting to share the tool without each user installing R locally.
- **Performance profiling on large datasets.** Bootstrap procedures (`bootnet`, DAG hill-climbing bootstrap) are already parallelised via `rv$n_cores`, but no systematic profiling has been done for very large item sets (100+ variables) or very large samples (10,000+ rows); memory use during multiple imputation (`mice`) in particular is untested at scale.
- **Background/async job queue.** Long-running bootstrap procedures currently block their own module's reactive context (mitigated in places via `future`/`promises`, e.g. DAG bootstrap hill-climbing) but not uniformly across every bootstrap-heavy step; extending the async pattern app-wide would keep the UI responsive during the longest computations (Stability, Batch Full Analysis).

## Documentation

- **Video walkthrough / annotated example manuscript.** A worked end-to-end example (raw CSV → final APA docx) with narration would help first-time users more than static docs.
- **Contributor guide.** If this project is ever opened to outside contributors, a short guide covering the module pattern, the `rv` contract, and the "why" behind the gate/mirroring/promotion patterns documented in `README.md` would flatten the onboarding curve considerably faster than reading the full codebase.
