# Future Plans

Potential future enhancements for Cleome, organised by area. None of this is committed or scheduled — it's a running list of ideas worth considering, based on gaps observed during development and features common in comparable tools/literature.

Everything previously listed here as planned (test suite and CI, moderated networks, relative importance networks, power guidance, multi-group NCT, DAG/undirected comparison, PDF report, importance tiers, methods draft, named projects, undo, async all-pairs NCT, i18n groundwork, deployment and contributor guides, walkthrough) has shipped; see `README.md` and `REDESIGN_PLAN.md` for where each lives. Only open ideas remain below.

## Statistical/methodological coverage

- **Longitudinal and time-series networks.** The app currently only supports cross-sectional data. Adding `graphicalVAR`/`mlVAR`-based temporal, contemporaneous, and between-subjects network estimation (for ESM/EMA/panel data) would be a substantial but high-value extension, following the same module pattern.

## Reporting and export

- **Journal/style-guide variants beyond APA 7.** The Word export is currently APA-7-only. Supporting alternate house styles (e.g. a generic manuscript style, or specific journal templates) would broaden applicability outside psychology-specific outlets.
- **LaTeX/Overleaf export.** For users who typeset in LaTeX rather than Word, a parallel export path producing a `.tex` file (or a ready-to-upload Overleaf project bundle) referencing the same figures/tables would avoid a manual reformatting step.

## Usability and UX

- **Async-ify the remaining synchronous comparison workflow.** `mod_comparison.R`'s main `observeEvent(input$run_comparison, ...)` (within/multigroup/cross-dataset/sub-network estimation, plus single-pair NCT and bridge-centrality comparison, all sequentially in one large block sharing several `reactiveVal`s) still runs synchronously and blocks the UI for its duration. The All-Pairs NCT tab was converted to `future`/`promises` as a scoped, lower-risk first step (see above); converting this larger observer safely needs care around which `reactiveVal` writes must stay on the main process vs. what can move into the `future({...})` worker, and real testing against a live Shiny session (not just static code review) before shipping.
- **Undo/redo beyond Estimate.** The current "Undo Last Estimation" button is single-level and scoped to the Estimate page only. A more general undo/redo (multi-level history, covering other destructive actions like re-running a bootstrap that invalidates downstream stability results) would need a more invasive change to how `rv` mutations are tracked.
- **Accessibility audit.** A pass for screen-reader compatibility and colour-contrast compliance (WCAG) across the custom CSS/JS widgets (`.vcl-wrap` checklists, colour pickers, custom sliders) has not been done.
- **Full internationalisation.** All the remaining ~10 modules' worth of inline UI text, info panels, and generated report prose are still English-only; only `mod_powercalc.R` has been migrated to the i18n infrastructure so far (see "Recently implemented" above and `CONTRIBUTING.md`).

## Deployment and scale

- **Performance profiling on large datasets.** Bootstrap procedures (`bootnet`, DAG hill-climbing bootstrap) are already parallelised via `rv$n_cores`, but no systematic profiling has been done for very large item sets (100+ variables) or very large samples (10,000+ rows); memory use during multiple imputation (`mice`) in particular is untested at scale.
