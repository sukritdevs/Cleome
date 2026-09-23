# Future Plans

Potential future enhancements for Cleome, organised by area. None of this is committed or scheduled — it's a running list of ideas worth considering, based on gaps observed during development and features common in comparable tools/literature.

Everything previously listed here as planned (test suite and CI, moderated networks, relative importance networks, power guidance, multi-group NCT, DAG/undirected comparison, PDF report, importance tiers, methods draft, named projects, undo, async all-pairs NCT, i18n groundwork, deployment and contributor guides, walkthrough) has shipped; see `README.md` and `REDESIGN_PLAN.md` for where each lives. Only open ideas remain below.

## Statistical/methodological coverage

- **Longitudinal and time-series networks.** The app currently only supports cross-sectional data. Adding `graphicalVAR`/`mlVAR`-based temporal, contemporaneous, and between-subjects network estimation (for ESM/EMA/panel data) would be a substantial but high-value extension, following the same module pattern.

## Reporting and export

- **Journal/style-guide variants beyond APA 7.** The Word export is currently APA-7-only. Supporting alternate house styles (e.g. a generic manuscript style, or specific journal templates) would broaden applicability outside psychology-specific outlets.
- **LaTeX/Overleaf export.** For users who typeset in LaTeX rather than Word, a parallel export path producing a `.tex` file (or a ready-to-upload Overleaf project bundle) referencing the same figures/tables would avoid a manual reformatting step.

## Usability and UX

- **Session/project management.** Currently there is a single autosave slot (one `.rds` in `tempdir()`, restorable on next launch). Supporting multiple named saved projects, each independently restorable, would help users working on more than one dataset/manuscript at a time.
- **Undo/redo** for destructive actions (e.g. re-running an estimation that discards downstream results) beyond the existing stale-result warnings.
- **Accessibility audit.** A pass for screen-reader compatibility and colour-contrast compliance (WCAG) across the custom CSS/JS widgets (`.vcl-wrap` checklists, colour pickers, custom sliders) has not been done.
- **Mobile/narrow-viewport layout.** The app assumes a desktop-width browser window; tables and multi-column plot-customisation panels would need responsive treatment for tablet/phone use.
- **Internationalisation.** All UI text, info panels, and generated report prose are English-only. A translation layer would require externalising strings, which is a larger structural change given how much text currently lives inline in each module's UI function.

## Deployment and scale

- **Performance profiling on large datasets.** Bootstrap procedures (`bootnet`, DAG hill-climbing bootstrap) are already parallelised via `rv$n_cores`, but no systematic profiling has been done for very large item sets (100+ variables) or very large samples (10,000+ rows); memory use during multiple imputation (`mice`) in particular is untested at scale.
