
# Regex families for dynamically generated IDs and repeated download buttons.
TOOLTIP_PATTERNS <- list(
  list(pattern = "^dl_.*_png_?300$|^dl_.*_png$", text = "Download this figure as a PNG image."),
  list(pattern = "^dl_.*_svg$",   text = "Download this figure as SVG, a scalable vector format."),
  list(pattern = "^dl_.*_pdf$",   text = "Download as PDF."),
  list(pattern = "^dl_.*_csv$",   text = "Download this table as CSV (opens in Excel)."),
  list(pattern = "^dl_.*_xlsx$",  text = "Download this table as an Excel file."),
  list(pattern = "^dl_.*_latex$", text = "Download this table as LaTeX."),
  list(pattern = "^dl_.*_zip$",   text = "Download as a ZIP archive."),
  list(pattern = "_(colou?r|col)$", text = "Pick a colour."),
  list(pattern = "(text|font|label)_?(size)?$", text = "Font size."),
  list(pattern = "_?(point|dot)_size$", text = "Size of the dots."),
  list(pattern = "_line_width$", text = "Thickness of the lines."),
  list(pattern = "^include_|^inc_", text = "Include this variable in the network."),
  list(pattern = "^type_|_type$", text = "Variable type: continuous, ordinal, binary or categorical. Determines which correlations and models are appropriate."),
  list(pattern = "^grp_|^group_|_group$", text = "Group this variable belongs to (used to colour nodes and seed communities)."),
  list(pattern = "^name_|_name$|^label_", text = "Short display name shown in plots.")
)


# Inner tabs (navset_card_tab), matched by visible tab text.
TAB_TIPS <- c(
  "Distributions" = "Histograms and density plots for each variable: check skew, floor/ceiling effects and outliers.",
  "Normality Summary" = "Skewness, kurtosis and normality tests for every variable in one table.",
  "Redundancy" = "Find pairs of variables that are nearly duplicates of each other.",
  "Correlation Matrix" = "How strongly every pair of variables is correlated, before any network modelling.",
  "Strategy" = "Choose how missing values are handled.",
  "Patterns & Pre-tests" = "See where data are missing and test whether missingness looks random.",
  "Sensitivity" = "Check whether results change with the missing-data strategy.",
  "Overview" = "A summary of your setup and results so far.",
  "Summary" = "Key results at a glance.",
  "Network" = "The network figure.",
  "Layout" = "Controls for how nodes are positioned.",
  "Nodes" = "Controls for node size, colour, shape and labels.",
  "Edges" = "Controls for edge width, colour, transparency and thresholds.",
  "Global & Style" = "Background, palettes, presets and other whole-figure settings.",
  "Edge Legend" = "Which colours and widths mean what.",
  "Edge Accuracy (Bootstrap CIs)" = "Confidence intervals around every edge weight. Wide intervals mean the edge is uncertain.",
  "Edge Difference Tests" = "Tests whether any two edges differ significantly in weight.",
  "Centrality Stability (Case-Dropping)" = "Do centrality rankings hold up when participants are dropped? Gives the CS-coefficient.",
  "Stability Dashboard" = "All stability results together with plain-language guidance.",
  "Centrality Plot" = "Node centrality profile plot.",
  "Table" = "The same results as a table.",
  "Bridge Plot" = "Bridge-centrality profile plot.",
  "Debug" = "Technical output for troubleshooting.",
  "Networks" = "Networks for each group side by side.",
  "NCT" = "Network Comparison Test: do two groups' networks differ?",
  "Centrality" = "Compare centrality between groups.",
  "Bridge Centrality" = "Compare bridge centrality between groups.",
  "Centrality Diff. Test" = "Permutation test of centrality differences between groups.",
  "Bridge Comparison" = "Permutation test of bridge-centrality differences between groups.",
  "All-Pairs NCT" = "Run NCT on every pair of three or more groups, corrected for multiple testing.",
  "Convergence" = "Check that the results are stable across resamples or runs.",
  "Decision Log" = "Every methodological choice you have made, with justification.",
  "Decision Flow Chart" = "A diagram of your analysis decisions.",
  "Reporting-Standards Compliance" = "Checks your analysis against published reporting standards.",
  "Methods Paragraph" = "An auto-drafted methods paragraph you can paste into a manuscript.",
  "Full Analysis Report" = "A complete HTML or PDF report.",
  "Export Tables" = "Tables in CSV, Excel or LaTeX.",
  "Weight Matrix" = "The estimated edge weights as a matrix.",
  "R Replication Script" = "R code that reproduces your analysis.",
  "Reproducibility Bundle" = "Everything needed for others to reproduce your work.",
  "Download All (.zip)" = "All results in one ZIP."
)

#' JSON payload injected into the page for www/js/tooltips.js and app_ux.js
tooltip_payload <- function() {
  refs <- lapply(TOOLTIP_REFS, function(keys) {
    keys <- intersect(keys, names(REFS))
    unname(lapply(keys, function(k) unname(as.character(REFS[[k]]))))
  })
  cit <- CITATION_INDEX
  jsonlite::toJSON(
    list(
      exact     = as.list(TOOLTIPS),
      patterns  = lapply(TOOLTIP_PATTERNS, function(p) list(re = p$pattern, text = p$text)),
      tabs      = as.list(TAB_TIPS),
      refs      = refs,
      citations = unname(lapply(seq_len(nrow(cit)), function(i) list(re = cit$pattern[i], url = cit$url[i]))),
      nav       = unname(lapply(NAV_ITEMS, function(it)
                    list(value = it$value, label = it$label, group = it$group, desc = it$desc)))
    ),
    auto_unbox = TRUE
  )
}

