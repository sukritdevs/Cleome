#' @include helpers_nav_config.R
NULL

# Sources behind a tooltip's claim. Keys are REFS names (R/helpers/citations.R).
# A control listed here gets a clickable (i) that opens a popover with the
# explanation plus hyperlinked citations, instead of a plain hover tooltip.
TOOLTIP_REFS <- list(
  np_n = c("epskamp_bootnet", "fried_cramer"),
  np_p = c("epskamp_bootnet", "fried_cramer"),
  pc_nodes = "constantin_powerly",
  pc_density = c("constantin_powerly", "epskamp_tutorial"),
  pc_positive = "constantin_powerly",
  pc_measure = c("constantin_powerly", "epskamp_bootnet"),
  pc_measure_value = "constantin_powerly",
  pc_power = "constantin_powerly",
  pc_range_lower = "constantin_powerly",
  pc_range_upper = "constantin_powerly",
  pc_suggest_range = c("epskamp_bootnet", "fried_cramer", "constantin_powerly"),
  pc_preset = "constantin_powerly",
  pc_run = "constantin_powerly",
  method = c("epskamp_tutorial", "isvoranu_epskamp"),
  gamma = c("foygel_ebic", "chen_chen_ebic", "epskamp_tutorial"),
  cor_type_ebic = "epskamp_tutorial",
  nlambda = "friedman_glasso",
  ising_rule = "van_borkulo_ising",
  mgm_k = "haslbeck_mgm", mgm_rule = "haslbeck_mgm", mgm_criterion = "haslbeck_mgm", mgm_tuning = "haslbeck_mgm",
  bggm_type = "williams_bggm", bggm_iter = "williams_bggm",
  missing_method = c("little_rubin", "graham_missing", "van_buuren_mice"),
  mice_m = "van_buuren_mice",
  run_redundancy = c("christensen_goldbricker", "jones_networktools"),
  layout_algo = "fruchterman_reingold",
  n_boots_acc = c("epskamp_bootnet", "burger_reporting_standards"),
  show_only_nonzero = "burger_reporting_standards",
  n_boots_stab = "epskamp_bootnet",
  stab_measures = c("epskamp_bootnet", "bringmann_centrality"),
  measures = c("opsahl_centrality", "robinaugh_ei"),
  show_advanced = c("bringmann_centrality", "epskamp_bootnet"),
  advanced_measures = c("bringmann_centrality", "hallquist_centrality"),
  scale_mode = "burger_reporting_standards",
  scale_mode_ei = c("burger_reporting_standards", "robinaugh_ei"),
  bridge_measures = "jones_bridge", show_bridge_between = "jones_bridge",
  bridge_scale_mode = "burger_reporting_standards", bridge_scale_mode_ei = c("burger_reporting_standards", "jones_bridge"),
  run_bridge = "jones_bridge",
  algo = c("pons_walktrap", "blondel_louvain", "traag_leiden", "rosvall_infomap", "golino_ega"),
  ega_boots = "christensen_ega_stability", run_boot_ega = "christensen_ega_stability",
  pred_type = c("haslbeck_predictability", "haslbeck_pred_method"),
  run_pred = c("haslbeck_predictability", "haslbeck_pred_method"),
  do_nct = "van_borkulo_nct", multi_nct_it = "van_borkulo_nct", run_multi_nct = "van_borkulo_nct",
  do_centrality_compare = "haslbeck_group_moderation", do_bridge_compare = "haslbeck_group_moderation",
  same_scale = "fried_2018_ptsd",
  dag_method = c("briganti_bayesian_networks_tutorial", "kalisch_buhlmann_pc"),
  hc_mode = "briganti_bayesian_networks_tutorial",
  hc_threshold_mode = "scutari_nagarajan_threshold", hc_threshold = "scutari_nagarajan_threshold",
  hc_score = "scutari_bnlearn", dag_npn = "ganai_autism_psychosis_dag",
  mod_vars = "haslbeck_moderated", mod_moderator = "haslbeck_moderated", run_mod = "haslbeck_moderated",
  relimp_vars = c("robinaugh_2014_relimp", "groemping_relaimpo"),
  run_relimp = c("robinaugh_2014_relimp", "groemping_relaimpo")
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

