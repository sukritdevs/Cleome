#' @include helpers_replication_script.R
NULL

# Every table the app can export, in one registry.
#
# Each spec has: label, group, description, needs (shown when the table is not
# available yet), available(rv) and build(rv) -> data.frame or NULL. The Report
# page, the "download everything" ZIP and the replication bundle all read this
# list, so a table added here appears everywhere. Formats: CSV, Excel, LaTeX.

.et_num <- function(df, digits = 4) round_numeric_cols(df, digits)
.et_labels <- function(rv, raw) relabel_nodes(raw, node_label_map(rv))
.et_zscore <- function(x) { s <- stats::sd(x, na.rm = TRUE); if (is.na(s) || s == 0) x - mean(x, na.rm = TRUE) else (x - mean(x, na.rm = TRUE)) / s }

.et_edge_list <- function(rv) {
  wm <- rv$weight_matrix
  if (is.null(wm)) return(NULL)
  lab <- .et_labels(rv, colnames(wm))
  idx <- which(upper.tri(wm) & wm != 0, arr.ind = TRUE)
  if (nrow(idx) == 0) return(data.frame(Node_1 = character(), Node_2 = character(), Weight = numeric()))
  df <- data.frame(Node_1 = lab[idx[, 1]], Node_2 = lab[idx[, 2]], Weight = wm[idx], stringsAsFactors = FALSE)
  df$Abs_weight <- abs(df$Weight)
  df <- df[order(-df$Abs_weight), ]
  rownames(df) <- NULL
  df
}

.et_bridge <- function(rv) {
  br <- rv$bridge_result
  if (is.null(br)) return(NULL)
  nodes <- rv$node_names %||% NULL
  first <- br[["Bridge Strength"]]
  n <- length(first)
  lab <- if (!is.null(nodes) && length(nodes) == n) unname(nodes) else if (!is.null(names(first))) names(first) else paste0("V", seq_len(n))
  df <- data.frame(Node = lab, stringsAsFactors = FALSE)
  if (!is.null(rv$community_membership) && length(rv$community_membership) == n)
    df$Community <- rv$community_labels[rv$community_membership]
  for (m in names(BRIDGE_SLOTS)) {
    v <- br[[BRIDGE_SLOTS[[m]]]]
    if (!is.null(v) && length(v) == n) {
      df[[BRIDGE_SLOTS[[m]]]] <- as.numeric(v)
      df[[paste0(BRIDGE_SLOTS[[m]], " (z)")]] <- .et_zscore(as.numeric(v))
    }
  }
  df
}

EXPORT_TABLE_SPECS <- list(
  variable_setup = list(
    label = "Variable setup", group = "Data", needs = "Import a dataset first.",
    description = "Every variable with its display label, type, group and whether it is included in the network.",
    available = function(rv) !is.null(rv$var_manifest),
    build = function(rv) {
      vm <- rv$var_manifest
      data.frame(Variable = names(vm), Label = vapply(vm, function(v) v$label %||% "", ""),
                 Type = vapply(vm, function(v) v$type %||% "", ""), Group = vapply(vm, function(v) v$group %||% "", ""),
                 Included = vapply(vm, function(v) isTRUE(v$include), TRUE), row.names = NULL, stringsAsFactors = FALSE)
    }),
  descriptives = list(
    label = "Variable descriptives", group = "Data", needs = "Estimate a network first.",
    description = "N, missing values, mean, SD, minimum, maximum, skewness and kurtosis for every variable in the network.",
    available = function(rv) !is.null(rv$analysis_data) || (!is.null(rv$data) && !is.null(rv$weight_matrix)),
    build = function(rv) {
      d <- rv$analysis_data %||% rv$data
      d <- d[, intersect(colnames(rv$weight_matrix %||% d), colnames(d)), drop = FALSE]
      d <- d[, vapply(d, is.numeric, logical(1)), drop = FALSE]
      do.call(rbind, lapply(colnames(d), function(v) {
        x <- d[[v]]; xo <- x[!is.na(x)]; m <- mean(xo); s <- stats::sd(xo)
        data.frame(Variable = v, Label = .et_labels(rv, v), N = length(xo), Missing = sum(is.na(x)), Mean = m, SD = s,
                   Min = min(xo), Max = max(xo),
                   Skewness = if (s > 0) mean(((xo - m) / s)^3) else NA_real_,
                   Kurtosis = if (s > 0) mean(((xo - m) / s)^4) - 3 else NA_real_, stringsAsFactors = FALSE)
      }))
    }),
  weight_matrix = list(
    label = "Edge-weight matrix", group = "Network", needs = "Estimate a network first.",
    description = "The full symmetric matrix of estimated edge weights (partial correlations for EBICglasso).",
    available = function(rv) !is.null(rv$weight_matrix),
    build = function(rv) {
      wm <- as.data.frame(rv$weight_matrix); lab <- .et_labels(rv, colnames(wm))
      cbind(Node = lab, setNames(wm, lab), row.names = NULL)
    }),
  edge_list = list(
    label = "Edge list", group = "Network", needs = "Estimate a network first.",
    description = "Every non-zero edge (node pair, weight and absolute weight), strongest first.",
    available = function(rv) !is.null(rv$weight_matrix), build = .et_edge_list),
  node_summary = list(
    label = "Node summary", group = "Network", needs = "Estimate a network first.",
    description = "One row per node: label, group, type, degree, strength, expected influence, community and predictability.",
    available = function(rv) !is.null(rv$weight_matrix),
    build = function(rv) {
      wm <- rv$weight_matrix; raw <- colnames(wm); nz <- wm != 0 & !is.na(wm); diag(nz) <- FALSE
      df <- data.frame(Variable = raw, Label = .et_labels(rv, raw),
                       Group = vapply(raw, function(v) rv$var_manifest[[v]]$group %||% "", ""),
                       Type = vapply(raw, function(v) rv$var_manifest[[v]]$type %||% "", ""),
                       Degree = rowSums(nz), Strength = rowSums(abs(wm)), Expected_influence = rowSums(wm), row.names = NULL, stringsAsFactors = FALSE)
      if (!is.null(rv$community_membership) && length(rv$community_membership) == length(raw))
        df$Community <- rv$community_labels[rv$community_membership]
      if (!is.null(rv$r2_values)) df$R2 <- unname(rv$r2_values[raw])
      df
    }),
  centrality = list(
    label = "Centrality indices (raw and z-scores)", group = "Network", needs = "Calculate centrality first.",
    description = "Strength, expected influence (1- and 2-step), betweenness and closeness, as raw scores and z-scores.",
    available = function(rv) !is.null(rv$centrality_df),
    build = function(rv) {
      d <- rv$centrality_df; num <- setdiff(colnames(d)[vapply(d, is.numeric, logical(1))], "Node")
      out <- d[, c("Node", num), drop = FALSE]
      for (m in num) out[[paste0(m, " (z)")]] <- .et_zscore(d[[m]])
      out
    }),
  communities = list(
    label = "Community membership", group = "Network", needs = "Detect or define communities first.",
    description = "Which community every variable belongs to.",
    available = function(rv) !is.null(rv$community_membership),
    build = function(rv) {
      n <- length(rv$community_membership)
      lab <- rv$node_names %||% paste0("V", seq_len(n))
      data.frame(Variable = unname(lab), Community = rv$community_labels[rv$community_membership], stringsAsFactors = FALSE)
    }),
  bridge = list(
    label = "Bridge centrality", group = "Network", needs = "Compute bridge centrality first.",
    description = "Bridge strength, bridge expected influence (1- and 2-step), bridge betweenness and closeness, raw and z-scores.",
    available = function(rv) !is.null(rv$bridge_result), build = .et_bridge),
  predictability = list(
    label = "Predictability (R²)", group = "Network", needs = "Compute predictability first.",
    description = "Proportion of each node's variance explained by its neighbours.",
    available = function(rv) !is.null(rv$r2_values),
    build = function(rv) { r2 <- rv$r2_values; data.frame(Label = .et_labels(rv, names(r2)), Variable = names(r2), R2 = as.numeric(r2), row.names = NULL, stringsAsFactors = FALSE) }),
  edge_accuracy = list(
    label = "Edge accuracy (bootstrap CIs)", group = "Stability", needs = "Run the edge bootstrap on the Stability page first.",
    description = "Sample edge weight, bootstrap mean and 95% confidence interval for every edge, with the interval width.",
    available = function(rv) !is.null(rv$boot_accuracy),
    build = function(rv) {
      summ <- tryCatch(summary(rv$boot_accuracy), error = function(e) NULL); if (is.null(summ)) return(NULL)
      cc <- ci_cols(summ); tc <- intersect(c("type", "Type"), colnames(summ))[1]
      if (!is.na(tc)) summ <- summ[!is.na(summ[[tc]]) & summ[[tc]] == "edge", , drop = FALSE]
      out <- as.data.frame(summ)
      if (!is.na(cc$lo) && !is.na(cc$hi)) out$CI_width <- abs(out[[cc$hi]] - out[[cc$lo]])
      out[, vapply(out, function(x) is.numeric(x) || is.character(x) || is.factor(x), logical(1)), drop = FALSE]
    }),
  edge_accuracy_summary = list(
    label = "Edge accuracy summary (mean and range of CI width)", group = "Stability", needs = "Run the edge bootstrap on the Stability page first.",
    description = "The publication table of bootstrap settings and the mean and range of the 95% CI widths.",
    available = function(rv) !is.null(rv$boot_accuracy),
    build = function(rv) {
      a <- stability_accuracy_stats(rv$boot_accuracy); if (is.null(a)) return(NULL)
      data.frame(Statistic = c("Bootstrap samples (B)", "Non-zero edges", "Possible edges", "Mean 95% CI width", "Minimum CI width", "Maximum CI width"),
                 Value = c(a$B, a$n_nonzero, a$n_edges, round(a$mean_width, 4), round(a$min_width, 4), round(a$max_width, 4)), stringsAsFactors = FALSE)
    }),
  cs_coefficients = list(
    label = "Centrality stability (CS-coefficients)", group = "Stability", needs = "Run the case-dropping bootstrap on the Stability page first.",
    description = "The correlation-stability coefficient for each centrality measure.",
    available = function(rv) !is.null(rv$cs_coefficients),
    build = function(rv) {
      cs <- rv$cs_coefficients
      data.frame(Measure = .pretty_measure(names(cs)), CS = round(as.numeric(unlist(cs)), 3),
                 Interpretation = vapply(unlist(cs), function(x) sub(" —.*$", "", cs_interpretation(x)), ""), stringsAsFactors = FALSE)
    }),
  dag_edges = list(
    label = "DAG edge list", group = "Directed graph", needs = "Estimate a DAG first.",
    description = "Every arrow of the directed graph, with arc strength and direction probability for bootstrap fits.",
    available = function(rv) !is.null(rv$dag_adjacency),
    build = function(rv) build_dag_edge_list(rv$dag_adjacency, rv$dag_node_names, rv$dag_arc_strength, rv$dag_boot_strength)),
  dag_nodes = list(
    label = "DAG node structure", group = "Directed graph", needs = "Estimate a DAG first.",
    description = "Root, mediator and terminal nodes with in- and out-degree.",
    available = function(rv) !is.null(rv$dag_adjacency),
    build = function(rv) {
      res <- build_dag_node_structure(rv$dag_adjacency, rv$dag_node_names, arc_str = rv$dag_arc_strength, boot_strength = rv$dag_boot_strength)
      if (is.null(res)) NULL else res$table
    }),
  moderation_edges = list(
    label = "Moderated network edge changes", group = "Other models", needs = "Fit a moderated network first.",
    description = "Edge weights at each conditioned moderator value and their range.",
    available = function(rv) is.data.frame(rv$export_moderation),
    build = function(rv) rv$export_moderation),
  relimp_strengths = list(
    label = "Relative importance strengths", group = "Other models", needs = "Fit a relative importance network first.",
    description = "Node-level relative importance (LMG) strengths.",
    available = function(rv) is.data.frame(rv$export_relimp),
    build = function(rv) rv$export_relimp),
  nct_results = list(
    label = "NCT results", group = "Comparison", needs = "Run a Network Comparison Test first.",
    description = "Global strength and structure invariance plus edge-wise Holm-corrected tests.",
    available = function(rv) is.data.frame(rv$export_nct),
    build = function(rv) rv$export_nct),
  psy_structure = list(
    label = "EGA pipeline: EFA and EGA by item", group = "Psychometrics", needs = "Run the workflow on the EGA pipeline page first.",
    description = "Loadings, EGA community, item stability and network loading for every item, and why items were removed.",
    available = function(rv) is.list(rv$export_psy) && length(rv$export_psy) > 0,
    build = function(rv) rv$export_psy[[1]]),
  psy_cfa = list(
    label = "EGA pipeline: CFA fit, loadings and reliability", group = "Psychometrics", needs = "Run the workflow on the EGA pipeline page first.",
    description = "Fit indices, standardised loadings, alpha, composite reliability, AVE and MSV for the confirmed structure.",
    available = function(rv) is.list(rv$export_psy) && any(grepl("^Table 2", names(rv$export_psy))),
    build = function(rv) {
      t <- rv$export_psy; t <- t[grepl("^Table 2b", names(t))]
      if (length(t)) t[[1]] else NULL
    }),
  psy_invariance = list(
    label = "EGA pipeline: measurement invariance", group = "Psychometrics", needs = "Run the workflow with a grouping variable first.",
    description = "Configural, threshold, metric and scalar steps with fit changes and decisions.",
    available = function(rv) is.list(rv$export_psy) && any(grepl("^Table 3", names(rv$export_psy))),
    build = function(rv) rv$export_psy[[grep("^Table 3", names(rv$export_psy))[1]]]),
  psy_validity = list(
    label = "EGA pipeline: validity correlations", group = "Psychometrics", needs = "Run the workflow with related measures first.",
    description = "Spearman correlations between factor scores and related measures, Holm-adjusted.",
    available = function(rv) is.list(rv$export_psy) && any(grepl("^Table 4", names(rv$export_psy))),
    build = function(rv) rv$export_psy[[grep("^Table 4", names(rv$export_psy))[1]]]),
  psy_groups = list(
    label = "EGA pipeline: group differences", group = "Psychometrics", needs = "Run the workflow with a two-level grouping variable first.",
    description = "Welch t-tests and Cohen's d for each factor score and the total.",
    available = function(rv) is.list(rv$export_psy) && any(grepl("^Table 6", names(rv$export_psy))),
    build = function(rv) rv$export_psy[[grep("^Table 6", names(rv$export_psy))[1]]]),
  batch_summary = list(
    label = "Batch networks summary", group = "Batch", needs = "Run Batch Networks first.",
    description = "One row per preset: sample size, variables, edges and method.",
    available = function(rv) length(rv$batch_networks %||% list()) > 0,
    build = function(rv) {
      nets <- rv$batch_networks
      do.call(rbind, lapply(names(nets), function(pn) {
        r <- nets[[pn]]
        data.frame(Preset = pn, Method = r$method, N = r$n, Variables = r$p, Edges = sum(r$weight_matrix[upper.tri(r$weight_matrix)] != 0), stringsAsFactors = FALSE)
      }))
    }),
  decision_log = list(
    label = "Decision log", group = "Record", needs = "Nothing has been logged yet.",
    description = "Every methodological choice made in this session, with its rationale.",
    available = function(rv) length(rv$decision_log %||% list()) > 0,
    build = function(rv) {
      lg <- Filter(function(e) !isTRUE(e$superseded), rv$decision_log)
      do.call(rbind, lapply(lg, function(e) data.frame(
        Step = as.character(e$step %||% ""), Decision = as.character(e$decision %||% ""), Choice = as.character(e$choice %||% ""),
        Rationale = as.character(e$rationale %||% ""), stringsAsFactors = FALSE)))
    })
)

export_table_available <- function(rv, key) {
  spec <- EXPORT_TABLE_SPECS[[key]]
  !is.null(spec) && isTRUE(tryCatch(spec$available(rv), error = function(e) FALSE))
}

#' Build an export table (data frame) or NULL.
export_table_build <- function(rv, key) {
  spec <- EXPORT_TABLE_SPECS[[key]]
  if (is.null(spec) || !export_table_available(rv, key)) return(NULL)
  df <- tryCatch(spec$build(rv), error = function(e) NULL)
  if (is.null(df)) return(NULL)
  round_numeric_cols(df, 4)
}

#' Write one table to `file` as csv / xlsx / tex.
write_export_table <- function(df, file, format = c("csv", "xlsx", "tex"), caption = NULL) {
  format <- match.arg(format)
  switch(format,
    csv  = utils::write.csv(df, file, row.names = FALSE),
    xlsx = openxlsx::write.xlsx(df, file),
    tex  = writeLines(as.character(knitr::kable(df, format = "latex", booktabs = TRUE, row.names = FALSE, caption = caption)), file))
  invisible(file)
}

#' File name for an exported table.
export_table_filename <- function(rv, key, ext) {
  spec <- EXPORT_TABLE_SPECS[[key]]
  plain_filename(gsub("²", "2", spec$label %||% key, fixed = TRUE), ext)
}
