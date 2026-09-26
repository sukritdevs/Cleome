
# ALL matching entries regardless of superseded status, in chronological
# order. Used only for the bootstrap step: mod_stability.R logs both the
# edge-accuracy bootstrap and the case-dropping stability bootstrap under the
# identical step/decision pair ("Stability/Accuracy" / "Bootstrap type"), so
# log_decision()'s idempotency rule marks the first as "superseded" when the
# second runs — even though both descriptions are still substantively true
# and both should be reported. decision_log_active() would only surface the
# most recent of the two, so we deliberately read the raw log here instead.
.apa_dlog_all <- function(rv, step, decision = NULL) {
  log <- rv$decision_log %||% list()
  Filter(function(e) identical(e$step, step) &&
           (is.null(decision) || identical(e$decision, decision)),
         log)
}

# ── Methods section text ───────────────────────────────────────────────────────

#' Build the ordered list of Methods paragraphs for the Word report.
#' Returns a character vector (one paragraph per element); empty/NULL pieces
#' are dropped so missing information never renders as blank paragraphs.
build_apa_methods_paragraphs <- function(rv) {
  p    <- rv$estimation_params %||% list()

  # Bootstrap — prefer actual decision-log entries (real B, CS-coefficients)
  # over the generator's hardcoded "B = 1,000" text; combine both the
  # edge-accuracy and case-dropping stability entries when both exist (see
  # .apa_dlog_all()'s comment above for why raw log entries are used here).
  boot_entries <- .apa_dlog_all(rv, "Stability/Accuracy", "Bootstrap type")
  boot_sent <- if (length(boot_entries) > 0) {
    choices <- unique(vapply(boot_entries, function(e) e$choice %||% "", character(1)))
    paste(choices, collapse = " ")
  } else if (!is.null(rv$boot_accuracy)) {
    paste0(
      "Edge weight accuracy was assessed using non-parametric case bootstrapping and centrality ",
      "stability was evaluated using case-dropping subset bootstrapping (Epskamp et al., 2018)."
    )
  } else NULL
}

# ── Numeral formatting (APA 7, Section 6.36) ────────────────────────────────────

#' Formats a number that is mathematically bounded to |x| <= 1 (correlations,
#' partial correlations / edge weights, proportions) WITHOUT a leading zero,
#' e.g. 0.45 -> ".45", -0.45 -> "-.45", exactly `digits` decimal places.
#' Values >= 1 in magnitude (which should not normally occur for this class
#' of statistic, but can for e.g. a perfectly correlated pair) are left with
#' their leading digit intact ("1.00" stays "1.00").
apa_num_noz <- function(x, digits = 2) {
  if (is.na(x)) return("")
  s <- sprintf(paste0("%.", digits, "f"), x)
  sub("^(-?)0\\.", "\\1.", s)
}

#' Formats an unbounded number (raw centrality, R^2, CS-coefficients, counts)
#' with the leading zero retained, exactly `digits` decimal places.
apa_num <- function(x, digits = 2) {
  if (is.na(x)) return("")
  sprintf(paste0("%.", digits, "f"), x)
}

# ── Table-data builders (each returns a data.frame or NULL if unavailable) ─────

#' APA-style lower-triangle edge-weight matrix: diagonal and upper triangle
#' left blank, node names as row/column headers. Edge weights are partial
#' correlations / regularised weights bounded to |x| <= 1, so they are
#' printed without a leading zero (apa_num_noz()), per APA numerals style.
build_edge_weight_apa_df <- function(weight_matrix, node_names = NULL) {
  if (is.null(weight_matrix)) return(NULL)
  n  <- ncol(weight_matrix)
  nm <- node_names %||% colnames(weight_matrix) %||% paste0("V", seq_len(n))
  if (length(nm) != n) nm <- paste0("V", seq_len(n))

  m <- matrix("", nrow = n, ncol = n)
  for (i in seq_len(n)) {
    for (j in seq_len(n)) {
      if (j < i) m[i, j] <- apa_num_noz(round(weight_matrix[i, j], 2), digits = 2)
    }
  }
  df <- as.data.frame(m, stringsAsFactors = FALSE)
  colnames(df) <- nm
  cbind(data.frame(Node = nm, stringsAsFactors = FALSE), df)
}

#' Bridge centrality table — one row per node, one column per bridge measure
#' actually present in the bridge_result list (networktools::bridge() output).
#' BRIDGE_SLOTS (defined in R/modules/mod_bridge.R, sourced before this file
#' is used) gives the verified slot names.
build_bridge_apa_df <- function(bridge_result, node_names = NULL) {
  if (is.null(bridge_result)) return(NULL)
  slot_labels <- tryCatch(unlist(BRIDGE_SLOTS, use.names = FALSE), error = function(e) character(0))
  if (length(slot_labels) == 0) {
    slot_labels <- c("Bridge Strength", "Bridge Betweenness", "Bridge Closeness",
                      "Bridge Expected Influence (1-step)", "Bridge Expected Influence (2-step)")
  }
  avail <- intersect(slot_labels, names(bridge_result))
  if (length(avail) == 0) return(NULL)

  nodes <- node_names %||% names(bridge_result[[avail[1]]])
  df <- data.frame(Node = nodes, stringsAsFactors = FALSE)
  for (k in avail) {
    colname <- gsub("[^A-Za-z0-9]+", "_", k)
    colname <- gsub("_+$", "", colname)
    vals <- as.numeric(bridge_result[[k]])
    if (length(vals) == length(nodes)) df[[colname]] <- vapply(vals, apa_num, character(1), digits = 3)
  }
  df
}

#' Community membership table.
build_community_apa_df <- function(membership, labels, node_names = NULL) {
  if (is.null(membership) || is.null(labels)) return(NULL)
  nodes <- node_names %||% paste0("V", seq_along(membership))
  if (length(nodes) != length(membership)) nodes <- paste0("V", seq_along(membership))
  data.frame(Node = nodes, Community = labels[membership], stringsAsFactors = FALSE)
}

#' Bootstrap edge-accuracy summary table — reuses the same CI-column-detection
#' logic and "mean CI width" statistic used for the on-screen bootstrap
#' dashboard value boxes in mod_stability.R (output$accuracy_summary), rather
#' than recomputing something new.
build_bootstrap_summary_apa_df <- function(boot_accuracy) {
  if (is.null(boot_accuracy)) return(NULL)
  summ <- tryCatch(summary(boot_accuracy), error = function(e) NULL)
  if (is.null(summ)) return(NULL)

  lo <- intersect(c("CI.lower", "CIlower", "q2.5%", "quantile0.025"), colnames(summ))[1]
  hi <- intersect(c("CI.upper", "CIupper", "q97.5%", "quantile0.975"), colnames(summ))[1]
  type_col <- intersect(c("type", "Type"), colnames(summ))[1]

  summ_edges <- if (!is.na(type_col)) {
    summ[!is.na(summ[[type_col]]) & summ[[type_col]] == "edge", ]
  } else summ

  n_edges <- nrow(summ_edges)
  mean_ci_width <- if (!is.na(lo) && !is.na(hi))
    mean(abs(summ_edges[[hi]] - summ_edges[[lo]]), na.rm = TRUE) else NA
  n_nonzero <- if (!is.na(lo) && !is.na(hi))
    sum(!is.na(summ_edges[[lo]]) & (summ_edges[[lo]] > 0 | summ_edges[[hi]] < 0), na.rm = TRUE) else NA
  n_boots <- tryCatch(length(boot_accuracy$boots), error = function(e) NA_integer_)

  data.frame(
    Statistic = c("Bootstrap resamples (B)", "Number of edges", "Edges excluding zero (95% CI)",
                  "Mean 95% CI width"),
    Value = c(
      if (is.na(n_boots)) "Unknown" else as.character(n_boots),
      as.character(n_edges),
      if (is.na(n_nonzero)) "Unknown" else as.character(n_nonzero),
      if (is.na(mean_ci_width)) "Unknown" else apa_num(round(mean_ci_width, 3), digits = 3)
    ),
    stringsAsFactors = FALSE
  )
}
