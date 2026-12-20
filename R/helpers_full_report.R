#' @include helpers_methods_text.R
NULL

# Full analysis report (HTML; the PDF export renders this same HTML).
#
# Publication-oriented: numbered APA-style tables, embedded figures, the
# structured Methods draft, interpretation notes with hyperlinked citations, the
# decision trail, software versions and a reference list. Sections appear only
# when requested AND available. The function returns a character vector of HTML
# lines (first "<!DOCTYPE html><html><head>", last "</body></html>").

REPORT_SECTION_CHOICES <- c(
  "Methods (structured draft)"       = "methods",
  "Network summary and figure"       = "summary",
  "Strongest edges"                  = "edges",
  "Centrality"                       = "centrality",
  "Accuracy and stability"           = "stability",
  "Communities"                      = "communities",
  "Bridge centrality"                = "bridge",
  "Predictability"                   = "predictability",
  "Directed acyclic graph (DAG)"     = "dag",
  "EGA pipeline (EFA, EGA, CFA)" = "psychometrics",
  "Analysis decisions (decision log)" = "decisions"
)

# data frame -> APA table string (numbers formatted, text escaped)
.fr_table <- function(df, number, title, note = NULL, digits = 3) {
  if (is.null(df) || nrow(df) == 0) return("")
  fmt <- function(x) if (is.numeric(x)) ifelse(is.na(x), "—", formatC(x, format = "f", digits = digits)) else html_esc(as.character(x))
  rows <- lapply(seq_len(nrow(df)), function(i) vapply(df, function(col) fmt(col)[i], ""))
  apa_table_string(number, title, headers = html_esc(colnames(df)), rows = rows, note = note)
}

.fr_para <- function(text) paste0("<p>", linkify_citations(text), "</p>")

build_full_report_html <- function(rv, sections, figures = TRUE) {
  p    <- rv$estimation_params %||% list()
  secs <- as.character(sections %||% character(0))
  method_lbl <- switch(as.character(p$method %||% ""), ebicglasso = "EBICglasso", pcor = "Partial correlations", ising = "Ising model",
                       mgm = "Mixed graphical model", cor = "Correlation network", bggm = "Bayesian GGM", as.character(p$method %||% "not recorded"))

  specs <- if (isTRUE(figures) && length(secs) > 0) tryCatch(build_report_figure_specs(rv), error = function(e) list()) else list()
  spec_keys <- vapply(specs, function(s) s$key, "")
  fig <- function(key) {
    i <- match(key, spec_keys)
    if (is.na(i)) return("")
    s <- specs[[i]]
    tryCatch(html_figure(sprintf("Figure %d", i), s$caption, png_data_uri(s$draw, width = s$width %||% 7, height = s$height %||% 6)),
             error = function(e) "")
  }
  tno <- 0L; nt <- function() { tno <<- tno + 1L; sprintf("Table %d", tno) }
  ref_keys <- character(0)
  labels_of <- function(raw) relabel_nodes(raw, node_label_map(rv))

  head <- c(
    "<!DOCTYPE html><html><head>",
    '<meta charset="UTF-8">',
    '<meta name="viewport" content="width=device-width, initial-scale=1">',
    "<title>Cleome — Network Analysis Report</title>",
    paste0("<style>", REPORT_CSS, "</style>"),
    "</head><body>",
    "<h1>Network Analysis Report</h1>",
    sprintf('<div class="meta">%s &middot; %s &middot; N = %s, %s variables</div>',
            html_esc(rv$data_name %||% "Dataset"), format(Sys.Date(), "%d %B %Y"), html_esc(p$n %||% "?"), html_esc(p$p %||% "?"))
  )
  body <- character()

  # ── Methods ────────────────────────────────────────────────────────────────
  if ("methods" %in% secs) {
    ms <- tryCatch(methods_sections(rv), error = function(e) list())
    body <- c(body, "<h2>Methods</h2>",
              if (length(ms) == 0) "<p><i>No analyses have been run yet.</i></p>"
              else vapply(ms, function(s) sprintf("<p><b>%s.</b> %s</p>", html_esc(s$heading), linkify_citations(s$text)), ""))
    ref_keys <- c(ref_keys, methods_reference_keys(ms))
  }

  # ── Network summary ────────────────────────────────────────────────────────
  if ("summary" %in% secs) {
    wm <- rv$weight_matrix
    rows <- list(c("Estimation method", html_esc(method_lbl)),
                 c("Sample size (<i>N</i>)", html_esc(p$n %||% "?")), c("Number of nodes", html_esc(p$p %||% "?")))
    if (!is.null(wm)) {
      k <- ncol(wm); pairs <- k * (k - 1) / 2; nz <- sum(wm[upper.tri(wm)] != 0, na.rm = TRUE)
      mabs <- if (nz > 0) mean(abs(wm[upper.tri(wm)][wm[upper.tri(wm)] != 0])) else NA_real_
      rows <- c(rows, list(c("Non-zero edges / possible edges", sprintf("%d / %d", nz, pairs)),
                           c("Network density", sprintf("%.2f", nz / max(pairs, 1))),
                           c("Mean absolute edge weight", if (is.na(mabs)) "—" else sprintf("%.3f", mabs))))
    }
    body <- c(body, "<h2>Network Summary</h2>",
              apa_table_string(nt(), "Summary of the Estimated Network", c("Statistic", "Value"), rows,
                               note = "Density is the proportion of possible edges that are non-zero."),
              fig("network"))
    ref_keys <- c(ref_keys, "epskamp_qgraph")
  }

  if ("edges" %in% secs && !is.null(rv$weight_matrix)) {
    el <- export_table_build(rv, "edge_list")
    if (!is.null(el) && nrow(el) > 0) {
      top <- utils::head(el[, c("Node_1", "Node_2", "Weight")], 20)
      colnames(top) <- c("Node 1", "Node 2", "Edge weight")
      body <- c(body, "<h2>Strongest Edges</h2>",
                .fr_table(top, nt(), sprintf("The %d Strongest Edges in the Network", nrow(top)),
                          note = sprintf("Showing %d of %d non-zero edges, ordered by absolute weight. The full edge list is available as a CSV export.", nrow(top), nrow(el))))
    }
  }

  # ── Centrality ─────────────────────────────────────────────────────────────
  if ("centrality" %in% secs && !is.null(rv$centrality_df)) {
    d <- rv$centrality_df
    num <- vapply(d, is.numeric, logical(1))
    raw <- d; raw[num] <- lapply(raw[num], round, digits = 3)
    z <- d; z[num] <- lapply(d[num], .et_zscore); z[num] <- lapply(z[num], round, digits = 3)
    body <- c(body, "<h2>Centrality Indices</h2>",
              .fr_para("Raw centrality scores are reported alongside standardised scores because z-scores can exaggerate the differences between indices and hide how much raw values vary between nodes (Burger et al., 2023). Expected influence preserves edge signs (Robinaugh, Millner, & McNally, 2016)."),
              .fr_table(raw, nt(), "Raw Centrality Indices", note = "Raw scores as returned by qgraph."),
              .fr_table(z, nt(), "Standardised (z-score) Centrality Indices", note = "z-scores computed across nodes."),
              fig("centrality"))
    ref_keys <- c(ref_keys, "robinaugh_ei", "burger_reporting_standards", "opsahl_centrality")
  }

  # ── Accuracy and stability ─────────────────────────────────────────────────
  if ("stability" %in% secs && (!is.null(rv$cs_coefficients) || !is.null(rv$boot_accuracy))) {
    acc <- tryCatch(stability_accuracy_stats(rv$boot_accuracy), error = function(e) NULL)
    tbl <- tryCatch(stability_tables(p, acc, rv$cs_coefficients, tryCatch(length(rv$boot_stability$boots), error = function(e) NULL)),
                    error = function(e) list())
    txt <- tryCatch(stability_results_text(acc, rv$cs_coefficients, p), error = function(e) list())
    body <- c(body, "<h2>Centrality Stability (CS-Coefficients) and Edge Accuracy</h2>",
              if (!is.null(txt$acc_html)) paste0("<p>", txt$acc_html, "</p>"), tbl$acc, fig("edge_accuracy"), fig("edge_difference"),
              if (!is.null(txt$cs_html)) paste0("<p>", txt$cs_html, "</p>"), tbl$cs, fig("stability"),
              .fr_para("CS-coefficients of at least .25 are required and .50 or more preferred before centrality rankings are interpreted (Epskamp, Borsboom, & Fried, 2018)."))
    ref_keys <- c(ref_keys, "epskamp_bootnet", "burger_reporting_standards")
  }

  # ── Communities ────────────────────────────────────────────────────────────
  if ("communities" %in% secs && !is.null(rv$community_membership)) {
    nodes <- rv$node_names %||% paste0("V", seq_along(rv$community_membership))
    df <- data.frame(Variable = unname(nodes), Community = rv$community_labels[rv$community_membership], stringsAsFactors = FALSE)
    body <- c(body, "<h2>Community Membership</h2>", .fr_table(df, nt(), "Community Membership of Each Variable"))
  }

  # ── Bridge ─────────────────────────────────────────────────────────────────
  if ("bridge" %in% secs && !is.null(rv$bridge_result)) {
    bt <- export_table_build(rv, "bridge")
    if (!is.null(bt)) {
      keep <- c("Node", "Community", grep("^Bridge", colnames(bt), value = TRUE)); keep <- keep[keep %in% colnames(bt) & !grepl("\\(z\\)$", keep)]
      body <- c(body, "<h2>Bridge Centrality</h2>",
                .fr_para("Bridge centrality identifies nodes that connect communities (Jones, Ma, & McNally, 2021). It is a property of the estimated network and should be treated as hypothesis-generating."),
                .fr_table(bt[, keep, drop = FALSE], nt(), "Bridge Centrality Indices"), fig("bridge"))
      ref_keys <- c(ref_keys, "jones_bridge")
    }
  }

  # ── Predictability ─────────────────────────────────────────────────────────
  if ("predictability" %in% secs && !is.null(rv$r2_values)) {
    pr <- export_table_build(rv, "predictability")
    r2 <- rv$r2_values
    body <- c(body, "<h2>Predictability</h2>",
              .fr_para(sprintf("Mean node predictability was %.2f (range %.2f–%.2f), i.e. on average %.0f%% of a node's variance was explained by its neighbours (Haslbeck & Fried, 2017).",
                               mean(r2, na.rm = TRUE), min(r2, na.rm = TRUE), max(r2, na.rm = TRUE), 100 * mean(r2, na.rm = TRUE))),
              .fr_table(pr[, c("Label", "R2"), drop = FALSE], nt(), "Node Predictability (R²)"), fig("predictability"))
    ref_keys <- c(ref_keys, "haslbeck_predictability")
  }

  # ── EGA pipeline ───────────────────────────────────────────────────────
  if ("psychometrics" %in% secs && !is.null(rv$psy_result)) {
    pres <- rv$psy_result
    ptabs <- tryCatch(psy_tables(pres), error = function(e) list())
    body <- c(body, "<h2>EGA pipeline</h2>",
              .fr_para(paste(psy_results_text(pres), collapse = " ")),
              unlist(lapply(names(ptabs), function(nm) .fr_table(ptabs[[nm]], nt(), sub("^Table [0-9a-z]+\\. ", "", nm)))))
    ref_keys <- c(ref_keys, "anyan_2026", "golino_ega", "christensen_bootega", "wu_estabrook", "chen_2007")
  }

  # ── DAG ────────────────────────────────────────────────────────────────────
  if ("dag" %in% secs && !is.null(rv$dag_adjacency)) {
    de <- export_table_build(rv, "dag_edges")
    body <- c(body, "<h2>Directed Acyclic Graph</h2>",
              .fr_para("The directed graph is exploratory. Arrows describe a possible ordering consistent with the data, not established causal effects (Ryan, Bringmann, & Schuurman, 2022; Briganti, Scutari, & McNally, 2023)."),
              if (!is.null(de)) .fr_table(de, nt(), "Arrows of the Estimated Directed Graph"), fig("dag_bic"), fig("dag_direction"), fig("dag"))
    ref_keys <- c(ref_keys, "briganti_bayesian_networks_tutorial", "ryan_causal_network")
  }

  # ── Decisions ──────────────────────────────────────────────────────────────
  if ("decisions" %in% secs && length(rv$decision_log %||% list()) > 0) {
    dt <- export_table_build(rv, "decision_log")
    if (!is.null(dt)) body <- c(body, "<h2>Analysis Decisions</h2>", .fr_table(dt[, c("Step", "Decision", "Choice")], nt(), "Methodological Decisions Recorded During the Analysis"))
  }

  # ── Software (always) ──────────────────────────────────────────────────────
  v <- function(pkg) tryCatch(as.character(utils::packageVersion(pkg)), error = function(e) NA_character_)
  pk <- c("qgraph", "bootnet", "EGAnet", "networktools", "mgm", "igraph", "NetworkComparisonTest", "bnlearn")
  used <- vapply(pk, function(x) !is.na(v(x)), TRUE)
  sw <- data.frame(Software = c("R", pk[used]), Version = c(paste(R.version$major, R.version$minor, sep = "."), vapply(pk[used], v, "")), stringsAsFactors = FALSE)
  body <- c(body, "<h2>Software Versions</h2>", .fr_table(sw, nt(), "Software Used"))

  refs <- if (length(ref_keys) > 0) html_reference_list(unique(ref_keys)) else ""
  c(head, body, refs,
    sprintf('<p class="draft">Generated with Cleome on %s. Machine-generated draft: verify every value and add your own interpretation before submission.</p>', format(Sys.Date(), "%d %B %Y")),
    "</body></html>")
}
