
# ── APA 7-ready Word (.docx) export ────────────────────────────────────────────
#
# Builds a genuine Word document (via `officer` + `flextable`, both required
# dependencies per R/setup/packages.R) — the "APA-ready" counterpart to
# mod_reporting.R's HTML "Full Analysis Report" (which cannot produce a real
# .docx on its own).
#
# Design notes:
#   - Tables use `flextable::theme_apa()` — the package's own purpose-built
#     APA-7 table theme (three-line borders: a rule above the header row, a
#     rule below it, and a rule at the very bottom; NO vertical lines
#     anywhere; NO cell shading; non-bold, centred header text). An earlier
#     version of this file used officer's built-in "Table Grid" style
#     instead, which draws a full grid — vertical AND horizontal lines on
#     every cell — and is explicitly NOT APA format. flextable was added as
#     a project dependency specifically to fix this; see the comment in
#     R/setup/packages.R.
#   - Every numbered table/figure caption follows APA 7 exactly: the number
#     line ("Table N" / "Figure N") in BOLD on its own line, the title in
#     ITALICS in Title Case on the next line, then the table/image itself,
#     then an optional Note line where ONLY the word "Note." is italicised
#     and the remaining text is regular weight (a full-line italic "Note. …"
#     — which the previous version of this file used — is also not correct
#     APA style).
#   - Values that are mathematically bounded to |x| <= 1 (edge weights /
#     partial correlations) are printed WITHOUT a leading zero (".45", not
#     "0.45"; "-.45", not "-0.45") per APA numerals convention. Values that
#     are not so bounded (raw centrality, R², CS-coefficients, counts) keep
#     the leading zero.
#   - Body text uses one APA-7-sanctioned font (Times New Roman 12pt) with
#     double line spacing throughout, applied explicitly rather than left to
#     whatever the underlying blank docx template happens to default to.
#   - Table numbering follows the EXACT SAME order as R/helpers/
#     download_naming.R's TABLE_KEYS, so "Table 3" here and a standalone
#     "Table_3_…" download of the same content always agree. Figure
#     numbering reuses mod_reporting.R's build_report_figure_specs()
#     directly (that function is itself the source of truth FIGURE_KEYS
#     mirrors) so the SAME figures, in the SAME order, appear here as in the
#     Step 11 figure bundle and every individual Step tab's own download.
#   - Every section is gated on the presence of its underlying rv$ field —
#     sections are silently skipped (not shown as empty/blank) if the user
#     hasn't produced that result yet.
#   - The Methods section reuses mod_reporting.R's existing
#     methods_paragraph_text()/methods_estimation_sentence() functions (do
#     not duplicate that prose here) and additionally layers in decision-log
#     detail (rv$decision_log, via R/helpers/decision_log.R) for
#     methodological choices the original generator never covered (missing-
#     data handling, community-detection algorithm, centrality/bridge EI
#     scaling, the actual bootstrap B / NCT permutations actually used) —
#     preferring the decision log (what the user actually did) over the
#     generator's own text wherever both exist.

# ── Decision-log lookup helpers ────────────────────────────────────────────────

# Latest *active* (non-superseded) entry for a step (+ optional decision key).
# Appropriate for one-shot choices where a later run should fully replace the
# earlier description (estimation method, missing-data handling, centrality
# scaling, community-detection algorithm, bridge measures, NCT).
.apa_dlog_latest <- function(rv, step, decision = NULL) {
  entries <- decision_log_active(rv)
  entries <- Filter(function(e) identical(e$step, step) &&
                       (is.null(decision) || identical(e$decision, decision)),
                     entries)
  if (length(entries) == 0) return(NULL)
  entries[[length(entries)]]
}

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
  est_sent <- if (!is.null(est_entry)) {
    paste0("Networks were estimated using ", est_entry$choice, ".",
           if (nchar(est_entry$rationale %||% "") > 0) paste0(" ", est_entry$rationale) else "")
  } else {
    methods_estimation_sentence(rv)
  }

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

#' Case-dropping stability CS-coefficients table (bootnet::corStability()
#' output, one row per centrality measure it was computed for).
build_stability_cs_apa_df <- function(cs_coefficients) {
  if (is.null(cs_coefficients) || length(cs_coefficients) == 0) return(NULL)
  vals <- unlist(cs_coefficients)
  data.frame(
    Measure         = names(vals),
    CS_Coefficient  = vapply(vals, apa_num, character(1), digits = 2),
    Interpretation  = ifelse(vals >= 0.50, "Good",
                        ifelse(vals >= 0.25, "Acceptable", "Insufficient (< .25)")),
    stringsAsFactors = FALSE
  )
}

#' Predictability (R^2) table — one row per node.
build_predictability_apa_df <- function(r2_values) {
  if (is.null(r2_values) || length(r2_values) == 0) return(NULL)
  df <- data.frame(
    Node = names(r2_values),
    R2   = vapply(as.numeric(r2_values), apa_num_noz, character(1), digits = 2),
    stringsAsFactors = FALSE
  )
  names(df)[2] <- "R²"   # display as "R²" (superscript 2), not the literal "R2"
  df
}

# ── Document-wide APA typography ────────────────────────────────────────────────
# One sanctioned APA-7 font (Table 2.1, "Font") used everywhere in this
# document — headings, body text, table content, figure captions, notes —
# rather than leaving it to whatever the underlying blank docx template
# defaults to (unverified, and inconsistent between machines/Word versions).
APA_FONT      <- "Times New Roman"
                           # double spacing and a smaller size than body text
                           # for table content as long as it stays legible

# ── A4 page geometry ─────────────────────────────────────────────────────────
# officer::read_docx()'s bundled blank template's default page size is not
# guaranteed to be A4 (it can default to US Letter depending on the
# officer/Word installation) — explicitly setting it here, rather than
# trusting the template, is what actually guarantees "never overflows an A4
# sheet" instead of merely hoping the default happens to already be A4.
# Standard 1-inch margins on all sides, per APA 7 Section 2.19.
APA_PAGE_WIDTH_IN  <- 8.27   # A4 width

# ── officer building blocks ─────────────────────────────────────────────────────

.apa_fp_text <- function(bold = FALSE, italic = FALSE, size = APA_FONT_SIZE) {
  officer::fp_text(bold = bold, italic = italic, font.size = size, font.family = APA_FONT)
}

# Single-spaced paragraph formatting (used for table/figure Notes, which APA
# permits at single/1.5/double spacing — single keeps notes visually
# distinct from double-spaced body prose and is the most common published
# convention).
.apa_fp_par_note <- function(align = "left") {
  officer::fp_par(text.align = align, line_spacing = 1)
}

# APA 7 Level 1 heading: centred, bold, Title Case (Table 2.1). Built
# explicitly with body_add_fpar rather than relying on the docx template's
# built-in "heading 1" style, since that style's font is unverified and, in
# officer's default blank template, is NOT Times New Roman — using it would
# silently break the "one consistent font throughout" requirement this file
# otherwise enforces everywhere else.
.apa_heading <- function(doc, text) {
  officer::body_add_fpar(
    doc,
    officer::fpar(officer::ftext(text, .apa_fp_text(bold = TRUE, size = APA_FONT_SIZE)),
                  fp_p = officer::fp_par(text.align = "center", line_spacing = 2))
  )
}

# Table/figure Note line: ONLY the word "Note." is italicised; the remainder
# of the note text is regular weight, single-spaced, in a single paragraph —
# per APA 7 Section 7.14 (tables) / 7.27 (figures). A previous version of
# this file italicised the ENTIRE note line, which is not correct APA style.
.apa_note_par <- function(doc, note_text) {
  officer::body_add_fpar(
    doc,
    officer::fpar(
      officer::ftext("Note. ", .apa_fp_text(italic = TRUE, size = APA_TABLE_SIZE)),
      officer::ftext(note_text, .apa_fp_text(italic = FALSE, size = APA_TABLE_SIZE)),
      fp_p = .apa_fp_par_note("left")
    )
  )
}

# Resolve an actually-available PARAGRAPH style name from the CURRENT doc's
# real style list before ever referencing one by a hardcoded guess (e.g.
# "centered", for image centring). officer's style-name validation for
# several body_add_*() functions is effectively deferred to
# print(doc, target=file) time rather than raised immediately at the call
# site, so a per-call tryCatch does NOT reliably catch a bad style name — an
# earlier version of this file hit exactly this failure mode with a
# hardcoded "Table Grid" table-style reference (see this file's header
# comment). Checking the real style list up front avoids ever referencing a
# style that doesn't exist.
.apa_resolve_paragraph_style <- function(doc, preferred) {
  info <- tryCatch(officer::styles_info(doc), error = function(e) NULL)
  if (is.null(info) || !("style_type" %in% names(info))) return(NULL)
  par_styles <- info$style_name[info$style_type == "paragraph"]
  if (preferred %in% par_styles) preferred else NULL
}

# Build a data.frame into a genuinely APA-7-formatted table: flextable's
# theme_apa() gives the three-line border (top rule / rule under header /
# bottom rule, no vertical lines, no shading, non-bold centred header) that
# is the actual APA requirement — officer's own body_add_table() has no
# per-border formatting API capable of this, which is why flextable is used
# here instead of (as an earlier version of this file did) approximating
# with officer's built-in "Table Grid" style.
.apa_add_table <- function(doc, df) {
  ft <- tryCatch({
    # Underscore-separated column names (e.g. "CS_Coefficient",
    # "Bridge_Strength" — used internally so they're valid, unambiguous
    # data.frame names) are given human-readable, space-separated header
    # labels for display, without touching the underlying data.frame names
    # anywhere else in the codebase that might read these columns back.
    header_labels <- setNames(as.list(gsub("_", " ", names(df))), names(df))

    ft0 <- flextable::flextable(df)
    ft0 <- flextable::set_header_labels(ft0, values = header_labels)
    ft0 <- flextable::theme_apa(ft0)
    ft0 <- flextable::font(ft0, fontname = APA_FONT, part = "all")
    ft0 <- flextable::fontsize(ft0, size = APA_TABLE_SIZE, part = "all")
    ft0 <- flextable::align(ft0, align = "center", part = "header")
    ft0 <- flextable::align(ft0, j = 1, align = "left", part = "all")
    ft0 <- flextable::autofit(ft0)
    # autofit() alone sizes columns to their content with no page-width cap —
    # a wide table (e.g. an edge-weight matrix for a 20+ node network) can
    # end up wider than the page and get clipped/overflow in Word. fit_to_width()
    # proportionally shrinks column widths (never enlarges) so the table
    # never exceeds the usable A4 content width (APA_CONTENT_WIDTH_IN).
    ft0 <- tryCatch(
      flextable::fit_to_width(ft0, max_width = APA_CONTENT_WIDTH_IN),
      error = function(e) ft0
    )
    ft0
  }, error = function(e) NULL)

  if (is.null(ft)) {
    # Extremely defensive fallback (flextable failed to build for some
    # reason) — still produce SOME output rather than losing the report.
    return(tryCatch(
      officer::body_add_table(doc, value = df, first_row = TRUE),
      error = function(e2) officer::body_add_par(doc, "[Table could not be rendered.]")
    ))
  }

  tryCatch(
    flextable::body_add_flextable(doc, ft, align = "left"),
    error = function(e) officer::body_add_par(doc, "[Table could not be rendered.]")
  )
}

# ── Main entry point ────────────────────────────────────────────────────────────

#' Build a complete APA-7-ready Word (.docx) report from the current session
#' state. Every section is skipped (not shown blank) when its underlying
#' rv$ field is NULL. Returns an officer "rdocx" object; the caller is
#' responsible for `print(doc, target = file)`.
build_apa_report_docx <- function(rv) {
  doc <- officer::read_docx()

  # Explicitly force A4 page size + 1" margins on the default section, rather
  # than trusting officer's bundled blank template (which is not guaranteed
  # to default to A4 — it can vary by officer version/locale). Wrapped in
  # tryCatch: if this specific officer version's prop_section()/page_size()/
  # page_mar() argument names don't match, silently fall back to the
  # template's own default page size rather than failing the whole export —
  # APA_CONTENT_WIDTH_IN (used for table/figure width capping below) still
  # assumes A4, so tables/figures stay safely undersized either way.
  doc <- tryCatch({
    officer::body_set_default_section(doc, officer::prop_section(
      page_size    = officer::page_size(width = APA_PAGE_WIDTH_IN, height = APA_PAGE_HEIGHT_IN, orient = "portrait"),
      page_margins = officer::page_mar(
        top = APA_MARGIN_IN, bottom = APA_MARGIN_IN,
        left = APA_MARGIN_IN, right = APA_MARGIN_IN,
        header = 0.5, footer = 0.5, gutter = 0
      )
    ))
  }, error = function(e) doc)

  # ── Title block (centred, per APA 7 title-page convention) ────────────────
  doc <- officer::body_add_fpar(
    doc,
    officer::fpar(officer::ftext("Network Analysis Report", .apa_fp_text(bold = TRUE, size = 16)),
                  fp_p = officer::fp_par(text.align = "center"))
  )
  doc <- officer::body_add_fpar(
    doc,
    officer::fpar(officer::ftext(
      paste0("Generated by Cleome on ", format(Sys.Date(), "%B %d, %Y")),
      .apa_fp_text(italic = TRUE, size = APA_FONT_SIZE)
    ), fp_p = officer::fp_par(text.align = "center"))
  )

  # ── Results — split into 3 importance-ranked sections (R/helpers/
  # result_importance.R), rather than one flat Tables-then-Figures dump.
  # Grounded in Burger et al. (2023)'s reporting-standards checklist: a
  # compact main-text SUMMARY STATISTIC for several results (density, CS-
  # coefficient, mean R², mean CI width) is treated as non-negotiable
  # regardless of study focus, while the full table/figure behind that
  # statistic is standard supplementary material — see
  # result_importance.R's header comment for the full rationale and the
  # explicit caveat that bridge/DAG/comparison results should be manually
  # promoted to Tier 1 if they ARE the study's central research question.
  #
  # Table/figure NUMBERING still comes from download_naming.R's
  # table_number_for_key()/fig_number_for_key() (the same canonical,
  # availability-gated order used by every standalone download and the
  # Step 11 bundle) regardless of which of the 3 sections below a given
  # table/figure ends up displayed in — so "Table 3" always means the same
  # content everywhere in the app, independent of importance tier.
  cen_df   <- rv$centrality_df
  # Arc list (From/To/Type/BIC/Directional Probability) — reuses mod_dag.R's
  # own edge-list builder (the same data driving the DAG figures' edge
  # widths) so the table and the narrative sentences added in
  # result_importance.R's dag/dag_bic/dag_direction entries are always
  # describing the exact same arcs. TABLE_AVAILABLE$dag already existed in
  # download_naming.R (for numbering purposes) before this table itself
  # existed — a table_defs entry was the missing half.
  dag_df <- if (!is.null(rv$dag_adjacency)) {
    tryCatch(
      build_dag_edge_list(rv$dag_adjacency, rv$dag_node_names,
                           arc_str = rv$dag_arc_strength, boot_strength = rv$dag_boot_strength),
      error = function(e) NULL
    )
  } else NULL

  # key -> list(title=, df=, note=) — one entry per possible table, in the
  # SAME key-order as download_naming.R's TABLE_KEYS.
  table_defs <- list(
    weight_matrix = list(title = "Edge Weight Matrix", df = wm_df, note = paste0(
      "Values are edge weights (",
      switch(rv$estimation_params$method %||% "",
        mgm   = "mixed graphical model pairwise weights; edges involving a categorical variable are unsigned",
        ising = "Ising model edge parameters",
        pcor  = "partial correlations",
        cor   = "zero-order correlations",
        "partial correlations / regularised weights"),
      ") from the estimated ",
      "network, shown without a leading zero as they are bounded to |1| (APA numerals convention). ",
      "Only the lower triangle is shown, following convention for symmetric matrices; the diagonal ",
      "and upper triangle are left blank.")),
    centrality = list(title = "Centrality Indices for the Estimated Network", df = cen_df_fmt, note =
      "Higher values indicate greater centrality. See Method for the scaling (raw vs. z-standardised) applied to each measure."),
    edge_accuracy = list(title = "Bootstrapped Edge-Weight Accuracy Summary", df = boot_df, note =
      "A mean 95% CI width below approximately .30 is generally considered to indicate acceptable edge-weight precision (Epskamp et al., 2018)."),
    stability = list(title = "Centrality Stability (CS-Coefficients)", df = cs_df, note =
      "CS-coefficient indicates the proportion of the sample that can be dropped while centrality rankings remain stable (correlation >= .70). Values below .25 are considered unacceptable stability (Epskamp et al., 2018)."),
    communities = list(title = "Community Membership", df = comm_df, note =
      "See Method for the community-detection algorithm (or a priori assignment) used to derive these groupings."),
    bridge = list(title = "Bridge Centrality Indices", df = bridge_df, note =
      "Bridge indices quantify each node's connectivity to communities other than its own (Jones et al., 2019). See Method for scaling and community definitions used."),
    predictability = list(title = "Node Predictability (R²)", df = pred_df, note =
      "R² is the proportion of each node's variance explained by its neighbours in the network, shown without a leading zero as it is bounded to [0, 1]. Values > .30 indicate a well-connected network; values < .10 suggest sparse connections or measurement issues (Haslbeck & Fried, 2017)."),
    dag = list(title = "Directed Acyclic Graph — Arc List", df = dag_df, note = paste0(
      "\"Type\" distinguishes fully directed arcs from PC-algorithm edges whose direction could not be ",
      "determined (\"Undirected (ambiguous)\"). BIC = the model-fit contribution of removing that arc ",
      "(bootstrap-averaged hill-climbing only); Directional Probability = the proportion of bootstrap ",
      "resamples supporting the direction shown (bootstrap-averaged hill-climbing only) — both are blank ",
      "for PC-algorithm results and single hill-climbing fits, which have no bootstrap basis for either value."))
  )
    for (i in seq_along(fig_specs)) {
      spec <- fig_specs[[i]]
      png_path <- file.path(tmp_dir, sprintf("fig_%d.png", i))
      ok <- tryCatch({
        # Word handles very large embedded rasters poorly, so the document
        # copy is capped at 600 dpi; the figure bundle / standalone downloads
        # use the full resolution chosen in the top bar.
        save_figure(png_path, spec$draw, width = spec$width %||% 7, height = spec$height %||% 6,
                    fmt = "png", dpi = min(export_dpi(rv), 600L), bg = spec$bg %||% "white")
        TRUE
      }, error = function(e) FALSE)
      if (isTRUE(ok)) fig_by_key[[spec$key]] <- list(spec = spec, png_path = png_path)
    }

    # rv$importance_tier_overrides (set from Step 11's "Customise importance
    # tiers" UI) lets a user reclassify any key against a different
    # sub-discipline/journal convention than the Burger et al. (2023) default
    # baked into RESULT_IMPORTANCE_BURGER2023 — see result_importance_for().
    importance_overrides <- rv$importance_tier_overrides %||% list()
    # as.integer() below: result_importance_for()$tier values (and the 3L
    # fallback) are correct in VALUE but RESULT_IMPORTANCE_BURGER2023's own
    # `tier = 1`/`2`/`3` entries in result_importance.R are bare numeric
    # literals (type double, not integer, since R only treats a literal as
    # integer when suffixed `1L`) — vapply(FUN.VALUE = integer(1)) enforces
    # strict typing and errored on that double with "values must be type
    # 'integer', but FUN(X[[1]]) result is type 'double'" on every export.
    tiers    <- setNames(vapply(all_keys, function(k) as.integer(result_importance_for(k, importance_overrides)$tier %||% 3L), integer(1)), all_keys)

    # ── Section 2 — Supplementary Materials ─────────────────────────────
    # Tier 2 items, PLUS the full table/figure "detail" behind every Tier 1
    # summary statistic printed above (weight matrix, edge-accuracy ladder,
    # stability plot, predictability table) — these are standard
    # supplementary material in this literature, not omitted, just not in
    # the main body.
    supp_keys <- all_keys[tiers == 2 | (tiers == 1 & has_stat)]
  doc <- .apa_note_par(
    doc,
    paste0(
      "Report generated automatically by Cleome on ", format(Sys.Date(), "%B %d, %Y"), ". ",
      "All results should be reviewed and interpreted by the researcher before publication."
    )
  )
}
