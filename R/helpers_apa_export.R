#' @include helpers_decision_log.R
NULL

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
  n    <- p$n %||% "?"
  pvar <- p$p %||% "?"

  opening <- paste0(
    "Psychological network analysis was employed to examine the structure of ",
    "associations among ", pvar, " variables (N = ", n, ")."
  )

  # Missing data — the original generator never mentions this at all; only
  # available via the decision log (logged in mod_import.R Step 1).
  md <- .apa_dlog_latest(rv, "Missing Data", "Handling method")
  missing_sent <- if (!is.null(md)) {
    paste0("Missing data were handled using ", md$choice, ".",
           if (nchar(md$rationale %||% "") > 0) paste0(" ", md$rationale) else "")
  } else NULL

  # Network estimation — prefer the decision log (captures e.g. multiple-
  # imputation pooling that the generator's hardcoded switch() does not),
  # falling back to the existing generator logic when no entry exists yet.
  est_entry <- .apa_dlog_latest(rv, "Network Estimation", "Estimation method")
  est_sent <- if (!is.null(est_entry)) {
    paste0("Networks were estimated using ", est_entry$choice, ".",
           if (nchar(est_entry$rationale %||% "") > 0) paste0(" ", est_entry$rationale) else "")
  } else {
    methods_estimation_sentence(rv)
  }

  # Centrality scaling (incl. Expected Influence scaling choice)
  cen_entry <- .apa_dlog_latest(rv, "Centrality", "Centrality measure scaling")
  centrality_sent <- if (!is.null(cen_entry)) {
    paste0("Centrality indices were computed with the following scaling: ", cen_entry$choice, ".")
  } else NULL

  # Community detection algorithm actually used
  comm_entry <- .apa_dlog_latest(rv, "Community Detection", "Algorithm")
  community_sent <- if (!is.null(comm_entry)) {
    paste0("Community structure was determined using ", comm_entry$choice, ".")
  } else NULL

  # Bridge centrality measures / EI scaling
  bridge_entry <- .apa_dlog_latest(rv, "Bridge Analysis", "Bridge centrality measure(s)")
  bridge_sent <- if (!is.null(bridge_entry)) {
    paste0("Bridge centrality was computed using: ", bridge_entry$choice, ".")
  } else NULL

  # Bootstrap — prefer actual decision-log entries (real B, CS-coefficients)
  # over the generator's hardcoded "B = 1,000" text; combine both the
  # edge-accuracy and case-dropping stability entries when both exist (see
  # .apa_dlog_all()'s comment above for why raw log entries are used here).
  boot_entries <- .apa_dlog_all(rv, "Stability/Accuracy", "Bootstrap type")
  boot_sent <- if (length(boot_entries) > 0) {
    # The log records e.g. "Non-parametric case bootstrapping — edge-weight accuracy (B = 1000)";
    # written here as one sentence. The CS-coefficients are results and are reported there.
    choices <- unique(vapply(boot_entries, function(e) e$choice %||% "", character(1)))
    # The number of resamples, logged as "(B = 1000)" or "(1,000 resamples)".
    b_of <- function(pattern) {
      hit <- grep(pattern, choices, value = TRUE, ignore.case = TRUE)
      if (!length(hit)) return(NA_character_)
      m <- regmatches(hit[1], regexec("\\(B = ([0-9,]+)\\)|\\(([0-9,]+) resamples\\)", hit[1]))[[1]]
      if (!length(m)) NA_character_ else if (nzchar(m[2])) m[2] else m[3]
    }
    b_acc <- b_of("accuracy"); b_stab <- b_of("stability|case-dropping")
    parts <- c(if (!is.na(b_acc)) sprintf("edge-weight accuracy was assessed with a nonparametric bootstrap (B = %s)", b_acc),
               if (!is.na(b_stab)) sprintf("the stability of the centrality indices with a case-dropping subset bootstrap (B = %s)", b_stab))
    # One pair of brackets: "(B = 1,000; Epskamp et al., 2018)", not "(B = 1,000) (Epskamp et al., 2018)".
    if (length(parts)) sub("\\)$", "; Epskamp et al., 2018).", paste0(toupper(substr(parts[1], 1, 1)), substring(paste(parts, collapse = " and "), 2)))
    else paste(choices, collapse = " ")
  } else if (!is.null(rv$boot_accuracy)) {
    paste0(
      "Edge weight accuracy was assessed using non-parametric case bootstrapping and centrality ",
      "stability was evaluated using case-dropping subset bootstrapping (Epskamp et al., 2018)."
    )
  } else NULL

  # Network comparison / NCT
  nct_entry <- .apa_dlog_latest(rv, "Network Comparison", "Comparison method")
  nct_sent <- if (!is.null(nct_entry)) {
    paste0(sub("\\.$", "", nct_entry$choice), ".",
           if (nchar(nct_entry$rationale %||% "") > 0) paste0(" ", nct_entry$rationale) else "")
  } else NULL

  r_ver  <- paste(R.version$major, R.version$minor, sep = ".")
  # The version as the package states it ("1.9.8"), not packageVersion()'s re-formatting.
  qg_ver <- tryCatch(utils::packageDescription("qgraph", fields = "Version"), error = function(e) "?")
  bn_ver <- tryCatch(utils::packageDescription("bootnet", fields = "Version"), error = function(e) "?")
  pkg_sent <- paste0(
    "All analyses were conducted in R version ", r_ver, " (R Core Team, ", R.version$year, ") using the ",
    "qgraph (version ", qg_ver, "; Epskamp et al., 2012) and bootnet (version ", bn_ver, "; Epskamp et al., 2018) ",
    "packages, through Cleome version ", .apa_reference_records()[["cleome_software"]]$version %||% "", " (Bhatnagar, 2026), a point-and-click interface to these packages."
  )

  para1 <- paste(Filter(Negate(is.null), list(opening, missing_sent, est_sent)), collapse = " ")
  para2 <- paste(Filter(Negate(is.null), list(centrality_sent, community_sent, bridge_sent)), collapse = " ")
  para3 <- paste(Filter(Negate(is.null), list(boot_sent, nct_sent)), collapse = " ")
  para4 <- pkg_sent

  paras <- c(para1, para2, para3, para4)
  paras[nchar(trimws(paras)) > 0]
}

# Logged method choices as sentences: "gamma=0.5" -> "\u03b3 = 0.5", "steps=4" -> "steps = 4", and
# sentences about the app's own pages (which a manuscript would not contain) left out.
.apa_clean_method_text <- function(x) {
  words <- c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine")
  x <- gsub("correlation\\s*=\\s*cor_auto", "correlations from the cor_auto procedure", x)
  x <- gsub("\\bgamma\\s*=\\s*", "\u03b3 = ", x)
  x <- gsub("([A-Za-z_]+)=([^ ,;)]+)", "\\1 = \\2", x)
  x <- gsub("using: ", "using ", x, fixed = TRUE)
  x <- gsub(" \u2014 ([1-9]) communities detected", ", which identified \\1 communities", x)
  for (i in 1:9) x <- gsub(sprintf("identified %d communities", i), sprintf("identified %s communities", words[i]), x, fixed = TRUE)
  sentences <- strsplit(x, "(?<=[.])\\s+(?=[A-Z])", perl = TRUE)[[1]]
  sentences <- sentences[!grepl("\\b(from Import|on the Import page|Step [0-9]+)\\b", sentences)]
  paste(sentences, collapse = " ")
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
    whole <- all(is.na(vals) | abs(vals - round(vals)) < 1e-9)
    if (length(vals) == length(nodes)) df[[colname]] <- vapply(vals, function(v) if (whole) (if (is.na(v)) "" else format(round(v))) else apa_num(v, digits = 3), character(1))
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
    Measure         = .apa_measure_label(names(vals)),
    # A proportion of the sample (0 to 1): no leading zero (APA 7, Section 6.36).
    CS_Coefficient  = vapply(vals, apa_num_noz, character(1), digits = 2),
    Interpretation  = ifelse(vals >= 0.50, "Good",
                        ifelse(vals >= 0.25, "Acceptable", "Insufficient (< .25)")),
    stringsAsFactors = FALSE
  )
}

# "expectedInfluence" / "ExpectedInfluence2step" -> "Expected influence (2-step)", as words for tables and text.
.apa_measure_label <- function(x) {
  map <- c(strength = "Strength", expectedInfluence = "Expected influence", ExpectedInfluence = "Expected influence",
           ExpectedInfluence2step = "Expected influence (2-step)", expectedInfluence2step = "Expected influence (2-step)",
           betweenness = "Betweenness", closeness = "Closeness", Strength = "Strength", Betweenness = "Betweenness",
           Closeness = "Closeness", bridgeStrength = "Bridge strength")
  out <- unname(ifelse(x %in% names(map), map[x], x))
  out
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
APA_FONT_SIZE <- 12       # body text
APA_TABLE_SIZE <- 11      # table/figure-note text — APA permits single/1.5/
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
APA_PAGE_HEIGHT_IN <- 11.69  # A4 height
APA_MARGIN_IN      <- 1
APA_CONTENT_WIDTH_IN <- APA_PAGE_WIDTH_IN - 2 * APA_MARGIN_IN  # usable width for tables/figures

# ── officer building blocks ─────────────────────────────────────────────────────

.apa_fp_text <- function(bold = FALSE, italic = FALSE, size = APA_FONT_SIZE) {
  officer::fp_text(bold = bold, italic = italic, font.size = size, font.family = APA_FONT)
}

# Double-spaced (APA 7, Section 2.21) body paragraph formatting.
.apa_fp_par_body <- function(align = "left") {
  officer::fp_par(text.align = align, line_spacing = 2)
}

# Single-spaced paragraph formatting (used for table/figure Notes, which APA
# permits at single/1.5/double spacing — single keeps notes visually
# distinct from double-spaced body prose and is the most common published
# convention).
.apa_fp_par_note <- function(align = "left") {
  officer::fp_par(text.align = align, line_spacing = 1)
}

# Bold, whole-paragraph text (e.g. "Table 1" / "Figure 1"), double-spaced
# like surrounding body text so it doesn't visually collapse the line
# spacing rhythm of the document.
.apa_bold_par <- function(doc, text, align = "left") {
  officer::body_add_fpar(
    doc,
    officer::fpar(officer::ftext(text, .apa_fp_text(bold = TRUE)), fp_p = .apa_fp_par_body(align))
  )
}

# Italicized, whole-paragraph text (APA table/figure title lines).
.apa_italic_par <- function(doc, text, align = "left") {
  officer::body_add_fpar(
    doc,
    officer::fpar(officer::ftext(text, .apa_fp_text(italic = TRUE)), fp_p = .apa_fp_par_body(align))
  )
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

# APA 7 Level 2 heading: flush left, bold, Title Case.
.apa_heading2 <- function(doc, text) {
  officer::body_add_fpar(
    doc,
    officer::fpar(officer::ftext(text, .apa_fp_text(bold = TRUE, size = APA_FONT_SIZE)),
                  fp_p = .apa_fp_par_body("left"))
  )
}

# Text as APA 7 sets it: minus signs rather than hyphens before numbers, and statistical
# symbols in Latin letters in italics (N, M, SD, SE, p, t, F, r, b, B, z, df; Greek letters and
# abbreviations such as CI or CS stay upright).
.apa_typeset <- function(text) gsub("(^|[\\s(\\[])-(?=[.0-9])", "\\1\u2212", text, perl = TRUE)
.apa_stat_runs <- function(text, size = APA_FONT_SIZE) {
  text <- .apa_typeset(text)
  re <- "(?<![[:alpha:]])(N|n|M|SD|SE|p|t|F|r|b|B|z|df)(?=\\s?(=|<|>|\u2264|\u2265|\\())"
  hits <- gregexpr(re, text, perl = TRUE)[[1]]
  if (hits[1] == -1) return(list(officer::ftext(text, .apa_fp_text(size = size))))
  runs <- list(); pos <- 1
  for (k in seq_along(hits)) {
    start <- hits[k]; len <- attr(hits, "match.length")[k]
    if (start > pos) runs <- c(runs, list(officer::ftext(substr(text, pos, start - 1), .apa_fp_text(size = size))))
    runs <- c(runs, list(officer::ftext(substr(text, start, start + len - 1), .apa_fp_text(italic = TRUE, size = size))))
    pos <- start + len
  }
  if (pos <= nchar(text)) runs <- c(runs, list(officer::ftext(substring(text, pos), .apa_fp_text(size = size))))
  runs
}

# Plain, double-spaced body paragraph, first line indented 0.5 in (APA 7, Section 2.24).
.apa_par <- function(doc, text) {
  officer::body_add_fpar(doc, do.call(officer::fpar, c(.apa_stat_runs(text),
    list(fp_p = officer::fp_par(text.align = "left", line_spacing = 2, first_line = 36)))))
}

# Table/figure Note line: ONLY the word "Note." is italicised; the remainder
# of the note text is regular weight, single-spaced, in a single paragraph —
# per APA 7 Section 7.14 (tables) / 7.27 (figures). A previous version of
# this file italicised the ENTIRE note line, which is not correct APA style.
.apa_note_par <- function(doc, note_text) {
  officer::body_add_fpar(
    doc,
    do.call(officer::fpar, c(
      list(officer::ftext("Note. ", .apa_fp_text(italic = TRUE, size = APA_TABLE_SIZE))),
      .apa_stat_runs(note_text, size = APA_TABLE_SIZE),
      list(fp_p = .apa_fp_par_note("left"))))
  )
}

.apa_spacer <- function(doc) {
  officer::body_add_fpar(doc, officer::fpar(officer::ftext("", .apa_fp_text())))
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
APA_MIN_TABLE_SIZE <- 8     # APA 7: table text between 8 and 14 pt
APA_WIDE_TABLE_COLS <- 9    # wider tables go on a landscape page
.apa_header_label <- function(x) {
  x <- gsub("_", " ", x)
  # Sentence case: "Bridge Expected Influence" -> "Bridge expected influence"; acronyms and node names stay.
  x <- vapply(x, function(h) { w <- strsplit(h, " ", fixed = TRUE)[[1]]
    if (length(w) > 1) w[-1] <- ifelse(grepl("^\\(?[A-Z][a-z]+\\)?$", w[-1]), tolower(w[-1]), w[-1]); paste(w, collapse = " ") }, "", USE.NAMES = FALSE)
  x <- sub("^CS [Cc]oefficient$", "CS-coefficient", x)
  x <- gsub("([Ee]xpected [Ii]nfluence) ([0-9]) step", "\\1 (\\2-step)", x)
  x <- sub("^ExpectedInfluence2step$", "Expected influence (2-step)", x)
  x <- sub("^ExpectedInfluence$", "Expected influence", x)
  x
}
.apa_add_table <- function(doc, df, width = APA_CONTENT_WIDTH_IN) {
  df[] <- lapply(df, function(col) if (is.character(col)) .apa_typeset(col) else col)
  ft <- tryCatch({
    # Underscore-separated column names (e.g. "CS_Coefficient",
    # "Bridge_Strength" — used internally so they're valid, unambiguous
    # data.frame names) are given human-readable, space-separated header
    # labels for display, without touching the underlying data.frame names
    # anywhere else in the codebase that might read these columns back.
    # Columns named after the nodes (the edge-weight matrix) keep the user's labels as they are.
    node_cols <- ncol(df) > 1 && all(names(df)[-1] %in% df[[1]])
    header_labels <- setNames(as.list(if (node_cols) names(df) else .apa_header_label(names(df))), names(df))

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
      flextable::fit_to_width(ft0, max_width = width),
      error = function(e) ft0
    )
    # fit_to_width() may shrink the type below what APA allows; never below 8 pt.
    sizes <- tryCatch(c(ft0$body$styles$text$font.size$data, ft0$header$styles$text$font.size$data), error = function(e) NULL)
    if (is.null(sizes) || any(sizes < APA_MIN_TABLE_SIZE))
      ft0 <- flextable::autofit(flextable::fontsize(ft0, size = APA_MIN_TABLE_SIZE, part = "all"))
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

#' Add one complete APA-style table block: bold "Table N" line, italicized
#' Title Case title line, the table itself, and an optional Note line
#' (only "Note." italicised).
.apa_section <- function(orient) {
  w <- if (orient == "landscape") APA_PAGE_HEIGHT_IN else APA_PAGE_WIDTH_IN
  h <- if (orient == "landscape") APA_PAGE_WIDTH_IN else APA_PAGE_HEIGHT_IN
  officer::block_section(officer::prop_section(
    page_size = officer::page_size(width = w, height = h, orient = orient),
    page_margins = officer::page_mar(top = APA_MARGIN_IN, bottom = APA_MARGIN_IN, left = APA_MARGIN_IN, right = APA_MARGIN_IN,
                                     header = 0.5, footer = 0.5, gutter = 0),
    header_default = .apa_page_number_header(), type = "nextPage"))
}
# APA 7: the page number, flush right in the header of every page.
.apa_page_number_header <- function() {
  officer::block_list(officer::fpar(officer::run_word_field(field = "PAGE"),
    fp_p = officer::fp_par(text.align = "right")))
}
.apa_add_table_block <- function(doc, table_num, title, df, note = NULL) {
  wide <- ncol(df) > APA_WIDE_TABLE_COLS
  # A wide table gets a landscape page of its own: a section break closes the portrait text
  # before it, and a second one closes the landscape page after it.
  if (wide) doc <- officer::body_end_block_section(doc, .apa_section("portrait"))
  doc <- .apa_bold_par(doc, paste0("Table ", table_num))
  doc <- .apa_italic_par(doc, title)
  doc <- .apa_add_table(doc, df, width = if (wide) APA_PAGE_HEIGHT_IN - 2 * APA_MARGIN_IN else APA_CONTENT_WIDTH_IN)
  if (!is.null(note) && nchar(trimws(note)) > 0) {
    doc <- .apa_note_par(doc, note)
  }
  if (wide) doc <- officer::body_end_block_section(doc, .apa_section("landscape")) else doc <- .apa_spacer(doc)
  doc
}

#' Add one complete APA-style figure block: bold "Figure N" line, italicized
#' Title Case title line, the image itself (scaled to fit within the usable
#' A4 content width — APA_CONTENT_WIDTH_IN, page width minus 1" margins on
#' each side — so it never overflows the page regardless of the size it was
#' originally rendered at for on-screen/PNG-download use), and an optional
#' Note line (only "Note." italicised).
.apa_add_figure_block <- function(doc, fig_num, title, png_path, note = NULL,
                                   src_width = 7, src_height = 6) {
  doc <- .apa_bold_par(doc, paste0("Figure ", fig_num))
  doc <- .apa_italic_par(doc, title)

  max_w <- APA_CONTENT_WIDTH_IN
  ins_w <- min(max_w, src_width)
  ins_h <- src_height * (ins_w / src_width)

  img_style <- .apa_resolve_paragraph_style(doc, "centered")
  doc <- tryCatch(
    if (!is.null(img_style)) {
      officer::body_add_img(doc, src = png_path, width = ins_w, height = ins_h, style = img_style)
    } else {
      officer::body_add_img(doc, src = png_path, width = ins_w, height = ins_h)
    },
    error = function(e) officer::body_add_par(doc, "[Figure could not be rendered.]")
  )

  if (!is.null(note) && nchar(trimws(note)) > 0) {
    doc <- .apa_note_par(doc, note)
  }
  doc <- .apa_spacer(doc)
  doc
}

# "Estimated_Network" -> "Estimated Network" — turns a spec$desc slug (see
# mod_reporting.R's build_report_figure_specs()) into an APA Title Case
# figure title.
.apa_desc_to_title <- function(desc) {
  gsub("_", " ", desc %||% "Figure")
}

# ── Reference list ──────────────────────────────────────────────────────────────
# Each work cited in the report, formatted in APA 7 from its Crossref record
# (inst/extdata/references.json, written by dev/check_references.R), never typed from memory.

.apa_reference_records <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) {
      path <- tryCatch(app_sys("extdata/references.json"), error = function(e) "")
      cache <<- if (nzchar(path) && file.exists(path)) jsonlite::fromJSON(path, simplifyVector = FALSE) else list()
    }
    cache
  }
})

# Sentence case for titles stored in title case: lower-case every word except the first, the first
# after a colon or question mark, acronyms, names with inner capitals and the listed proper nouns.
.APA_TITLE_PROPER <- c("Bayesian", "Gaussian", "Ising", "Markov", "Monte", "Carlo", "Pearson", "R", "PTSD", "DSM",
                       "Wald", "Fisher", "Erdos", "Renyi", "Spanish", "English", "COVID-19", "Walktrap", "Louvain")
.APA_TITLE_LOWER <- c("qgraph", "bootnet", "networktools", "mgm", "psychonetrics", "EGAnet", "lavaan", "bnlearn", "glasso")
.apa_sentence_case <- function(title) {
  words <- strsplit(title, " ", fixed = TRUE)[[1]]
  keep <- function(core) core %in% .APA_TITLE_PROPER || core %in% .APA_TITLE_LOWER ||
    grepl("[[:upper:]]", substring(core, 2)) || grepl("[0-9]", core) || grepl("^[B-HJ-Z][^a-z]*$", core)
  one <- function(part, first) {
    core <- gsub("^[^[:alnum:]]+|[^[:alnum:]'\u2019]+$", "", part)
    if (nzchar(core) && core %in% .APA_TITLE_LOWER) return(part)
    if (first) return(paste0(toupper(substr(part, 1, 1)), substring(part, 2)))
    if (nzchar(core) && keep(core)) part else tolower(part)
  }
  cap_next <- TRUE; out <- character(length(words))
  for (i in seq_along(words)) {
    parts <- strsplit(words[i], "-", fixed = TRUE)[[1]]
    out[i] <- paste(vapply(seq_along(parts), function(j) one(parts[j], cap_next && j == 1), ""), collapse = "-")
    cap_next <- grepl("[:?.!\u2014]$", words[i])
  }
  paste(out, collapse = " ")
}
.apa_author_list <- function(authors) {
  one <- function(a) {
    given <- trimws(gsub("\\([^)]*\\)", "", a$given %||% ""))
    if (!nzchar(given)) return(a$family)
    initials <- paste0(substr(strsplit(gsub("-", " ", given), "\\s+")[[1]], 1, 1), ".", collapse = " ")
    paste0(a$family, ", ", initials)
  }
  n <- vapply(authors, one, "")
  if (length(n) == 1) return(n)
  if (length(n) > 20) n <- c(n[1:19], "\u2026", utils::tail(n, 1))
  paste0(paste(utils::head(n, -1), collapse = ", "), ", & ", utils::tail(n, 1))
}
# One reference as officer runs: journal name and volume in italics (articles), title in italics
# (books and other stand-alone works).
.apa_reference_runs <- function(r) {
  plain <- .apa_fp_text(); ital <- .apa_fp_text(italic = TRUE)
  # Software (APA 7, Section 10.10): Author. (Year). Title (Version x) [Computer software]. DOI
  if (identical(r$type, "software"))
    return(list(officer::ftext(sprintf("%s (%s). ", .apa_author_list(r$authors), r$year), plain),
                officer::ftext(r$title, ital),
                officer::ftext(sprintf(" (Version %s) [Computer software]. https://doi.org/%s", r$version %||% "", r$doi), plain)))
  title <- .apa_sentence_case(sub("\\.$", "", gsub(" :", ":", gsub("\\s+", " ", r$title))))
  head <- sprintf("%s (%s). ", .apa_author_list(r$authors), r$year)
  doi <- paste0(" https://doi.org/", r$doi)
  if (nzchar(r$journal %||% "") && !identical(r$type, "book-chapter")) {
    issue <- if (nzchar(r$issue %||% "")) paste0("(", r$issue, ")") else ""
    pages <- if (nzchar(r$pages %||% "")) paste0(", ", gsub("-", "\u2013", r$pages)) else ""
    list(officer::ftext(paste0(head, title, ". "), plain), officer::ftext(r$journal, ital),
         if (nzchar(r$volume %||% "")) officer::ftext(", ", plain), if (nzchar(r$volume %||% "")) officer::ftext(r$volume, ital),
         officer::ftext(paste0(if (nzchar(r$volume %||% "")) issue else "", pages, ".", doi), plain)) |> Filter(f = Negate(is.null))
  } else if (identical(r$type, "book-chapter")) {
    list(officer::ftext(paste0(head, title, ". In "), plain), officer::ftext(r$journal, ital),
         officer::ftext(paste0(if (nzchar(r$pages %||% "")) paste0(" (pp. ", gsub("-", "\u2013", r$pages), ")") else "", ". ",
                               r$publisher %||% "", ".", doi), plain))
  } else {
    list(officer::ftext(head, plain), officer::ftext(title, ital), officer::ftext(paste0(". ", r$publisher %||% "", ".", doi), plain))
  }
}
# The works cited in `text` (all of the report's text), found by their in-text form:
# "Surname, 2018", "Surname & Other, 2018" or "Surname et al., 2018" (also with the year in brackets).
.apa_cited_keys <- function(text) {
  text <- paste(text, collapse = " ")
  recs <- .apa_reference_records()
  Filter(function(key) {
    r <- recs[[key]]; a <- r$authors
    if (!length(a)) return(FALSE)
    # The year as the app cites it (the label in REFS), which can differ from Crossref's by a year.
    year <- sub(".*\\(([0-9]{4})\\).*", "\\1", REFS[[key]][1] %||% "")
    if (!grepl("^[0-9]{4}$", year)) year <- as.character(r$year)
    first <- a[[1]]$family
    names <- if (length(a) == 1) first else if (length(a) == 2) c(paste(first, "&", a[[2]]$family), paste(first, "and", a[[2]]$family)) else paste(first, "et al.")
    any(vapply(names, function(nm) grepl(paste0(nm, ", ", year), text, fixed = TRUE) || grepl(paste0(nm, " (", year, ")"), text, fixed = TRUE), NA))
  }, names(recs))
}
# When one in-text label fits several works ("Epskamp et al., 2018": bootnet and the GGM paper),
# the work the report means by it.
.APA_PREFERRED_REFS <- c("epskamp_bootnet", "epskamp_qgraph", "burger_reporting_standards", "jones_bridge", "haslbeck_predictability")
.apa_add_references <- function(doc, text) {
  keys <- unique(.apa_cited_keys(text))
  recs_all <- .apa_reference_records()
  label <- vapply(keys, function(k) { a <- recs_all[[k]]$authors
    paste(a[[1]]$family, if (length(a) == 2) a[[2]]$family else if (length(a) > 2) "et al." else "",
          sub(".*\\(([0-9]{4})\\).*", "\\1", REFS[[k]][1])) }, "")
  keys <- unlist(lapply(split(keys, label), function(ks) if (length(ks) > 1 && any(ks %in% .APA_PREFERRED_REFS)) intersect(ks, .APA_PREFERRED_REFS) else ks), use.names = FALSE)
  recs <- .apa_reference_records()[keys]
  # One record per DOI (two REFS keys can point at the same work).
  recs <- recs[!duplicated(vapply(recs, `[[`, "", "doi"))]
  r_core <- grepl("R Core Team", paste(text, collapse = " "), fixed = TRUE)
  if (!length(recs) && !r_core) return(doc)
  entries <- lapply(recs, .apa_reference_runs)
  sort_key <- vapply(recs, function(r) tolower(paste(.apa_author_list(r$authors), r$year)), "")
  if (r_core) {
    entries <- c(entries, list(list(officer::ftext(sprintf("R Core Team. (%s). ", R.version$year), .apa_fp_text()),
      officer::ftext("R: A language and environment for statistical computing", .apa_fp_text(italic = TRUE)),
      officer::ftext(sprintf(" (Version %s.%s) [Computer software]. R Foundation for Statistical Computing. https://www.R-project.org/",
                             R.version$major, R.version$minor), .apa_fp_text()))))
    sort_key <- c(sort_key, "r core team")
  }
  doc <- officer::body_add_break(doc)
  doc <- .apa_heading(doc, "References")
  for (e in entries[order(sort_key)]) {
    doc <- officer::body_add_fpar(doc, do.call(officer::fpar, c(e,
      list(fp_p = officer::fp_par(line_spacing = 2, hanging = 36, padding.left = 36)))))
  }
  doc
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
      ),
      header_default = .apa_page_number_header()
    ))
  }, error = function(e) doc)

  # ── Title block (centred, per APA 7 title-page convention) ────────────────
  # The paper's title: bold, centred, the same size as the text (APA 7, Section 2.27). The
  # bracketed draft note is meant to be deleted.
  doc <- officer::body_add_fpar(
    doc,
    officer::fpar(officer::ftext("Method and Results", .apa_fp_text(bold = TRUE)),
                  fp_p = officer::fp_par(text.align = "center", line_spacing = 2))
  )
  doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext(paste0(
    "[Draft written by Cleome on ", format(Sys.Date(), "%B %d, %Y"), " from the analyses that were run. ",
    "Check every number and sentence against your results, put the text in your own words, and delete this paragraph.]"),
    .apa_fp_text(italic = TRUE)), fp_p = officer::fp_par(line_spacing = 2, first_line = 36)))

  # ── Method ───────────────────────────────────────────────────────────────
  doc <- .apa_heading(doc, "Method")
  methods_paras <- build_apa_methods_paragraphs(rv)
  for (para in methods_paras) {
    doc <- .apa_par(doc, .apa_clean_method_text(para))
  }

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
  wm_df    <- build_edge_weight_apa_df(rv$weight_matrix, rv$node_names)
  boot_df  <- build_bootstrap_summary_apa_df(rv$boot_accuracy)
  cs_df    <- build_stability_cs_apa_df(rv$cs_coefficients)
  comm_df  <- build_community_apa_df(rv$community_membership, rv$community_labels, rv$node_names)
  bridge_df <- build_bridge_apa_df(rv$bridge_result, rv$node_names)
  pred_df  <- build_predictability_apa_df(relabel_named_vector(rv$r2_values, node_label_map(rv)))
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

  cen_df_fmt <- NULL
  if (!is.null(cen_df)) {
    num_cols <- vapply(cen_df, is.numeric, logical(1))
    cen_df_fmt <- cen_df
    # Counts (betweenness) as whole numbers, other indices to three decimals.
    cen_df_fmt[num_cols] <- lapply(cen_df[num_cols], function(v)
      if (all(is.na(v) | abs(v - round(v)) < 1e-9)) vapply(v, function(x) if (is.na(x)) "" else format(round(x)), character(1))
      else vapply(v, apa_num, character(1), digits = 3))
  }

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
      ") from the estimated network. The matrix is symmetric, so only the lower triangle is shown.")),
    centrality = list(title = "Centrality Indices for the Estimated Network", df = cen_df_fmt, note =
      "Higher values indicate greater centrality. Betweenness is the number of shortest paths that pass through a node."),
    edge_accuracy = list(title = "Bootstrapped Edge-Weight Accuracy Summary", df = boot_df, note =
      "CI = confidence interval. Nonparametric bootstrap (Epskamp et al., 2018)."),
    stability = list(title = "Centrality Stability (CS-Coefficients)", df = cs_df, note =
      "The CS-coefficient is the largest proportion of cases that can be dropped while the centrality estimates still correlate at least .70 with those of the full sample (95% probability). It should be at least .25 and preferably above .50 (Epskamp et al., 2018)."),
    communities = list(title = "Community Membership", df = comm_df, note =
      NULL),
    bridge = list(title = "Bridge Centrality Indices", df = bridge_df, note =
      "Bridge indices describe each node's connections to communities other than its own (Jones et al., 2021)."),
    predictability = list(title = "Node Predictability (R²)", df = pred_df, note =
      "R² is the proportion of each node's variance explained by its neighbours in the network (Haslbeck & Fried, 2017)."),
    dag = list(title = "Directed Acyclic Graph — Arc List", df = dag_df, note = paste0(
      "\"Type\" distinguishes fully directed arcs from PC-algorithm edges whose direction could not be ",
      "determined (\"Undirected (ambiguous)\"). BIC = the model-fit contribution of removing that arc ",
      "(bootstrap-averaged hill-climbing only); Directional Probability = the proportion of bootstrap ",
      "resamples supporting the direction shown (bootstrap-averaged hill-climbing only) — both are blank ",
      "for PC-algorithm results and single hill-climbing fits, which have no bootstrap basis for either value."))
  )
  table_defs <- Filter(function(td) !is.null(td$df), table_defs)

  fig_specs <- tryCatch(build_report_figure_specs(rv), error = function(e) list())
  any_table  <- length(table_defs) > 0
  any_figure <- length(fig_specs) > 0

  if (any_table || any_figure) {
    doc <- .apa_heading(doc, "Results")

    # Render every figure to a temp PNG ONCE, keyed by spec$key, so each one
    # can be looked up and embedded in whichever of the 3 sections its
    # importance tier routes it to below.
    tmp_dir <- file.path(tempdir(), paste0("apa_figs_", format(Sys.time(), "%H%M%S")))
    dir.create(tmp_dir, showWarnings = FALSE)
    fig_by_key <- list()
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

    importance_overrides <- rv$importance_tier_overrides %||% list()
    all_keys <- union(names(table_defs), names(fig_by_key))
    # as.integer(): RESULT_IMPORTANCE_BURGER2023's tiers are doubles (see result_importance.R).
    tiers <- setNames(vapply(all_keys, function(k) as.integer(result_importance_for(k, importance_overrides)$tier %||% 3L), integer(1)), all_keys)
    stat_of <- function(key) {
      fn <- result_importance_for(key, importance_overrides)$main_text_stat
      if (is.null(fn)) NULL else tryCatch(fn(rv), error = function(e) NULL)
    }

    # Where each result goes. Main text: the essential results (Burger et al., 2023) — a summary
    # sentence where one exists, otherwise the table or figure itself. Supplemental material: the
    # full tables and figures behind those sentences, and everything else.
    tier1_order <- c("network", "centrality", "weight_matrix", "edge_accuracy", "stability", "predictability")
    supp_order  <- c("weight_matrix", "edge_accuracy", "stability", "predictability", "communities", "bridge",
                     "edge_difference", "dag_bic", "dag_direction", "dag")
    main_keys <- intersect(tier1_order, all_keys[tiers == 1])
    stats <- setNames(lapply(main_keys, stat_of), main_keys)
    has_main_stat <- vapply(main_keys, function(k) !is.null(stats[[k]]), logical(1))
    supp_keys <- intersect(supp_order, c(all_keys[tiers >= 2], main_keys[has_main_stat]))

    # APA 7: tables and figures are numbered in the order they are first mentioned; supplemental
    # ones are numbered separately (Table S1, Figure S1).
    tnum <- list(); fnum <- list(); n_t <- 0L; n_f <- 0L; s_t <- 0L; s_f <- 0L
    for (k in main_keys[!has_main_stat]) {
      if (!is.null(table_defs[[k]])) { n_t <- n_t + 1L; tnum[[k]] <- as.character(n_t) }
      if (!is.null(fig_by_key[[k]])) { n_f <- n_f + 1L; fnum[[k]] <- as.character(n_f) }
    }
    for (k in supp_keys) {
      if (!is.null(table_defs[[k]]) && is.null(tnum[[k]])) { s_t <- s_t + 1L; tnum[[k]] <- paste0("S", s_t) }
      if (!is.null(fig_by_key[[k]]) && is.null(fnum[[k]])) { s_f <- s_f + 1L; fnum[[k]] <- paste0("S", s_f) }
    }
    callout <- function(k) c(if (!is.null(tnum[[k]])) paste("Table", tnum[[k]]), if (!is.null(fnum[[k]])) paste("Figure", fnum[[k]]))
    # "Centrality Indices for the Estimated Network" -> "centrality indices for the estimated network"
    lower_title <- function(x) paste(vapply(strsplit(x, " ", fixed = TRUE)[[1]], function(w)
      paste(vapply(strsplit(w, "-", fixed = TRUE)[[1]], function(part) if (grepl("^\\(?[A-Z][a-z]+\\)?$", part)) tolower(part) else part, ""), collapse = "-"), ""),
      collapse = " ")
    describe <- function(k) {
      co <- callout(k)
      if (!length(co)) return(NULL)
      what <- table_defs[[k]]$title %||% .apa_desc_to_title(fig_by_key[[k]]$spec$desc)
      sprintf("%s %s the %s.", paste(co, collapse = " and "), if (length(co) > 1) "show" else "shows", lower_title(what))
    }
    with_callout <- function(sentence, k) {
      co <- callout(k)
      if (!length(co)) return(sentence)
      # "(Epskamp et al., 2018; see Table S3)" rather than two brackets in a row.
      if (grepl("\\)\\.$", sentence)) sub("\\)\\.$", sprintf("; see %s).", paste(co, collapse = " and ")), sentence)
      else sub("\\.$", sprintf(" (see %s).", paste(co, collapse = " and ")), sentence)
    }

    render_table <- function(key) {
      td <- table_defs[[key]]
      if (is.null(td) || is.null(tnum[[key]])) return(invisible(NULL))
      doc <<- .apa_add_table_block(doc, tnum[[key]], td$title, td$df, note = td$note)
    }
    render_figure <- function(key) {
      fk <- fig_by_key[[key]]
      if (is.null(fk) || is.null(fnum[[key]])) return(invisible(NULL))
      # Captions written for the app ("as currently configured in Centrality") read as manuscript notes.
      note <- gsub(",? as currently configured in [A-Z][A-Za-z]*( [A-Z][A-Za-z]*)*", "", fk$spec$caption %||% "")
      doc <<- .apa_add_figure_block(
        doc, fnum[[key]], .apa_desc_to_title(fk$spec$desc), fk$png_path,
        note = note, src_width = fk$spec$width %||% 7, src_height = fk$spec$height %||% 6
      )
    }

    for (k in main_keys) {
      if (!is.null(stats[[k]])) {
        doc <- .apa_par(doc, with_callout(stats[[k]], k))
      } else {
        intro <- describe(k)
        if (!is.null(intro)) doc <- .apa_par(doc, intro)
        render_table(k); render_figure(k)
      }
    }

    if (length(supp_keys) > 0) {
      doc <- officer::body_add_break(doc)
      doc <- .apa_heading(doc, "Supplemental Material")
      for (k in supp_keys) {
        st <- if (tiers[[k]] >= 2) stat_of(k) else NULL
        intro <- if (!is.null(st)) with_callout(st, k) else describe(k)
        if (!is.null(intro)) doc <- .apa_par(doc, intro)
        render_table(k); render_figure(k)
      }
    }

    if (any_figure) unlink(tmp_dir, recursive = TRUE)
  }

  # ── References: every work cited above, from its Crossref record ─────────
  doc <- .apa_add_references(doc, tryCatch(officer::docx_summary(doc)$text, error = function(e) character(0)))

  doc
}
