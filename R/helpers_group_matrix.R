#' @include i18n_strings_es.R
NULL

# Group comparison matrix: an interactive lower-triangle matrix that shows WHERE
# two groups differ (correlations, or network edge weights), instead of leaving
# the reader to compare two tables cell by cell. The front end is one
# self-contained HTML file (inst/extdata/group_matrix_template.html) shown in an
# <iframe srcdoc>, so its CSS and ids never clash with the app.
#
# Entry points
#   group_matrix_data()          raw data + a grouping column -> correlations in each group,
#                                differences tested with Fisher's z
#   group_matrix_from_matrices() matrices you already have (edge weights + any p-value matrix)
#   group_matrix_from_nct()      two weight matrices + a NetworkComparisonTest result
#   group_matrix_html()          data list -> page (string, optionally written to a file)
#   group_matrix_iframe()        page -> shiny tag
#
# Do NOT use Fisher's z on regularised partial correlations (network edges): use
# the permutation test in the NCT, via group_matrix_from_nct().

.gm_strings_en <- c(
  gm_choose = "Choose what to show", gm_difference = "Difference", gm_full = "Full sample",
  gm_variable = "Variable", gm_not_tested = "not tested", gm_groups_differ = "groups differ",
  gm_key_diff = "{a} minus {b}.", gm_higher_in = "higher in {g}",
  gm_key_grey = "Grey = no real difference. Darker = bigger gap.",
  gm_key_boxed = "Boxed cells differ between {a} and {b}.",
  gm_largest = "Largest differences:", gm_none_differ = "No pair passes the test.",
  gm_note = "Click or point at any cell to compare the groups. A difference counts when {test} gives p < {alpha}. {adjust} There are {n} comparisons."
)

#' The widget's text in a language, from the i18n registry (English fallback).
group_matrix_ui_strings <- function(lang = "en") {
  keys <- names(.gm_strings_en)
  out <- stats::setNames(vapply(keys, function(k) tr(k, lang = lang), ""), sub("^gm_", "", keys))
  as.list(out)
}

#' Correlations, p-values and pairwise n for one group.
gm_cor_parts <- function(x, method = c("pearson", "spearman")) {
  method <- match.arg(method)
  x <- as.data.frame(x)
  r <- suppressWarnings(stats::cor(x, use = "pairwise.complete.obs", method = method))
  n <- crossprod(!is.na(as.matrix(x)))
  tt <- r * sqrt((n - 2) / pmax(1 - r^2, 1e-12))
  p <- 2 * stats::pt(-abs(tt), df = pmax(n - 2, 1))
  diag(p) <- NA
  list(r = unname(r), p = unname(p), n = unname(n))
}

#' Adjust the p-values of the lower triangle for multiple comparisons ("none", "holm", "fdr").
group_matrix_adjust <- function(p, method = c("none", "holm", "fdr")) {
  method <- match.arg(method)
  if (method == "none") return(p)
  lt <- lower.tri(p) & !is.na(p)
  adj <- stats::p.adjust(p[lt], method = if (method == "fdr") "BH" else "holm")
  p[lt] <- adj
  p[upper.tri(p)] <- t(p)[upper.tri(p)]
  p
}

.gm_adjust_note <- function(adjust, already = NULL) {
  if (!is.null(already)) return(already)
  switch(adjust, none = "No correction for multiple testing.", holm = "P-values are Holm-corrected across all comparisons.",
         fdr = "P-values are FDR-corrected (Benjamini-Hochberg) across all comparisons.")
}

#' Matrix from raw data: one correlation matrix per group and Fisher's z for the difference.
#'
#' @param df data frame; @param vars numeric columns; @param group grouping column
#' @param groups which two levels to compare (default: the first two, and an error if there are not exactly two)
#' @param method "pearson" or "spearman"; @param adjust "none", "holm" or "fdr"
group_matrix_data <- function(df, vars, group, labels = vars, alpha = .05, groups = NULL,
                              method = c("pearson", "spearman"), adjust = c("none", "holm", "fdr"), include_full = TRUE) {
  method <- match.arg(method); adjust <- match.arg(adjust)
  stopifnot(length(vars) >= 2, length(labels) == length(vars), all(c(vars, group) %in% names(df)))
  g <- factor(df[[group]])
  if (is.null(groups)) {
    g <- droplevels(g)
    if (nlevels(g) != 2) stop("`group` must have exactly two levels, found ", nlevels(g), "; pick two with `groups`.", call. = FALSE)
    groups <- levels(g)
  }
  if (length(groups) != 2 || !all(groups %in% levels(g))) stop("`groups` must name two levels of the grouping variable.", call. = FALSE)
  a <- gm_cor_parts(df[which(g == groups[1]), vars, drop = FALSE], method)
  b <- gm_cor_parts(df[which(g == groups[2]), vars, drop = FALSE], method)
  se_scale <- if (method == "spearman") 1.06 else 1   # Fieller et al. variance inflation for Spearman
  z <- (atanh(pmin(pmax(a$r, -.9999999), .9999999)) - atanh(pmin(pmax(b$r, -.9999999), .9999999))) /
    sqrt(se_scale^2 * (1 / (a$n - 3) + 1 / (b$n - 3)))
  pd <- unname(2 * stats::pnorm(-abs(z))); diag(pd) <- NA
  list(labels = labels, groups = groups, alpha = alpha,
       test = if (method == "spearman") "Fisher's z test on Spearman correlations" else "Fisher's z test",
       adjust_note = .gm_adjust_note(adjust),
       a = a, b = b, full = if (include_full) gm_cor_parts(df[which(g %in% groups), vars, drop = FALSE], method) else NULL,
       pdiff = group_matrix_adjust(pd, adjust))
}

#' For values computed elsewhere. `a` and `b` are square matrices, `pdiff` the matching
#' matrix of p-values for the difference (NA = not tested).
group_matrix_from_matrices <- function(a, b, pdiff, groups, labels = colnames(a), alpha = .05,
                                       test = "the supplied test", adjust_note = "") {
  stopifnot(identical(dim(a), dim(b)), identical(dim(a), dim(pdiff)), length(groups) == 2, length(labels) == ncol(a))
  list(labels = labels, groups = groups, alpha = alpha, test = test, adjust_note = adjust_note,
       a = list(r = unname(a)), b = list(r = unname(b)), pdiff = unname(pdiff))
}

#' Edge weights of two networks with the edge-wise p-values of a NetworkComparisonTest.
#' NCT's `einv.pvals` has columns Var1, Var2 and a p-value (already adjusted by the
#' `p.adjust.methods` used when it ran).
group_matrix_from_nct <- function(w1, w2, nct, groups, labels = colnames(w1), alpha = .05) {
  vars <- colnames(w1)
  e <- nct$einv.pvals
  pm <- matrix(NA_real_, length(vars), length(vars), dimnames = list(vars, vars))
  if (is.data.frame(e) && nrow(e) > 0) {
    pc <- grep("p", names(e), ignore.case = TRUE, value = TRUE)
    pc <- pc[!grepl("stat", pc, ignore.case = TRUE)][1]
    i <- match(as.character(e[[1]]), vars); j <- match(as.character(e[[2]]), vars)
    ok <- !is.na(i) & !is.na(j)
    pm[cbind(i[ok], j[ok])] <- pm[cbind(j[ok], i[ok])] <- as.numeric(e[[pc]][ok])
  }
  group_matrix_from_matrices(w1, w2, pm, groups, labels, alpha, test = "the Network Comparison Test (edge-wise)",
                             adjust_note = "The permutation p-values are already corrected for the number of edges tested (Holm).")
}

#' The page as a string; written to `file` when given.
group_matrix_html <- function(x, file = NULL, title = "Group comparison", lang = "en", id = NULL) {
  tpl <- app_sys("extdata", "group_matrix_template.html")
  if (!nzchar(tpl) || !file.exists(tpl)) stop("group_matrix_template.html is missing from the installed package.", call. = FALSE)
  x$ui <- x$ui %||% group_matrix_ui_strings(lang)
  json <- jsonlite::toJSON(x, auto_unbox = TRUE, digits = 6, na = "null", null = "null")
  json <- gsub("</", "<\\/", json, fixed = TRUE)           # a label cannot close the <script>
  id <- id %||% paste0("gm-", paste(sample(c(letters, 0:9), 8, replace = TRUE), collapse = ""))
  esc <- function(s) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", s, fixed = TRUE), fixed = TRUE), fixed = TRUE)
  fill <- function(h, token, value) {                       # literal replace of every occurrence, no regex
    pos <- gregexpr(token, h, fixed = TRUE)[[1]]
    if (pos[1] == -1L) return(h)
    out <- ""; last <- 1L
    for (p in pos) { out <- paste0(out, substr(h, last, p - 1L), value); last <- p + nchar(token) }
    paste0(out, substr(h, last, nchar(h)))
  }
  html <- paste(readLines(tpl, encoding = "UTF-8"), collapse = "\n")
  html <- fill(html, "__TITLE__", esc(title))
  html <- fill(html, "__ID__", id)
  html <- fill(html, "__LANG__", lang)
  html <- fill(html, "__DATA__", as.character(json))
  if (!is.null(file)) writeLines(enc2utf8(html), file, useBytes = TRUE)
  html
}

#' Shiny tag: the page inside an <iframe srcdoc> sized to the matrix.
group_matrix_iframe <- function(html, n_vars, id = NULL) {
  tags$iframe(
    id = id, srcdoc = html, title = "Group comparison matrix", class = "cl-gm-frame",
    style = sprintf("width:100%%; border:1px solid var(--cl-border, #d9dce3); border-radius:6px; height:%dpx;", 330L + 29L * as.integer(n_vars)),
    sandbox = "allow-scripts"
  )
}
