#' @include helpers_citations.R
NULL

# ── Citation index & auto-linking ─────────────────────────────────────────────
# Every "Author (Year)" / "(Author, Year)" mention in the app is turned into a
# hyperlink to the registry DOI (R/helpers/citations.R). The same regex patterns
# are used in two places:
#   * client side  — www/js/tooltips.js walks the rendered page and links any
#                    matching text (so citations in dynamic outputs are covered);
#   * server side  — linkify_citations() for downloaded HTML reports.
# Patterns are generated from the label of each REFS entry (the text before " — ")
# plus the hand-written aliases below for other spellings used in the app.
# Sourced after citations.R.

REF_ALIASES <- list(
  epskamp_bootnet = c("Epskamp,? Borsboom,? (?:&|and) Fried,? \\(?2018\\)?"),
  epskamp_tutorial = c("Epskamp (?:&|and) Fried,? \\(?2018\\)?"),
  burger_reporting_standards = c("Burger et al\\.?,? \\(?2023\\)?"),
  cai_depression_anxiety_network = c("Cai et al\\.?,? \\(?2024\\)?"),
  mcnally_ocd_depression_bayesian = c("McNally et al\\.?,? \\(?2017\\)?",
                                      "McNally,? Mair,? Mugno,? (?:&|and) Riemann,? \\(?2017\\)?"),
  briganti_bayesian_networks_tutorial = c("Briganti,? Scutari,? (?:&|and) McNally,? \\(?2023\\)?",
                                          "Briganti et al\\.?,? \\(?2023\\)?"),
  haslbeck_mgm = c("Haslbeck (?:&|and) Waldorp,? \\(?2020\\)?"),
  haslbeck_moderated = c("Haslbeck,? Borsboom,? (?:&|and) Waldorp,? \\(?2021\\)?"),
  haslbeck_pred_method = c("Haslbeck (?:&|and) Waldorp,? \\(?2018\\)?"),
  robinaugh_ei = c("Robinaugh,? Millner,? (?:&|and) McNally,? \\(?2016\\)?", "Robinaugh et al\\.?,? \\(?2016\\)?"),
  robinaugh_2014_relimp = c("Robinaugh et al\\.?,? \\(?2014\\)?"),
  jones_bridge = c("Jones,? Ma,? (?:&|and) McNally,? \\(?2021\\)?", "Jones et al\\.?,? \\(?2021\\)?"),
  van_borkulo_nct = c("van Borkulo et al\\.?,? \\(?202[123]\\)?", "van Borkulo et al\\.? \\(?2021/2022\\)?"),
  van_borkulo_ising = c("van Borkulo et al\\.?,? \\(?2014\\)?"),
  constantin_powerly = c("Constantin,? Schuurman,? (?:&|and) Vermunt,? \\(?20(?:21|23|26)\\)?",
                         "Constantin et al\\.?,? \\(?20(?:21|23|26)\\)?"),
  williams_limits = c("Williams et al\\.?,? \\(?2019\\)?"),
  williams_rast = c("Williams (?:&|and) Rast,? \\(?2020\\)?"),
  ganai_autism_psychosis_dag = c("Ganai,? \\(?2025\\)?"),
  hallquist_centrality = c("Hallquist,? Wright,? (?:&|and) Molenaar,? \\(?2021\\)?"),
  scutari_nagarajan_threshold = c("Scutari (?:&|and) Nagarajan,? \\(?2013\\)?"),
  moffa_dag_psychosis = c("Moffa et al\\.?,? \\(?2017\\)?"),
  fried_cramer = c("Fried (?:&|and) Cramer,? \\(?2017\\)?"),
  friedman_glasso = c("Friedman et al\\.?,? \\(?2008\\)?", "Friedman,? Hastie,? (?:&|and) Tibshirani,? \\(?2008\\)?"),
  foygel_ebic = c("Foygel (?:&|and) Drton,? \\(?2010\\)?"),
  chen_chen_ebic = c("Chen (?:&|and) Chen,? \\(?2008\\)?"),
  isvoranu_epskamp = c("Isvoranu (?:&|and) Epskamp,? \\(?2023\\)?"),
  tonidandel_relimp = c("Tonidandel (?:&|and) LeBreton,? \\(?2011\\)?"),
  groemping_relaimpo = c("Gr(?:o|\u00f6)mping,? \\(?2006\\)?")
)

.ref_label <- function(key) sub(" \u2014 .*$", "", REFS[[key]][1])

# "Epskamp & Fried (2018)" -> regex matching "Epskamp & Fried (2018)", "Epskamp and Fried, 2018", ...
.label_to_pattern <- function(label) {
  yr <- regmatches(label, regexpr("[0-9]{4}", label))
  if (length(yr) == 0) return(NULL)
  author <- trimws(sub("\\s*\\(?[0-9]{4}.*$", "", label))
  a <- gsub("([.^$*+?()|{}]|\\[|\\]|\\\\)", "\\\\\\1", author, perl = TRUE)   # escape regex specials
  a <- gsub("&", "(?:&|and)", a, fixed = TRUE)
  a <- gsub("et al\\.", "et al\\.?", a, fixed = TRUE)                           # "et al" with optional dot
  a <- gsub(",\\s+", ",? ", a)
  paste0(a, ",? \\(?", yr, "[a-z]?\\)?")
}

#' Build the citation index: data.frame(pattern, key, url), longest pattern first.
build_citation_index <- function() {
  rows <- list()
  for (key in names(REFS)) {
    url <- REFS[[key]][2]
    if (is.na(url)) next
    pats <- c(.label_to_pattern(.ref_label(key)), REF_ALIASES[[key]])
    for (p in unique(pats[!is.na(pats)])) {
      rows[[length(rows) + 1]] <- data.frame(pattern = p, key = key, url = url, stringsAsFactors = FALSE)
    }
  }
  idx <- do.call(rbind, rows)
  idx[order(-nchar(idx$pattern)), , drop = FALSE]
}

CITATION_INDEX <- build_citation_index()

#' Turn a plain-text string into an HTML string in which every recognised
#' citation is a hyperlink to its DOI. Non-citation text is HTML-escaped.
linkify_citations <- function(text, index = CITATION_INDEX) {
  text <- paste(text, collapse = " ")
  spans <- data.frame(start = integer(), end = integer(), url = character(), stringsAsFactors = FALSE)
  for (i in seq_len(nrow(index))) {
    m <- gregexpr(index$pattern[i], text, perl = TRUE)[[1]]
    if (m[1] == -1) next
    for (j in seq_along(m)) {
      s <- as.integer(m[j]); e <- s + attr(m, "match.length")[j] - 1L
      if (nrow(spans) == 0 || !any(s <= spans$end & e >= spans$start))
        spans[nrow(spans) + 1, ] <- list(s, e, index$url[i])
    }
  }
  if (nrow(spans) == 0) return(htmltools::htmlEscape(text))
  spans <- spans[order(spans$start), ]
  out <- character(); pos <- 1L
  for (k in seq_len(nrow(spans))) {
    if (spans$start[k] > pos)
      out <- c(out, htmltools::htmlEscape(substr(text, pos, spans$start[k] - 1L)))
    out <- c(out, sprintf('<a href="%s" target="_blank" rel="noopener">%s</a>', spans$url[k],
                          htmltools::htmlEscape(substr(text, spans$start[k], spans$end[k]))))
    pos <- spans$end[k] + 1L
  }
  if (pos <= nchar(text)) out <- c(out, htmltools::htmlEscape(substr(text, pos, nchar(text))))
  paste(out, collapse = "")
}

#' Hyperlinked full reference labels for a set of REFS keys, as an HTML string.
ref_links_html <- function(keys, sep = " \u00b7 ") {
  keys <- intersect(keys, names(REFS))
  paste(vapply(keys, function(k) {
    r <- REFS[[k]]
    if (is.na(r[2])) htmltools::htmlEscape(r[1])
    else sprintf('<a href="%s" target="_blank" rel="noopener">%s</a>', r[2], htmltools::htmlEscape(r[1]))
  }, ""), collapse = sep)
}
