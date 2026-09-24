# Helpers: in-page explanation blocks.
#
# The original triple-layer accordion ("Plain Language / Technical Details /
# References") looked like a separate widget bolted onto every page. These
# helpers keep the same three layers of content but render them as part of the
# page: an "About" paragraph in normal reading style, technical detail as an
# unobtrusive disclosure line, and hyperlinked references as a footnote line.
# Author-year mentions inside any of the text are linked automatically by
# www/js/tooltips.js (and linkify_citations() in R for downloaded reports).

.as_paragraphs <- function(x) {
  if (is.character(x)) lapply(x, function(s) tags$p(s)) else x
}

.ref_footnote <- function(references, keys = NULL) {
  items <- list()
  if (!is.null(keys)) {
    for (k in intersect(keys, names(REFS))) {
      r <- REFS[[k]]
      items[[length(items) + 1]] <- if (is.na(r[2])) tags$span(r[1]) else tags$a(r[1], href = r[2], target = "_blank", rel = "noopener")
    }
  }
  for (r in references %||% list()) {
    items[[length(items) + 1]] <- tags$a(r[1], href = r[2], target = "_blank", rel = "noopener")
  }
  if (length(items) == 0) return(NULL)
  tags$div(
    class = "cl-guide-refs",
    tags$span(class = "cl-guide-refs-label", "References"),
    tags$ul(lapply(items, tags$li))
  )
}

#' In-page explanation block.
#'
#' @param id         Unique id (kept for API compatibility)
#' @param plain      Plain-language explanation (string / tagList) — always visible
#' @param technical  Technical explanation (string / tagList) — collapsed disclosure
#' @param references list of c(text, url) — footnote list
#' @param warning    Optional "when NOT to use" text
#' @param debate     Optional "active methodological debate" text
#' @param ref_keys   Optional character vector of REFS keys, appended to `references`
#' @param title      Heading of the block
info_panel <- function(id, plain, technical = NULL, references = list(),
                       warning = NULL, debate = NULL, ref_keys = NULL,
                       title = "About this analysis") {
  div(
    class = "cl-guide",
    id = paste0("guide_", id),
    if (!is.null(title)) div(class = "cl-guide-title", bsicons::bs_icon("info-circle"), title),
    div(class = "cl-guide-body", .as_paragraphs(plain)),
    if (!is.null(technical))
      tags$details(
        class = "cl-guide-more",
        tags$summary("Technical details"),
        div(class = "cl-guide-more-body", .as_paragraphs(technical))
      ),
    if (!is.null(warning))
      div(class = "cl-guide-note cl-guide-note-warn",
          bsicons::bs_icon("exclamation-triangle"), tags$div(tags$b("When not to use: "), warning)),
    if (!is.null(debate))
      div(class = "cl-guide-note cl-guide-note-info",
          bsicons::bs_icon("flag"), tags$div(tags$b("Active methodological debate: "), debate)),
    .ref_footnote(references, ref_keys)
  )
}

#' "How to interpret / how to report" block shown next to results.
#'
#' @param interpret  Character vector or tagList: how to read the result
#' @param report     Optional example sentence for a Results section (rendered as a quotation)
#' @param ref_keys   Optional REFS keys for the sources of this guidance
#' @param title      Heading (default "Interpreting and reporting this result")
interpret_note <- function(interpret, report = NULL, ref_keys = NULL,
                           title = "Interpreting and reporting this result") {
  div(
    class = "cl-guide cl-guide-interpret",
    div(class = "cl-guide-title", bsicons::bs_icon("journal-text"), title),
    div(class = "cl-guide-body",
        tags$div(class = "cl-guide-sub", "How to interpret it"),
        .as_paragraphs(interpret),
        if (!is.null(report)) tagList(
          tags$div(class = "cl-guide-sub", "How it is usually reported"),
          tags$blockquote(class = "cl-guide-quote", report)
        )),
    .ref_footnote(NULL, ref_keys)
  )
}

#' Non-dismissible critical warning banner
critical_warning <- function(text) {
  div(
    class = "alert alert-danger d-flex gap-2",
    style = "font-size:0.88rem; border-left: 4px solid #dc3545;",
    tags$i(class = "bi bi-shield-exclamation flex-shrink-0 mt-1"),
    tags$div(tags$strong("Critical Warning: "), text)
  )
}

#' Stability badge
stability_badge <- function(cs_value) {
  if (is.null(cs_value) || is.na(cs_value)) {
    return(span(class = "badge bg-secondary", "Not run"))
  }
  if (cs_value >= 0.50) {
    span(class = "badge bg-success", paste0("CS = ", round(cs_value, 2), " ✔ Excellent"))
  } else if (cs_value >= 0.25) {
    span(class = "badge bg-warning text-dark", paste0("CS = ", round(cs_value, 2), " ⚠ Adequate"))
  } else {
    span(class = "badge bg-danger", paste0("CS = ", round(cs_value, 2), " ✖ Poor"))
  }
}

#' Sample size badge — based on N:p ratio (Epskamp et al. 2018; Fried & Cramer 2017)
#'
#' Thresholds (N:p ratio):
#'   < 3  : Critical   — estimates unreliable
#'   3–5  : Low        — regularisation essential, interpret very cautiously
#'   5–10 : Borderline — stability analysis essential before publication
#'  10–20 : Adequate   — standard analysis appropriate
#'  ≥ 20  : Excellent  — well-powered
sample_size_badge <- function(n, p) {
  ratio <- n / p
  if (ratio < 3) {
    list(class = "danger",  icon = "exclamation-circle-fill",
         label = paste0("N:p = ", round(ratio, 1), "  Critical — estimates are unreliable"))
  } else if (ratio < 5) {
    list(class = "warning", icon = "exclamation-triangle-fill",
         label = paste0("N:p = ", round(ratio, 1), "  Low — interpret very cautiously"))
  } else if (ratio < 10) {
    list(class = "warning", icon = "exclamation-triangle",
         label = paste0("N:p = ", round(ratio, 1), "  Borderline — stability analysis essential"))
  } else if (ratio < 20) {
    list(class = "info",    icon = "info-circle-fill",
         label = paste0("N:p = ", round(ratio, 1), "  Adequate — stability analysis recommended"))
  } else {
    list(class = "success", icon = "check-circle-fill",
         label = paste0("N:p = ", round(ratio, 1), "  Excellent — well-powered for network estimation"))
  }
}
