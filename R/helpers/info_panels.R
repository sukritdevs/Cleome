# Helper: Triple-layer info panel generator
# Every feature in the app uses this function to render educational content

#' Generate a triple-layer educational info panel
#'
#' @param id         Unique panel ID (string)
#' @param plain      Plain-language explanation (string or tagList)
#' @param technical  Technical explanation (string or tagList)
#' @param references Named list: list(c(text, url), c(text, url), ...)
#' @param warning    Optional "When NOT to use" text (NULL = omit)
#' @param debate     Optional "Active Debate" text (NULL = omit)
info_panel <- function(id, plain, technical, references, warning = NULL, debate = NULL) {

  ref_links <- lapply(references, function(r) {
    tags$li(tags$a(href = r[2], target = "_blank", rel = "noopener", r[1]))
  })

  accordion_items <- list(
    accordion_panel(
      "Plain Language",
      icon = bsicons::bs_icon("chat-text"),
      tags$p(class = "text-secondary", style = "font-size:0.92rem;", plain)
    ),
    accordion_panel(
      "Technical Details",
      icon = bsicons::bs_icon("journal-code"),
      tags$p(class = "text-secondary", style = "font-size:0.92rem;", technical)
    ),
    accordion_panel(
      "References",
      icon = bsicons::bs_icon("book"),
      tags$ul(class = "list-unstyled", style = "font-size:0.85rem;", ref_links)
    )
  )

  warning_block <- if (!is.null(warning)) {
    div(
      class = "alert alert-warning d-flex gap-2 mt-2",
      style = "font-size:0.85rem;",
      tags$i(class = "bi bi-exclamation-triangle-fill flex-shrink-0 mt-1"),
      tags$div(tags$strong("When NOT to use: "), warning)
    )
  }

  debate_block <- if (!is.null(debate)) {
    div(
      class = "alert alert-info d-flex gap-2 mt-2",
      style = "font-size:0.85rem;",
      tags$i(class = "bi bi-flag-fill flex-shrink-0 mt-1"),
      tags$div(tags$strong("Active Methodological Debate: "), debate)
    )
  }

  div(
    class = "info-panel mt-3",
    accordion(
      id = paste0("acc_", id),
      open = "Plain Language",
      accordion_items
    ),
    warning_block,
    debate_block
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
