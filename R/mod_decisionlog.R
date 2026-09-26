#' @include mod_reporting.R
NULL

# Module — Decision Log, Flow Chart & Reporting-Standards Compliance
#
# Renders the methodological justification trail accumulated via
# log_decision() calls throughout the app (R/helpers/decision_log.R).
# Three sub-tabs:
#   A. Decision Log        — chronological table, downloadable as CSV
#   B. Decision Flow Chart — visual sequence of steps taken (DiagrammeR if
#                            available, otherwise a dependency-free HTML/CSS
#                            fallback built with htmltools tags)
#   C. Reporting-Standards Compliance — checklist modelled on Burger et al.
#                            (2023) reporting standards, evaluated live
#                            against the current session's rv state.

# ── Helpers (module-local, no rv/ns needed) ───────────────────────────────────

#' Render a citation as a link (or plain text if no DOI is on file)
.dl_citation_tag <- function(key) {
  ref <- REFS[[key]]
  if (is.null(ref)) return(NULL)
  if (is.na(ref[2])) tags$span(ref[1]) else tags$a(ref[1], href = ref[2], target = "_blank", rel = "noopener")
}

    empty_state <- function(...) {
      div(class = "alert alert-secondary mt-2",
          bsicons::bs_icon("info-circle"), " ", ...)
    }

    # ── Tab C: Reporting-Standards Compliance ─────────────────────────────────
    output$compliance_ui <- renderUI({
      log <- rv$decision_log %||% list()

      by_step <- function(step, decision = NULL) {
        Filter(function(e) identical(e$step, step) &&
                 (is.null(decision) || identical(e$decision, decision)), log)
      }

      # 1. Missing-data strategy explicitly chosen ------------------------------
      miss_entries <- by_step("Missing Data")

      # 3. Centrality stability (CS-coefficients) -------------------------------
      cs <- rv$cs_coefficients

      # 6. Formal network comparison test (not visual only) ---------------------
      nct_entries <- by_step("Network Comparison")
    }
    )
