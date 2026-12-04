#' @include helpers_misconceptions.R
NULL

# ── Decision Log infrastructure ────────────────────────────────────────────────
#
# Every time the user finalises a substantive methodological choice (missing
# data handling, network estimation, centrality scaling, community detection,
# bridge analysis, stability bootstraps, network comparison), the responsible
# module calls log_decision() once. The accumulated trail is rendered by
# mod_decisionlog.R as (a) a table, (b) a flow chart, and (c) checked against
# reporting standards (Burger et al., 2023).
#
# Storage: rv$decision_log is a plain list of list-entries (not a data.frame)
# so that appending/superseding is O(1) list assignment and each entry can
# carry a variable-length citation_keys character vector without needing a
# list-column. R/modules/mod_decisionlog.R flattens it into a data.frame for
# DT::datatable rendering.

#' Log (or re-log) a methodological decision
#'
#' @param rv             Shared reactiveValues object
#' @param step           Module / pipeline step label, e.g. "Missing Data"
#' @param decision       Short decision label, e.g. "Handling method"
#' @param choice         The actual choice made, in human-readable form
#' @param rationale      Optional one-line rationale (string or NULL)
#' @param citation_keys  Character vector of keys into REFS (citations.R)
#' @param warning        Optional caveat / warning string (or NULL)
#'
#' Idempotency: if an existing, not-yet-superseded entry with the same
#' `step` + `decision` combination exists (e.g. the user re-ran the same
#' analysis step, or an unrelated reactive invalidation re-fired the
#' observer), that prior entry is flagged `superseded = TRUE` rather than
#' left to accumulate as an exact duplicate. A fresh entry is always
#' appended so the flow chart reflects the sequence of *actions taken*,
#' but the log table only needs to highlight the latest one per decision
#' point (superseded rows are shown struck-through / greyed, not deleted —
#' preserving the full audit trail for methods reporting).
log_decision <- function(rv, step, decision, choice, rationale = NULL,
                          citation_keys = character(0), warning = NULL) {

  log <- rv$decision_log %||% list()

  # Mark any prior, still-active entry for this exact step+decision as
  # superseded. Keeps the log from growing unboundedly duplicated when the
  # same decision point fires again (either a genuine re-run, or unrelated
  # reactive invalidation re-triggering the observeEvent).
  if (length(log) > 0) {
    for (i in seq_along(log)) {
      if (identical(log[[i]]$step, step) &&
          identical(log[[i]]$decision, decision) &&
          !isTRUE(log[[i]]$superseded)) {
        log[[i]]$superseded <- TRUE
      }
    }
  }

  entry <- list(
    timestamp     = Sys.time(),
    step          = step,
    decision      = decision,
    choice        = choice,
    rationale     = rationale %||% "",
    citation_keys = citation_keys,
    warning       = warning %||% "",
    superseded    = FALSE
  )

  log[[length(log) + 1]] <- entry
  rv$decision_log <- log
  invisible(entry)
}

#' Active (non-superseded) entries, in chronological order — used to build
#' the flow chart, which should only show the current, "live" methodological
#' path rather than every abandoned attempt.
decision_log_active <- function(rv) {
  log <- rv$decision_log %||% list()
  Filter(function(e) !isTRUE(e$superseded), log)
}

#' Flatten the decision log (all entries, including superseded ones) into a
#' data.frame suitable for DT::datatable(). Citation keys are collapsed into
#' a single comma-separated string of "REFS" keys; the UI layer resolves
#' those into clickable links.
decision_log_df <- function(rv) {
  log <- rv$decision_log %||% list()
  if (length(log) == 0) {
    return(data.frame(
      Timestamp = character(0), Step = character(0), Decision = character(0),
      Choice = character(0), Rationale = character(0), Warning = character(0),
      Citations = character(0), Status = character(0),
      stringsAsFactors = FALSE
    ))
  }

  data.frame(
    Timestamp = vapply(log, function(e) format(e$timestamp, "%Y-%m-%d %H:%M:%S"), character(1)),
    Step      = vapply(log, function(e) e$step %||% "", character(1)),
    Decision  = vapply(log, function(e) e$decision %||% "", character(1)),
    Choice    = vapply(log, function(e) e$choice %||% "", character(1)),
    Rationale = vapply(log, function(e) e$rationale %||% "", character(1)),
    Warning   = vapply(log, function(e) e$warning %||% "", character(1)),
    Citations = vapply(log, function(e) paste(e$citation_keys %||% character(0), collapse = ", "), character(1)),
    Status    = vapply(log, function(e) if (isTRUE(e$superseded)) "Superseded" else "Current", character(1)),
    stringsAsFactors = FALSE
  )
}
