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

#' One flow-chart node + connecting arrow, as a fallback-safe HTML block.
#' Used both as the always-available fallback AND underneath the DiagrammeR
#' diagram (when present) so every node's full detail is still reachable
#' via a <details> disclosure without needing a modal.
.dl_flow_html <- function(entries) {
  n <- length(entries)
  blocks <- lapply(seq_along(entries), function(i) {
    e   <- entries[[i]]
    keys <- intersect(e$citation_keys %||% character(0), names(REFS))
    tagList(
      div(
        class = "card mb-0",
        style = "border-left:4px solid #3498db; max-width:600px; margin:0 auto;",
        div(
          class = "card-body py-2 px-3",
          div(
            class = "d-flex justify-content-between align-items-start gap-2",
            tags$span(class = "badge bg-primary", paste0("Step ", i)),
            tags$span(class = "text-muted small", e$step)
          ),
          tags$div(class = "fw-semibold mt-1", e$decision),
          tags$div(class = "small", e$choice),
          if (nchar(e$warning %||% "") > 0)
            div(class = "alert alert-warning py-1 px-2 mt-2 mb-0 small",
                bsicons::bs_icon("exclamation-triangle-fill"), " ", e$warning),
          tags$details(
            class = "small mt-2",
            tags$summary(class = "text-primary", style = "cursor:pointer;", "Full detail"),
            if (nchar(e$rationale %||% "") > 0)
              tags$p(class = "mb-1 mt-1", tags$b("Rationale: "), e$rationale),
            if (length(keys) > 0)
              tags$p(
                class = "mb-0",
                tags$b("References: "),
                tagList(lapply(seq_along(keys), function(j) {
                  tagList(.dl_citation_tag(keys[j]), if (j < length(keys)) ", ")
                }))
              ),
            tags$p(class = "mb-0 text-muted", tags$small(format(e$timestamp, "%Y-%m-%d %H:%M:%S")))
          )
        )
      ),
      if (i < n) div(class = "text-center text-secondary", style = "font-size:1.5rem; line-height:1.2;", "↓")
    )
  })
  div(class = "pn-flow-chart d-flex flex-column gap-2", blocks)
}

#' Build a Graphviz DOT string for the same sequence (DiagrammeR enhancement)
.dl_flow_dot <- function(entries) {
  esc <- function(x) gsub('"', '\\"', gsub("\\\\", "", x %||% ""), fixed = TRUE)
  nodes <- vapply(seq_along(entries), function(i) {
    e   <- entries[[i]]
    lbl <- sprintf("%s\\n%s\\n\\n%s", esc(e$step), esc(e$decision), esc(e$choice))
    sprintf('n%d [label = "%s"]', i, lbl)
  }, character(1))
  edges <- if (length(entries) > 1) {
    vapply(seq_len(length(entries) - 1), function(i) sprintf("n%d -> n%d", i, i + 1), character(1))
  } else character(0)

  paste0(
    "digraph decision_flow {\n",
    "  graph [rankdir = TB, bgcolor = \"transparent\"]\n",
    "  node [shape = box, style = \"rounded,filled\", fillcolor = \"#eaf4fc\", ",
    "color = \"#3498db\", fontname = \"Helvetica\", fontsize = 11, margin = \"0.2,0.15\"]\n",
    "  edge [color = \"#7f8c8d\", arrowsize = 0.7]\n  ",
    paste(nodes, collapse = "\n  "), "\n  ",
    paste(edges, collapse = "\n  "), "\n",
    "}"
  )
}

#' One compliance-checklist card
.dl_compliance_card <- function(status = c("pass", "warning", "fail", "na"),
                                 title, explanation, detail = NULL,
                                 citation_keys = character(0)) {
  status <- match.arg(status)
  icon_name <- switch(status,
    pass    = "check-circle-fill",
    warning = "exclamation-triangle-fill",
    fail    = "x-circle-fill",
    "dash-circle"
  )
  border_cls <- switch(status, pass = "success", warning = "warning", fail = "danger", "secondary")
  icon_cls   <- switch(status, pass = "text-success", warning = "text-warning", fail = "text-danger", "text-secondary")

  keys <- intersect(citation_keys, names(REFS))

  div(
    class = paste0("card mb-2 border-", border_cls),
    div(
      class = "card-body py-2 px-3 d-flex gap-2 align-items-start",
      tags$i(class = paste0("bi bi-", icon_name, " ", icon_cls), style = "font-size:1.2rem; margin-top:2px;"),
      div(
        class = "flex-grow-1",
        tags$b(title),
        tags$p(class = "mb-1 small text-secondary", explanation),
        if (!is.null(detail)) tags$p(class = "mb-1 small", detail),
        if (length(keys) > 0)
          tags$p(class = "mb-0 small",
                 tagList(lapply(seq_along(keys), function(j) {
                   tagList(.dl_citation_tag(keys[j]), if (j < length(keys)) tags$span(" · "))
                 })))
      )
    )
  )
}

# ── Server ────────────────────────────────────────────────────────────────────

decisionlogServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$log_table <- renderDT({
      log <- rv$decision_log %||% list()
      req(length(log) > 0)
      df <- decision_log_df(rv)

      # Rebuild the Citations column with clickable HTML links (escape = FALSE below)
      df$Citations <- vapply(log, function(e) {
        keys <- intersect(e$citation_keys %||% character(0), names(REFS))
        if (length(keys) == 0) return("")
        paste(vapply(keys, function(k) {
          ref <- REFS[[k]]
          if (is.na(ref[2])) ref[1]
          else sprintf('<a href="%s" target="_blank" rel="noopener">%s</a>', ref[2], ref[1])
        }, character(1)), collapse = "<br>")
      }, character(1))

      datatable(
        df[, c("Timestamp", "Step", "Decision", "Choice", "Rationale", "Warning", "Citations", "Status")],
        escape  = FALSE,
        rownames = FALSE,
        options = list(pageLength = 15, scrollX = TRUE,
                        order = list(list(0, "desc"))),
        class   = "compact stripe hover"
      )
    })

      # 3. Centrality stability (CS-coefficients) -------------------------------
      cs <- rv$cs_coefficients
  }
  )
}
