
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
