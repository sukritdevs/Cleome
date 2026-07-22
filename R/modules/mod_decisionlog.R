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

# ── UI ────────────────────────────────────────────────────────────────────────

decisionlogUI <- function(id) {
  ns <- NS(id)
  tagList(
    h4("Decision Log — Methodology & Reporting-Standards Compliance", class = "mb-3"),

    div(class = "small text-muted mb-2",
        "Every substantive methodological choice you make in this session is recorded automatically ",
        "here as a table, a flow chart, and a checklist against established reporting standards."),

    navset_card_tab(
      nav_panel(
        "Decision Log",
        icon = bsicons::bs_icon("list-check"),
        uiOutput(ns("log_table_ui"))
      ),
      nav_panel(
        "Decision Flow Chart",
        icon = bsicons::bs_icon("diagram-2"),
        uiOutput(ns("flowchart_ui"))
      ),
      nav_panel(
        "Reporting-Standards Compliance",
        icon = bsicons::bs_icon("clipboard-check"),
        uiOutput(ns("compliance_ui"))
      )
    )
  )
}

# ── Server ────────────────────────────────────────────────────────────────────

decisionlogServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    empty_state <- function(...) {
      div(class = "alert alert-secondary mt-2",
          bsicons::bs_icon("info-circle"), " ", ...)
    }

    # ── Tab A: Decision Log table ─────────────────────────────────────────────
    output$log_table_ui <- renderUI({
      if (length(rv$decision_log %||% list()) == 0) {
        return(empty_state(
          "No decisions logged yet. As you apply a missing-data strategy, estimate a network, ",
          "compute centrality, detect communities, run bridge analysis, bootstrap stability, or ",
          "run a network comparison, your choices will appear here automatically."
        ))
      }
      tagList(
        div(class = "d-flex justify-content-end mb-2",
            downloadButton(ns("dl_log_csv"), "Download Log (.csv)",
                           class = "btn-sm btn-outline-secondary")),
        DTOutput(ns("log_table"))
      )
    })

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

    output$dl_log_csv <- downloadHandler(
      filename = function() plain_filename("Decision_Log", "csv"),
      content  = function(file) {
        write.csv(decision_log_df(rv), file, row.names = FALSE)
      }
    )

    # ── Tab B: Decision Flow Chart ─────────────────────────────────────────────
    output$flowchart_ui <- renderUI({
      entries <- decision_log_active(rv)
      if (length(entries) == 0) {
        return(empty_state(
          "No completed steps yet — the flow chart will populate as you run each analysis step ",
          "(missing data → estimation → centrality → communities → bridge → stability → comparison)."
        ))
      }

      if (requireNamespace("DiagrammeR", quietly = TRUE)) {
        tagList(
          DiagrammeR::grVizOutput(ns("flow_diagram"),
                                   height = paste0(max(280, length(entries) * 110), "px")),
          tags$hr(),
          tags$p(class = "small text-muted",
                 "Expand a step below for its full rationale, references, and any caveats."),
          .dl_flow_html(entries)
        )
      } else {
        tagList(
          div(class = "alert alert-light border small mb-3",
              bsicons::bs_icon("info-circle"),
              " Install the ", tags$code("DiagrammeR"), " package for an enhanced graph rendering. ",
              "Showing the built-in sequential view:"),
          .dl_flow_html(entries)
        )
      }
    })

    if (requireNamespace("DiagrammeR", quietly = TRUE)) {
      output$flow_diagram <- DiagrammeR::renderGrViz({
        entries <- decision_log_active(rv)
        req(length(entries) > 0)
        DiagrammeR::grViz(.dl_flow_dot(entries))
      })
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
      check1 <- if (length(miss_entries) == 0) {
        .dl_compliance_card(
          "fail", "Missing-data strategy not yet applied",
          "No missing-data handling strategy has been explicitly applied in Import of this session.",
          citation_keys = c("graham_missing", "schafer_graham")
        )
      } else {
        latest <- miss_entries[[length(miss_entries)]]
        .dl_compliance_card(
          "pass", "Missing-data strategy explicitly chosen and logged",
          "Burger et al. (2023) recommend explicitly reporting how missing data were handled, rather than relying on an unreported default.",
          detail = paste0("Logged choice: ", latest$choice),
          citation_keys = c("graham_missing", "schafer_graham")
        )
      }

      # 2. Bootstrap edge-accuracy run ------------------------------------------
      check2 <- if (is.null(rv$boot_accuracy)) {
        .dl_compliance_card(
          "fail", "Edge-weight accuracy not yet assessed",
          "No bootstrapped edge-weight accuracy analysis has been run (Stability).",
          citation_keys = c("epskamp_bootnet")
        )
      } else {
        .dl_compliance_card(
          "pass", "Edge-weight accuracy bootstrapped",
          "Non-parametric bootstrap confidence intervals for edge weights were computed, as recommended by Epskamp et al. (2018).",
          citation_keys = c("epskamp_bootnet")
        )
      }

      # 3. Centrality stability (CS-coefficients) -------------------------------
      cs <- rv$cs_coefficients
      check3 <- if (is.null(cs) || length(cs) == 0) {
        .dl_compliance_card(
          "fail", "Centrality stability not yet assessed",
          "No case-dropping bootstrap has been run to compute CS-coefficients (Stability).",
          citation_keys = c("epskamp_bootnet")
        )
      } else {
        cs_vals <- unlist(cs)
        cs_txt  <- paste(sprintf("%s = %s", names(cs), round(cs_vals, 2)), collapse = ", ")
        if (any(cs_vals < 0.25, na.rm = TRUE)) {
          .dl_compliance_card(
            "warning", "Centrality stability assessed — some coefficients below threshold",
            "One or more CS-coefficients fall below the 0.25 threshold. Per this app's own stability_badge() thresholds and Epskamp et al. (2018), centrality rankings below this level should not be interpreted or reported.",
            detail = paste0("CS-coefficients: ", cs_txt),
            citation_keys = c("epskamp_bootnet")
          )
        } else {
          .dl_compliance_card(
            "pass", "Centrality stability assessed and adequate",
            "All computed CS-coefficients meet or exceed the 0.25 minimum threshold.",
            detail = paste0("CS-coefficients: ", cs_txt),
            citation_keys = c("epskamp_bootnet")
          )
        }
      }

      # 4. Raw AND z-scored Expected Influence both considered ------------------
      # mod_centrality.R logs step="Centrality", decision="Centrality measure
      # scaling" with a composite choice string like "Strength/Betweenness/
      # Closeness: raw; Expected Influence (1-step & 2-step): z-standardised".
      # Each re-run of Step 6 supersedes the prior entry (same step+decision),
      # so read the RAW log here (not by_step(), which is filtered to active-
      # only) to see every EI scaling the user has tried across the session.
      cen_entries_all <- Filter(function(e) identical(e$step, "Centrality") &&
                                   identical(e$decision, "Centrality measure scaling"),
                                 log)
      # mod_centrality.R's "Both (side by side)" mode logs a choice string
      # like "...Expected Influence (1-step & 2-step): both raw and
      # z-standardised shown" — a single such entry already satisfies both
      # halves of this check on its own, so it must contribute BOTH labels
      # here rather than only the first substring an if/else happens to hit.
      ei_scalings_seen <- unique(unlist(lapply(cen_entries_all, function(e) {
        txt <- e$choice %||% ""
        seg <- regmatches(txt, regexpr("Expected Influence[^;]*", txt))
        if (length(seg) == 0 || !nzchar(seg)) return(character(0))
        out <- character(0)
        if (grepl("both raw and z-standardised", seg)) out <- c(out, "raw", "z-standardised")
        else if (grepl("z-standardised", seg))         out <- c(out, "z-standardised")
        else if (grepl("raw", seg))                    out <- c(out, "raw")
        out
      })))
      check4 <- if (length(cen_entries_all) == 0) {
        .dl_compliance_card(
          "na", "Expected Influence scaling not yet assessed",
          "Centrality has not been computed yet (Centrality)."
        )
      } else if (all(c("raw", "z-standardised") %in% ei_scalings_seen)) {
        .dl_compliance_card(
          "pass", "Both raw and z-standardised Expected Influence considered",
          "Burger et al. (2023) caution against reporting z-scores as the sole Expected Influence metric — this session examined both scalings.",
          citation_keys = c("robinaugh_ei", "bringmann_centrality")
        )
      } else {
        .dl_compliance_card(
          "warning", "Only one Expected Influence scaling considered",
          sprintf("Only %s Expected Influence was examined in this session. Burger et al. (2023) caution against reporting z-scored EI as the sole metric — toggle the EI standardisation option in Centrality to compare both.",
                  if (length(ei_scalings_seen) > 0) ei_scalings_seen[1] else "one form of"),
          citation_keys = c("robinaugh_ei", "bringmann_centrality")
        )
      }

      # 5. Bridge communities: a priori vs. data-driven -------------------------
      check5 <- if (is.null(rv$bridge_result)) {
        .dl_compliance_card(
          "na", "Bridge analysis not run",
          "Bridge centrality has not been computed in this session (Bridge)."
        )
      } else {
        src <- rv$community_source %||% "unknown"
        if (identical(src, "manual")) {
          .dl_compliance_card(
            "pass", "Communities defined a priori",
            "Bridge centrality was computed over theory-driven (a priori) community definitions, which Jones et al. (2019) consider the most defensible basis for bridge interpretation.",
            citation_keys = c("jones_bridge")
          )
        } else {
          .dl_compliance_card(
            "warning", "Communities were data-driven, not defined a priori",
            sprintf("Bridge analysis used algorithmically detected communities (%s). Bridge centrality is most interpretable when communities reflect theoretically motivated, a priori groupings rather than purely data-driven clusters.", src),
            citation_keys = c("jones_bridge")
          )
        }
      }

      # 6. Formal network comparison test (not visual only) ---------------------
      nct_entries <- by_step("Network Comparison")
      check6 <- if (length(nct_entries) == 0) {
        .dl_compliance_card(
          "na", "No formal network comparison performed",
          "No network comparison test has been logged in this session. If two networks were compared only visually, note that a formal statistical test (e.g., NCT) is recommended rather than visual comparison alone.",
          citation_keys = c("van_borkulo_nct")
        )
      } else {
        latest <- nct_entries[[length(nct_entries)]]
        .dl_compliance_card(
          "pass", "Formal difference test performed",
          "A formal permutation-based Network Comparison Test was used rather than relying on visual comparison alone.",
          detail = paste0("Logged: ", latest$choice),
          citation_keys = c("van_borkulo_nct")
        )
      }

      tagList(
        div(class = "alert alert-info small mt-2",
            bsicons::bs_icon("info-circle"),
            " This checklist reflects reporting standards proposed by Burger et al. (2023) for psychological network analysis, evaluated live against your current session state. ",
            tags$b("Not applicable"), " means the relevant step has not been run yet in this session — that may be expected depending on your analysis plan."),
        check1, check2, check3, check4, check5, check6
      )
    })

  })
}
