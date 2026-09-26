
# Relative Importance Network — parallel/alternative analysis, not a
# renumbered step (same convention as DAG, Batch, and Moderated Networks).
#
# FUTURE_PLANS.md: "could add relative importance networks (qgraph::pcor2 or
# dedicated packages) as an alternative to regularised partial correlation,
# useful when justifying edge existence rather than just weight." The actual
# dedicated implementation is bootnet::estimateNetwork(default = "relimp"),
# which calls relaimpo::calc.relimp() to re-weight an existing network
# structure by each predictor's (LMG) relative contribution to each other
# node's variance, producing a DIRECTED network rather than the symmetric
# undirected one every other tab in this app assumes.
#
# Kept as its OWN tab (rather than added as a 7th option in Step 3's method
# picker) precisely because of that directedness: Steps 4-10 (visualisation,
# centrality, communities, bridge, stability, comparison) all assume a
# symmetric weight matrix, and retrofitting asymmetric-matrix handling into
# every one of those modules would be a much larger and riskier change than
# this feature's scope justifies. This tab is self-contained: import data,
# fit, inspect the directed network and its in-/out-strength ranking here.

# ── Pure helper (top-level, no Shiny/bootnet/relaimpo dependency) ───────────

#' relaimpo's own documentation does not commit to a fixed row/column
#' convention for the DIRECTED weight matrix bootnet::estimateNetwork()
#' returns for `default = "relimp"` (rows could be "predictor" or "outcome"
#' depending on package version) - rather than hardcoding a guess that could
#' silently mislabel the plot, this cross-checks BOTH the row-sum and
#' column-sum against node predictability (R², already computed in Step 9 if
#' available), since one mathematical fact IS guaranteed regardless of
#' orientation: "in-strength of a non-normalized relative importance network
#' equals R²" (a direct algebraic consequence of the LMG decomposition
#' summing each outcome's total explained variance). Whichever sum
#' correlates more strongly with the known R² values is labelled "in-
#' strength (predictability)"; the other, "out-strength (influence)".
#'
#' @param wm   A square, directed (possibly asymmetric) weight matrix with
#'   row/column names.
#' @param r2   Optional named numeric vector of node R² values (e.g.
#'   rv$r2_values from Step 9) to auto-detect the row/column orientation.
#' @return A list with `table` (data.frame: Node, Row_Sum, Col_Sum) and
#'   `orientation` ("row", "col", or "unknown" if r2 wasn't usable), or NULL
#'   for empty input.
relimp_orient_strengths <- function(wm, r2 = NULL) {
  if (is.null(wm) || nrow(wm) == 0) return(NULL)
  nodes   <- colnames(wm) %||% paste0("V", seq_len(ncol(wm)))
  row_sum <- rowSums(abs(wm))
  col_sum <- colSums(abs(wm))

  orientation <- "unknown"
  if (!is.null(r2) && !is.null(names(r2)) && all(nodes %in% names(r2))) {
    r2_aligned <- as.numeric(r2[nodes])
    if (!anyNA(r2_aligned) && stats::sd(r2_aligned) > 0) {
      cor_row <- suppressWarnings(stats::cor(row_sum, r2_aligned))
      cor_col <- suppressWarnings(stats::cor(col_sum, r2_aligned))
      if (!is.na(cor_row) && !is.na(cor_col)) {
        orientation <- if (cor_row >= cor_col) "row" else "col"
      }
    }
  }

  list(
    table = data.frame(
      Node = nodes, Row_Sum = round(row_sum, 4), Col_Sum = round(col_sum, 4),
      stringsAsFactors = FALSE
    ),
    orientation = orientation
  )
}

# ── UI ──────────────────────────────────────────────────────────────────────

# Starting style for the relative-importance network: round white nodes on a
# circle, blue arrows scaled proportionally to the importance share.
RELIMP_BASE_SPEC <- list(
  layout_algo = "circle", node_shape = "circle", node_size = 34, node_color = "#FFFFFF",
  node_border = "#1D2530", edge_color = "#0072B2", edge_width_mode = "proportional",
  edge_min_width = 0.5, edge_max_width = 10, edge_opacity = 0.85, edge_curve = 0,
  label_size = 12, fig_width = 8, fig_height = 7
)

# ── Server ──────────────────────────────────────────────────────────────────

relimpServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$gate_msg <- renderUI({
      if (is.null(rv$data))
        div(class = "alert alert-info", icon("info-circle"),
            " Import data in Import first.")
    })
    })

    output$relimp_progress_ui <- renderUI({
      if (!fit_running()) return(NULL)
      div(class = "alert alert-info d-flex align-items-center gap-2 py-2 mt-2",
          tags$span(class = "spinner-border spinner-border-sm flex-shrink-0"),
          "Fitting relative importance network — one regression per variable, so this can take a moment for larger variable sets.")
    })

    output$highlight_nodes_ui <- renderUI({
      res <- fit_result()
      selectizeInput(ns("highlight_nodes"), NULL,
                     choices = if (is.null(res)) character(0) else relabel_nodes(res$nodes, node_label_map(rv)),
                     selected = isolate(input$highlight_nodes), multiple = TRUE,
                     options = list(placeholder = "None selected"))
    })

    output$relimp_table <- renderDT({
      res <- fit_result(); req(res)
      orient <- relimp_orient_strengths(res$wm, rv$r2_values)
      df <- orient$table
      df$Node <- relabel_nodes(df$Node, node_label_map(rv))
      if (orient$orientation == "row") {
        names(df) <- c("Node", "In-strength (predictability)", "Out-strength (influence)")
      } else if (orient$orientation == "col") {
        names(df) <- c("Node", "Out-strength (influence)", "In-strength (predictability)")
      }
      datatable(df, rownames = FALSE, options = list(pageLength = 10))
    })
}
