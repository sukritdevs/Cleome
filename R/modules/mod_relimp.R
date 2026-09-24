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

relimpUI <- function(id) {
  ns <- NS(id)
  tagList(
    page_header("relimp"),
    uiOutput(ns("gate_msg")),
    uiOutput(ns("relimp_content"))
  )
}

# ── Server ──────────────────────────────────────────────────────────────────

relimpServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$gate_msg <- renderUI({
      if (is.null(rv$data))
        div(class = "alert alert-info", icon("info-circle"),
            " Import data in Import first.")
    })

    fit_result  <- reactiveVal(NULL)
    fit_error   <- reactiveVal(NULL)
    fit_running <- reactiveVal(FALSE)

    output$relimp_content <- renderUI({
      req(rv$data)
      df_all <- rv$analysis_data %||% rv$data
      num_cols <- colnames(df_all)[sapply(df_all, is.numeric)]
      req(length(num_cols) >= 3)

      tagList(
        info_panel(
          id = "relimp",
          title = "About relative importance networks",
          plain = tagList(
            tags$p(
              "EBICglasso and unregularised partial correlations ask: ", tags$em("how strong is the direct link between these two variables?"),
              " A relative importance network asks a related but different question: ",
              tags$em("of everything that predicts this variable, how much credit does each of the others get?"),
              " Each variable is predicted from all the others, and its explained variance (R\u00b2) is divided among the predictors. ",
              "The result is a network of arrows: the weight of an arrow from A to B is the share of B's explained variance that A accounts for."
            ),
            tags$dl(
              class = "cl-kv",
              tags$dt("When to use it"),
              tags$dd("When you want to show which variables carry the predictive weight for each symptom, rather than pin down one precise edge weight; when you want a directed, predictability-based view to sit next to an EBICglasso network; or when you want to justify that an edge should exist at all."),
              tags$dt("What it tells you"),
              tags$dd("How each node's predictability (its R\u00b2, the in-strength) is distributed across its neighbours, and how much of the rest of the network a node helps to predict (out-strength, a measure of influence)."),
              tags$dt("How to read it"),
              tags$dd("Arrows point from predictor to predicted variable. Thick arrows are large shares of the target's variance. An asymmetric pair (A \u2192 B strong, B \u2192 A weak) means A is a much better predictor of B than the reverse; that is a statement about prediction, not about causation.")
            )
          ),
          technical = tagList(
            tags$p(
              "Implemented with ", tags$code('bootnet::estimateNetwork(default = "relimp")'),
              ", which calls ", tags$code("relaimpo::calc.relimp()"),
              " to decompose each node's R\u00b2 (predicted from all other selected variables) into each predictor's relative contribution using the LMG metric (Lindeman, Merenda, & Gold, 1980; Gr\u00f6mping, 2006), the average of a predictor's contribution over all orders in which predictors can enter the model. ",
              "The edge structure comes from a re-fitted EBICglasso network. Relative importance analysis is described by Tonidandel & LeBreton (2011); dominance analysis (Budescu, 1993) is a closely related approach."
            ),
            tags$p(
              "Unlike every other network in this app the result is ", tags$b("directed"),
              " and generally asymmetric: the arrow A", HTML("&rarr;"), "B need not equal B", HTML("&rarr;"), "A. Because of this, results here are not fed into the Visualise, Stability, Centrality, Communities, Bridge, Predictability and Compare pages, which all assume a symmetric weight matrix."
            ),
            tags$p(
              tags$b("Papers using this kind of network: "),
              "Robinaugh et al. (2014) used relative importance networks to study persistent complex bereavement disorder symptoms, and the approach is available as a default in the bootnet package (Epskamp, Borsboom, & Fried, 2018)."
            )
          ),
          ref_keys = c("groemping_relaimpo", "robinaugh_2014_relimp", "tonidandel_relimp", "budescu_dominance", "epskamp_bootnet"),
          warning = "Relative importance is computed from the same cross-sectional, correlational data as the rest of this app. An arrow does not establish that one variable causes changes in another. Predictors that are strongly correlated share credit, so their individual shares can be unstable in small samples."
        ),

        card(
          class = "mt-3",
          card_header("Configure"),
          card_body(
            selectizeInput(ns("relimp_vars"), "Variables:",
                            choices = num_cols, selected = num_cols,
                            multiple = TRUE, options = list(plugins = list("remove_button"))),
            if (!requireNamespace("relaimpo", quietly = TRUE)) {
              div(class = "alert alert-warning",
                  bsicons::bs_icon("exclamation-triangle"),
                  " This tab requires the ", tags$code("relaimpo"), " package, which is not ",
                  "installed. Install it with ", tags$code('install.packages("relaimpo")'), ".")
            } else {
              actionButton(ns("run_relimp"), "Fit Relative Importance Network",
                           class = "btn-primary", icon = icon("play"))
            }
          )
        ),

        uiOutput(ns("relimp_progress_ui")),

        tags$details(
          class = "cl-guide-more mt-3",
          tags$summary("Plot settings (node size, arrows, transparency, colours)"),
          div(
            class = "p-3 mt-2 rounded",
            style = "border:1px solid var(--cl-border); background:var(--cl-surface);",
            layout_columns(
              col_widths = c(4, 4, 4),
              tagList(
                selectInput(ns("relimp_layout"), "Layout:", c("Circle" = "circle", "Spring (force-directed)" = "spring"), "circle"),
                sliderInput(ns("relimp_node_size"), "Node size:", 4, 20, 10, 1),
                sliderInput(ns("relimp_label_size"), "Label size:", 0.5, 2.5, 1, 0.1),
                colourInput(ns("relimp_node_col"), "Node colour:", value = "#ffffff")
              ),
              tagList(
                sliderInput(ns("relimp_edge_width"), "Maximum arrow width:", 1, 20, 8, 1),
                sliderInput(ns("relimp_arrow_size"), "Arrowhead size:", 1, 10, 5, 0.5),
                sliderInput(ns("relimp_arrow_angle"), "Arrowhead angle (degrees):", 10, 60, 23, 1),
                sliderInput(ns("relimp_curve"), "Arrow curvature:", 0, 1, 0, 0.05)
              ),
              tagList(
                sliderInput(ns("relimp_alpha"), "Arrow transparency (1 = solid):", 0.1, 1, 0.85, 0.05),
                sliderInput(ns("relimp_min_weight"), "Hide arrows lighter than:", 0, 0.3, 0, 0.01),
                colourInput(ns("relimp_pos_col"), "Arrow colour:", value = "#0072B2"),
                checkboxInput(ns("relimp_edge_labels"), "Show weights on arrows", FALSE)
              )
            )
          )
        ),

        uiOutput(ns("relimp_results_ui"))
      )
    })

    output$relimp_progress_ui <- renderUI({
      if (!fit_running()) return(NULL)
      div(class = "alert alert-info d-flex align-items-center gap-2 py-2 mt-2",
          tags$span(class = "spinner-border spinner-border-sm flex-shrink-0"),
          "Fitting relative importance network — one regression per variable, so this can take a moment for larger variable sets.")
    })

    observeEvent(input$run_relimp, {
      req(input$relimp_vars)
      if (length(input$relimp_vars) < 3) {
        showNotification("Select at least 3 variables.", type = "error")
        return()
      }
      df_all <- rv$analysis_data %||% rv$data
      df <- df_all[, input$relimp_vars, drop = FALSE]
      df <- df[complete.cases(df), , drop = FALSE]
      if (nrow(df) < 30) {
        showNotification("Fewer than 30 complete cases available.", type = "error", duration = NULL)
        return()
      }

      fit_running(TRUE); fit_error(NULL)
      shinyjs::disable("run_relimp")
      showNotification("Fitting relative importance network…", id = "relimp_fit_msg",
                        duration = NULL, type = "message")

      result <- tryCatch({
        net <- bootnet::estimateNetwork(
          df, default = "relimp", normalized = TRUE, type = "lmg",
          # bootnet's own relimp estimator (bootnet:::bootnet_relimp()) only
          # accepts "listwise" or "stop" for `missing` — NOT "pairwise" (a
          # valid choice for the EBICglasso/pcor/cor estimators elsewhere in
          # this app, but not this one) — passing "pairwise" here threw
          # 'arg' should be one of "listwise", "stop" on every run. Also
          # effectively a no-op either way since `df` above is already
          # filtered to complete.cases() before this call.
          structureDefault = "EBICglasso", missing = "listwise", verbose = FALSE
        )
        wm <- as.matrix(net$graph)
        list(wm = wm, nodes = colnames(df), n = nrow(df))
      }, error = function(e) { fit_error(conditionMessage(e)); NULL })

      removeNotification("relimp_fit_msg")
      fit_running(FALSE)
      shinyjs::enable("run_relimp")

      if (!is.null(result)) {
        fit_result(result)
        record_analysis(rv, "relimp", list(vars = result$nodes, n = result$n, layout = input$relimp_layout))
        log_decision(
          rv, step = "Relative Importance", decision = "Alternative estimation method",
          choice = sprintf("Relative importance network (LMG, EBICglasso structure) over %d variables (N = %d complete cases).",
                            length(result$nodes), result$n),
          rationale = "Complements the regularized partial-correlation network with a directed view of each variable's relative contribution to predicting the others.",
          citation_keys = c("groemping_relaimpo")
        )
        showNotification("Relative importance network fitted.", type = "message")
      } else {
        showNotification(paste("Relative importance error:", fit_error()), type = "error", duration = NULL)
      }
    })

    output$relimp_results_ui <- renderUI({
      err <- fit_error()
      if (!is.null(err)) return(div(class = "alert alert-danger mt-2", tags$b("Error: "), err))
      res <- fit_result()
      if (is.null(res)) return(NULL)

      orient <- relimp_orient_strengths(res$wm, rv$r2_values)
      orient_note <- switch(orient$orientation,
        row = "Row sums are labelled \"In-strength (predictability)\" below — they matched this session's Predictability R² values closely.",
        col = "Column sums are labelled \"In-strength (predictability)\" below — they matched this session's Predictability R² values closely.",
        "Orientation shown as raw row/column sums - run Predictability first to auto-label which one is \"in-strength\" (they should equal R² exactly for this method)."
      )

      tagList(
        card(class = "mt-3",
          card_header("Directed network"),
          card_body(
            plotOutput(ns("relimp_plot"), height = "450px"),
            div(class = "mt-2", downloadButton(ns("dl_relimp_png"), "PNG", class = "btn-sm btn-outline-secondary"))
          )
        ),
        card(class = "mt-3",
          card_header("Row/column sums per node"),
          card_body(
            div(class = "alert alert-light border small", orient_note),
            DTOutput(ns("relimp_table")),
            div(class = "mt-2", downloadButton(ns("dl_relimp_csv"), "CSV", class = "btn-sm btn-outline-secondary"))
          )
        ),
        interpret_note(
          interpret = list(
            tags$p("Read each arrow as \u201cthe source variable accounts for this share of the target's explained variance\u201d. The ", tags$b("in-strength"),
                   " of a node (all arrows pointing into it) equals its R\u00b2, its predictability; the ", tags$b("out-strength"),
                   " (all arrows leaving it) is how much of the rest of the network it helps to predict. A node with high out-strength is an important predictor of others, which is not the same as being a cause."),
            tags$p("Compare with the EBICglasso network from Estimate: edges that appear in both are the most robust connections, whereas edges present only here reflect predictive contribution rather than conditional dependence.")
          ),
          report = "A relative importance network (LMG metric; Gr\u00f6mping, 2006) was estimated to show how the explained variance of each symptom was distributed across the other symptoms (cf. Robinaugh et al., 2014). Arrows point from predictor to predicted symptom; in-strength equals node predictability (R\u00b2).",
          ref_keys = c("groemping_relaimpo", "robinaugh_2014_relimp")
        )
      )
    })

    draw_relimp_plot <- function() {
      res <- fit_result(); req(res)
      alpha <- input$relimp_alpha %||% 0.85
      col   <- input$relimp_pos_col %||% "#0072B2"
      curve <- input$relimp_curve %||% 0
      wm <- res$wm
      dimnames(wm) <- list(relabel_nodes(res$nodes, node_label_map(rv)), relabel_nodes(res$nodes, node_label_map(rv)))
      qgraph::qgraph(
        wm, labels = colnames(wm), directed = TRUE, layout = input$relimp_layout %||% "circle",
        theme = "colorblind", fade = FALSE,
        vsize = input$relimp_node_size %||% 10, label.cex = input$relimp_label_size %||% 1,
        color = input$relimp_node_col %||% "#ffffff",
        esize = input$relimp_edge_width %||% 8,
        asize = input$relimp_arrow_size %||% 5,
        arrowAngle = (input$relimp_arrow_angle %||% 23) * pi / 180,
        curve = curve, curveAll = curve > 0,
        minimum = input$relimp_min_weight %||% 0,
        posCol = grDevices::adjustcolor(col, alpha.f = alpha),
        negCol = grDevices::adjustcolor("#D55E00", alpha.f = alpha),
        edge.labels = isTRUE(input$relimp_edge_labels)
      )
    }

    output$relimp_plot <- renderPlot(draw_relimp_plot())

    output$dl_relimp_png <- downloadHandler(
      filename = function() plain_filename("Relative_Importance_Network", "png"),
      content  = function(file) {
        grDevices::png(file, width = 8, height = 7, units = "in", res = 300)
        draw_relimp_plot(); grDevices::dev.off()
      }
    )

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

    output$dl_relimp_csv <- downloadHandler(
      filename = function() plain_filename("Relative_Importance_Strengths", "csv"),
      content  = function(file) {
        res <- fit_result(); req(res)
        tb <- relimp_orient_strengths(res$wm, rv$r2_values)$table
        tb <- cbind(Label = relabel_nodes(tb$Node, node_label_map(rv)), Variable = tb$Node, tb[, -1, drop = FALSE])
        write.csv(tb, file, row.names = FALSE)
      }
    )

    # Keep the result table on rv so Report & Export can offer it
    observeEvent(fit_result(), {
      res <- fit_result(); req(res)
      rv$export_relimp <- tryCatch({
        tb <- relimp_orient_strengths(res$wm, rv$r2_values)$table
        cbind(Label = relabel_nodes(tb$Node, node_label_map(rv)), Variable = tb$Node, tb[, -1, drop = FALSE])
      }, error = function(e) NULL)
    }, ignoreNULL = TRUE)
  })
}
