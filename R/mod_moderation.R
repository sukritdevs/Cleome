
# Moderated Networks — parallel/alternative analysis, not a renumbered step
# (same convention as DAG and Batch Networks). Exposes mgm's `moderators=`
# argument, which was previously an unexposed capability of the app's
# already-hard-dependency `mgm` package (used unconditionally elsewhere for
# the plain pairwise MGM estimation method and for node predictability/R²).
#
# A "moderated network" lets a third variable (the moderator) change the
# STRENGTH of edges between other variables, rather than assuming every edge
# is fixed across the whole sample. Practically: fit one mgm model with
# `moderators = <column index>`, which is equivalent to including all 3-way
# interactions between the moderator and every pair of other variables
# (Haslbeck & Waldorp, 2020), then use mgm::condition() to "slice" that model
# at a few representative values of the moderator and inspect how the
# resulting pairwise network changes.

# ── Pure helper (top-level, no Shiny/mgm dependency — testable in isolation) ──

#' Choose representative values to condition on for a given moderator.
#'
#' mgm() by default scales every Gaussian ("g"-type) column to mean 0, SD 1
#' before fitting (see ?mgm, `scale` argument, default TRUE) and
#' mgm::condition()'s own documentation explicitly warns that "fixed values
#' should be selected based on the scaled version of variables" — so for a
#' CONTINUOUS moderator this deliberately returns -1/0/+1 (representing -1
#' SD/mean/+1 SD in mgm's own internally-rescaled space), NOT the moderator's
#' raw-scale mean ± SD, which would silently condition on the wrong values
#' and mislabel the resulting networks. For a categorical/binary moderator
#' (never rescaled by mgm), this instead returns every one of its actually-
#' observed levels, since there is no meaningful "±1 SD" for a category.
#'
#' @param is_continuous  TRUE for a continuous ("g") moderator, FALSE for
#'   binary/categorical.
#' @param levels         For a non-continuous moderator, the actual observed
#'   values (e.g. c(0, 1) or c(1, 2, 3)) — ignored when is_continuous = TRUE.
#' @return A data.frame with one row per representative value: `label`
#'   (for display) and `value` (to pass into mgm::condition()).
moderator_condition_grid <- function(is_continuous, levels = NULL) {
  if (isTRUE(is_continuous)) {
    return(data.frame(
      label = c("-1 SD", "Mean", "+1 SD"),
      value = c(-1, 0, 1),
      stringsAsFactors = FALSE
    ))
  }
  lv <- sort(unique(levels))
  if (length(lv) == 0) return(NULL)
  data.frame(
    label = paste0("Level = ", lv),
    value = lv,
    stringsAsFactors = FALSE
  )
}

#' Builds the "Moderator variable" selectizeInput choices, grouped into two
#' optgroups so a demographic/excluded variable is easy to find in a long
#' variable list rather than sitting unlabeled in one flat alphabetical
#' dropdown: variables currently included in Step 3's network analysis
#' first, then every other imported variable (the ones a user would
#' typically want as a moderator precisely BECAUSE they excluded them from
#' the network itself — e.g. gender, age group). A named list of character
#' vectors is Shiny's documented way to render `<optgroup>` labels in a
#' select/selectize input.
#'
#' @param df_all All imported variables' data.frame (e.g.
#'   rv$data_processed %||% rv$data) — only its column names are used.
#' @param var_manifest rv$var_manifest, or NULL. Each entry's `$include`
#'   flag determines the grouping; if NULL (e.g. before Step 1's type
#'   detection has run), every variable falls into a single ungrouped list.
#' @return Either a named list of two character vectors (for
#'   selectizeInput's optgroup display) or a plain character vector if
#'   grouping isn't possible/meaningful.
mod_moderator_choices <- function(df_all, var_manifest) {
  all_vars <- colnames(df_all)
  if (is.null(var_manifest) || length(var_manifest) == 0) return(all_vars)

  included <- names(Filter(function(v) isTRUE(v$include), var_manifest))
  included <- intersect(included, all_vars)
  other    <- setdiff(all_vars, included)

  if (length(included) == 0 || length(other) == 0) return(all_vars)  # nothing to usefully split

  list(
    "Included in network analysis (Estimate)" = included,
    "Other imported variables"              = other
  )
}

#' Ranks edges by how much their weight changes across the conditioned
#' networks (max - min absolute weight for that edge across all conditioning
#' values) — the direct "which relationships does the moderator actually
#' change the most" answer, rather than requiring the user to eyeball several
#' side-by-side network plots and guess. Top-level and pure: takes a plain
#' list of symmetric weight matrices (already extracted from each
#' mgm::condition() result via the same `(wadj + t(wadj)) / 2` convention
#' used for the app's ordinary mgm estimation method), not the mgm objects
#' themselves.
#'
#' @param wadj_list   Named list of equal-dimension symmetric weight matrices,
#'   one per conditioning value (names = the grid's `label` column).
#' @param node_names  Column/row names shared by every matrix in wadj_list.
#' @return A data.frame (Node_1, Node_2, one column per conditioning value,
#'   Range = max-min across those columns), sorted by Range descending, or
#'   NULL if wadj_list has fewer than 2 matrices.
build_moderation_edge_table <- function(wadj_list, node_names) {
  if (length(wadj_list) < 2) return(NULL)
  p <- length(node_names)
  pairs <- which(upper.tri(matrix(0, p, p)), arr.ind = TRUE)

  vals <- sapply(wadj_list, function(m) m[upper.tri(m)])
  # sapply() returns a matrix (n_edges x n_conditions) when every element has
  # the same length, which is guaranteed here since all matrices share `p`.
  colnames(vals) <- names(wadj_list)

  df <- data.frame(
    Node_1 = node_names[pairs[, 1]],
    Node_2 = node_names[pairs[, 2]],
    round(vals, 4),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  df$Range <- round(apply(vals, 1, function(r) max(r) - min(r)), 4)
  df[order(-df$Range), ]
}

# ── UI ──────────────────────────────────────────────────────────────────────

# Starting style for the moderated-network panels: a shared circular layout so
# the same node sits at the same place in every panel.
MOD_BASE_SPEC <- list(layout_algo = "circle", node_size = 30, label_size = 12,
                      edge_opacity = 0.9, fig_width = 5, fig_height = 5)

# ── Server ──────────────────────────────────────────────────────────────────

moderationServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$gate_msg <- renderUI({
      if (is.null(rv$data))
        div(class = "alert alert-info", icon("info-circle"),
            " Import data in Import first.")
    })
    })

    output$mod_progress_ui <- renderUI({
      if (!fit_running()) return(NULL)
      div(class = "alert alert-info d-flex align-items-center gap-2 py-2 mt-2",
          tags$span(class = "spinner-border spinner-border-sm flex-shrink-0"),
          "Fitting moderated network — this can take longer than an ordinary network due to the extra interaction terms.")
    })

      # type/level derivation deliberately mirrors the SAME g/b/c convention
      # already used (and already proven working on this project's actual
      # target R installs) by estimate_network_core()'s "mgm" branch
      # (R/helpers/network_estimation_core.R) and mod_predictability.R/
      # mod_batch.R's mgm calls — kept identical here rather than diverging,
      # so the same variable is never typed differently depending on which
      # tab happens to call mgm().
      vm <- rv$var_manifest

      result <- tryCatch({
        fit <- mgm::mgm(
          data = as.matrix(df), type = unname(types), level = unname(levels),
          moderators = mod_idx, lambdaSel = "CV", pbar = FALSE, verbatim = TRUE
        )
        grid <- moderator_condition_grid(mod_is_continuous, mod_levels)
        wadj_list <- setNames(lapply(grid$value, function(v) {
          cond <- mgm::condition(object = fit, values = setNames(list(v), as.character(mod_idx)))
          # mgm::condition() returns an unnamed adjacency matrix whose rows and
          # columns follow the column order of the data (network variables first,
          # moderator last), so index by position and re-attach the names.
          k <- length(net_vars)
          w <- cond$pairwise$wadj[seq_len(k), seq_len(k), drop = FALSE]
          dimnames(w) <- list(net_vars, net_vars)
          (w + t(w)) / 2
        }), grid$label)
        list(fit = fit, grid = grid, wadj_list = wadj_list, net_vars = net_vars,
             moderator = input$mod_moderator, n = nrow(df))
      }, error = function(e) { fit_error(conditionMessage(e)); NULL })

    output$highlight_nodes_ui <- renderUI({
      res <- fit_result()
      selectizeInput(ns("highlight_nodes"), NULL,
                     choices = if (is.null(res)) character(0) else relabel_nodes(res$net_vars, node_label_map(rv)),
                     selected = isolate(input$highlight_nodes), multiple = TRUE,
                     options = list(placeholder = "None selected"))
    })

    output$mod_edge_table <- renderDT({
      res <- fit_result(); req(res)
      df <- build_moderation_edge_table(res$wadj_list, relabel_nodes(res$net_vars, node_label_map(rv)))
      req(df)
      datatable(df, rownames = FALSE, options = list(pageLength = 10))
    })
}
