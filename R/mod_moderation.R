#' @include mod_batch.R
NULL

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

moderationUI <- function(id) {
  ns <- NS(id)
  tagList(
    page_header("moderation"),
    uiOutput(ns("gate_msg")),
    uiOutput(ns("mod_content"))
  )
}

# ── Server ──────────────────────────────────────────────────────────────────

moderationServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$gate_msg <- renderUI({
      if (is.null(rv$data))
        div(class = "alert alert-info", icon("info-circle"),
            " Import data in Import first.")
    })

    fit_result   <- reactiveVal(NULL)
    fit_error    <- reactiveVal(NULL)
    fit_running  <- reactiveVal(FALSE)

    output$mod_content <- renderUI({
      req(rv$data)
      # Deliberately NOT rv$analysis_data here: that field only exists after
      # Step 3 has been run, and even then it's narrowed to the "included
      # for network analysis" numeric variables (see mod_estimation.R) —
      # which is exactly wrong for moderators. A moderator (e.g. gender,
      # age group) is very often a variable the user intentionally EXCLUDED
      # from the network itself; rv$data_processed (the full imported/
      # cleaned dataset) is the correct source so it's always offered here
      # regardless of what Step 3's include toggles were set to.
      df_all <- rv$data_processed %||% rv$data
      num_cols <- colnames(df_all)[sapply(df_all, is.numeric)]
      req(length(num_cols) >= 3)

      tagList(
        info_panel(
          id = "moderation",
          plain = tagList(
            tags$p(
              "A standard network assumes every connection between two variables is the ",
              "same strength for everyone. A moderated network instead lets a third ",
              "variable — the moderator — change how strong (or even the direction of) ",
              "a connection is. For example, the link between two symptoms might be ",
              "stronger for younger participants and weaker for older ones."
            ),
            tags$p(
              "This tool fits one such model and then shows you the resulting network ",
              "at a few representative values of the moderator (its low, average, and ",
              "high values if continuous, or each of its categories if categorical), ",
              "so you can see which connections actually change."
            )
          ),
          technical = tagList(
            tags$p(
              "Implemented via ", tags$code("mgm::mgm()"), "'s ", tags$code("moderators="),
              " argument (Haslbeck, Borsboom, & Waldorp, 2021; software: Haslbeck & Waldorp, 2020), which is equivalent to including all ",
              "three-way interactions between the specified moderator and every pair of ",
              "the other selected variables. The fitted model is then \"sliced\" at each ",
              "representative moderator value using ", tags$code("mgm::condition()"),
              ", which fixes the moderator to that value and returns the implied pairwise ",
              "network at that value."
            ),
            tags$p(
              "Continuous moderators are conditioned on -1 SD / mean / +1 SD ",
              tags$b("in mgm's own internally rescaled space"), " (mgm centers and scales ",
              "all continuous variables to mean 0, SD 1 before fitting by default), matching ",
              "the exact guidance in mgm::condition()'s own documentation. Categorical/binary ",
              "moderators are instead conditioned on each of their actually observed levels."
            )
          ),
          ref_keys = c("haslbeck_moderated", "haslbeck_mgm", "haslbeck_group_moderation"),
          title = "About moderated networks",
          warning = "A moderation effect here is a statistical interaction, not evidence that the moderator causes the change in connection strength. Interpret with the same caution as any other regularized, cross-sectional estimate — and expect to need a considerably larger sample than for an ordinary pairwise network, since three-way interaction terms are estimated with much less power than two-way ones."
        ),

        card(
          class = "mt-3",
          card_header("Configure"),
          card_body(
            layout_columns(
              col_widths = c(6, 6),
              selectizeInput(ns("mod_vars"), "Network variables:",
                              choices = num_cols, selected = num_cols,
                              multiple = TRUE, options = list(plugins = list("remove_button"))),
              selectizeInput(ns("mod_moderator"), "Moderator variable:",
                              choices = mod_moderator_choices(df_all, rv$var_manifest),
                              selected = colnames(df_all)[1],
                              options = list(placeholder = "Search all imported variables…"))
            ),
            div(class = "text-muted small mb-2",
                "The moderator does not need to be one of the network variables above, or even ",
                "one you included in Estimate's network analysis — every imported variable is offered ",
                "here (grouped below), so a demographic variable excluded from the network itself ",
                "(e.g. gender, age group) can still be used as a moderator."),
            actionButton(ns("run_mod"), "Fit Moderated Network",
                         class = "btn-primary", icon = icon("play"))
          )
        ),

        uiOutput(ns("mod_progress_ui")),
        uiOutput(ns("mod_results_ui"))
      )
    })

    output$mod_progress_ui <- renderUI({
      if (!fit_running()) return(NULL)
      div(class = "alert alert-info d-flex align-items-center gap-2 py-2 mt-2",
          tags$span(class = "spinner-border spinner-border-sm flex-shrink-0"),
          "Fitting moderated network — this can take longer than an ordinary network due to the extra interaction terms.")
    })

    observeEvent(input$run_mod, {
      req(input$mod_vars, input$mod_moderator)
      # Same reasoning as the UI-build block above — must match, or picking
      # an excluded-from-network variable (e.g. gender) as moderator would
      # subscript-error here since it wouldn't exist in rv$analysis_data.
      df_all <- rv$data_processed %||% rv$data

      net_vars <- setdiff(input$mod_vars, input$mod_moderator)
      if (length(net_vars) < 3) {
        showNotification("Select at least 3 network variables (other than the moderator).",
                          type = "error")
        return()
      }
      all_vars <- c(net_vars, input$mod_moderator)
      df <- df_all[, all_vars, drop = FALSE]
      df <- df[complete.cases(df), , drop = FALSE]
      if (nrow(df) < 30) {
        showNotification("Fewer than 30 complete cases available — moderated networks need a reasonably large sample.",
                          type = "error", duration = NULL)
        return()
      }

      # type/level derivation deliberately mirrors the SAME g/b/c convention
      # already used (and already proven working on this project's actual
      # target R installs) by estimate_network_core()'s "mgm" branch
      # (R/helpers/network_estimation_core.R) and mod_predictability.R/
      # mod_batch.R's mgm calls — kept identical here rather than diverging,
      # so the same variable is never typed differently depending on which
      # tab happens to call mgm().
      vm <- rv$var_manifest
      types <- sapply(colnames(df), function(v) {
        t <- if (!is.null(vm)) vm[[v]]$type %||% "continuous" else "continuous"
        switch(t, continuous = "g", ordinal = "g", binary = "b", categorical = "c", "g")
      })
      levels <- sapply(colnames(df), function(v) {
        if (types[v] %in% c("b", "c")) length(unique(na.omit(df[[v]]))) else 1
      })
      mod_idx <- which(colnames(df) == input$mod_moderator)
      mod_is_continuous <- types[input$mod_moderator] == "g"
      mod_levels <- if (!mod_is_continuous) sort(unique(na.omit(df[[input$mod_moderator]]))) else NULL

      fit_running(TRUE); fit_error(NULL)
      shinyjs::disable("run_mod")
      showNotification("Fitting moderated network…", id = "mod_fit_msg", duration = NULL, type = "message")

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

      removeNotification("mod_fit_msg")
      fit_running(FALSE)
      shinyjs::enable("run_mod")

      if (!is.null(result)) {
        fit_result(result)
        record_analysis(rv, "moderation", list(net_vars = result$net_vars, moderator = result$moderator, n = result$n))
        log_decision(
          rv, step = "Moderated Networks", decision = "Moderator variable",
          choice = sprintf("Moderated MGM with '%s' as moderator over %d network variables (N = %d complete cases).",
                            result$moderator, length(result$net_vars), result$n),
          rationale = "Tests whether edge strengths vary as a function of a third variable, beyond what a single pairwise network can show.",
          citation_keys = c("mgm_moderated")
        )
        showNotification("Moderated network fitted.", type = "message")
      } else {
        showNotification(paste("Moderated network error:", fit_error()), type = "error", duration = NULL)
      }
    })

    output$mod_results_ui <- renderUI({
      err <- fit_error()
      if (!is.null(err)) return(div(class = "alert alert-danger mt-2", tags$b("Error: "), err))
      res <- fit_result()
      if (is.null(res)) return(NULL)

      tagList(
        card(class = "mt-3",
          card_header(paste0("Networks conditioned on '", res$moderator, "'")),
          card_body(
            plotOutput(ns("mod_networks_plot"), height = "380px"),
            div(class = "mt-2", figure_download_ui(ns, "dl_mod")),
            tags$details(
              class = "cl-guide-more mt-3",
              tags$summary("Figure style (layout, nodes, edges, labels, canvas)"),
              div(class = "p-3 mt-2", net_controls_ui(ns, "network", base = MOD_BASE_SPEC))
            )
          )
        ),
        card(class = "mt-3",
          card_header("Edges that change most across moderator values"),
          card_body(
            DTOutput(ns("mod_edge_table")),
            div(class = "mt-2", downloadButton(ns("dl_mod_csv"), "CSV", class = "btn-sm btn-outline-secondary"))
          )
        ),
        interpret_note(
          interpret = list(
            tags$p("Each panel is the network implied by the model when the moderator is fixed at one value (\u22121 SD, mean and +1 SD for a continuous moderator, or each category otherwise). If an edge looks the same in every panel, it does not depend on the moderator; edges whose weight (or even sign) changes are moderated. The table ranks edges by how much their weight varies across the panels (Range)."),
            tags$p("Report which edges are moderated, in which direction, and at which moderator values, and treat this as exploratory: moderation terms are interactions estimated with far less power than ordinary edges, so sample size and the number of variables matter (Haslbeck, Borsboom, & Waldorp, 2021). If your question is simply whether two groups differ, the moderation approach of Haslbeck (2022) or the Network Comparison Test on the Compare Groups page may be more direct.")
          ),
          report = "A moderated network model (Haslbeck, Borsboom, & Waldorp, 2021) with age as moderator indicated that the connection between A and B was stronger at +1 SD of age (weight = 0.24) than at \u22121 SD (weight = 0.08). Moderation effects are interaction terms and should not be interpreted causally.",
          ref_keys = c("haslbeck_moderated", "haslbeck_group_moderation")
        )
      )
    })

    mod_spec <- reactive(net_input_spec(input, "network", base = MOD_BASE_SPEC))

    output$highlight_nodes_ui <- renderUI({
      res <- fit_result()
      selectizeInput(ns("highlight_nodes"), NULL,
                     choices = if (is.null(res)) character(0) else relabel_nodes(res$net_vars, node_label_map(rv)),
                     selected = isolate(input$highlight_nodes), multiple = TRUE,
                     options = list(placeholder = "None selected"))
    })
    net_controls_server(input, session, "network", base = MOD_BASE_SPEC)

    observe({ rv$moderation_display_settings <- mod_spec() })
    observeEvent(rv$ui_restore_token, {
      vals <- rv$moderation_display_settings
      req(vals)
      net_update_inputs(session, net_spec(vals, "network", base = MOD_BASE_SPEC))
    }, ignoreInit = TRUE)

    # Every panel shares ONE layout (from the mean absolute weights) and one
    # edge scale, so differences between panels are differences in the model,
    # not in the drawing.
    draw_mod_networks <- function() {
      res <- fit_result(); req(res)
      s <- mod_spec()
      lbl <- relabel_nodes(res$net_vars, node_label_map(rv))
      ref <- max(sapply(res$wadj_list, function(m) max(abs(m))), 1e-6)
      avg <- Reduce(`+`, lapply(res$wadj_list, abs)) / length(res$wadj_list)
      lay <- compute_net_layout(avg, s$layout_algo, s$layout_seed)
      op <- par(mfrow = c(1, length(res$wadj_list))); on.exit(par(op))
      for (nm in names(res$wadj_list)) {
        draw_network_panel(res$wadj_list[[nm]], lbl, s, layout = lay, title = nm, edge_ref = ref)
      }
    }

    output$mod_networks_plot <- renderPlot(draw_mod_networks(), res = 110)

    register_figure_downloads(
      output, "dl_mod", rv,
      filename = function(ext) plain_filename("Moderated_Networks", ext),
      draw   = draw_mod_networks,
      width  = function() { res <- fit_result(); req(res); length(res$wadj_list) * mod_spec()$fig_width },
      height = function() mod_spec()$fig_height,
      bg     = function() { s <- mod_spec(); if (isTRUE(s$bg_transparent)) "transparent" else s$bg_color },
      label  = "Moderated networks figure"
    )

    output$mod_edge_table <- renderDT({
      res <- fit_result(); req(res)
      df <- build_moderation_edge_table(res$wadj_list, relabel_nodes(res$net_vars, node_label_map(rv)))
      req(df)
      datatable(df, rownames = FALSE, options = list(pageLength = 10))
    })

    output$dl_mod_csv <- downloadHandler(
      filename = function() plain_filename("Moderated_Network_Edge_Changes", "csv"),
      content  = function(file) {
        res <- fit_result(); req(res)
        write.csv(build_moderation_edge_table(res$wadj_list, relabel_nodes(res$net_vars, node_label_map(rv))), file, row.names = FALSE)
      }
    )

    # Keep the result table on rv so Report & Export can offer it
    observeEvent(fit_result(), {
      res <- fit_result(); req(res)
      rv$export_moderation <- tryCatch(
        build_moderation_edge_table(res$wadj_list, relabel_nodes(res$net_vars, node_label_map(rv))),
        error = function(e) NULL)
    }, ignoreNULL = TRUE)
  })
}
