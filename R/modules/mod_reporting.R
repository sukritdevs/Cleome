# Module 11 — Reporting & Export
# Methods paragraph, figure exports, APA tables, R script, reproducibility bundle

# ── Methods paragraph — shared, reusable logic ───────────────────────────────
# Extracted as plain (non-reactive) top-level functions, rather than kept
# inline inside reportingServer()'s methods_text_plain reactive, so the exact
# same wording logic can be called both from this module (in-app draft +
# .txt/.zip/HTML report downloads) AND from R/helpers/apa_export.R's Word
# (.docx) export (build_apa_report_docx()), which additionally layers in
# decision-log-sourced detail (see apa_export.R) that this generator does not
# cover on its own (missing-data handling, community-detection algorithm,
# centrality/bridge EI scaling, actual bootstrap B / NCT permutations).

#' The "networks were estimated using ..." sentence, driven by the estimation
#' method actually used (rv$estimation_params). Kept as its own function so
#' apa_export.R can fall back to it when no matching decision-log entry exists.
methods_estimation_sentence <- function(rv) {
  p      <- rv$estimation_params %||% list()
  method <- p$method %||% "EBICglasso"
  gamma  <- p$gamma %||% 0.5

  switch(method,
    ebicglasso = paste0(
      "Networks were estimated using the Extended Bayesian Information Criterion graphical LASSO ",
      "(EBICglasso; Friedman et al., 2008; Foygel & Drton, 2010) with EBIC hyperparameter ",
      "γ = ", gamma, ", the value recommended by Epskamp and Fried (2018) for psychological network ",
      "analysis. EBICglasso applies L₁ regularisation to partial correlations, enforcing sparsity ",
      "by shrinking weak connections to exactly zero, thus retaining only edges that survive ",
      "penalisation when all other variables are controlled for."
    ),
    pcor = paste0(
      "Networks were estimated as unregularized partial correlation networks. Non-significant ",
      "edges were pruned using Holm-corrected p-values (Holm, 1979), controlling the family-wise ",
      "error rate across all tested edges (Williams & Rast, 2020)."
    ),
    ising = paste0(
      "Networks were estimated using the Ising model (van Borkulo et al., 2014) via nodewise ",
      "logistic regression with LASSO regularisation (IsingFit), appropriate for binary ",
      "symptom-present/absent data. The AND rule was applied such that an edge was retained ",
      "only when both nodewise regressions agreed on its presence."
    ),
    mgm = paste0(
      "Networks were estimated using a mixed graphical model (MGM; Haslbeck & Waldorp, 2020) to ",
      "accommodate variables of mixed measurement levels within a unified framework. Nodewise ",
      "regularised regressions of order k = ", p$mgm_k %||% 2, " were combined with the ",
      p$mgm_rule %||% "AND", " rule",
      if (identical(p$mgm_criterion %||% "EBIC", "EBIC"))
        paste0(", with the LASSO penalty selected by EBIC (γ = ", p$mgm_tuning %||% 0.25, ")")
      else ", with the LASSO penalty selected by 10-fold cross-validation",
      ". Edges involving a categorical variable are reported as absolute weights, as their ",
      "sign is not defined in this framework."
    ),
    bggm = paste0(
      "Networks were estimated using a Bayesian Gaussian Graphical Model (Williams et al., 2020) ",
      "implemented in the BGGM package, yielding posterior inclusion probabilities for each edge."
    ),
    "Psychological network analysis was conducted."
  )
}

#' Full plain-text Methods paragraph (used for the .txt download, the HTML
#' report, and as the base paragraph in the Word/.docx export).
#'
#' Brought to parity with apa_export.R's build_apa_methods_paragraphs() per
#' Burger et al. (2023): this in-app draft previously stopped after
#' estimation + bootstrap/stability, silently omitting centrality scaling,
#' community-detection algorithm, bridge measures, and the NCT comparison
#' method even when all four had actually been run — so the text a
#' researcher would actually read/copy from the Methods Paragraph tab was
#' LESS complete than the separate Word (.docx) export, despite both being
#' meant to describe the same session. Each addition below prefers the
#' decision log (what the user actually did/chose) exactly as apa_export.R
#' already does, and is silently omitted (not shown as an empty sentence)
#' when that step hasn't been run yet.
#' Extracted from methods_paragraph_text() so BOTH the plain-text (.txt
#' download) version AND the on-screen HTML draft (output$methods_text_ui
#' below) read the same underlying sentences instead of maintaining two
#' independently hand-written copies. Before this refactor, the on-screen
#' draft silently omitted the missing-data/centrality/community/bridge/NCT
#' sentences entirely (it only ever rendered the estimation-method and
#' bootstrap sentences), so the paragraph a researcher actually read and
#' copied out of the app was measurably less complete than the one they'd
#' get from the ".txt" download or the Word export — exactly the kind of
#' drift this project's "single source of truth" pattern exists to prevent.
#' Returns a named list of plain-text sentence fragments (each already
#' leading with its own space, or NULL if that step hasn't been run yet).
methods_extra_sentences <- function(rv) {
  # Centrality measure scaling (raw / z-standardised / both) — Burger et al.
  # (2023) specifically flag failing to report whether centrality indices
  # were standardised, and recommend reporting raw Expected Influence
  # alongside z-scores rather than z-scores alone.
  cen_entry <- .apa_dlog_latest(rv, "Centrality", "Centrality measure scaling")
  centrality_sent <- if (!is.null(cen_entry)) {
    paste0(" Centrality indices were computed with the following scaling: ", cen_entry$choice, ".")
  } else NULL

  # Community-detection algorithm actually used (Step 7)
  comm_entry <- .apa_dlog_latest(rv, "Community Detection", "Algorithm")
  community_sent <- if (!is.null(comm_entry)) {
    paste0(" Community structure was determined using ", comm_entry$choice, ".")
  } else NULL

  # Bridge centrality measures / EI scaling (Step 8)
  bridge_entry <- .apa_dlog_latest(rv, "Bridge Analysis", "Bridge centrality measure(s)")
  bridge_sent <- if (!is.null(bridge_entry)) {
    paste0(" Bridge centrality was computed using: ", bridge_entry$choice, ".")
  } else NULL

  # Network Comparison Test (Step 10) — Burger et al. recommend a formal
  # difference test rather than visual comparison alone; report it whenever
  # one has actually been run this session.
  nct_entry <- .apa_dlog_latest(rv, "Network Comparison", "Comparison method")
  nct_sent <- if (!is.null(nct_entry)) {
    paste0(" ", nct_entry$choice, ".",
           if (nchar(nct_entry$rationale %||% "") > 0) paste0(" ", nct_entry$rationale) else "")
  } else NULL

  # Missing-data handling — Burger et al. (2023) flag unreported/implicit
  # missing-data handling as a common reporting gap; always state whichever
  # strategy rv$missing_method actually resolves to, not a generic mention.
  miss_sent <- {
    miss_labels <- c(
      pairwise   = "Pairwise deletion was used for missing data (correlations computed from all available pairs).",
      listwise   = "Listwise deletion was used for missing data (cases with any missing value were excluded).",
      mice_pmm   = sprintf("Missing data were handled via multiple imputation using predictive mean matching (m = %s imputed datasets; van Buuren & Groothuis-Oudshoorn, 2011), with results pooled across imputations.",
                            rv$mice_m %||% "?"),
      mice_cart  = sprintf("Missing data were handled via multiple imputation using classification and regression trees (m = %s imputed datasets; Doove et al., 2014), with results pooled across imputations.",
                            rv$mice_m %||% "?")
    )
    miss_labels[[rv$missing_method %||% "pairwise"]] %||%
      "Missing data were handled using the method selected in Import."
  }

  list(
    missing_data = miss_sent,
    centrality   = centrality_sent,
    community    = community_sent,
    bridge       = bridge_sent,
    nct          = nct_sent
  )
}

# methods_paragraph_text() and methods_sections() live in R/helpers/methods_text.R

# build_full_report_html() lives in R/helpers/full_report.R (the PDF export renders the same HTML)

#' Write a minimal, genuinely openable one-page PDF explaining a failure,
#' using only base-R grDevices (always available — no extra package needed,
#' unlike the PDF export feature itself). Used as the fallback content for
#' output$dl_full_report_pdf so a pagedown/Chrome failure still produces a
#' file the downloadHandler can send and the user can open, following the
#' same "still write something to `file`" convention used by the Word and
#' HTML report handlers elsewhere in this file (a downloadHandler that sends
#' no file at all typically shows up to the user as an unexplained "failed -
#' no file" browser error, which is worse than a one-page PDF that just says
#' what went wrong).
.write_pdf_fallback_message <- function(file, msg) {
  grDevices::pdf(file, width = 8.5, height = 11)
  on.exit(grDevices::dev.off(), add = TRUE)
  graphics::plot.new()
  raw_lines <- unlist(strsplit(msg, "\n"))
  wrapped <- unlist(lapply(raw_lines, function(l) {
    if (nchar(l) == 0) "" else strwrap(l, width = 80)
  }))
  n <- max(length(wrapped), 1)
  graphics::text(
    x = 0.02,
    y = seq(0.95, by = -min(0.06, 0.9 / n), length.out = length(wrapped)),
    labels = wrapped, adj = c(0, 1), cex = 0.9
  )
}

# ── Figure bundle (manuscript-style naming) ──────────────────────────────────
# Regenerates every available result as a static, publication-quality PNG,
# numbered sequentially as "Figure 1.png", "Figure 2.png", ... — skipping any
# result that hasn't been computed yet rather than leaving numbering gaps —
# the same convention used when preparing figures for the accompanying
# manuscript. A "figure_list.txt" caption index is written alongside the
# images so figure numbers can be matched back to what each one shows.
# Reuses the SAME plotting functions the live tabs use wherever those are
# module-global (build_centrality_ladder, build_bridge_ladder,
# plot_dag_publication); for Steps whose plot builder is a private closure
# inside that module's Server function (Stability's CI/difference/case-
# dropping plots), this calls bootnet's own underlying plot() generic
# directly on the stored rv$boot_accuracy/rv$boot_stability objects instead
# of duplicating that closure's code here.
#' Builds the app's ordered list of core "manuscript figures". Order here is
#' the single source of truth for figure NUMBERING too — R/helpers/
#' download_naming.R's FIGURE_KEYS/FIGURE_AVAILABLE duplicate this exact
#' gating (network/centrality/edge_accuracy/edge_difference/stability/
#' bridge/predictability/dag) so a figure downloaded straight from its own
#' Step tab and the same figure inside this bundle always get the identical
#' "Figure N". If you add/reorder/remove a spec here, update
#' download_naming.R's FIGURE_KEYS/FIGURE_AVAILABLE to match.
build_report_figure_specs <- function(rv) {
  specs <- list()

  # 1. Network plot — reuses mod_visualization.R's draw_static_network_plot()
  # AND the live display settings mirrored into rv$viz_display_settings
  # (layout, node/edge colours and sizing, thresholding, curvature, etc.) so
  # this figure matches Step 4's "Publication (static)" view exactly, instead
  # of a separately hardcoded qgraph::qgraph() call with fixed defaults that
  # ignored every customization made in Step 4.
  if (!is.null(rv$weight_matrix)) {
    edge_desc <- switch(rv$estimation_params$method %||% "",
      mgm   = "mixed graphical model pairwise weights; sign shown where defined",
      ising = "Ising model edge parameters",
      pcor  = "partial correlations",
      cor   = "zero-order correlations",
      "partial correlations / regularised weights")
    specs[[length(specs) + 1]] <- list(
      key = "network", desc = "Estimated Network",
      caption = sprintf("Estimated network structure (nodes = variables, edges = %s).", edge_desc),
      width = 8, height = 7,
      draw = function() {
        tryCatch(
          draw_static_network_plot(
            wm = rv$weight_matrix, nodes = rv$node_names %||% colnames(rv$weight_matrix),
            community_membership = rv$community_membership,
            community_labels     = rv$community_labels,
            community_colors     = rv$community_colors,
            var_manifest = rv$var_manifest,
            group_defs   = rv$group_defs,
            settings = rv$viz_display_settings %||% list()
          ),
          error = function(e) { plot.new(); text(0.5, 0.5, "Network plot unavailable.", cex = 1) }
        )
      }
    )
  }

  # 2. Centrality plot — reuses mod_centrality.R's build_centrality_ladder()
  # AND the live display settings mod_centrality.R mirrors into
  # rv$centrality_display_settings (measures shown, raw/z/both, sort,
  # colours, sizes) so this figure matches what's actually on screen in
  # Step 6, instead of a separately hardcoded look that only coincidentally
  # resembled it.
  if (!is.null(rv$centrality_df)) {
    specs[[length(specs) + 1]] <- list(
      key = "centrality", desc = "Centrality",
      caption = "Centrality indices for each node, as currently configured in Centrality.",
      width = 7, height = 6,
      draw = function() {
        df <- rv$centrality_df
        ds <- rv$centrality_display_settings %||% list()
        measures <- intersect(ds$measures %||% c("Strength", "ExpectedInfluence"), colnames(df))
        if (length(measures) == 0) measures <- setdiff(colnames(df), "Node")[1]
        node_order <- compute_node_order(
          nodes = df$Node, df_wide = df,
          sort_by = ds$sort_by %||% "none", sort_dir = ds$sort_dir %||% "asc",
          community_membership = rv$community_membership, community_labels = rv$community_labels
        )
        p <- build_centrality_ladder(
          df_wide = df, measures = measures, node_order = node_order,
          mode        = ds$mode        %||% "raw",
          mode_ei     = ds$mode_ei     %||% "both",
          text_size   = ds$text_size   %||% 11,
          point_size  = ds$point_size  %||% 2,
          line_width  = ds$line_width  %||% 0.7,
          line_colour = ds$line_colour %||% "#000000",
          cb_safe     = isTRUE(ds$cb_safe %||% FALSE)
        )
        if (!is.null(p)) print(p)
        else { plot.new(); text(0.5, 0.5, "No plottable centrality data.", cex = 1) }
      }
    )
  }

  if (!is.null(rv$boot_accuracy)) {
    # 3. Edge accuracy bootstrap CIs — reuses mod_stability.R's own
    # draw_ci_plot(), the exact function Tab 1 renders on screen. This used
    # to call bootnet's generic plot(..., plot="interval") instead, which
    # (a) looks nothing like the app's own CI-ladder plot and (b) — like
    # every bootnet plot() call — returns a ggplot rather than drawing
    # itself, so calling it as the sole statement of this draw() function
    # meant the returned object was discarded unprinted: this figure came
    # out blank in every downloaded bundle.
    specs[[length(specs) + 1]] <- list(
      key = "edge_accuracy", desc = "Edge_Accuracy_CI",
      caption = "Bootstrapped 95% confidence intervals for edge weights (non-parametric case bootstrapping).",
      width = 10, height = 11,
      draw = function() {
        tryCatch(
          draw_ci_plot(rv$boot_accuracy, text_size = 11),
          error = function(e) { plot.new(); text(0.5, 0.5, "Edge accuracy plot unavailable.", cex = 1) }
        )
      }
    )

    # 4. Edge difference test — reuses mod_stability.R's
    # draw_bootnet_difference_plot(), which captures bootnet's returned
    # ggplot and prints it (same fix applied to the live Tab 2 render and
    # its own download button, both of which had the identical blank-figure
    # bug for the same reason).
    specs[[length(specs) + 1]] <- list(
      key = "edge_difference", desc = "Edge_Difference_Test",
      caption = "Bootstrapped edge-weight difference test (black = significantly different edge pair; grey = not significantly different).",
      width = 10, height = 9,
      draw = function() {
        result <- tryCatch(
          draw_bootnet_difference_plot(rv$boot_accuracy, text_size = 11),
          error = function(e) NULL
        )
        if (!is.null(result) && inherits(result, "ggplot")) print(result)
        else { plot.new(); text(0.5, 0.5, "Edge difference plot unavailable.", cex = 1) }
      }
    )
  }

  # 5. Centrality stability (case-dropping) — bootnet's native stability plot
  if (!is.null(rv$boot_stability)) {
    specs[[length(specs) + 1]] <- list(
      key = "stability", desc = "Centrality_Stability",
      caption = "Centrality stability under case-dropping subset bootstrapping (CS-coefficients reported in the accompanying table).",
      width = 7, height = 6,
      draw = function() {
        measures <- names(rv$cs_coefficients) %||% c("strength", "expectedInfluence")
        tryCatch({
          p <- plot(rv$boot_stability, statistics = measures)
          print(p)
        }, error = function(e) { plot.new(); text(0.5, 0.5, "Stability plot unavailable.", cex = 1) })
      }
    )
  }

  # 6. Bridge centrality — reuses mod_bridge.R's build_bridge_ladder()
  # (recently promoted to top-level — it used to be nested inside
  # bridgeServer, which meant this call would have failed outright the
  # first time this code path actually ran) AND the live display settings
  # mirrored into rv$bridge_display_settings, for the same "match the
  # screen" reasoning as the Centrality figure above.
  if (!is.null(rv$bridge_result)) {
    specs[[length(specs) + 1]] <- list(
      key = "bridge", desc = "Bridge_Centrality",
      caption = "Bridge centrality indices, as currently configured in Bridge (Jones et al., 2019).",
      width = 7, height = 6,
      draw = function() {
        br <- rv$bridge_result
        ds <- rv$bridge_display_settings %||% list()
        measures <- intersect(
          ds$measures %||% c("bridge.strength", "bridge.expected.influence.1step"),
          names(BRIDGE_SLOTS)
        )
        bs_slot  <- BRIDGE_SLOTS[["bridge.strength"]]
        nodes    <- rv$node_names %||% names(br[[bs_slot]]) %||% paste0("V", seq_along(br[[bs_slot]]))
        p <- build_bridge_ladder(
          br = br, measures = measures, nodes = nodes,
          sort_by     = ds$sort_by    %||% "bridge.expected.influence.1step",
          sort_dir    = ds$sort_dir   %||% "asc",
          mode        = ds$mode       %||% "raw",
          mode_ei     = ds$mode_ei    %||% "both",
          text_size   = ds$text_size  %||% 11,
          point_size  = ds$point_size %||% 2,
          line_width  = ds$line_width %||% 0.7,
          line_colour = ds$line_colour %||% "#000000",
          cb_safe     = isTRUE(ds$cb_safe %||% FALSE),
          community_membership = rv$community_membership,
          community_labels     = rv$community_labels
        )
        if (!is.null(p)) print(p)
        else { plot.new(); text(0.5, 0.5, "No plottable bridge data.", cex = 1) }
      }
    )
  }

  # 7. Predictability (R^2) — reuses mod_predictability.R's
  # build_predictability_ladder(), the same ladder-style plot Step 9 now
  # shows on screen (previously a differently-styled bar chart here).
  if (!is.null(rv$r2_values)) {
    specs[[length(specs) + 1]] <- list(
      key = "predictability", desc = "Predictability_R2",
      caption = "Node predictability (R²) — the proportion of each node's variance explained by its neighbours (Haslbeck & Fried, 2017).",
      width = 7, height = max(5, length(rv$r2_values) * 0.25 + 1.5),
      draw = function() {
        ds <- rv$predictability_display_settings %||% list()
        p <- build_predictability_ladder(
          relabel_named_vector(rv$r2_values, node_label_map(rv)),
          text_size   = ds$text_size  %||% 11,
          point_size  = ds$point_size %||% 2,
          line_width  = ds$line_width %||% 0.7,
          line_colour = ds$line_colour %||% "#3498db",
          sort_by     = ds$sort_by  %||% "value",
          sort_dir    = ds$sort_dir %||% "asc",
          node_order  = { m <- node_label_map(rv); if (is.null(m)) rv$node_names else unname(m) }
        )
        if (!is.null(p)) print(p)
        else { plot.new(); text(0.5, 0.5, "No plottable predictability data.", cex = 1) }
      }
    )
  }

  # 8. DAG — reuses mod_dag.R's plot_dag()/plot_dag_publication() AND the
  # SAME rv$dag_display_settings mirror mod_dag.R's own renderPlot()s read,
  # so a downloaded/reported DAG figure always matches the on-screen one
  # (node size, label size, edge curvature, arrow size, edge-thickness range
  # all previously fell back to hardcoded defaults here regardless of what
  # the user had set with the Step "DAG" sliders).
  #
  # Bootstrap-averaged hill-climbing (the recommended, default fitting mode)
  # is presented on screen as TWO companion figures, not one — arc-importance
  # (BIC) and directional probability — so both are produced here when that
  # mode was used; single-fit mode has only the one plain plot. An earlier
  # version of this function only ever emitted a single "dag" spec, which is
  # why the APA docx and figure bundle previously contained only 1 DAG figure
  # instead of the 2 the bootstrap-mode UI actually shows.
  if (!is.null(rv$dag_adjacency)) {
    ds <- rv$dag_display_settings %||% list()

    if (isTRUE(rv$dag_hc_bootstrap)) {
      edges <- tryCatch(
        build_dag_edge_list(rv$dag_adjacency, rv$dag_node_names,
                             arc_str = rv$dag_arc_strength, boot_strength = rv$dag_boot_strength),
        error = function(e) NULL
      )

      specs[[length(specs) + 1]] <- list(
        key = "dag_bic", desc = "DAG Arc Importance (BIC)",
        caption = "Directed acyclic graph (DAG); arrow thickness = importance of each arc to overall model fit (BIC), via bnlearn::arc.strength() on the bootstrap-averaged network (Ganai et al., 2025).",
        width = 9, height = 8,
        draw = function() {
          tryCatch(
            plot_dag_publication(
              rv$dag_adjacency, node_labels = rv$dag_node_names, layout = rv$dag_layout,
              edge_width        = if (!is.null(edges)) abs(edges$BIC) else NULL,
              edge_width_range  = ds$edge_width_range  %||% c(1, 8),
              vertex_size_scale = ds$vertex_size_scale %||% 1,
              vertex_label_cex  = ds$vertex_label_cex  %||% 0.8,
              edge_curved       = ds$edge_curved       %||% 0.2,
              edge_arrow_size   = ds$edge_arrow_size   %||% 0.6,
              edge_arrow_width  = ds$edge_arrow_width  %||% 1,
              vertex_fill       = ds$node_fill         %||% "white",
              frame_color       = ds$border_color      %||% "black",
              frame_width       = ds$border_width      %||% 1.5,
              highlight_nodes   = ds$highlight_nodes    %||% character(0),
              highlight_color   = ds$highlight_color    %||% "#e74c3c",
              highlight_width   = ds$highlight_width    %||% 4
            ),
            error = function(e) { plot.new(); text(0.5, 0.5, "DAG plot unavailable.", cex = 1) }
          )
        }
      )

      specs[[length(specs) + 1]] <- list(
        key = "dag_direction", desc = "DAG Directional Probability",
        caption = "Directed acyclic graph (DAG); arrow thickness = bootstrap-estimated probability the arc points the way shown, given that it exists (bnlearn::boot.strength(), Ganai et al., 2025).",
        width = 9, height = 8,
        draw = function() {
          tryCatch(
            plot_dag_publication(
              rv$dag_adjacency, node_labels = rv$dag_node_names, layout = rv$dag_layout,
              edge_width        = if (!is.null(edges)) edges[["Directional Probability"]] else NULL,
              edge_width_range  = ds$edge_width_range  %||% c(1, 8),
              vertex_size_scale = ds$vertex_size_scale %||% 1,
              vertex_label_cex  = ds$vertex_label_cex  %||% 0.8,
              edge_curved       = ds$edge_curved       %||% 0.2,
              edge_arrow_size   = ds$edge_arrow_size   %||% 0.6,
              edge_arrow_width  = ds$edge_arrow_width  %||% 1,
              vertex_fill       = ds$node_fill         %||% "white",
              frame_color       = ds$border_color      %||% "black",
              frame_width       = ds$border_width      %||% 1.5,
              highlight_nodes   = ds$highlight_nodes    %||% character(0),
              highlight_color   = ds$highlight_color    %||% "#e74c3c",
              highlight_width   = ds$highlight_width    %||% 4
            ),
            error = function(e) { plot.new(); text(0.5, 0.5, "DAG plot unavailable.", cex = 1) }
          )
        }
      )
    } else {
      specs[[length(specs) + 1]] <- list(
        key = "dag", desc = "DAG",
        caption = "Directed acyclic graph (DAG) of the estimated causal structure (single hill-climbing fit).",
        width = 9, height = 8,
        draw = function() {
          tryCatch(
            plot_dag(
              rv$dag_adjacency, node_labels = rv$dag_node_names, layout = rv$dag_layout,
              vertex_size_scale = ds$vertex_size_scale %||% 1,
              vertex_label_cex  = ds$vertex_label_cex  %||% 0.85,
              edge_curved       = ds$edge_curved       %||% 0.15,
              edge_arrow_size   = ds$edge_arrow_size   %||% 0.6,
              edge_arrow_width  = ds$edge_arrow_width  %||% 1,
              vertex_fill       = ds$node_fill         %||% "#3498db",
              frame_color       = ds$border_color      %||% "#2c3e50",
              frame_width       = ds$border_width      %||% 1.5,
              highlight_nodes   = ds$highlight_nodes    %||% character(0),
              highlight_color   = ds$highlight_color    %||% "#e74c3c",
              highlight_width   = ds$highlight_width    %||% 4
            ),
            error = function(e) { plot.new(); text(0.5, 0.5, "DAG plot unavailable.", cex = 1) }
          )
        }
      )
    }
  }

  specs
}

#' Writes every available figure spec to `dir` as
#' "Figure_<n>_<Description>_<date>.png" (via R/helpers/download_naming.R's
#' fig_filename() — the SAME helper every individual Step tab's own PNG
#' download button now uses, so a figure downloaded standalone and the same
#' figure inside this bundle always share the identical filename/number)
#' plus a "figure_list.txt" caption index. Returns the vector of file paths
#' written (or character(0) if nothing was available yet).
write_report_figures <- function(rv, dir) {
  specs <- build_report_figure_specs(rv)
  if (length(specs) == 0) return(character(0))

  paths    <- character(0)
  captions <- character(0)
  for (i in seq_along(specs)) {
    spec  <- specs[[i]]
    fname <- fig_filename(rv, spec$key, spec$desc %||% spec$key, "png")
    fpath <- file.path(dir, fname)
    ok <- tryCatch({
      grDevices::png(fpath, width = spec$width %||% 7, height = spec$height %||% 6,
                     units = "in", res = 300)
      spec$draw()
      grDevices::dev.off()
      TRUE
    }, error = function(e) {
      if (!is.null(grDevices::dev.list())) grDevices::dev.off()
      FALSE
    })
    if (isTRUE(ok)) {
      paths    <- c(paths, fpath)
      captions <- c(captions, sprintf("Figure %d. %s", i, spec$caption))
    }
  }

  if (length(captions) > 0) {
    caption_path <- file.path(dir, "Figure List.txt")
    writeLines(captions, caption_path)
    paths <- c(paths, caption_path)
  }

  paths
}

reportingUI <- function(id) {
  ns <- NS(id)
  tagList(
    page_header("report"),
    uiOutput(ns("reporting_content"))
  )
}

reportingServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$reporting_content <- renderUI({
      navset_card_tab(

        # ── Methods paragraph ─────────────────────────────────────────────────
        nav_panel(
          "Methods Paragraph",
          icon = bsicons::bs_icon("file-text"),
          uiOutput(ns("methods_text_ui")),
          div(
            class = "mt-2",
            downloadButton(ns("dl_methods_txt"), "Download .txt",
                           class = "btn-sm btn-outline-secondary")
          )
        ),

        # ── R replication script ──────────────────────────────────────────────
        nav_panel(
          "R Replication Script",
          icon = bsicons::bs_icon("code-slash"),
          div(
            class = "alert alert-success",
            icon("check-circle"),
            " Downloading this script lets you reproduce all analyses in R without
             using this platform. Share it with reviewers to verify your results."
          ),
          verbatimTextOutput(ns("r_script_preview")),
          downloadButton(ns("dl_r_script"), "Download R Script (.R)",
                         class = "btn-primary")
        ),

        # ── Export tables ─────────────────────────────────────────────────────
        nav_panel(
          "Export Tables",
          icon = bsicons::bs_icon("table"),
          uiOutput(ns("export_tables_ui"))
        ),

        # ── Full report ───────────────────────────────────────────────────────
        nav_panel(
          "Full Analysis Report",
          icon = bsicons::bs_icon("file-earmark-code"),
          div(
            class = "alert alert-info",
            icon("info-circle"),
            " This report compiles your methods paragraph, all tables, and
             stability results into a single self-contained HTML document
             (viewable in any browser) or a PDF. Both require no extra
             software to open once downloaded — the PDF option does need a
             browser (Chrome, Edge, or Chromium) already installed on ",
            tags$em("this"), " computer to generate it, since that's how the
             PDF gets built; if that's not available, the HTML version
             always works, and can itself be printed to PDF from any
             browser's own Print dialog. For a Word (.docx) document
             formatted with APA-style tables — suitable for pasting into a
             manuscript — use the ",
            tags$b("Download APA-Ready Word Report"), " button below instead."
          ),
          checkboxGroupInput(
            ns("report_sections"),
            "Include in report:",
            choices  = REPORT_SECTION_CHOICES,
            selected = unname(REPORT_SECTION_CHOICES)
          ),
          tags$details(
            class = "mb-3",
            tags$summary(class = "small text-muted", style = "cursor:pointer;",
                         "Customise importance tiers for the Word (.docx) export"),
            div(class = "border rounded p-3 mt-2",
                tags$p(class = "small text-muted",
                       "The Word report sorts results into Main Text / Supplementary Materials / Other, ",
                       "following Burger et al. (2023)'s reporting-standards conventions by default. If bridge ",
                       "centrality, network comparison, or another result is your study's specific research ",
                       "question, reclassify it here — your choice is remembered for this session only."),
                uiOutput(ns("tier_override_ui"))
            )
          ),
          div(
            class = "d-flex gap-2 flex-wrap",
            downloadButton(ns("dl_full_report"), "Generate Full Report (HTML)",
                           class = "btn-outline-primary", icon = icon("file-code")),
            if (requireNamespace("pagedown", quietly = TRUE)) {
              downloadButton(ns("dl_full_report_pdf"), "Generate Full Report (PDF)",
                             class = "btn-outline-primary", icon = icon("file-pdf"))
            } else {
              div(class = "alert alert-warning small mb-0 py-2 px-3",
                  icon("exclamation-triangle"),
                  " PDF export unavailable — the ", tags$code("pagedown"),
                  " package is not installed.")
            },
            if (requireNamespace("officer", quietly = TRUE)) {
              downloadButton(ns("dl_apa_docx"), "Download APA-Ready Word Report (.docx)",
                             class = "btn-primary", icon = icon("file-word"))
            } else {
              div(class = "alert alert-warning small mb-0 py-2 px-3",
                  icon("exclamation-triangle"),
                  " Word export unavailable — the ", tags$code("officer"),
                  " package is not installed.")
            }
          )
        ),

        # ── Download all results as ZIP ───────────────────────────────────────
        nav_panel(
          "Download All (.zip)",
          icon = bsicons::bs_icon("file-zip"),
          div(
            class = "alert alert-info",
            bsicons::bs_icon("info-circle"),
            " Packages every available result file into a single ZIP — useful before sharing or archiving."
          ),
          uiOutput(ns("all_zip_summary")),
          downloadButton(ns("dl_all_zip"), "Download All Results (.zip)",
                         class = "btn-primary mt-2", icon = icon("download"))
        ),

        # ── Reproducibility bundle ────────────────────────────────────────────
        nav_panel(
          "Reproducibility Bundle",
          icon = bsicons::bs_icon("archive"),
          div(
            class = "alert alert-warning",
            icon("exclamation-triangle"),
            tags$b(" Data privacy notice: "),
            "The reproducibility bundle may include your raw data. Ensure you
             have the right to share it before distributing."
          ),
          checkboxGroupInput(
            ns("bundle_contents"),
            "Bundle contents:",
            choices = c(
              "R replication script"      = "rscript",
              "Session/analysis file (.rds)" = "session",
              "Exported figures (PNG, numbered Figure 1/2/3... + caption list)" = "figures",
              "Software version manifest"    = "versions"
            ),
            selected = c("rscript", "session", "figures", "versions")
          ),
          checkboxInput(ns("include_data"), "Include raw data (check privacy first)", FALSE),
          downloadButton(ns("dl_bundle"), "Download Reproducibility Bundle (.zip)",
                         class = "btn-primary", icon = icon("download"))
        )
      )
    })

    # ── Methods paragraph ─────────────────────────────────────────────────────
    # Plain-text version (for download). Logic lives in the top-level
    # methods_paragraph_text()/methods_estimation_sentence() functions above
    # (also reused by R/helpers/apa_export.R's Word export) so it isn't
    # duplicated between this reactive and the .docx builder.
    methods_text_plain <- reactive({
      methods_paragraph_text(rv)
    })

    # On-screen draft: one run-in-headed paragraph per analysis that has been run.
    # Author-year citations are hyperlinked automatically (www/js/tooltips.js).
    output$methods_text_ui <- renderUI({
      secs <- methods_sections(rv)
      if (length(secs) == 0) {
        return(div(class = "alert alert-info",
                   "Nothing to describe yet. Import data and run an analysis, and the Methods draft will be written from what you did."))
      }
      keys <- methods_reference_keys(secs)
      tagList(
        div(
          class = "d-flex justify-content-between align-items-start mb-2",
          tags$b("Draft Methods \u2014 edit before submission"),
          copy_button("pn-methods-prose-text", "methods text", "Copy")
        ),
        div(
          id = "pn-methods-prose-text", class = "methods-prose",
          lapply(secs, function(s) tags$p(tags$b(paste0(s$heading, ".")), " ", s$text))
        ),
        tags$h6(class = "mt-4", "References"),
        tags$ul(class = "small",
                lapply(intersect(keys, names(REFS)), function(k) {
                  r <- REFS[[k]]
                  tags$li(if (is.na(r[2])) r[1] else tags$a(sub(" \u2014 ", ". ", r[1]), href = r[2], target = "_blank", rel = "noopener"))
                })),
        div(class = "alert alert-warning small mt-2", icon("exclamation-triangle"),
            " Machine-generated draft. Verify all package versions, confirm parameter values, and add your own theoretical framing before submission.")
      )
    })

    output$dl_methods_txt <- downloadHandler(
      filename = function() plain_filename("Methods_Paragraph", "txt"),
      content  = function(file) writeLines(methods_text_plain(), file)
    )

    # ── R replication script ──────────────────────────────────────────────────
    r_script <- reactive({
      build_replication_script(rv)
    })

    output$r_script_preview <- renderText({
      r_script()
    })

    output$dl_r_script <- downloadHandler(
      filename = function() plain_filename("Network_Analysis_Replication_Script", "R"),
      content  = function(file) writeLines(r_script(), file)
    )

    # ── Table exports ─────────────────────────────────────────────────────────
    # Tick a report section automatically as soon as its results exist, so the
    # default report contains everything that has been computed.
    auto_tick_section <- function(section) {
      cur <- isolate(input$report_sections)
      if (!(section %in% cur))
        updateCheckboxGroupInput(session, "report_sections", selected = union(cur, section))
    }
    observeEvent(rv$community_membership, if (!is.null(rv$community_membership)) auto_tick_section("communities"),
                 ignoreInit = TRUE)
    observeEvent(rv$bridge_result, if (!is.null(rv$bridge_result)) auto_tick_section("bridge"),
                 ignoreInit = TRUE)
    observeEvent(rv$r2_values, if (!is.null(rv$r2_values)) auto_tick_section("predictability"), ignoreInit = TRUE)
    observeEvent(rv$dag_adjacency, if (!is.null(rv$dag_adjacency)) auto_tick_section("dag"), ignoreInit = TRUE)

    # ── Export tables: one registry (R/helpers/export_tables.R) ──────────────
    output$export_tables_ui <- renderUI({
      groups <- unique(vapply(EXPORT_TABLE_SPECS, `[[`, "", "group"))
      n_ready <- sum(vapply(names(EXPORT_TABLE_SPECS), function(k) export_table_available(rv, k), TRUE))
      tagList(
        tags$p(class = "small text-muted",
               sprintf("%d of %d tables are ready. Every table can be downloaded as CSV, Excel or LaTeX; tables appear as soon as the analysis behind them has been run.",
                       n_ready, length(EXPORT_TABLE_SPECS))),
        lapply(groups, function(g) {
          keys <- names(Filter(function(sp) identical(sp$group, g), EXPORT_TABLE_SPECS))
          card(
            class = "mb-3",
            card_header(tags$b(g)),
            card_body(
              class = "p-0",
              tags$table(
                class = "table table-sm align-middle mb-0",
                tags$tbody(lapply(keys, function(k) {
                  sp <- EXPORT_TABLE_SPECS[[k]]; ok <- export_table_available(rv, k)
                  tags$tr(
                    tags$td(class = "ps-3", tags$b(sp$label), tags$div(class = "small text-muted", sp$description)),
                    tags$td(class = "text-end text-nowrap pe-3",
                            if (ok) tagList(
                              downloadButton(ns(paste0("dl_tbl_", k, "_csv")),  "CSV",   class = "btn-sm btn-outline-secondary me-1"),
                              downloadButton(ns(paste0("dl_tbl_", k, "_xlsx")), "Excel", class = "btn-sm btn-outline-secondary me-1"),
                              downloadButton(ns(paste0("dl_tbl_", k, "_tex")),  "LaTeX", class = "btn-sm btn-outline-secondary")
                            ) else tags$span(class = "small text-muted", sp$needs))
                  )
                }))
              )
            )
          )
        })
      )
    })

    for (k in names(EXPORT_TABLE_SPECS)) local({
      key <- k
      for (fmt in c("csv", "xlsx", "tex")) local({
        f <- fmt
        output[[paste0("dl_tbl_", key, "_", f)]] <- downloadHandler(
          filename = function() export_table_filename(rv, key, f),
          content  = safe_download(function(file) {
            df <- export_table_build(rv, key)
            req(df)
            write_export_table(df, file, f, caption = EXPORT_TABLE_SPECS[[key]]$label)
          }, EXPORT_TABLE_SPECS[[key]]$label)
        )
      })
    })

    # ── Configurable importance tiers (FUTURE_PLANS.md: "Configurable
    # importance tiers") ────────────────────────────────────────────────────
    # One "Tier: [Main text/Supplementary/Other]" dropdown per classified
    # result key, defaulting to RESULT_IMPORTANCE_BURGER2023's own tier for
    # that key ("Default (Burger et al., 2023): Tier N"). Choosing anything
    # other than "Use default" writes a bare tier-number override into
    # rv$importance_tier_overrides[[key]], which result_importance_for()
    # (R/helpers/result_importance.R) then prefers over the built-in default
    # wherever it's consulted (build_apa_report_docx() in apa_export.R).
    output$tier_override_ui <- renderUI({
      keys <- names(RESULT_IMPORTANCE_BURGER2023)
      # NOTE: .apa_desc_to_title() (apa_export.R) is a plain gsub("_", " ", .)
      # with no case conversion - it's designed for already-Title_Cased figure
      # `desc` strings (e.g. "Estimated_Network" -> "Estimated Network"), not
      # the lowercase snake_case RESULT_IMPORTANCE keys used here (e.g.
      # "weight_matrix"), so it is deliberately NOT reused for this label.
      key_to_label <- function(k) {
        words <- strsplit(gsub("_", " ", k), " ")[[1]]
        paste(toupper(substring(words, 1, 1)), substring(words, 2), sep = "", collapse = " ")
      }
      tagList(lapply(keys, function(k) {
        default_tier <- RESULT_IMPORTANCE_BURGER2023[[k]]$tier %||% 3L
        selectInput(
          ns(paste0("tier_override_", k)),
          key_to_label(k),
          choices = setNames(
            c("default", "1", "2", "3"),
            c(sprintf("Use default (Tier %d)", default_tier),
              "Main Text (Tier 1)", "Supplementary Materials (Tier 2)", "Other Results (Tier 3)")
          ),
          selected = "default", width = "100%"
        )
      }))
    })

    observe({
      keys <- names(RESULT_IMPORTANCE_BURGER2023)
      overrides <- list()
      for (k in keys) {
        val <- input[[paste0("tier_override_", k)]]
        if (!is.null(val) && val != "default") overrides[[k]] <- as.integer(val)
      }
      rv$importance_tier_overrides <- overrides
    })

    # ── APA-ready Word (.docx) export (R/helpers/apa_export.R) ───────────────
    output$dl_apa_docx <- downloadHandler(
      filename = function() plain_filename("APA_Network_Analysis_Report", "docx"),
      content  = safe_download(function(file) {
        if (!requireNamespace("officer", quietly = TRUE)) {
          showNotification(
            "The 'officer' package is required to generate the Word report and is not installed.",
            type = "error", duration = NULL
          )
          writeLines("The 'officer' package is required to generate this report but is not installed.", file)
          return(invisible(NULL))
        }
        # build_apa_report_docx() previously had no error handling at all in
        # this handler — any single failure anywhere inside it (a bad table,
        # a missing rv field an internal helper didn't expect, an officer
        # style-name issue on this machine's Word template) meant Shiny
        # aborted the download with no file and often no visible message,
        # which is indistinguishable from "the button does nothing." Wrap
        # the whole build + write step so any failure surfaces as an actual
        # error notification AND a .docx-named file the user can still open
        # (as a plain-text explanation) rather than a silent no-op.
        tryCatch({
          doc <- build_apa_report_docx(rv)
          print(doc, target = file)
        }, error = function(e) {
          msg <- conditionMessage(e)
          showNotification(
            paste("Word report generation failed:", msg),
            type = "error", duration = NULL
          )
          # Still write something to `file` — downloadHandler has already
          # committed to sending a response at this point; an empty/missing
          # file at this path can otherwise manifest as a browser-side
          # "failed - no file" download error with no indication why.
          fallback <- officer::read_docx()
          fallback <- officer::body_add_par(
            fallback,
            paste0("Word report generation failed: ", msg,
                   ". Please report this error message so it can be fixed."),
            style = "Normal"
          )
          print(fallback, target = file)
        })
      }, "APA Word report")
    )

    # ── Full report (HTML — reliable, no LaTeX needed) ───────────────────────
    output$dl_full_report <- downloadHandler(
      filename = function() plain_filename("Network_Analysis_Full_Report", "html"),
      content  = safe_download(function(file) {
       tryCatch({
        sections <- input$report_sections %||% unname(REPORT_SECTION_CHOICES)
        html_parts <- build_full_report_html(rv, sections)
        writeLines(html_parts, file)
       }, error = function(e) {
         # This handler previously had no error handling at all — a single
         # failure anywhere while building html_parts (e.g. the round() on
         # a non-numeric column bug just fixed above) meant the download
         # aborted with no file and no visible explanation. Now any failure
         # surfaces as a notification AND still writes a viewable .html
         # explaining what broke, so a recurrence is diagnosable instead of
         # just "the button does nothing".
         msg <- conditionMessage(e)
         showNotification(paste("HTML report generation failed:", msg),
                           type = "error", duration = NULL)
         writeLines(c(
           "<!DOCTYPE html><html><body>",
           paste0("<p>Report generation failed: ", htmltools::htmlEscape(msg), "</p>"),
           "<p>Please report this error message so it can be fixed.</p>",
           "</body></html>"
         ), file)
       })
      }, "Full report")
    )

    # ── Full report (PDF) ─────────────────────────────────────────────────────
    # Renders the SAME html_parts as output$dl_full_report above (via the
    # shared build_full_report_html()) through pagedown::chrome_print(),
    # which drives a locally installed Chrome/Edge/Chromium via the Chrome
    # DevTools Protocol to print the page to PDF. Deliberately NOT using
    # rmarkdown::render(..., output_format = "pdf_document"), which would
    # need a full LaTeX distribution (TinyTeX or similar) installed — a much
    # heavier and more failure-prone ask for a non-technical user's machine
    # than "already has Chrome or Edge installed," which is true for the
    # overwhelming majority of researchers' computers already. See
    # DEPLOYMENT.md and install_packages.R's comment on `pagedown` for the
    # same reasoning.
    output$dl_full_report_pdf <- downloadHandler(
      filename = function() plain_filename("Network_Analysis_Full_Report", "pdf"),
      content  = safe_download(function(file) {
        sections <- input$report_sections %||% unname(REPORT_SECTION_CHOICES)

        if (!requireNamespace("pagedown", quietly = TRUE)) {
          showNotification(
            "The 'pagedown' package is required for PDF export and is not installed. Run install_packages.R, or use the HTML report instead and print it to PDF from your browser's own Print dialog.",
            type = "error", duration = NULL
          )
          .write_pdf_fallback_message(file,
            "The 'pagedown' package is required to generate a PDF report but is not installed.\n\nRun install_packages.R, then try again — or download the HTML report instead and use your browser's own Print > Save as PDF option, which needs no extra software.")
          return(invisible(NULL))
        }

        tryCatch({
          html_parts <- build_full_report_html(rv, sections)
          tmp_html <- tempfile(fileext = ".html")
          writeLines(html_parts, tmp_html)
          on.exit(unlink(tmp_html), add = TRUE)

          # chrome_print() looks for a local Chrome/Edge/Chromium install
          # automatically (or respects the PAGEDOWN_CHROME env var if set);
          # if it can't find one, it errors, which the outer tryCatch below
          # turns into the same graceful fallback-file behaviour every other
          # export handler in this file uses rather than a silent failure.
          pagedown::chrome_print(input = tmp_html, output = file, timeout = 120)
        }, error = function(e) {
          msg <- conditionMessage(e)
          showNotification(
            paste0("PDF report generation failed (", msg,
                   "). This usually means no compatible browser (Chrome, Edge, or Chromium) was found on this computer. ",
                   "Install one of those free browsers and try again, or download the HTML report instead and use your browser's own Print > Save as PDF option."),
            type = "error", duration = NULL
          )
          .write_pdf_fallback_message(file,
            paste0("PDF report generation failed: ", msg,
                   "\n\nThis usually means no compatible browser (Chrome, Edge, or Chromium) was found on this computer. ",
                   "Install one of those free browsers and try again, or download the HTML report instead and use your browser's own Print > Save as PDF option, which needs no extra software."))
        })
      }, "PDF report")
    )

    # ── All-results ZIP ───────────────────────────────────────────────────────
    output$all_zip_summary <- renderUI({
      n_tbl <- sum(vapply(names(EXPORT_TABLE_SPECS), function(k) export_table_available(rv, k), TRUE))
      n_fig <- length(tryCatch(build_report_figure_specs(rv), error = function(e) list()))
      items <- list(
        list(label = "Full analysis report (HTML)", ok = !is.null(rv$weight_matrix)),
        list(label = "Stability report (HTML)", ok = !is.null(rv$boot_accuracy) || !is.null(rv$boot_stability)),
        list(label = "Methods draft (.txt)", ok = !is.null(rv$estimation_params)),
        list(label = sprintf("%d of %d tables (.csv)", n_tbl, length(EXPORT_TABLE_SPECS)), ok = n_tbl > 0),
        list(label = sprintf("%d figures (.png) with a caption list", n_fig), ok = n_fig > 0),
        list(label = "R replication script (.R)", ok = !is.null(rv$weight_matrix)),
        list(label = "APA Word report (.docx)", ok = !is.null(rv$weight_matrix) && requireNamespace("officer", quietly = TRUE)),
        list(label = "Session information (.txt)", ok = TRUE)
      )
      tagList(
        tags$p(class = "small text-muted mb-2", "The ZIP is organised into folders (Reports, Tables, Figures, Code) and includes everything computed so far:"),
        tags$ul(class = "small mb-0", lapply(items, function(it) tags$li(
          if (it$ok) tags$span(class = "text-success", bsicons::bs_icon("check-circle"), " ", it$label)
          else tags$span(class = "text-muted", bsicons::bs_icon("circle"), " ", it$label, tags$em(" (not available yet)")))))
      )
    })

    output$dl_all_zip <- downloadHandler(
      filename = function() plain_filename("Cleome Results", "zip"),
      content  = safe_download(function(file) {
        root <- file.path(tempdir(), paste0("nat_all_", format(Sys.time(), "%H%M%S")))
        for (d in c("Reports", "Tables", "Figures", "Code")) dir.create(file.path(root, d), recursive = TRUE, showWarnings = FALSE)
        on.exit(unlink(root, recursive = TRUE), add = TRUE)
        listing <- character()
        note <- function(path, what) listing <<- c(listing, sprintf("%-60s %s", path, what))

        # Reports
        if (!is.null(rv$estimation_params)) {
          f <- file.path("Reports", plain_filename("Methods draft", "txt")); writeLines(methods_text_plain(), file.path(root, f)); note(f, "structured Methods draft with references")
        }
        if (!is.null(rv$weight_matrix)) {
          f <- file.path("Reports", plain_filename("Full analysis report", "html"))
          tryCatch({ writeLines(build_full_report_html(rv, unname(REPORT_SECTION_CHOICES)), file.path(root, f)); note(f, "full report with tables and figures") },
                   error = function(e) NULL)
        }
        if (!is.null(rv$boot_accuracy) || !is.null(rv$boot_stability)) {
          f <- file.path("Reports", plain_filename("Stability report", "html"))
          tryCatch({
            writeLines(stability_report_html(rv$estimation_params %||% list(), rv$boot_accuracy, rv$boot_stability, rv$cs_coefficients,
                                             tryCatch(length(rv$boot_stability$boots), error = function(e) NULL)), file.path(root, f), useBytes = TRUE)
            note(f, "publication-ready accuracy and stability report")
          }, error = function(e) NULL)
        }
        if (!is.null(rv$weight_matrix) && requireNamespace("officer", quietly = TRUE)) {
          f <- file.path("Reports", plain_filename("APA report", "docx"))
          tryCatch({ print(build_apa_report_docx(rv), target = file.path(root, f)); note(f, "APA-formatted Word report") }, error = function(e) NULL)
        }
        # Tables
        for (k in names(EXPORT_TABLE_SPECS)) {
          df <- export_table_build(rv, k)
          if (!is.null(df)) { f <- file.path("Tables", export_table_filename(rv, k, "csv")); utils::write.csv(df, file.path(root, f), row.names = FALSE); note(f, EXPORT_TABLE_SPECS[[k]]$label) }
        }
        # Figures
        figs <- tryCatch(write_report_figures(rv, file.path(root, "Figures")), error = function(e) character(0))
        for (fp in figs) note(file.path("Figures", basename(fp)), "figure")
        # Code and environment
        if (!is.null(rv$weight_matrix)) { f <- file.path("Code", plain_filename("Replication script", "R")); writeLines(r_script(), file.path(root, f)); note(f, "reproduces every analysis run") }
        f <- file.path("Code", plain_filename("Session info", "txt")); writeLines(capture.output(sessionInfo()), file.path(root, f)); note(f, "R and package versions")

        writeLines(c("Cleome results", paste("Generated:", format(Sys.time(), "%Y-%m-%d %H:%M")), paste("Dataset:", rv$data_name %||% "(unnamed)"), "", "Contents:", listing),
                   file.path(root, "README.txt"))
        zip::zip(file, files = list.files(root, recursive = TRUE), root = root)
      }, "Download all results")
    )

    output$dl_bundle <- downloadHandler(
      filename = function() plain_filename("Reproducibility_Bundle", "zip"),
      content  = safe_download(function(file) {
        tmp_dir <- tempdir()
        files   <- c()

        if ("rscript" %in% input$bundle_contents) {
          rscript_path <- file.path(tmp_dir, plain_filename("Replication_Script", "R"))
          writeLines(r_script(), rscript_path)
          files <- c(files, rscript_path)
        }
        if ("session" %in% input$bundle_contents) {
          session_path <- file.path(tmp_dir, plain_filename("Analysis_Session", "rds"))
          saveRDS(list(
            weight_matrix      = rv$weight_matrix,
            node_names         = rv$node_names,
            centrality_df      = rv$centrality_df,
            community_membership = rv$community_membership,
            cs_coefficients    = rv$cs_coefficients,
            estimation_params  = rv$estimation_params
          ), session_path)
          files <- c(files, session_path)
        }
        if ("versions" %in% input$bundle_contents) {
          vers_path <- file.path(tmp_dir, plain_filename("Session_Info", "txt"))
          writeLines(capture.output(sessionInfo()), vers_path)
          files <- c(files, vers_path)
        }
        if ("figures" %in% input$bundle_contents) {
          # Written directly into tmp_dir (not a subfolder) since the
          # zip::zip() call below zips basename(files) relative to
          # root = tmp_dir — a subfolder's contents would zip to the wrong
          # relative path and silently fail to appear in the archive.
          fig_files <- write_report_figures(rv, tmp_dir)
          if (length(fig_files) > 0) {
            files <- c(files, fig_files)
          } else {
            showNotification(
              "No results computed yet — nothing to export as figures.",
              type = "warning", duration = 6
            )
          }
        }
        if (isTRUE(input$include_data) && !is.null(rv$data)) {
          data_path <- file.path(tmp_dir, plain_filename("Raw_Data", "csv"))
          write.csv(rv$data, data_path, row.names = FALSE)
          files <- c(files, data_path)
        }

        if (length(files) > 0) {
          zip::zip(file, files = basename(files), root = tmp_dir)
        } else {
          writeLines("No files selected.", file)
        }
      }, "Reproducibility bundle")
    )

  })
}

