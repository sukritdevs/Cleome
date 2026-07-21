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
      "Networks were estimated using a mixed graphical model (Haslbeck & Waldorp, 2020) to ",
      "accommodate variables of mixed measurement levels within a unified framework."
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
methods_paragraph_text <- function(rv) {
  p      <- rv$estimation_params %||% list()
  n      <- p$n %||% "?"
  pvar   <- p$p %||% "?"
  r_ver  <- paste(R.version$major, R.version$minor, sep = ".")
  qg_ver <- tryCatch(as.character(packageVersion("qgraph")), error = function(e) "?")
  bn_ver <- tryCatch(as.character(packageVersion("bootnet")), error = function(e) "?")

  est_sent <- methods_estimation_sentence(rv)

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
      "Missing data were handled using the method selected in Step 1."
  }

  # Bootstrap accuracy / stability — read the ACTUAL resample count from the
  # bootnet object itself (length(boots)) rather than assuming a fixed B, so
  # this sentence never drifts out of sync with what was actually run; per
  # Burger et al. (2023), the exact B used must be reported, not a generic
  # "bootstrapping was performed."
  boot_sent <- if (!is.null(rv$boot_accuracy)) {
    b_acc <- rv$boot_accuracy
    n_boot_acc <- tryCatch(length(b_acc$boots), error = function(e) NA_integer_)
    acc_txt <- sprintf(
      "Edge weight accuracy was assessed using non-parametric case bootstrapping (B = %s; Epskamp et al., 2018).",
      if (!is.na(n_boot_acc)) n_boot_acc else "not recorded"
    )

    cs <- rv$cs_coefficients
    cs_txt <- if (!is.null(cs) && length(cs) > 0) {
      cs_parts <- sprintf("%s (CS = %.2f, %s)", names(cs), unlist(cs),
                           ifelse(unlist(cs) >= 0.50, "excellent stability",
                                  ifelse(unlist(cs) >= 0.25, "adequate stability", "below the 0.25 threshold — rankings not interpreted")))
      sprintf(
        " Centrality stability was evaluated using case-dropping subset bootstrapping (Epskamp et al., 2018). The correlation-stability (CS) coefficient — the maximum proportion of cases that can be dropped while maintaining a Spearman correlation of >= .70 with the full-sample centrality ordering — was: %s.",
        paste(cs_parts, collapse = "; ")
      )
    } else {
      " Centrality stability (CS-coefficients) had not yet been assessed at the time this paragraph was generated; Burger et al. (2023) recommend reporting CS-coefficients for every centrality measure discussed in the Results."
    }

    paste0(acc_txt, cs_txt)
  } else {
    " Edge weight accuracy and centrality stability had not yet been assessed at the time this paragraph was generated — Burger et al. (2023) recommend both be reported alongside any centrality results."
  }

  pkg_sent <- paste0(
    "All analyses were conducted in R (v", r_ver, "; R Core Team, 2024) using the ",
    "qgraph (v", qg_ver, "; Epskamp et al., 2012) and bootnet (v", bn_ver, "; Epskamp et al., 2018) ",
    "packages, implemented via Cleome, a network analysis tool."
  )

  refs <- paste(
    "\nREFERENCES",
    "Epskamp, S., Borsboom, D., & Fried, E. I. (2018). Estimating psychological networks and their accuracy: A tutorial paper. Behavior Research Methods, 50(1), 195-212. https://doi.org/10.3758/s13428-017-0862-1",
    "Epskamp, S., Cramer, A. O. J., Waldorp, L. J., Schmittmann, V. D., & Borsboom, D. (2012). qgraph: Network visualizations of relationships in psychometric data. Journal of Statistical Software, 48(4), 1-18. https://doi.org/10.18637/jss.v048.i04",
    "Epskamp, S., & Fried, E. I. (2018). A tutorial on regularized partial correlation networks. Psychological Methods, 23(4), 617-634. https://doi.org/10.1080/00273171.2018.1454823",
    "Foygel, R., & Drton, M. (2010). Extended Bayesian information criteria for Gaussian graphical models. Advances in Neural Information Processing Systems, 23. https://proceedings.neurips.cc/paper/2010/hash/072b030ba126b2f4b2374f342be9ed44-Abstract.html",
    "Friedman, J., Hastie, T., & Tibshirani, R. (2008). Sparse inverse covariance estimation with the graphical lasso. Biostatistics, 9(3), 432-441. https://doi.org/10.1093/biostatistics/kxm045",
    sep = "\n"
  )

  paste0(
    "Psychological network analysis was employed to examine the structure of associations among ",
    pvar, " variables (N = ", n, "). ", miss_sent, " ", est_sent, " ",
    boot_sent,
    centrality_sent %||% "", community_sent %||% "", bridge_sent %||% "", nct_sent %||% "",
    " ",
    pkg_sent,
    refs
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
    specs[[length(specs) + 1]] <- list(
      key = "network", desc = "Estimated Network",
      caption = "Estimated network structure (nodes = variables, edges = partial correlations / regularised weights).",
      width = 8, height = 7,
      draw = function() {
        tryCatch(
          draw_static_network_plot(
            wm = rv$weight_matrix, nodes = rv$node_names %||% colnames(rv$weight_matrix),
            community_membership = rv$community_membership,
            community_labels     = rv$community_labels,
            community_colors     = rv$community_colors,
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
      caption = "Centrality indices for each node, as currently configured in Step 6.",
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
          mode        = ds$mode        %||% "z",
          mode_ei     = ds$mode_ei     %||% "z",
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
      caption = "Bridge centrality indices, as currently configured in Step 8 (Jones et al., 2019).",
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
          mode        = ds$mode       %||% "z",
          mode_ei     = ds$mode_ei    %||% "z",
          text_size   = ds$text_size  %||% 11,
          point_size  = ds$point_size %||% 2,
          line_width  = ds$line_width %||% 0.7,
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
          rv$r2_values,
          text_size  = ds$text_size  %||% 11,
          point_size = ds$point_size %||% 2,
          line_width = ds$line_width %||% 0.7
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
              edge_arrow_size   = ds$edge_arrow_size   %||% 0.6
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
              edge_arrow_size   = ds$edge_arrow_size   %||% 0.6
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
              edge_arrow_size   = ds$edge_arrow_size   %||% 0.6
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
    h4("Step 11 — Reporting & Export", class = "mb-3"),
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

          h6("Available Tables"),
          layout_columns(
            col_widths = c(6, 6),

            card(
              card_header("Edge Weight Matrix"),
              card_body(
                uiOutput(ns("weight_matrix_preview")),
                div(
                  class = "d-flex gap-2 mt-2 flex-wrap",
                  downloadButton(ns("dl_wm_csv"),   "CSV",   class = "btn-sm btn-outline-secondary"),
                  downloadButton(ns("dl_wm_xlsx"),  "Excel", class = "btn-sm btn-outline-secondary"),
                  downloadButton(ns("dl_wm_latex"), "LaTeX", class = "btn-sm btn-outline-secondary")
                )
              )
            ),

            card(
              card_header("Centrality Indices"),
              card_body(
                uiOutput(ns("centrality_preview")),
                div(
                  class = "d-flex gap-2 mt-2",
                  downloadButton(ns("dl_cen_csv"),   "CSV",   class = "btn-sm btn-outline-secondary"),
                  downloadButton(ns("dl_cen_xlsx"),  "Excel", class = "btn-sm btn-outline-secondary"),
                  downloadButton(ns("dl_cen_latex"), "LaTeX", class = "btn-sm btn-outline-secondary")
                )
              )
            )
          ),

          if (!is.null(rv$bridge_result)) {
            card(
              class = "mt-3",
              card_header("Bridge Centrality"),
              card_body(
                div(class = "small text-muted mb-2", "Bridge centrality indices, ready for export."),
                div(
                  class = "d-flex gap-2 mt-2",
                  downloadButton(ns("dl_bridge_latex"), "LaTeX", class = "btn-sm btn-outline-secondary")
                )
              )
            )
          },

          if (!is.null(rv$boot_accuracy)) {
            card(
              class = "mt-3",
              card_header("Bootstrap CI Table (Edges)"),
              card_body(
                downloadButton(ns("dl_boot_csv"), "Download Bootstrap CIs (.csv)",
                               class = "btn-sm btn-outline-secondary")
              )
            )
          }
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
             (viewable in any browser). It does not require any extra software
             to open. For a Word (.docx) document formatted with APA-style
             tables — suitable for pasting into a manuscript — use the ",
            tags$b("Download APA-Ready Word Report"), " button below instead."
          ),
          checkboxGroupInput(
            ns("report_sections"),
            "Include in report:",
            choices = c(
              "Methods paragraph"         = "methods",
              "Network summary statistics" = "summary",
              "Centrality table"          = "centrality",
              "Bootstrap stability"       = "stability",
              "Community membership"      = "communities",
              "Bridge centrality"         = "bridge"
            ),
            selected = c("methods", "summary", "centrality", "stability")
          ),
          div(
            class = "d-flex gap-2 flex-wrap",
            downloadButton(ns("dl_full_report"), "Generate Full Report (HTML)",
                           class = "btn-outline-primary", icon = icon("file-code")),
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

    # HTML version (for display in app, with hyperlinked citations)
    output$methods_text_ui <- renderUI({
      p      <- rv$estimation_params %||% list()
      method <- p$method %||% "EBICglasso"
      n      <- p$n %||% "?"
      pvar   <- p$p %||% "?"
      gamma  <- p$gamma %||% 0.5
      r_ver  <- paste(R.version$major, R.version$minor, sep = ".")
      qg_ver <- tryCatch(as.character(packageVersion("qgraph")), error = function(e) "?")
      bn_ver <- tryCatch(as.character(packageVersion("bootnet")), error = function(e) "?")

      ref <- function(txt, url) tags$a(txt, href = url, target = "_blank")

      est_html <- switch(method,
        ebicglasso = tagList(
          "Networks were estimated using the Extended Bayesian Information Criterion graphical LASSO (EBICglasso; ",
          ref("Friedman et al., 2008", "https://doi.org/10.1093/biostatistics/kxm045"), "; ",
          ref("Foygel & Drton, 2010", "https://proceedings.neurips.cc/paper/2010/hash/072b030ba126b2f4b2374f342be9ed44-Abstract.html"),
          paste0(") with EBIC hyperparameter γ = ", gamma, ", the value recommended by "),
          ref("Epskamp and Fried (2018)", "https://doi.org/10.1080/00273171.2018.1454823"),
          " for psychological network analysis. EBICglasso applies L₁ regularisation to partial correlations, ",
          "enforcing sparsity by shrinking weak connections to exactly zero, thus retaining only edges that survive ",
          "penalisation when all other variables are controlled for."
        ),
        pcor = tagList(
          "Networks were estimated as unregularized partial correlation networks. Non-significant edges were pruned using Holm-corrected p-values (",
          ref("Holm, 1979", "https://doi.org/10.2307/4615733"), "), controlling the family-wise error rate across all tested edges (",
          ref("Williams & Rast, 2020", "https://doi.org/10.1111/bmsp.12186"), ")."
        ),
        ising = tagList(
          "Networks were estimated using the Ising model (",
          ref("van Borkulo et al., 2014", "https://doi.org/10.1371/journal.pone.0112375"),
          ") via nodewise logistic regression with LASSO regularisation (IsingFit), appropriate for binary symptom-present/absent data. The AND rule was applied such that an edge was retained only when both nodewise regressions agreed on its presence."
        ),
        mgm = tagList(
          "Networks were estimated using a mixed graphical model (",
          ref("Haslbeck & Waldorp, 2020", "https://doi.org/10.3758/s13428-015-0594-5"),
          ") to accommodate variables of mixed measurement levels within a unified framework."
        ),
        bggm = tagList(
          "Networks were estimated using a Bayesian Gaussian Graphical Model (",
          ref("Williams et al., 2020", "https://doi.org/10.1177/2515245920930289"),
          ") implemented in the BGGM package, yielding posterior inclusion probabilities for each edge."
        ),
        tags$span("Psychological network analysis was conducted.")
      )

      boot_html <- if (!is.null(rv$boot_accuracy)) {
        tagList(
          "Edge weight accuracy was assessed via non-parametric case bootstrapping (B = 1,000) and centrality stability via case-dropping subset bootstrapping (",
          ref("Epskamp et al., 2018", "https://doi.org/10.3758/s13428-017-0862-1"),
          "). The case-stability (CS) coefficient was computed to indicate the proportion of data removable while maintaining a Spearman correlation of ≥ 0.70 with the full-sample centrality order."
        )
      } else NULL

      pkg_html <- tagList(
        "All analyses were conducted in R (v", r_ver, "; R Core Team, 2024) using the ",
        ref(paste0("qgraph (v", qg_ver, "; Epskamp et al., 2012)"),
            "https://doi.org/10.18637/jss.v048.i04"),
        " and ",
        ref(paste0("bootnet (v", bn_ver, "; Epskamp et al., 2018)"),
            "https://doi.org/10.3758/s13428-017-0862-1"),
        " packages, implemented via Cleome, a network analysis tool."
      )

      refs_list <- tags$ul(
        tags$li(ref("Epskamp et al. (2018) — bootnet", "https://doi.org/10.3758/s13428-017-0862-1")),
        tags$li(ref("Epskamp et al. (2012) — qgraph", "https://doi.org/10.18637/jss.v048.i04")),
        tags$li(ref("Epskamp & Fried (2018) — EBICglasso tutorial", "https://doi.org/10.1080/00273171.2018.1454823")),
        tags$li(ref("Foygel & Drton (2010) — Extended BIC for GGMs", "https://proceedings.neurips.cc/paper/2010/hash/072b030ba126b2f4b2374f342be9ed44-Abstract.html")),
        tags$li(ref("Friedman et al. (2008) — graphical LASSO", "https://doi.org/10.1093/biostatistics/kxm045"))
      )

      tagList(
        div(
          class = "card border-0 bg-light p-3 mb-2",
          div(
            class = "d-flex justify-content-between align-items-start mb-2",
            tags$b("Draft Methods Paragraph — edit before submission:"),
            copy_button("pn-methods-prose-text", "methods text", "Copy")
          ),
          div(
            id    = "pn-methods-prose-text",
            class = "methods-prose",
            tags$p(
              paste0("Psychological network analysis was employed to examine the structure of associations among ",
                     pvar, " variables (N = ", n, "). "),
              est_html
            ),
            if (!is.null(boot_html)) tags$p(boot_html),
            tags$p(pkg_html)
          )
        ),
        card(
          class = "mt-3",
          card_header(tags$b("References")),
          card_body(refs_list)
        ),
        div(
          class = "alert alert-warning small mt-2",
          icon("exclamation-triangle"),
          " Machine-generated draft. Verify all package versions, confirm parameter values, and add your own theoretical framing before submission."
        )
      )
    })

    output$dl_methods_txt <- downloadHandler(
      filename = function() plain_filename("Methods_Paragraph", "txt"),
      content  = function(file) writeLines(methods_text_plain(), file)
    )

    # ── R replication script ──────────────────────────────────────────────────
    r_script <- reactive({
      p      <- rv$estimation_params %||% list()
      method <- p$method %||% "EBICglasso"
      gamma  <- p$gamma %||% 0.5
      n_boot <- 1000

      # Actual missing-data strategy selected in Step 1 (see mod_import.R),
      # not a hardcoded assumption — determines both the imputation code
      # emitted below and whether estimateNetwork() gets a `missing=` argument.
      missing_method <- rv$missing_method %||% "pairwise"

      # pairwise/listwise are handled inline by estimateNetwork()'s own
      # `missing=` argument; mean/mice/missForest impute a complete dataset
      # *before* estimation (see mod_import.R's apply_missing handler and
      # mod_estimation.R's missing_arg logic), so no `missing=` argument
      # should be emitted for those.
      uses_inline_missing <- missing_method %in% c("pairwise", "listwise")
      missing_arg_value   <- if (missing_method == "listwise") "listwise" else "pairwise"

      imputation_note <- switch(missing_method,
        mean = paste0(
          '# Missing data handled via mean substitution (Step 1) BEFORE network estimation:\n',
          'for (v in names(df)) {\n',
          '  if (is.numeric(df[[v]]) && any(is.na(df[[v]]))) df[[v]][is.na(df[[v]])] <- mean(df[[v]], na.rm = TRUE)\n',
          '}\n\n'
        ),
        mice_pmm = paste0(
          '# Missing data handled via multiple imputation (mice, method = "pmm") BEFORE network estimation.\n',
          '# The network below is estimated on the first completed dataset; m datasets were generated\n',
          '# in the app for sensitivity analysis.\n',
          'imp <- mice::mice(df, m = ', p$mice_m %||% 5, ', method = "pmm", printFlag = FALSE)\n',
          'df  <- mice::complete(imp, 1)\n\n'
        ),
        mice_cart = paste0(
          '# Missing data handled via multiple imputation (mice, method = "cart") BEFORE network estimation.\n',
          '# The network below is estimated on the first completed dataset; m datasets were generated\n',
          '# in the app for sensitivity analysis.\n',
          'imp <- mice::mice(df, m = ', p$mice_m %||% 5, ', method = "cart", printFlag = FALSE)\n',
          'df  <- mice::complete(imp, 1)\n\n'
        ),
        missforest = paste0(
          '# Missing data handled via Random Forest imputation (missForest) BEFORE network estimation.\n',
          'imp <- missForest::missForest(df)\n',
          'df  <- imp$ximp\n\n'
        ),
        ''  # pairwise / listwise -> passed inline via estimateNetwork(missing = ...)
      )

      # Resolve actual variable names and labels
      raw_vars  <- if (!is.null(rv$weight_matrix)) colnames(rv$weight_matrix) else character(0)
      node_lbls <- if (!is.null(rv$node_names) && length(rv$node_names) == length(raw_vars))
        rv$node_names else raw_vars

      # Build var selection block
      if (length(raw_vars) > 0) {
        vars_str  <- paste0('"', raw_vars, '"', collapse = ", ")
        label_comments <- paste(
          mapply(function(v, l) sprintf('  # %s = "%s"', v, l), raw_vars, node_lbls),
          collapse = "\n"
        )
        var_block <- paste0(
          "vars <- c(", vars_str, ")\n",
          "# Variable labels used in analysis:\n",
          label_comments, "\n",
          "df <- data[, vars]\n",
          "colnames(df) <- c(", paste0('"', node_lbls, '"', collapse = ", "), ")  # apply labels\n"
        )
      } else {
        var_block <- '# vars <- c("var1", "var2", ...)  # No network estimated yet\n# df <- data[, vars]\n'
      }

      # Build method-specific estimation chunk
      estimation_chunk <- switch(method,
        ebicglasso = paste0(
          imputation_note,
          'network <- bootnet::estimateNetwork(df,\n',
          '                default   = "EBICglasso",\n',
          '                corMethod = "cor_auto",\n',
          '                tuning    = ', gamma, ',\n',
          '                nlambda   = ', p$nlambda %||% 100,
          if (uses_inline_missing)
            paste0(',\n                missing   = "', missing_arg_value, '")\n')
          else ')\n',
          'qgraph::qgraph(network$graph, layout = "spring", labels = colnames(df))'
        ),
        pcor = paste0(
          imputation_note,
          'network <- bootnet::estimateNetwork(df, default = "pcor", threshold = "sig"',
          if (uses_inline_missing) paste0(', missing = "', missing_arg_value, '"') else '',
          ')\n',
          'qgraph::qgraph(network$graph, layout = "spring", labels = colnames(df))'
        ),
        ising = paste0(
          imputation_note,
          'fit <- IsingFit::IsingFit(as.matrix(df), AND = TRUE, plot = FALSE)\n',
          'qgraph::qgraph(fit$weiadj, layout = "spring", labels = colnames(df))'
        ),
        paste0(
          imputation_note,
          'network <- bootnet::estimateNetwork(df, default = "EBICglasso", tuning = 0.5)\n',
          'qgraph::qgraph(network$graph, layout = "spring", labels = colnames(df))'
        )
      )

      paste0(
        "# Cleome — R Replication Script\n",
        "# Generated: ", Sys.Date(), "\n",
        "# Analysis: ", method, " network | N = ", p$n %||% "?",
        " | p = ", p$p %||% "?", " variables\n\n",
        "# --- 1. Install & load packages ---\n",
        'required_packages <- c("qgraph", "bootnet", "NetworkComparisonTest",\n',
        '                       "IsingFit", "mgm", "EGAnet", "networktools",\n',
        '                       "corrplot", "ggplot2", "igraph")\n',
        "install_if_missing <- function(pkg) if (!requireNamespace(pkg, quietly=TRUE)) install.packages(pkg)\n",
        "invisible(lapply(required_packages, install_if_missing))\n",
        "lapply(required_packages, library, character.only = TRUE)\n\n",
        "# --- 2. Load your data ---\n",
        '# Replace with your actual file path:\n',
        '# data <- rio::import("your_data_file.csv")\n\n',
        "# --- 3. Select variables ---\n",
        var_block, "\n",
        "# --- 4. Estimate network ---\n",
        estimation_chunk, "\n\n",
        "# --- 5. Centrality ---\n",
        'qgraph::centralityPlot(network, include = c("Strength", "ExpectedInfluence"))\n\n',
        "# --- 6. Bootstrap accuracy (edge CIs) ---\n",
        "boot_acc <- bootnet::bootnet(network, nBoots = ", n_boot, ', type = "nonparametric",\n',
        '                             statistics = c("edge", "strength", "expectedInfluence"))\n',
        'plot(boot_acc, labels = TRUE, order = "sample")\n\n',
        "# --- 7. Case-dropping bootstrap (centrality stability) ---\n",
        "boot_stab <- bootnet::bootnet(network, nBoots = ", n_boot, ', type = "case",\n',
        '                              statistics = c("strength", "expectedInfluence"))\n',
        'plot(boot_stab, statistics = c("strength", "expectedInfluence"))\n',
        "bootnet::corStability(boot_stab)\n\n",
        "# --- 8. Community detection ---\n",
        "g     <- igraph::graph_from_adjacency_matrix(abs(network$graph),\n",
        '          mode = "undirected", weighted = TRUE, diag = FALSE)\n',
        "comms  <- igraph::cluster_walktrap(g)\n",
        "groups <- igraph::membership(comms)\n",
        'qgraph::qgraph(network$graph, layout = "spring",\n',
        "               groups = as.factor(groups), labels = colnames(df))\n\n",
        "# --- 9. Session info ---\n",
        "sessionInfo()\n"
      )
    })

    output$r_script_preview <- renderText({
      r_script()
    })

    output$dl_r_script <- downloadHandler(
      filename = function() plain_filename("Network_Analysis_Replication_Script", "R"),
      content  = function(file) writeLines(r_script(), file)
    )

    # ── Table exports ─────────────────────────────────────────────────────────
    output$weight_matrix_preview <- renderUI({
      req(rv$weight_matrix)
      wm <- round(rv$weight_matrix, 3)
      n  <- ncol(wm)
      div(class = "small text-muted",
          paste0(n, " × ", n, " weight matrix ready for export."))
    })

    output$dl_wm_csv <- downloadHandler(
      filename = function() table_filename(rv, "weight_matrix", "Weight_Matrix", "csv"),
      content  = function(file) {
        req(rv$weight_matrix)
        wm <- as.data.frame(round(rv$weight_matrix, 4))
        rownames(wm) <- colnames(wm) <- rv$node_names %||% colnames(wm)
        write.csv(wm, file)
      }
    )
    output$dl_wm_xlsx <- downloadHandler(
      filename = function() table_filename(rv, "weight_matrix", "Weight_Matrix", "xlsx"),
      content  = function(file) {
        req(rv$weight_matrix)
        wm <- as.data.frame(round(rv$weight_matrix, 4))
        rownames(wm) <- colnames(wm) <- rv$node_names %||% colnames(wm)
        openxlsx::write.xlsx(cbind(Node = rownames(wm), wm), file)
      }
    )
    output$dl_wm_latex <- downloadHandler(
      filename = function() table_filename(rv, "weight_matrix", "Weight_Matrix", "tex"),
      content  = function(file) {
        req(rv$weight_matrix)
        wm <- as.data.frame(round(rv$weight_matrix, 3))
        rownames(wm) <- colnames(wm) <- rv$node_names %||% colnames(wm)
        tbl <- knitr::kable(cbind(Node = rownames(wm), wm), format = "latex", booktabs = TRUE,
                             row.names = FALSE)
        writeLines(as.character(tbl), file)
      }
    )

    output$centrality_preview <- renderUI({
      req(rv$centrality_df)
      div(class = "small text-muted",
          paste0(nrow(rv$centrality_df), " nodes × ",
                 ncol(rv$centrality_df) - 1, " centrality measures ready."))
    })

    output$dl_cen_csv <- downloadHandler(
      filename = function() table_filename(rv, "centrality", "Centrality", "csv"),
      content  = function(file) {
        req(rv$centrality_df)
        write.csv(round(rv$centrality_df, 4), file, row.names = FALSE)
      }
    )
    output$dl_cen_xlsx <- downloadHandler(
      filename = function() table_filename(rv, "centrality", "Centrality", "xlsx"),
      content  = function(file) {
        req(rv$centrality_df)
        openxlsx::write.xlsx(round(rv$centrality_df, 4), file)
      }
    )
    output$dl_cen_latex <- downloadHandler(
      filename = function() table_filename(rv, "centrality", "Centrality", "tex"),
      content  = function(file) {
        req(rv$centrality_df)
        tbl <- knitr::kable(round(rv$centrality_df, 3), format = "latex", booktabs = TRUE)
        writeLines(as.character(tbl), file)
      }
    )
    output$dl_boot_csv <- downloadHandler(
      filename = function() table_filename(rv, "edge_accuracy", "Edge_Accuracy_CI", "csv"),
      content  = function(file) {
        req(rv$boot_accuracy)
        write.csv(summary(rv$boot_accuracy), file, row.names = FALSE)
      }
    )
    output$dl_bridge_latex <- downloadHandler(
      filename = function() table_filename(rv, "bridge", "Bridge_Centrality", "tex"),
      content  = function(file) {
        req(rv$bridge_result)
        br_df <- build_bridge_apa_df(rv$bridge_result, rv$node_names)
        req(br_df)
        tbl <- knitr::kable(br_df, format = "latex", booktabs = TRUE, row.names = FALSE)
        writeLines(as.character(tbl), file)
      }
    )

    # ── APA-ready Word (.docx) export (R/helpers/apa_export.R) ───────────────
    output$dl_apa_docx <- downloadHandler(
      filename = function() plain_filename("APA_Network_Analysis_Report", "docx"),
      content  = function(file) {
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
      }
    )

    # ── Full report (HTML — reliable, no LaTeX needed) ───────────────────────
    output$dl_full_report <- downloadHandler(
      filename = function() plain_filename("Network_Analysis_Full_Report", "html"),
      content  = function(file) {
       tryCatch({
        sections <- input$report_sections %||% c("methods", "summary", "centrality")
        p <- rv$estimation_params %||% list()

        # Build HTML report without LaTeX dependencies
        html_parts <- c(
          '<!DOCTYPE html><html><head>',
          '<meta charset="UTF-8">',
          '<title>Cleome — Analysis Report</title>',
          '<style>body{font-family:Arial,sans-serif;max-width:900px;margin:40px auto;padding:0 20px;line-height:1.6;}',
          'h1{color:#2c3e50;border-bottom:2px solid #3498db;padding-bottom:8px;}',
          'h2{color:#34495e;margin-top:2em;}',
          'table{border-collapse:collapse;width:100%;}',
          'th,td{border:1px solid #ddd;padding:8px;text-align:left;}',
          'th{background:#f2f2f2;}tr:nth-child(even){background:#f9f9f9;}',
          '.footer{color:#999;font-size:0.85em;margin-top:3em;border-top:1px solid #eee;padding-top:1em;}',
          '</style></head><body>',
          '<h1>Cleome — Analysis Report</h1>',
          paste0('<p><strong>Date:</strong> ', Sys.Date(), '</p>')
        )

        if ("methods" %in% sections) {
          html_parts <- c(html_parts,
            '<h2>Methods</h2>',
            paste0('<p>', gsub("\n", " ", methods_text_plain()), '</p>'))
        }
        if ("summary" %in% sections) {
          n_edges <- if (!is.null(rv$weight_matrix))
            sum(rv$weight_matrix[upper.tri(rv$weight_matrix)] != 0, na.rm = TRUE) else "?"
          html_parts <- c(html_parts,
            '<h2>Network Summary</h2><ul>',
            paste0('<li>Estimation method: ', p$method %||% "Unknown", '</li>'),
            paste0('<li>N = ', p$n %||% "?", ', p = ', p$p %||% "?", '</li>'),
            paste0('<li>Non-zero edges: ', n_edges, '</li>'),
            '</ul>')
        }
        if ("centrality" %in% sections && !is.null(rv$centrality_df)) {
          # round() cannot be called directly on a data.frame that contains
          # a non-numeric column — rv$centrality_df's "Node" column is
          # character, so `round(rv$centrality_df, 3)` threw immediately
          # ("non-numeric argument to mathematical function"), aborting this
          # entire downloadHandler with no file written and no visible
          # error (before the tryCatch added below). Round only the numeric
          # columns, same pattern already used correctly in apa_export.R's
          # build_apa_report_docx().
          df_r <- rv$centrality_df
          num_cols <- vapply(df_r, is.numeric, logical(1))
          df_r[num_cols] <- lapply(df_r[num_cols], round, digits = 3)
          thead <- paste0('<th>', colnames(df_r), '</th>', collapse = "")
          tbody <- paste(apply(df_r, 1, function(row)
            paste0('<tr><td>', paste(row, collapse = '</td><td>'), '</td></tr>')), collapse = "")
          html_parts <- c(html_parts,
            '<h2>Centrality Indices</h2>',
            paste0('<table><thead><tr>', thead, '</tr></thead><tbody>', tbody, '</tbody></table>'))
        }
        if ("stability" %in% sections && !is.null(rv$cs_coefficients)) {
          cs_rows <- paste(sapply(names(rv$cs_coefficients), function(m)
            paste0('<li>', m, ': CS = ', round(rv$cs_coefficients[[m]], 3), '</li>')),
            collapse = "")
          html_parts <- c(html_parts,
            '<h2>Centrality Stability (CS-Coefficients)</h2>',
            paste0('<ul>', cs_rows, '</ul>'),
            '<p><em>CS ≥ 0.50: Excellent | CS 0.25–0.50: Adequate | CS < 0.25: Do not interpret</em></p>')
        }
        if ("communities" %in% sections && !is.null(rv$community_membership)) {
          nodes <- rv$node_names %||% paste0("V", seq_along(rv$community_membership))
          comms <- rv$community_labels[rv$community_membership]
          tbody <- paste(mapply(function(v, c)
            paste0('<tr><td>', v, '</td><td>', c, '</td></tr>'), nodes, comms),
            collapse = "")
          html_parts <- c(html_parts,
            '<h2>Community Membership</h2>',
            paste0('<table><thead><tr><th>Variable</th><th>Community</th></tr></thead><tbody>',
                   tbody, '</tbody></table>'))
        }

        # Software versions
        v <- function(pkg) tryCatch(as.character(packageVersion(pkg)), error = function(e) "?")
        html_parts <- c(html_parts,
          '<h2>Software Versions</h2><ul>',
          paste0('<li>R: ', paste(R.version$major, R.version$minor, sep = "."), '</li>'),
          paste0('<li>qgraph: ', v("qgraph"), '</li>'),
          paste0('<li>bootnet: ', v("bootnet"), '</li>'),
          paste0('<li>EGAnet: ', v("EGAnet"), '</li>'),
          '</ul>',
          '<div class="footer">Generated by Cleome</div>',
          '</body></html>')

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
      }
    )

    # ── Reproducibility bundle ────────────────────────────────────────────────
    # ── All-results ZIP summary ───────────────────────────────────────────────
    output$all_zip_summary <- renderUI({
      items <- list(
        list(label = "Methods paragraph (.txt)",   available = !is.null(rv$estimation_params)),
        list(label = "R replication script (.R)",  available = !is.null(rv$weight_matrix)),
        list(label = "Edge weight matrix (.csv)",  available = !is.null(rv$weight_matrix)),
        list(label = "Centrality indices (.csv)",  available = !is.null(rv$centrality_df)),
        list(label = "Community membership (.csv)", available = !is.null(rv$community_membership)),
        list(label = "Bridge centrality (.csv)",   available = !is.null(rv$bridge_result)),
        list(label = "Predictability R² (.csv)",   available = !is.null(rv$r2_values)),
        list(label = "Session info (.txt)",        available = TRUE)
      )
      n_ready <- sum(sapply(items, `[[`, "available"))
      tagList(
        tags$p(class = "small text-muted mb-2",
               paste0(n_ready, " of ", length(items), " result files ready:")),
        tags$ul(class = "small mb-0",
                lapply(items, function(it)
                  tags$li(
                    if (it$available)
                      tags$span(class = "text-success", bsicons::bs_icon("check-circle"), " ", it$label)
                    else
                      tags$span(class = "text-muted",   bsicons::bs_icon("circle"), " ", it$label,
                                tags$em(" (not yet computed)"))
                  )
                ))
      )
    })

    output$dl_all_zip <- downloadHandler(
      filename = function() plain_filename("Cleome Results", "zip"),
      content  = function(file) {
        tmp_dir <- file.path(tempdir(), paste0("nat_all_", format(Sys.time(), "%H%M%S")))
        dir.create(tmp_dir, showWarnings = FALSE)
        files <- c()

        # Methods text
        if (!is.null(rv$estimation_params)) {
          p_file <- file.path(tmp_dir, plain_filename("Methods_Paragraph", "txt"))
          writeLines(methods_text_plain(), p_file)
          files <- c(files, p_file)
        }
        # R script
        if (!is.null(rv$weight_matrix)) {
          r_file <- file.path(tmp_dir, plain_filename("Replication_Script", "R"))
          writeLines(r_script(), r_file)
          files <- c(files, r_file)
        }
        # Weight matrix
        if (!is.null(rv$weight_matrix)) {
          wm <- as.data.frame(round(rv$weight_matrix, 4))
          rownames(wm) <- colnames(wm) <- rv$node_names %||% colnames(wm)
          wm_file <- file.path(tmp_dir, table_filename(rv, "weight_matrix", "Weight_Matrix", "csv"))
          write.csv(wm, wm_file)
          files <- c(files, wm_file)
        }
        # Centrality
        if (!is.null(rv$centrality_df)) {
          cen_file <- file.path(tmp_dir, table_filename(rv, "centrality", "Centrality", "csv"))
          write.csv(round(rv$centrality_df, 4), cen_file, row.names = FALSE)
          files <- c(files, cen_file)
        }
        # Communities
        if (!is.null(rv$community_membership)) {
          m     <- rv$community_membership
          nodes <- rv$node_names %||% paste0("V", seq_along(m))
          comm_file <- file.path(tmp_dir, table_filename(rv, "communities", "Community_Membership", "csv"))
          write.csv(data.frame(Variable = nodes, Community = rv$community_labels[m]),
                    comm_file, row.names = FALSE)
          files <- c(files, comm_file)
        }
        # Bridge
        if (!is.null(rv$bridge_result)) {
          br   <- rv$bridge_result
          nodes <- rv$node_names %||% names(br[[1]])
          br_df <- data.frame(Node = nodes,
                              Bridge_Strength = br[["Bridge Strength"]] %||% NA,
                              Bridge_EI_1step = br[["Bridge Expected Influence (1-step)"]] %||% NA)
          br_file <- file.path(tmp_dir, table_filename(rv, "bridge", "Bridge_Centrality", "csv"))
          write.csv(round(br_df, 4), br_file, row.names = FALSE)
          files <- c(files, br_file)
        }
        # Predictability R²
        if (!is.null(rv$r2_values)) {
          r2 <- rv$r2_values
          r2_file <- file.path(tmp_dir, table_filename(rv, "predictability", "Predictability_R2", "csv"))
          write.csv(data.frame(Node = names(r2), R2 = round(r2, 4)), r2_file, row.names = FALSE)
          files <- c(files, r2_file)
        }
        # Session info
        si_file <- file.path(tmp_dir, plain_filename("Session_Info", "txt"))
        writeLines(capture.output(sessionInfo()), si_file)
        files <- c(files, si_file)

        zip::zip(file, files = basename(files), root = tmp_dir)
        unlink(tmp_dir, recursive = TRUE)
      }
    )

    output$dl_bundle <- downloadHandler(
      filename = function() plain_filename("Reproducibility_Bundle", "zip"),
      content  = function(file) {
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
      }
    )

  })
}

