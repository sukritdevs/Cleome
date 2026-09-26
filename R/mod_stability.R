
# Module 6 — Stability and Accuracy Assessment
# Edge bootstrap (accuracy), difference testing, case-dropping (stability), CS-coefficients

# ── Shared helpers (top-level — reused by the live tabs AND
# mod_reporting.R's figure bundle, so bundle exports are pixel-consistent
# with what's shown on screen instead of a separately-hardcoded look) ──────

# Find CI column names robustly across bootnet versions.
ci_cols <- function(summ) {
  lo <- intersect(c("CI.lower", "CIlower", "q2.5%",  "quantile0.025"), colnames(summ))[1]
  hi <- intersect(c("CI.upper", "CIupper", "q97.5%", "quantile0.975"), colnames(summ))[1]
  list(lo = lo, hi = hi)
}

#' Edge-accuracy CI ladder plot (Tab 1). Promoted to top-level (was
#' previously a closure nested inside stabilityServer) so it can also be
#' called from mod_reporting.R's figure bundle — without this, the bundle
#' had to re-implement its own simplified version using bootnet's generic
#' plot(), which looked nothing like what Tab 1 actually shows on screen.
draw_ci_plot <- function(b, show_only_nonzero = TRUE, text_size = 10,
                          show_point = TRUE, show_bar = TRUE, show_ci = TRUE) {
  summ <- tryCatch(summary(b), error = function(e) NULL)
  if (is.null(summ)) {
    plot.new(); text(0.5, 0.5, "Bootstrap summary unavailable.", cex = 0.9); return(invisible())
  }
  cc       <- ci_cols(summ)
  type_col <- intersect(c("type", "Type"), colnames(summ))[1]
  if (!is.na(type_col))
    summ <- summ[!is.na(summ[[type_col]]) & summ[[type_col]] == "edge", ]
  if (nrow(summ) == 0) {
    plot.new(); text(0.5, 0.5, "No edge data in bootstrap result.", cex = 1); return(invisible())
  }
  if (isTRUE(show_only_nonzero) && "mean" %in% colnames(summ))
    summ <- summ[!is.na(summ$mean) & abs(summ$mean) > 1e-6, ]
  if ("mean" %in% colnames(summ)) summ <- summ[order(summ$mean), ]

  id_col <- intersect(c("id", "node1"), colnames(summ))[1]
  if (!is.na(id_col)) {
    summ$edge_label <- if ("node2" %in% colnames(summ))
      paste(summ[[id_col]], "—", summ$node2)
    else summ[[id_col]]
  } else {
    summ$edge_label <- seq_len(nrow(summ))
  }
  summ$edge_label <- factor(summ$edge_label, levels = unique(summ$edge_label))

  # text_size is taken exactly as passed in — always honoring the user's
  # slider. An earlier version of this function silently clamped text_size
  # down for dense networks (many edges), which is what made the "Plot text
  # size" slider appear to stop responding once a network had more than ~25
  # edges (moving the slider did nothing because the clamp always won). The
  # density-aware default is now applied ONCE, as the slider's starting
  # value when new bootstrap results load (see the observeEvent(boot_accuracy()
  # ...) block in stabilityServer), so dense networks still get a sane
  # starting size, but the user's own choice afterwards is never overridden.
  n_edges       <- nrow(summ)
  eff_text_size <- text_size

  p <- ggplot(summ, aes(x = .data[["mean"]], y = edge_label))

  if (isTRUE(show_bar))
    p <- p + geom_col(fill = "#bdc3c7", alpha = 0.7, width = 0.5)

  p <- p +
    geom_vline(xintercept = 0, linetype = "dashed", color = "grey30") +
    labs(x = "Mean bootstrapped edge weight", y = NULL,
         title = paste0("Edge accuracy — 95% CI (B = ", length(b$boots), ")")) +
    scale_x_continuous(expand = expansion(mult = 0.1)) +
    theme_minimal(base_size = eff_text_size) +
    theme(
      axis.text.y = element_text(size = max(5, eff_text_size - 2), margin = margin(r = 6)),
      axis.title.x = element_text(size = eff_text_size, margin = margin(t = 10)),
      plot.title  = element_text(size = eff_text_size, face = "bold"),
      # Generous margins on all sides — the previous default (ggplot's
      # tiny 5.5pt margin) left long edge labels (e.g. "GAD1 — GAD3")
      # crowded against the left edge of the plotOutput container and
      # the x-axis title crowded against the bottom, which is why both
      # were reported as illegible/cut off. plot.margin doesn't reserve
      # space FOR axis text (ggplot's layout already auto-sizes that),
      # but it does add breathing room around the whole panel so labels
      # at the very edges of the device aren't flush against the border.
      plot.margin = margin(t = 12, r = 20, b = 12, l = 12)
    )

  if (!is.na(cc$lo) && !is.na(cc$hi)) {
    if (isTRUE(show_ci))
      p <- p + geom_errorbar(
        aes(xmin = .data[[cc$lo]], xmax = .data[[cc$hi]]),
        orientation = "y", width = 0.3, color = "#1D2530", linewidth = 0.5
      )
    if (isTRUE(show_point))
      p <- p +
        geom_point(aes(color = .data[[cc$lo]] > 0 | .data[[cc$hi]] < 0), size = 1.5) +
        scale_color_manual(values = c("TRUE" = "#27ae60", "FALSE" = "#95a5a6"), guide = "none")
  }
  print(p)
}

#' Shared bootnet "difference" plot wrapper (top-level — reused by the live
#' Tab 2 render AND mod_reporting.R's figure bundle). bootnet's
#' plot(b, plot="difference", ...) builds and returns a ggplot object rather
#' than drawing to the active device itself — callers MUST capture the
#' return value and print() it (see the live call site's comment for the
#' full story on why that matters). This wrapper additionally enlarges the
#' axis text and left margin, since the left-hand edge labels were reported
#' illegible at bootnet's own default sizing.
draw_bootnet_difference_plot <- function(b, text_size = 11) {
  p <- plot(b, plot = "difference", onlyNonZero = TRUE, order = "sample")
  if (inherits(p, "ggplot")) {
    p <- p + theme(
      axis.text.y = element_text(size = text_size),
      axis.text.x = element_text(size = text_size, angle = 45, hjust = 1),
      plot.margin = margin(t = 10, r = 10, b = 10, l = max(60, text_size * 6))
    )
  }
  p
}

# ── Server ────────────────────────────────────────────────────────────────────

stabilityServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$no_network_msg <- renderUI({
      if (is.null(rv$network_object))
        div(class = "alert alert-info", icon("info-circle"),
            " Estimate a network in Estimate first.")
    })

    output$stability_content <- renderUI({
      # NOTE: this renders the static 4-tab structure once per NEW network
      # estimation — its only reactive dependency is rv$network_object.
      # The "stale results" check used to be computed inline here, which
      # made this renderUI (and every plotOutput/uiOutput nested inside it,
      # across all 4 tabs) also depend on rv$boot_accuracy and
      # rv$stability_est_id. Both of those are written at the exact moment
      # a bootstrap finishes — the same moment that bootstrap's own
      # renderPlot() is invalidated — so the whole tab structure (including
      # the just-populated plot's DOM container) was torn down and rebuilt
      # in the same reactive flush that pushed the plot image to the
      # client. The image arrived for a binding that had just been
      # destroyed/recreated, leaving the Edge Difference and Case-Dropping
      # plots permanently blank. The staleness check now lives in its own
      # independent uiOutput (stale_banner, below) so this structural
      # renderUI stays stable across bootstrap runs.
      req(rv$network_object)

      # MGM bootstraps re-fit a nodewise regularised regression for every
      # variable on every resample — far slower than a single glasso — so
      # start MGM users at a lower default B and tell them why.
      is_mgm      <- isTRUE((rv$network_method %||% "") == "mgm")
      boot_default <- if (is_mgm) 200 else 1000
      boot_max     <- if (is_mgm) 1000 else 2000
      mgm_speed_note <- if (is_mgm) div(
        class = "small text-warning mt-1",
        bsicons::bs_icon("hourglass-split"),
        " MGM bootstraps re-fit a regularised regression per node per resample and are substantially slower than GGM methods — start with fewer samples and increase once you know the runtime."
      ) else NULL

      tagList(
        uiOutput(ns("stale_banner")),
        navset_card_tab(

        # ── Tab 4: Summary dashboard ─────────────────────────────────────────
        nav_panel(
          "Stability Dashboard",
          icon = bsicons::bs_icon("speedometer2"),
          uiOutput(ns("summary_dashboard")),
          downloadButton(ns("dl_stability_report"), "Download publication-ready report (HTML)",
                         class = "btn-primary mt-3")
        )
      )  # end navset_card_tab
      )  # end tagList
    })

    # Independent from stability_content on purpose (see note above) — this
    # can freely re-render whenever a bootstrap finishes without tearing
    # down the plot containers built by stability_content.
    output$stale_banner <- renderUI({
      stale <- !is.null(rv$boot_accuracy) &&
               !is.null(rv$stability_est_id) &&
               rv$stability_est_id != (rv$estimation_id %||% 0L)
      if (stale) stale_banner("Stability results") else NULL
    })

    # ── Core count control ────────────────────────────────────────────────────
    observeEvent(input$n_cores_ui, {
      nc <- max(1L, min(as.integer(input$n_cores_ui %||% 1L),
                        parallel::detectCores(logical = TRUE)))
      rv$n_cores <- nc
    }, ignoreInit = TRUE)

    output$cores_display <- renderUI({
      nc <- rv$n_cores %||% 1L
      div(class = "small text-muted mt-1",
          bsicons::bs_icon("cpu"), sprintf(" %d cores active", nc))
    })

    # ── Time estimates ────────────────────────────────────────────────────────
    est_time <- function(n_boots, type = "edge") {
      secs_per_boot <- if (type == "edge") 0.35 else 0.30
      nc      <- isolate(rv$n_cores %||% 1L)
      est_sec <- round(n_boots * secs_per_boot / nc)
      if (est_sec < 60) paste0("~", est_sec, " sec")
      else if (est_sec < 3600) paste0("~", round(est_sec / 60, 1), " min")
      else paste0("~", round(est_sec / 3600, 1), " hr")
    }

    output$time_est_acc <- renderUI({
      n <- nrow(rv$analysis_data %||% rv$data %||% data.frame())
      if (n == 0) return(NULL)
      div(class = "small text-muted mt-1",
          bsicons::bs_icon("clock"), " Est. time: ",
          est_time(input$n_boots_acc %||% 1000, "edge"),
          " (B = ", input$n_boots_acc %||% 1000, ", ", rv$n_cores %||% 1L, " cores)")
    })

    output$time_est_stab <- renderUI({
      n <- nrow(rv$analysis_data %||% rv$data %||% data.frame())
      if (n == 0) return(NULL)
      div(class = "small text-muted mt-1",
          bsicons::bs_icon("clock"), " Est. time: ",
          est_time(input$n_boots_stab %||% 1000, "case"),
          " (B = ", input$n_boots_stab %||% 1000, ", ", rv$n_cores %||% 1L, " cores)")
    })

    output$acc_progress_ui <- renderUI({
      acc_timer()
      if (!acc_running()) return(NULL)
      t_start <- acc_start_time()
      if (is.null(t_start)) return(NULL)
      elapsed <- round(as.numeric(difftime(Sys.time(), t_start, units = "secs")))
      div(
        class = "alert alert-info d-flex align-items-center gap-2 py-2 mt-2",
        tags$span(class = "spinner-border spinner-border-sm flex-shrink-0"),
        div(
          tags$b("Edge bootstrap running"),
          tags$span(class = "ms-2 text-muted small",
                    sprintf("%ds elapsed", elapsed)),
          div(class = "progress mt-1", style = "height:3px;",
              div(class = "progress-bar progress-bar-striped progress-bar-animated bg-info",
                  role  = "progressbar", style = "width:100%;"))
        )
      )
    })

    output$accuracy_status <- renderUI({
      if (is.null(boot_accuracy())) {
        div(class = "text-muted small mt-2", "Not run yet.")
      } else {
        div(class = "alert alert-success small mt-2 p-2",
            icon("check"), " Bootstrap complete (B = ", input$n_boots_acc, ")")
      }
    })

    output$accuracy_summary <- renderUI({
      b <- boot_accuracy()
      if (is.null(b)) return(NULL)
      summ <- tryCatch(summary(b), error = function(e) NULL)
      if (is.null(summ)) return(NULL)
      cc <- ci_cols(summ)
      mean_ci_width <- if (!is.na(cc$lo) && !is.na(cc$hi))
        mean(abs(summ[[cc$hi]] - summ[[cc$lo]]), na.rm = TRUE) else NA
      n_nonzero <- if (!is.na(cc$lo) && !is.na(cc$hi))
        sum(!is.na(summ[[cc$lo]]) & (summ[[cc$lo]] > 0 | summ[[cc$hi]] < 0), na.rm = TRUE) else NA
      layout_columns(
        col_widths = c(4, 4, 4),
        value_box("Mean CI Width",     round(mean_ci_width, 3), theme = if (!is.na(mean_ci_width) && mean_ci_width < 0.3) "success" else "warning"),
        value_box("Edges excl. zero",  n_nonzero, theme = "info"),
        value_box("Bootstrap samples", input$n_boots_acc, theme = "secondary")
      )
    })

    # ── Edge difference tests ─────────────────────────────────────────────────
    output$diff_test_banner <- renderUI({
      b <- boot_accuracy()
      if (is.null(b)) {
        return(div(class = "alert alert-warning",
                   "Run the Edge Accuracy bootstrap first (Tab 1)."))
      }
      div(class = "mb-3 text-muted small",
          "Heatmap below shows which pairs of edges differ significantly. ",
          tags$b("Black = significant difference"), "; grey = no significant difference. ",
          "The colour gradient on the diagonal reflects CI width (not significance). ",
          "Only edges present (non-zero) in the sample are tested.")
    })

    output$diff_plot <- renderPlot({
      b <- boot_accuracy()
      if (is.null(b)) {
        plot.new()
        text(0.5, 0.5, "Run the Edge Accuracy bootstrap first (Tab 1).",
             cex = 1.1, col = "grey40")
        return(invisible())
      }

      # Guard against bootnet's difference plot silently rendering an
      # essentially-blank grid when there are fewer than 2 non-zero edges to
      # compare pairwise (onlyNonZero=TRUE) — surface an explicit message
      # instead of a blank panel in that edge case.
      summ <- tryCatch(summary(b), error = function(e) NULL)
      if (!is.null(summ)) {
        type_col <- intersect(c("type", "Type"), colnames(summ))[1]
        edge_rows <- if (!is.na(type_col)) summ[!is.na(summ[[type_col]]) & summ[[type_col]] == "edge", ] else summ
        n_nonzero <- if ("mean" %in% colnames(edge_rows)) sum(!is.na(edge_rows$mean) & abs(edge_rows$mean) > 1e-6) else nrow(edge_rows)
        if (is.na(n_nonzero) || n_nonzero < 2) {
          plot.new()
          text(0.5, 0.5,
               "Fewer than 2 non-zero edges in this network — nothing to compare pairwise.",
               cex = 1, col = "grey40")
          return(invisible())
        }
      }

      withProgress(message = "Computing edge differences...", value = 0.5, {
        # bootnet's plot(..., plot="difference") BUILDS a ggplot object and
        # returns it — it does not draw to the active device itself (confirmed
        # by output$stability_plot below, which correctly does
        # `p <- plot(b, ...); print(p)` for the same generic). Calling this
        # as a non-final statement inside a block whose last statement is
        # something else (setProgress(1) here) constructs the ggplot and
        # discards it unprinted — see draw_bootnet_difference_plot() above,
        # which captures and (for readability) restyles the returned object;
        # callers just need to print() what it returns.
        result <- tryCatch(
          draw_bootnet_difference_plot(b, text_size = input$diff_text_size %||% 12),
          error = function(e) {
            plot.new()
            text(0.5, 0.5, paste("Difference plot failed:", conditionMessage(e)), cex = 1)
            NULL
          }
        )
        setProgress(1)
        if (!is.null(result) && inherits(result, "ggplot")) print(result)
      })
    },
    height = 900)

    output$stab_progress_ui <- renderUI({
      stab_timer()
      if (!stab_running()) return(NULL)
      t_start <- stab_start_time()
      if (is.null(t_start)) return(NULL)
      elapsed <- round(as.numeric(difftime(Sys.time(), t_start, units = "secs")))
      div(
        class = "alert alert-info d-flex align-items-center gap-2 py-2 mt-2",
        tags$span(class = "spinner-border spinner-border-sm flex-shrink-0"),
        div(
          tags$b("Stability bootstrap running"),
          tags$span(class = "ms-2 text-muted small",
                    sprintf("%ds elapsed", elapsed)),
          div(class = "progress mt-1", style = "height:3px;",
              div(class = "progress-bar progress-bar-striped progress-bar-animated bg-info",
                  role  = "progressbar", style = "width:100%;"))
        )
      )
    })
  }
  )
}
