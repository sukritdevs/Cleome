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
        orientation = "y", width = 0.3, color = "#2c3e50", linewidth = 0.5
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

# ── UI ────────────────────────────────────────────────────────────────────────

stabilityUI <- function(id) {
  ns <- NS(id)

  tagList(
    page_header("stability"),

    uiOutput(ns("no_network_msg")),
    uiOutput(ns("stability_content"))
  )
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

        # ── Tab 1: Edge accuracy ─────────────────────────────────────────────
        nav_panel(
          "Edge Accuracy (Bootstrap CIs)",
          icon = bsicons::bs_icon("arrows-expand"),

          layout_sidebar(
            sidebar = sidebar(
              width = 260,
              sliderInput(ns("n_boots_acc"), "Bootstrap samples (B):",
                          500, 2000, 1000, 100),
              uiOutput(ns("time_est_acc")),
              actionButton(ns("run_accuracy"), "Run Edge Bootstrap",
                           class = "btn-primary w-100", icon = icon("play")),
              uiOutput(ns("acc_progress_ui")),
              div(
                class = "d-flex align-items-center gap-2 mt-1",
                bsicons::bs_icon("cpu"),
                numericInput(ns("n_cores_ui"), NULL,
                             value = isolate(rv$n_cores %||% 1L),
                             min = 1L, max = parallel::detectCores(logical = TRUE),
                             step = 1L, width = "65px"),
                span(class = "small text-muted", "cores")
              ),
              uiOutput(ns("accuracy_status")),
              tags$hr(),
              checkboxInput(ns("show_only_nonzero"), "Show only non-zero edges", TRUE),
              sliderInput(ns("ci_plot_width"),  "Plot text size:", 6, 16, 10, 1),
              tags$hr(),
              tags$b("Plot elements:", class = "small d-block mb-1"),
              checkboxInput(ns("show_sig_points"), "Significance dots (green/grey)", value = TRUE),
              checkboxInput(ns("show_mean_bar"),   "Mean estimate bar", value = TRUE),
              checkboxInput(ns("show_ci_bars"),    "CI error bars", value = TRUE)
            ),
            div(
              uiOutput(ns("boot_error_diag_acc")),
              uiOutput(ns("accuracy_summary")),
              # Fixed placeholder, not "auto" — renderPlot() below supplies its
              # own dynamic height = function(...). Pairing a server-side
              # dynamic height with UI-side height = "auto" creates a
              # client/server resize feedback loop (see mod_centrality.R's
              # centrality_plot for the same pattern, confirmed to cause an
              # infinite "unexpected state" loop in the browser console).
              plotOutput(ns("ci_plot"), height = "1300px"),
              div(
                class = "mt-2 d-flex gap-2",
                downloadButton(ns("dl_ci_png"),  "PNG",  class = "btn-sm btn-outline-secondary"),
                downloadButton(ns("dl_ci_csv"),  "CSV",  class = "btn-sm btn-outline-secondary")
              ),
              card(
                class = "mt-3 border-0 bg-light",
                card_body(
                  class = "small p-3",
                  tags$p(
                    tags$b("What this plot shows: "),
                    "Each row is one network edge. The horizontal bar is the 95% confidence interval
                     across ", tags$b("B bootstrap samples"), " — the range of edge weights seen when
                     your data are randomly resampled. Narrow bars = reliable estimate;
                     wide bars = high uncertainty."
                  ),
                  tags$p(
                    tags$b("Green dots"), " = CI excludes zero (edge is reliably non-zero). ",
                    tags$b("Grey dots"), " = CI includes zero (edge may not be distinguishable from zero)."
                  ),
                  tags$p(
                    tags$b("Mean CI Width"), " (shown above): values < 0.2 indicate good precision;
                     0.2–0.4 = moderate uncertainty; > 0.4 = high uncertainty — note in manuscript. ",
                    tags$a("Epskamp et al. (2018)",
                           href = "https://doi.org/10.3758/s13428-017-0862-1",
                           target = "_blank"),
                    " recommend reporting mean CI width alongside network figures."
                  )
                )
              )
            )
          )
        ),

        # ── Tab 2: Edge difference testing ───────────────────────────────────
        nav_panel(
          "Edge Difference Tests",
          icon = bsicons::bs_icon("arrows-collapse"),

          uiOutput(ns("diff_test_banner")),
          div(
            class = "d-flex align-items-center gap-2 mb-2",
            style = "max-width:320px;",
            tags$span(class = "small text-muted flex-shrink-0", "Plot text size:"),
            sliderInput(ns("diff_text_size"), NULL, 6, 20, 12, 1, width = "100%")
          ),
          # Static container — always present in the DOM from first render.
          # This used to be generated dynamically inside output$diff_test_ui,
          # recreated every time boot_accuracy() changed — the same moment
          # output$diff_plot (which also depends on boot_accuracy()) was
          # invalidated. The container was torn down/rebuilt in the same
          # tick the plot image was pushed to it, so the image never landed.
          # Keeping it static removes the race; only its content changes now.
          plotOutput(ns("diff_plot"), height = "900px"),
          div(
            class = "mt-2 d-flex gap-2",
            downloadButton(ns("dl_diff_png"), "Download",
                           class = "btn-sm btn-outline-secondary")
          ),
          card(
            class = "mt-3 border-0 bg-light",
            card_body(
              class = "small p-3",
              tags$p(
                tags$b("What this shows: "),
                "Two edges that look different in your network may not be statistically
                 distinguishable once sampling variability is accounted for. This matrix
                 compares every pair of edges using their bootstrap distributions."
              ),
              tags$p(
                tags$b("Black cell"), " = the two edges differ significantly (their bootstrap
                 distributions do not overlap). ",
                tags$b("Grey cell"), " = no reliable difference. The diagonal shows
                 CI width for each individual edge (not a significance test)."
              ),
              tags$p(
                "Interpretation: do not rank or compare individual edge weights unless the
                 difference test confirms they are distinguishable. See ",
                tags$a("Epskamp et al. (2018)",
                       href = "https://doi.org/10.3758/s13428-017-0862-1",
                       target = "_blank"), "."
              )
            )
          )
        ),

        # ── Tab 3: Case-dropping stability ───────────────────────────────────
        nav_panel(
          "Centrality Stability (Case-Dropping)",
          icon = bsicons::bs_icon("person-dash"),

          layout_sidebar(
            sidebar = sidebar(
              width = 260,
              sliderInput(ns("n_boots_stab"), "Bootstrap samples (B):",
                          500, 2000, 1000, 100),
              uiOutput(ns("time_est_stab")),
              checkboxGroupInput(
                ns("stab_measures"),
                "Centrality measures:",
                choices  = c("Strength"              = "strength",
                             "Expected Influence"    = "expectedInfluence",
                             "Betweenness"           = "betweenness",
                             "Closeness"             = "closeness"),
                selected = c("strength", "expectedInfluence")
              ),
              actionButton(ns("run_stability"), "Run Case-Dropping Bootstrap",
                           class = "btn-primary w-100", icon = icon("play")),
              uiOutput(ns("stab_progress_ui")),
              uiOutput(ns("cores_display")),
              uiOutput(ns("stability_run_status")),
              tags$hr(),
              tags$b("Line colours:", class = "small d-block mb-1"),
              div(class = "d-flex align-items-center gap-2 mb-1",
                  colourpicker::colourInput(ns("col_strength"), "Strength", value = "#2980b9", showColour = "background"),
                  tags$span(class = "small", "Strength")),
              div(class = "d-flex align-items-center gap-2 mb-1",
                  colourpicker::colourInput(ns("col_ei"), "Exp. Influence", value = "#27ae60", showColour = "background"),
                  tags$span(class = "small", "Exp. Influence")),
              div(class = "d-flex align-items-center gap-2 mb-1",
                  colourpicker::colourInput(ns("col_between"), "Betweenness", value = "#e74c3c", showColour = "background"),
                  tags$span(class = "small", "Betweenness")),
              div(class = "d-flex align-items-center gap-2 mb-1",
                  colourpicker::colourInput(ns("col_close"), "Closeness", value = "#8e44ad", showColour = "background"),
                  tags$span(class = "small", "Closeness"))
            ),
            div(
              uiOutput(ns("boot_error_diag_stab")),
              uiOutput(ns("cs_dashboard")),
              tags$hr(),
              plotOutput(ns("stability_plot"), height = "400px"),
              div(
                class = "mt-2 d-flex gap-2",
                downloadButton(ns("dl_stab_png"), "PNG",  class = "btn-sm btn-outline-secondary"),
                downloadButton(ns("dl_stab_csv"), "CSV",  class = "btn-sm btn-outline-secondary")
              ),
              card(
                class = "mt-3 border-0 bg-light",
                card_body(
                  class = "small p-3",
                  tags$p(
                    tags$b("What this checks: "),
                    "Drops an increasing proportion of participants (10%, 20%, … 80%), re-estimates
                     the network each time, and measures whether centrality rankings remain stable.
                     The ", tags$b("CS-coefficient"), " (Correlation Stability coefficient) is the
                     largest proportion of cases that can be dropped while keeping average
                     rank-order correlation ≥ 0.70. Higher CS = more stable."
                  ),
                  tags$p(class = "mb-1", tags$b("CS thresholds (", tags$a("Epskamp et al., 2018",
                    href = "https://doi.org/10.3758/s13428-017-0862-1", target = "_blank"), "):"),
                  ),
                  tags$ul(class = "mb-2",
                    tags$li(tags$b("CS ≥ 0.50"), " — Excellent: centrality can be interpreted"),
                    tags$li(tags$b("CS 0.25–0.50"), " — Adequate: interpret cautiously, note limitation"),
                    tags$li(tags$b("CS < 0.25"), " — Poor: do NOT interpret centrality rankings")
                  ),
                  div(class = "alert alert-warning py-2 mb-0 small",
                      bsicons::bs_icon("exclamation-triangle"),
                      " CS < 0.25 means your sample is too small or your network too variable
                        to report stable centrality rankings. This finding itself should be
                        reported as a limitation.")
                )
              )
            )
          )
        ),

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

    # ── Bootstrap progress timer ──────────────────────────────────────────────
    # Nielsen Heuristic #1: visibility of system status — users need to know
    # long-running tasks are progressing (Nielsen, 1994).
    acc_running    <- reactiveVal(FALSE)
    acc_start_time <- reactiveVal(NULL)
    acc_timer      <- reactiveTimer(1500)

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

    # ── Run edge accuracy bootstrap ───────────────────────────────────────────
    boot_accuracy   <- reactiveVal(NULL)
    acc_error_diag  <- reactiveVal(NULL)

    observeEvent(input$run_accuracy, {
      req(rv$network_object)
      net_obj  <- rv$network_object
      n_boots  <- input$n_boots_acc
      n_cores  <- rv$n_cores %||% 1L

      shinyjs::disable("run_accuracy")
      acc_running(TRUE)
      acc_start_time(Sys.time())
      acc_error_diag(NULL)
      showNotification("Edge bootstrap running — this may take several minutes.",
                       id = "boot_acc_msg", duration = NULL, type = "message")

      future({
        bootnet::bootnet(
          net_obj,
          nBoots     = n_boots,
          nCores     = n_cores,
          type       = "nonparametric",
          statistics = c("edge", "strength", "expectedInfluence"),
          verbose    = FALSE
        )
      }, seed = TRUE) %...>% (function(boot) {
        removeNotification("boot_acc_msg")
        boot_accuracy(boot)
        rv$boot_accuracy <- boot
        rv$stability_est_id <- rv$estimation_id %||% 0L

        # Set a density-aware STARTING value for the "Plot text size" slider
        # for this new set of results (many edges -> smaller default so
        # labels aren't overlapping out of the box), without ever touching
        # the slider again afterwards. This replaces the old behavior of
        # silently re-clamping the slider's value on every single render,
        # which is what made the slider appear broken/unresponsive for any
        # network with more than ~25 edges (see draw_ci_plot()'s comment).
        n_edges_new <- tryCatch({
          s <- summary(boot)
          tcol <- intersect(c("type", "Type"), colnames(s))[1]
          if (!is.na(tcol)) sum(!is.na(s[[tcol]]) & s[[tcol]] == "edge") else nrow(s)
        }, error = function(e) NA_integer_)
        if (!is.na(n_edges_new)) {
          suggested <- if (n_edges_new > 60) 6 else if (n_edges_new > 40) 7 else if (n_edges_new > 25) 8.5 else 10
          updateSliderInput(session, "ci_plot_width", value = suggested)
        }

        log_decision(
          rv, step = "Stability/Accuracy", decision = "Bootstrap type",
          choice = sprintf("Non-parametric case bootstrapping — edge-weight accuracy (B = %d)", n_boots),
          rationale = "Assesses precision (confidence intervals) of estimated edge weights.",
          citation_keys = c("epskamp_bootnet")
        )

        acc_running(FALSE)
        acc_start_time(NULL)
        shinyjs::enable("run_accuracy")
        showNotification("Edge bootstrap complete.", type = "message")
      }) %...!% (function(e) {
        removeNotification("boot_acc_msg")
        acc_running(FALSE)
        acc_start_time(NULL)
        shinyjs::enable("run_accuracy")
        acc_error_diag(diagnose_bootstrap_failure(net_obj, conditionMessage(e)))
        showNotification(paste("Bootstrap error:", conditionMessage(e)), type = "error", duration = NULL)
      })
      NULL
    })

    output$boot_error_diag_acc  <- renderUI({ acc_error_diag() })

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

    # draw_ci_plot() and ci_cols() are now top-level (module-file-level)
    # functions, defined above stabilityUI() — promoted out of this closure
    # so mod_reporting.R's figure bundle can call the exact same function
    # used here instead of a separately-hardcoded re-implementation.

    output$ci_plot <- renderPlot({
      b <- boot_accuracy()
      req(b)
      draw_ci_plot(b,
        show_only_nonzero = isTRUE(input$show_only_nonzero),
        text_size         = input$ci_plot_width %||% 10,
        show_point        = isTRUE(input$show_sig_points %||% TRUE),
        show_bar          = isTRUE(input$show_mean_bar   %||% TRUE),
        show_ci           = isTRUE(input$show_ci_bars    %||% TRUE)
      )
    },
    # NOTE: height is a fixed number, not a function(). A server-side
    # height=function(...) makes Shiny push a computed pixel height to the
    # client on every render regardless of the UI-side plotOutput()
    # placeholder — this is what caused the "unexpected state" client
    # console flood (see mod_centrality.R's centrality_plot for the full
    # explanation of the mechanism). A fixed height removes that
    # resize-message channel entirely. Bumped from 950 — with many edges,
    # a fixed height meant less vertical room per row no matter the text
    # size slider; draw_ci_plot() now also auto-damps text size for dense
    # networks, but a taller default canvas reduces how often that kicks in.
    height = 1300)

    output$dl_ci_png <- downloadHandler(
      filename = function() fig_filename(rv, "edge_accuracy", "Edge_Accuracy_CI", "png"),
      content  = safe_download(function(file) {
        b <- boot_accuracy()
        req(b)
        # Use the SAME text size the user has live on screen (was previously
        # hardcoded to 11 regardless of the "Plot text size" slider) so the
        # downloaded figure matches what's actually shown, not a different
        # fixed look.
        grDevices::png(file, width = 14, height = 13, units = "in", res = 300)
        draw_ci_plot(b,
          show_only_nonzero = isTRUE(input$show_only_nonzero),
          text_size         = input$ci_plot_width %||% 10,
          show_point        = isTRUE(input$show_sig_points %||% TRUE),
          show_bar          = isTRUE(input$show_mean_bar   %||% TRUE),
          show_ci           = isTRUE(input$show_ci_bars    %||% TRUE)
        )
        grDevices::dev.off()
      }, "Edge accuracy figure")
    )
    output$dl_ci_csv <- downloadHandler(
      filename = function() table_filename(rv, "edge_accuracy", "Edge_Accuracy_CI", "csv"),
      content  = safe_download(function(file) write.csv(summary(boot_accuracy()), file, row.names = FALSE), "Edge accuracy table")
    )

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

    output$dl_diff_png <- downloadHandler(
      filename = function() fig_filename(rv, "edge_difference", "Edge_Difference_Test", "png"),
      content  = safe_download(function(file) {
        b <- boot_accuracy(); req(b)
        grDevices::png(file, width = 12, height = 11, units = "in", res = 300)
        # Same bug the live plot had — plot(b, plot="difference", ...)
        # returns a ggplot rather than drawing itself; this download handler
        # was calling it as the last statement of the content function,
        # which for a PNG device does NOT auto-print (there's no "top level"
        # here, it's a function body), so every downloaded copy of this
        # figure was a blank image regardless of what appeared on screen.
        result <- tryCatch(
          draw_bootnet_difference_plot(b, text_size = input$diff_text_size %||% 12),
          error = function(e) NULL
        )
        if (!is.null(result) && inherits(result, "ggplot")) print(result)
        grDevices::dev.off()
      }, "Edge difference figure")
    )

    # ── Case-dropping progress timer ─────────────────────────────────────────
    stab_running    <- reactiveVal(FALSE)
    stab_start_time <- reactiveVal(NULL)
    stab_timer      <- reactiveTimer(1500)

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

    # ── Run case-dropping stability ───────────────────────────────────────────
    boot_stability  <- reactiveVal(NULL)
    stab_error_diag <- reactiveVal(NULL)

    observeEvent(input$run_stability, {
      req(rv$network_object)
      net_obj    <- rv$network_object
      n_boots    <- input$n_boots_stab
      n_cores    <- rv$n_cores %||% 1L
      stab_stats <- input$stab_measures

      # Same pre-flight check as the Edge Accuracy tab's identical guard
      # above — see its comment for why. MGM is a bootnetResult now, so only
      # Ising and BGGM remain unsupported.
      if (isTRUE((rv$network_method %||% "") %in% c("ising", "bggm"))) {
        stab_error_diag(diagnose_bootstrap_failure(net_obj, NULL, method = rv$network_method))
        return(invisible(NULL))
      }

      shinyjs::disable("run_stability")
      stab_running(TRUE)
      stab_start_time(Sys.time())
      stab_error_diag(NULL)
      showNotification("Case-dropping bootstrap running — this may take several minutes.",
                       id = "boot_stab_msg", duration = NULL, type = "message")

      future({
        boot <- bootnet::bootnet(
          net_obj,
          nBoots     = n_boots,
          nCores     = n_cores,
          type       = "case",
          statistics = stab_stats,
          verbose    = FALSE
        )
        cs <- tryCatch(
          bootnet::corStability(boot, verbose = FALSE),
          error = function(e) NULL
        )
        list(boot = boot, cs = cs)
      }, seed = TRUE) %...>% (function(result) {
        removeNotification("boot_stab_msg")
        boot_stability(result$boot)
        rv$boot_stability    <- result$boot
        rv$cs_coefficients   <- result$cs
        rv$stability_est_id  <- rv$estimation_id %||% 0L

        cs_txt <- if (!is.null(result$cs) && length(result$cs) > 0) {
          paste(sprintf("%s = %s", names(result$cs), round(unlist(result$cs), 2)), collapse = ", ")
        } else "not computed"
        log_decision(
          rv, step = "Stability/Accuracy", decision = "Bootstrap type",
          choice = sprintf("Case-dropping subset bootstrapping — centrality stability (B = %d); CS-coefficients: %s",
                            n_boots, cs_txt),
          rationale = "CS-coefficient indicates the proportion of the sample that can be dropped while centrality rankings remain stable (correlation >= 0.70). CS < 0.25 is considered unacceptable stability.",
          citation_keys = c("epskamp_bootnet"),
          warning = if (!is.null(result$cs) && any(unlist(result$cs) < 0.25, na.rm = TRUE))
            "One or more CS-coefficients are below 0.25 — centrality rankings from this network should not be interpreted or reported."
          else NULL
        )

        stab_running(FALSE)
        stab_start_time(NULL)
        shinyjs::enable("run_stability")
        showNotification("Case-dropping bootstrap complete.", type = "message")
      }) %...!% (function(e) {
        removeNotification("boot_stab_msg")
        stab_running(FALSE)
        stab_start_time(NULL)
        shinyjs::enable("run_stability")
        stab_error_diag(diagnose_bootstrap_failure(net_obj, conditionMessage(e), method = rv$network_method))
        showNotification(paste("Stability bootstrap error:", conditionMessage(e)), type = "error", duration = NULL)
      })
      NULL
    })

    output$boot_error_diag_stab <- renderUI({ stab_error_diag() })

    output$stability_run_status <- renderUI({
      if (is.null(boot_stability())) {
        div(class = "text-muted small mt-2", "Not run yet.")
      } else {
        div(class = "alert alert-success small mt-2 p-2",
            icon("check"), " Stability bootstrap complete.")
      }
    })

    output$cs_dashboard <- renderUI({
      cs <- rv$cs_coefficients
      if (is.null(cs)) return(NULL)

      badge_items <- lapply(names(cs), function(m) {
        div(class = "mb-2",
            tags$b(m, ": "),
            stability_badge(cs[[m]]),
            tags$br(),
            tags$small(class = "text-muted",
                        cs_interpretation(cs[[m]]))
        )
      })

      div(
        class = "alert alert-secondary p-3",
        tags$h6(tags$b("CS-Coefficients (Correlation Stability)")),
        badge_items,
        tags$hr(class = "my-2"),
        tags$small(class = "text-muted",
                   "CS ≥ 0.50: Excellent | CS 0.25–0.50: Adequate | CS < 0.25: Do not interpret")
      )
    })

    output$stability_plot <- renderPlot({
      b <- boot_stability()
      req(b)
      measures <- input$stab_measures
      color_map <- c(
        strength            = input$col_strength  %||% "#2980b9",
        expectedInfluence   = input$col_ei        %||% "#27ae60",
        betweenness         = input$col_between   %||% "#e74c3c",
        closeness           = input$col_close     %||% "#8e44ad"
      )
      custom_colors <- color_map[intersect(names(color_map), measures)]
      tryCatch({
        p <- plot(b, statistics = measures)
        if (inherits(p, "ggplot")) {
          print(p + ggplot2::scale_color_manual(values = custom_colors))
        } else {
          print(p)
        }
      }, error = function(e) {
        plot.new(); text(0.5, 0.5, "Stability plot failed.", cex = 1.2)
      })
    })

    output$dl_stab_png <- downloadHandler(
      filename = function() fig_filename(rv, "stability", "Centrality_Stability", "png"),
      content  = safe_download(function(file) {
        req(boot_stability())
        measures <- input$stab_measures
        color_map <- c(
          strength          = input$col_strength  %||% "#2980b9",
          expectedInfluence = input$col_ei        %||% "#27ae60",
          betweenness       = input$col_between   %||% "#e74c3c",
          closeness         = input$col_close     %||% "#8e44ad"
        )
        custom_colors <- color_map[intersect(names(color_map), measures)]
        grDevices::png(file, width = 10, height = 7, units = "in", res = 300)
        tryCatch({
          p <- plot(boot_stability(), statistics = measures)
          if (inherits(p, "ggplot")) {
            print(p + ggplot2::scale_color_manual(values = custom_colors))
          } else {
            print(p)
          }
        }, error = function(e) {
          plot.new(); text(0.5, 0.5, "Stability plot failed.", cex = 1.2)
        })
        grDevices::dev.off()
      }, "Stability figure")
    )
    output$dl_stab_csv <- downloadHandler(
      filename = function() table_filename(rv, "stability", "Centrality_Stability_CS_Coefficients", "csv"),
      content  = safe_download(function(file) {
        cs <- rv$cs_coefficients
        if (!is.null(cs))
          write.csv(data.frame(Measure = names(cs), CS = unlist(cs)), file, row.names = FALSE)
      }, "Stability table")
    )

    # ── Summary dashboard ─────────────────────────────────────────────────────
    output$summary_dashboard <- renderUI({
      b_acc  <- boot_accuracy()
      b_stab <- boot_stability()
      cs     <- rv$cs_coefficients
      p      <- rv$estimation_params %||% list()

      if (is.null(b_acc) && is.null(b_stab)) {
        return(tagList(
          h5("Bootstrap Stability Summary"),
          div(class = "alert alert-info",
              "Run both bootstraps (Tabs 1 and 3) to see the full APA-style summary and reporting recommendations.")
        ))
      }

      # ── Table 1 (APA style): Edge-weight bootstrap accuracy summary ─────────
      acc_table <- if (is.null(b_acc)) {
        div(class = "text-muted small mb-3", "Edge-accuracy bootstrap not run.")
      } else {
        summ <- tryCatch(summary(b_acc), error = function(e) NULL)
        if (is.null(summ)) {
          div(class = "text-muted small mb-3", "Edge-accuracy summary unavailable.")
        } else {
          cc <- ci_cols(summ)
          type_col <- intersect(c("type", "Type"), colnames(summ))[1]
          edge_rows <- if (!is.na(type_col)) summ[!is.na(summ[[type_col]]) & summ[[type_col]] == "edge", ] else summ
          n_edges_est   <- nrow(edge_rows)
          n_edges_nz    <- if ("mean" %in% colnames(edge_rows)) sum(!is.na(edge_rows$mean) & abs(edge_rows$mean) > 1e-6) else NA
          width_vec     <- if (!is.na(cc$lo) && !is.na(cc$hi)) abs(edge_rows[[cc$hi]] - edge_rows[[cc$lo]]) else NA
          mean_width    <- mean(width_vec, na.rm = TRUE)
          range_width   <- range(width_vec, na.rm = TRUE)

          apa_table_html(
            title  = "Table 1",
            caption = "Bootstrapped Edge-Weight Accuracy Summary",
            headers = c("Statistic", "Value"),
            rows = list(
              c("N (participants)",            as.character(p$n %||% "—")),
              c("Nodes",                       as.character(p$p %||% "—")),
              c("Estimation method",            as.character(p$method %||% "—")),
              c("Bootstrap resamples (B)",      as.character(input$n_boots_acc %||% "—")),
              c("Edges estimated (total)",       as.character(n_edges_est)),
              c("Edges non-zero in sample",      as.character(n_edges_nz %||% "—")),
              c("Mean 95% CI width",             sprintf("%.3f", mean_width)),
              c("Range of 95% CI width",         sprintf("[%.3f, %.3f]", range_width[1], range_width[2]))
            ),
            note = paste0(
              "Note. CI = bootstrapped percentile confidence interval. Non-parametric bootstrap ",
              "following Epskamp, Borsboom, & Fried (2018). Narrower CIs indicate more precisely ",
              "estimated edge weights; wide, overlapping CIs across many edges caution against ",
              "over-interpreting the precise rank order of edge weights."
            )
          )
        }
      }

      # ── Table 2 (APA style): Centrality stability (CS-coefficients) ─────────
      cs_table <- if (is.null(cs) || length(cs) == 0) {
        div(class = "text-muted small mb-3", "Case-dropping stability bootstrap not run.")
      } else {
        apa_table_html(
          title  = "Table 2",
          caption = "Correlation Stability (CS) Coefficients by Centrality Measure",
          headers = c("Centrality measure", "CS-coefficient", "Interpretation"),
          rows = lapply(names(cs), function(m)
            c(m, sprintf("%.3f", cs[[m]]), cs_interpretation(cs[[m]]))),
          note = paste0(
            "Note. CS-coefficient = the maximum proportion of cases that can be dropped such that the ",
            "correlation between original- and subsample-based centrality orderings remains ≥ .70 (average ",
            "over ", input$n_boots_stab %||% "?", " case-dropping resamples), following Epskamp, Borsboom, & ",
            "Fried (2018). CS ≥ .50 = excellent stability; .25–.49 = adequate, interpret with caution; ",
            "< .25 = do not interpret or report these rankings."
          )
        )
      }

      # ── Reporting recommendations (Burger et al., 2023) ─────────────────────
      recs <- .stability_burger_recommendations(rv, b_acc, cs, input)

      tagList(
        h5("Bootstrap Stability Summary (APA-Style)"),
        card(
          class = "mb-3",
          card_body(acc_table)
        ),
        card(
          class = "mb-3",
          card_body(cs_table)
        ),
        card(
          class = "mb-3 border-primary",
          card_header(tags$b("Recommendations for Reporting — Burger et al. (2023)")),
          card_body(recs)
        )
      )
    })

    output$dl_stability_report <- downloadHandler(
      filename = function() plain_filename("Stability_Accuracy_Report", "html"),
      content  = function(file) {
        cs    <- rv$cs_coefficients %||% list()
        p     <- rv$estimation_params %||% list()
        b_acc <- boot_accuracy()
        summ  <- if (!is.null(b_acc)) tryCatch(summary(b_acc), error = function(e) NULL) else NULL

        cs_rows <- if (length(cs) > 0)
          paste(sapply(names(cs), function(m)
            paste0('<tr><td>', m, '</td><td>', round(cs[[m]], 3),
                   '</td><td>', cs_interpretation(cs[[m]]), '</td></tr>')),
            collapse = "")
        else "<tr><td colspan='3'>Not run</td></tr>"

        html <- c(
          '<!DOCTYPE html><html><head><meta charset="UTF-8">',
          '<title>Cleome — Stability Report</title>',
          '<style>body{font-family:Arial,sans-serif;max-width:800px;margin:40px auto;padding:0 20px;}',
          'table{border-collapse:collapse;width:100%;}th,td{border:1px solid #ddd;padding:8px;}',
          'th{background:#f2f2f2;}</style></head><body>',
          '<h1>Cleome — Stability Report</h1>',
          paste0('<p>Date: ', Sys.Date(), '</p>'),
          '<h2>Bootstrap Parameters</h2><ul>',
          paste0('<li>Method: ', p$method %||% "Unknown", '</li>'),
          paste0('<li>N = ', p$n %||% "?", ', p = ', p$p %||% "?", '</li>'),
          paste0('<li>Edge bootstrap (B): ', input$n_boots_acc, '</li>'),
          paste0('<li>Stability bootstrap (B): ', input$n_boots_stab, '</li>'),
          '</ul>',
          '<h2>CS-Coefficients (Centrality Stability)</h2>',
          '<table><thead><tr><th>Measure</th><th>CS</th><th>Interpretation</th></tr></thead><tbody>',
          cs_rows,
          '</tbody></table>',
          '<p><em>CS ≥ 0.50: Excellent | CS 0.25–0.50: Adequate | CS < 0.25: Do not interpret</em></p>',
          '<div style="color:#999;font-size:0.85em;margin-top:2em;border-top:1px solid #eee;padding-top:1em;">',
          'Generated by Cleome</div></body></html>')

        writeLines(html, file)
      }
    )

  })
}

# ── Helpers ───────────────────────────────────────────────────────────────────

#' Build a minimal APA 7-style HTML table: italic "Table N" line, bold title
#' below it, horizontal rules only (top / below header / bottom — no vertical
#' or internal grid lines), and an italic "Note." line underneath explaining
#' abbreviations/thresholds. Used for the Step 5 dashboard so its tables can
#' be copied straight into a manuscript-style layout rather than looking like
#' an ad hoc app widget.
#' `rows` is a list of character vectors, each the same length as `headers`.
apa_table_html <- function(title, caption, headers, rows, note = NULL) {
  tags$div(
    class = "apa-table mb-4",
    tags$p(tags$em(title)),
    tags$p(tags$b(caption)),
    tags$table(
      style = "width:100%; border-collapse:collapse; font-size:0.92rem;",
      tags$thead(
        tags$tr(
          style = "border-top:2px solid #000; border-bottom:1px solid #000;",
          lapply(headers, function(h) tags$th(style = "text-align:left; padding:4px 10px;", h))
        )
      ),
      tags$tbody(
        lapply(seq_along(rows), function(i) {
          is_last <- i == length(rows)
          tags$tr(
            style = if (is_last) "border-bottom:2px solid #000;" else "",
            lapply(rows[[i]], function(cell) tags$td(style = "padding:4px 10px;", cell))
          )
        })
      )
    ),
    if (!is.null(note)) tags$p(class = "small text-muted mt-1", tags$em(note))
  )
}

#' Live, session-aware reporting recommendations for Step 5, modelled on the
#' same Burger, Sadlon, Vermunt-Andriessen, et al. (2023) reporting-standards
#' checks used in the Decision Log's compliance tab (mod_decisionlog.R) —
#' scoped here to the specific items Burger et al. flag around bootstrapped
#' accuracy/stability. Returns concrete pass/attention guidance rather than a
#' static block of text, so it stays accurate as the user's session evolves.
.stability_burger_recommendations <- function(rv, b_acc, cs, input) {
  items <- list()

  # 1. Number of bootstraps actually used vs. commonly-cited minimums
  n_boots <- input$n_boots_acc %||% NA
  items[[length(items) + 1]] <- if (is.null(b_acc)) {
    list(status = "na", text = "Edge-accuracy bootstrap not yet run — Burger et al. (2023) recommend reporting the exact number of bootstrap resamples used (B), not just that bootstrapping 'was performed'.")
  } else if (!is.na(n_boots) && n_boots < 1000) {
    list(status = "warning", text = sprintf("Only B = %d bootstrap resamples were used for edge accuracy. Report this exact number in the manuscript; B = 1,000+ is the more commonly cited convention for stable CI estimates.", n_boots))
  } else {
    list(status = "pass", text = sprintf("B = %s bootstrap resamples used for edge accuracy — report this exact number (not just 'bootstrapped') in the Methods section.", n_boots %||% "?"))
  }

  # 2. CS-coefficients reported with correct thresholds
  items[[length(items) + 1]] <- if (is.null(cs) || length(cs) == 0) {
    list(status = "na", text = "Case-dropping stability not yet run — Burger et al. (2023) require CS-coefficients to be reported for every centrality measure discussed in the Results, with the 0.25/0.50 thresholds stated explicitly.")
  } else if (any(unlist(cs) < 0.25, na.rm = TRUE)) {
    list(status = "warning", text = "At least one CS-coefficient is below 0.25. Per Burger et al. (2023)/Epskamp et al. (2018), rankings for that measure should not be substantively interpreted or reported as if precise — state this limitation explicitly rather than omitting it.")
  } else {
    list(status = "pass", text = "All CS-coefficients meet the 0.25 minimum. Report each coefficient with its measure and the 0.70 correlation criterion used to define it (standard bootnet/Epskamp et al. convention).")
  }

  # 3. Raw AND standardised Expected Influence both considered (mirrors the
  # Decision Log compliance check — surfaced here too since Step 5/6 are
  # used together in practice).
  ei_entries <- Filter(function(e) identical(e$step, "Centrality") && identical(e$decision, "Centrality measure scaling"),
                        rv$decision_log %||% list())
  ei_scalings <- unique(vapply(ei_entries, function(e) {
    if (grepl("Expected Influence.*z-standardised", e$choice %||% "")) "z" else if (grepl("Expected Influence.*raw", e$choice %||% "")) "raw" else NA_character_
  }, character(1)))
  ei_scalings <- ei_scalings[!is.na(ei_scalings)]
  items[[length(items) + 1]] <- if (length(ei_entries) == 0) {
    list(status = "na", text = "Centrality not yet computed (Step 6) — Burger et al. (2023) recommend reporting raw Expected Influence alongside (not instead of) z-scores.")
  } else if (all(c("raw", "z") %in% ei_scalings)) {
    list(status = "pass", text = "Both raw and z-standardised Expected Influence have been examined this session — report both, or explicitly justify reporting only one.")
  } else {
    list(status = "warning", text = "Only one Expected Influence scaling has been examined this session. Burger et al. (2023) caution against reporting z-scored EI alone — revisit Step 6 to compare both before finalising the manuscript.")
  }

  # 4. Sample-size-to-edge ratio note (Burger et al. flag chronically
  # underpowered network estimates as a recurring reporting gap).
  p <- rv$estimation_params %||% list()
  if (!is.null(p$n) && !is.null(p$p)) {
    ratio <- p$n / p$p
    items[[length(items) + 1]] <- if (ratio < 5) {
      list(status = "warning", text = sprintf("N/nodes ratio is low (N = %s, nodes = %s → %.1f obs/node). Burger et al. (2023) recommend explicitly stating this ratio and discussing it as a limitation on estimation precision, rather than leaving it implicit.", p$n, p$p, ratio))
    } else {
      list(status = "pass", text = sprintf("N/nodes ratio (N = %s, nodes = %s → %.1f obs/node) is reasonable — still worth stating explicitly in Methods.", p$n, p$p, ratio))
    }
  }

  icon_for <- function(status) switch(status,
    pass    = tags$span(class = "text-success", bsicons::bs_icon("check-circle-fill")),
    warning = tags$span(class = "text-warning", bsicons::bs_icon("exclamation-triangle-fill")),
    na      = tags$span(class = "text-muted", bsicons::bs_icon("dash-circle")),
    tags$span(class = "text-muted", bsicons::bs_icon("dash-circle"))
  )

  tagList(
    div(class = "small text-muted mb-2",
        "Evaluated live against this session's state — see the Decision Log tab for the full reporting-standards compliance checklist."),
    tags$ul(
      class = "list-unstyled",
      lapply(items, function(it)
        tags$li(class = "mb-2 d-flex gap-2 align-items-start",
                icon_for(it$status), tags$span(it$text)))
    )
  )
}

cs_interpretation <- function(cs) {
  if (is.null(cs) || is.na(cs)) return("Not computed")
  if (cs >= 0.50) "Excellent — can be interpreted"
  else if (cs >= 0.25) "Adequate — interpret with caution"
  else "Poor — do NOT report these rankings"
}

# Explains a failed bootnet::bootnet() run in terms of the user's actual data
# (bootnet's own error, e.g. "N nodes produced errors; first error: Maximum
# number of errors in bootstraps reached", means too many individual bootstrap
# resamples failed to produce a valid network — usually a non-positive-definite
# correlation matrix or glasso non-convergence within a resample).
diagnose_bootstrap_failure <- function(net_obj, err_msg, method = NULL) {
  # bootnet::bootnet() only accepts a genuine `bootnetResult` object (what
  # bootnet::estimateNetwork() itself returns — EBICglasso/pcor/cor AND mgm
  # here all produce one). Ising and BGGM in this app instead fit and store
  # the RAW IsingFit::IsingFit()/BGGM::explore() object directly (see
  # network_estimation_core.R) — not a bootnetResult — which is exactly why
  # bootnet::bootnet() throws the cryptic, otherwise-unexplained "incorrect
  # number of dimensions" (it ends up 2-D-indexing that fit object as if it
  # were the raw data). Caught here up front with a specific explanation
  # rather than falling through to the generic $data-based diagnosis below,
  # which can't say anything useful either (net_obj$data is NULL for those
  # two methods, since they aren't bootnetResult objects).
  #
  # Keyed on `method` (which callers already have from rv$network_method),
  # NOT on inherits(net_obj, "bootnetResult") — this file's own test suite
  # (test-bootstrap-diagnostics.R) exercises the $data-based diagnosis below
  # using plain, unclassed list(data = ...) fixtures that were never meant
  # to carry the real bootnetResult S3 class, and a class-based check broke
  # every one of those tests despite them having nothing to do with
  # Ising/BGGM.
  if (!is.null(method) && method %in% c("ising", "bggm")) {
    method_lbl <- switch(method %||% "",
      ising = "Ising Model", bggm = "Bayesian GGM",
      "this estimation method"
    )
    return(div(
      class = "alert alert-danger mt-2", style = "font-size:0.85rem;",
      tags$b(bsicons::bs_icon("exclamation-triangle-fill"), " Bootstrap not supported for this network type: "),
      tags$p(class = "mb-1 mt-1",
        sprintf("Stability's edge-accuracy and stability bootstraps support networks estimated with EBICglasso, Partial Correlations, the plain Correlation Network method, or Mixed Graphical Model (MGM) — not %s.", method_lbl)),
      tags$p(class = "mb-0",
        "Re-estimate the network in Estimate with one of those methods to use this tab, or skip Stability for this network and rely on other robustness checks.")
    ))
  }

  df <- tryCatch(net_obj$data, error = function(e) NULL)

  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) {
    return(div(class = "alert alert-danger mt-2", style = "font-size:0.85rem;",
               tags$b(bsicons::bs_icon("exclamation-triangle-fill"), " Bootstrap failed: "),
               tags$code(err_msg)))
  }

  n <- nrow(df); p <- ncol(df)
  ratio       <- round(n / p, 1)
  pct_missing <- round(100 * sum(is.na(df)) / (n * p), 1)

  zero_var <- names(df)[sapply(df, function(x) {
    v <- suppressWarnings(var(x, na.rm = TRUE))
    is.na(v) || v < 1e-8
  })]
  near_const <- setdiff(names(df)[sapply(df, function(x) {
    x <- na.omit(x)
    length(x) > 0 && (max(table(x)) / length(x)) > 0.95
  })], zero_var)

  issues <- list()
  if (ratio < 5)
    issues[[length(issues) + 1]] <- sprintf(
      "Low observations-per-node ratio (N = %d, %d nodes → %.1f obs/node). Bootstrap resamples with too few observations per node routinely fail to produce a valid EBICglasso solution. Aim for N ≥ 10× the number of nodes where possible.",
      n, p, ratio)
  if (pct_missing > 5)
    issues[[length(issues) + 1]] <- sprintf(
      "%.1f%% missing data detected. Pairwise deletion on small bootstrap resamples can leave some variable pairs with too few complete observations to estimate a correlation, causing repeated failures. Consider applying multiple imputation (Import → Strategy) instead of pairwise/listwise deletion.",
      pct_missing)
  if (length(zero_var) > 0)
    issues[[length(issues) + 1]] <- sprintf(
      "Zero/near-zero variance variable(s): %s. A bootstrap resample can easily draw a subsample where these become perfectly constant, which breaks correlation estimation. Consider excluding them in Import → Variable Setup.",
      paste(zero_var, collapse = ", "))
  if (length(near_const) > 0)
    issues[[length(issues) + 1]] <- sprintf(
      "Highly skewed/near-constant variable(s) (> 95%% same value): %s. These are prone to becoming constant within a bootstrap resample. Consider excluding or recoding them.",
      paste(near_const, collapse = ", "))
  if (length(issues) == 0)
    issues[[1]] <- "No obvious data issue detected (adequate observations-per-node ratio, low missingness, no near-constant variables) — this may be a borderline case where the network is near the edge of estimability. Try increasing gamma (more regularisation) in Estimate."

  div(
    class = "alert alert-danger mt-2",
    style = "font-size:0.85rem;",
    tags$b(bsicons::bs_icon("exclamation-triangle-fill"), " Bootstrap failed: "), tags$code(err_msg),
    tags$hr(class = "my-2"),
    tags$p(class = "mb-1",
      tags$b("What this means: "),
      "bootnet gives up after too many individual bootstrap resamples fail to produce a valid network ",
      "(usually a non-positive-definite correlation matrix or glasso non-convergence within a resample). ",
      "This reflects a property of your data, not an app error."),
    tags$p(class = "mb-1",
      tags$b(sprintf("Your data: N = %d, %d nodes (%.1f obs/node), %.1f%% missing.", n, p, ratio, pct_missing))),
    tags$b("Likely cause(s) found:"),
    tags$ul(class = "mb-1", lapply(issues, tags$li)),
    tags$p(class = "mb-0 small text-muted",
      "General remedies: increase sample size, apply multiple imputation instead of pairwise/listwise deletion (Import), ",
      "exclude near-constant/rare variables (Import → Variable Setup), or increase EBIC gamma (Estimate) for a sparser, ",
      "more stable model.")
  )
}



# ── Publication-ready stability tables, text and report ───────────────────────

.pretty_measure <- function(m) {
  map <- c(strength = "Strength", expectedInfluence = "Expected influence (1-step)", betweenness = "Betweenness",
           closeness = "Closeness", outStrength = "Out-strength", inStrength = "In-strength")
  ifelse(m %in% names(map), map[m], m)
}

#' Summary statistics of an edge-accuracy bootstrap (mean/range of 95% CI widths).
stability_accuracy_stats <- function(b_acc) {
  if (is.null(b_acc)) return(NULL)
  summ <- tryCatch(summary(b_acc), error = function(e) NULL)
  if (is.null(summ)) return(NULL)
  cc <- ci_cols(summ)
  if (is.na(cc$lo) || is.na(cc$hi)) return(NULL)
  type_col <- intersect(c("type", "Type"), colnames(summ))[1]
  rows <- if (!is.na(type_col)) summ[!is.na(summ[[type_col]]) & summ[[type_col]] == "edge", , drop = FALSE] else summ
  if (nrow(rows) == 0) return(NULL)
  nz <- if ("mean" %in% colnames(rows)) !is.na(rows$mean) & abs(rows$mean) > 1e-6 else rep(TRUE, nrow(rows))
  # CI widths are summarised over the edges that are non-zero in the sample network
  w <- abs(rows[[cc$hi]] - rows[[cc$lo]])
  w_nz <- w[nz]
  if (length(w_nz) == 0) w_nz <- w
  list(n_edges = nrow(rows), n_nonzero = sum(nz),
       mean_width = mean(w_nz, na.rm = TRUE), min_width = min(w_nz, na.rm = TRUE), max_width = max(w_nz, na.rm = TRUE),
       B = length(b_acc$boots))
}

#' Draft Results sentences (plain text with citations, and HTML with links).
stability_results_text <- function(acc, cs, p) {
  out <- list(acc = NULL, cs = NULL, acc_html = NULL, cs_html = NULL)
  if (!is.null(acc)) {
    t <- sprintf(paste0("Edge-weight accuracy was assessed with %s non-parametric bootstrap samples. The mean width of the 95%% bootstrapped confidence intervals ",
                        "of the non-zero edges was %.3f (range %.3f\u2013%.3f), indicating that edge weights were estimated %s (Epskamp, Borsboom, & Fried, 2018)."),
                 format(acc$B, big.mark = ","), acc$mean_width, acc$min_width, acc$max_width,
                 if (acc$mean_width < 0.2) "with good precision" else if (acc$mean_width < 0.4) "with moderate precision" else "with limited precision")
    out$acc <- t; out$acc_html <- linkify_citations(t)
  }
  if (!is.null(cs) && length(cs) > 0) {
    vals <- vapply(names(cs), function(m) sprintf("%s (<i>CS</i> = %.2f)", tolower(.pretty_measure(m)), as.numeric(cs[[m]])), "")
    worst <- min(unlist(cs), na.rm = TRUE)
    verdict <- if (worst >= 0.5) "was good for all measures, exceeding both the minimum (0.25) and the preferred (0.50) recommended values"
               else if (worst >= 0.25) "was adequate, above the minimum of 0.25 but below the preferred 0.50 for at least one measure, so rankings are interpreted with caution"
               else "was poor (below 0.25) for at least one measure, so rankings for that measure are not interpreted"
    t <- sprintf("Centrality stability, assessed with case-dropping subset bootstrapping, %s: %s (Epskamp, Borsboom, & Fried, 2018).",
                 verdict, paste(vals, collapse = "; "))
    out$cs <- gsub("</?i>", "", t)
    out$cs_html <- linkify_citations_keep_tags(t)
  }
  out
}

#' linkify_citations() escapes HTML; this variant lets the simple <i> tags used in
#' generated sentences through.
linkify_citations_keep_tags <- function(text) {
  html <- linkify_citations(text)
  gsub("&lt;(/?)i&gt;", "<\\1i>", html)
}

#' The two APA tables (HTML strings, NULL when the underlying bootstrap has not run).
stability_tables <- function(p, acc, cs, B_stab = NULL) {
  method_lbl <- switch(as.character(p$method %||% ""), ebicglasso = "EBICglasso", EBICglasso = "EBICglasso",
                       pcor = "Partial correlations", cor = "Correlations", mgm = "Mixed graphical model",
                       as.character(p$method %||% "\u2014"))
  t1 <- if (!is.null(acc)) apa_table_string(
    "Table 1", "Edge-Weight Accuracy From Non-Parametric Bootstrapping",
    headers = c("Statistic", "Value"),
    rows = list(
      c("Estimation method", html_esc(method_lbl)),
      c("Sample size (<i>N</i>)", as.character(p$n %||% "\u2014")),
      c("Number of nodes", as.character(p$p %||% "\u2014")),
      c("Bootstrap samples (<i>B</i>)", format(acc$B, big.mark = ",")),
      c("Non-zero edges / possible edges", sprintf("%d / %d", acc$n_nonzero, acc$n_edges)),
      c("Mean width of 95% CI", sprintf("%.3f", acc$mean_width)),
      c("Range of 95% CI widths", sprintf("%.3f\u2013%.3f", acc$min_width, acc$max_width))
    ),
    note = paste0("CI = bootstrapped percentile confidence interval; widths are summarised over edges that are non-zero in the sample network. ",
                  "Precision is judged by interval width rather than by whether an interval includes zero (Burger et al., 2023). ",
                  "Non-parametric bootstrap following Epskamp, Borsboom, & Fried (2018).")
  ) else NULL
  t2 <- if (!is.null(cs) && length(cs) > 0) apa_table_string(
    "Table 2", "Centrality Stability From Case-Dropping Subset Bootstrapping",
    headers = c("Centrality measure", "<i>CS</i>-coefficient", "Interpretation"),
    rows = lapply(names(cs), function(m) c(.pretty_measure(m), sprintf("%.2f", as.numeric(cs[[m]])),
                                            sub(" \u2014.*$", "", cs_interpretation(as.numeric(cs[[m]]))))),
    note = paste0("<i>CS</i>-coefficient = the maximum proportion of cases that can be dropped so that, with 95% probability, the correlation between the ",
                  "original and subset centrality orderings remains at least .70",
                  if (!is.null(B_stab)) sprintf(" (%s case-dropping samples)", format(B_stab, big.mark = ",")) else "",
                  ". <i>CS</i> \u2265 .50 = good; .25\u2013.49 = adequate, interpret with caution; < .25 = do not interpret (Epskamp, Borsboom, & Fried, 2018).")
  ) else NULL
  # linkify citations inside notes
  fix <- function(x) if (is.null(x)) NULL else gsub("&lt;(/?)i&gt;", "<\\1i>", linkify_citations(x))
  list(acc = fix(t1), cs = fix(t2))
}

#' Self-contained, print-friendly HTML report of the stability analyses.
stability_report_html <- function(p, b_acc, b_stab, cs, B_stab, ci_args = list(), stab_measures = NULL, stab_colors = NULL) {
  acc <- stability_accuracy_stats(b_acc)
  tbl <- stability_tables(p, acc, cs, B_stab)
  txt <- stability_results_text(acc, cs, p)
  method_lbl <- as.character(p$method %||% "not recorded")

  fig_acc <- if (!is.null(b_acc)) {
    n_edges <- if (!is.null(acc)) max(acc$n_nonzero, 6) else 20
    html_figure("Figure 1", "Bootstrapped 95% Confidence Intervals of Edge Weights",
                png_data_uri(function() do.call(draw_ci_plot, c(list(b_acc), ci_args)),
                             width = 7, height = min(12, max(4, 0.19 * n_edges + 1.5))),
                note = "Points show the sample edge weights, bars the 95% percentile bootstrap intervals; green points indicate intervals that exclude zero.")
  } else ""
  fig_cs <- if (!is.null(b_stab)) {
    meas <- stab_measures %||% intersect(c("strength", "expectedInfluence"), names(cs))
    cmap <- stab_colors[intersect(names(stab_colors), meas)]
    html_figure("Figure 2", "Correlation Between Original and Case-Dropped Centrality Orderings",
                png_data_uri(function() {
                  pl <- plot(b_stab, statistics = meas)
                  if (inherits(pl, "ggplot") && length(cmap) > 0) pl <- pl + ggplot2::scale_color_manual(values = cmap)
                  print(pl)
                }, width = 7, height = 4.5),
                note = "Lines show the mean correlation with the full-sample ordering as increasing proportions of cases are dropped; the CS-coefficient is where the correlation falls below .70.")
  } else ""

  params <- paste0('<table class="plain">',
    sprintf("<tr><td>Estimation method</td><td>%s</td></tr>", html_esc(method_lbl)),
    sprintf("<tr><td>Sample size (N)</td><td>%s</td></tr>", html_esc(p$n %||% "not recorded")),
    sprintf("<tr><td>Number of nodes</td><td>%s</td></tr>", html_esc(p$p %||% "not recorded")),
    if (!is.null(acc)) sprintf("<tr><td>Edge bootstrap samples</td><td>%s</td></tr>", format(acc$B, big.mark = ",")) else "",
    if (!is.null(B_stab) && !is.null(cs)) sprintf("<tr><td>Case-dropping bootstrap samples</td><td>%s</td></tr>", format(B_stab, big.mark = ",")) else "",
    "</table>")

  methods_p <- paste0("<p>", linkify_citations(paste0(
    "Edge-weight accuracy was evaluated with non-parametric case bootstrapping, and centrality stability with case-dropping subset bootstrapping ",
    "(Epskamp, Borsboom, & Fried, 2018). Following Burger et al. (2023), the number of bootstrap samples, the interval width statistics and the ",
    "correlation-stability (CS) coefficient for every interpreted centrality measure are reported.")), "</p>")

  body <- paste0(
    "<h2>Analysis settings</h2>", params,
    "<h2>Methods</h2>", methods_p,
    "<h2>Results</h2>",
    if (!is.null(txt$acc_html)) paste0("<h3>Edge-weight accuracy</h3><p>", txt$acc_html, "</p>") else "<p><i>The edge-weight bootstrap has not been run.</i></p>",
    if (!is.null(tbl$acc)) tbl$acc else "", fig_acc,
    if (!is.null(txt$cs_html)) paste0("<h3>Centrality stability</h3><p>", txt$cs_html, "</p>") else "<p><i>The case-dropping bootstrap has not been run.</i></p>",
    if (!is.null(tbl$cs)) tbl$cs else "", fig_cs,
    "<h2>Interpretation guide</h2>",
    "<p>", linkify_citations("Narrow confidence intervals indicate precisely estimated edges; judge precision by interval width rather than by whether an interval includes zero, because regularisation shrinks weak edges to exactly zero (Burger et al., 2023). A CS-coefficient of at least .50 supports interpreting centrality rankings, .25 to .49 supports cautious interpretation, and below .25 means the ranking should not be interpreted (Epskamp, Borsboom, & Fried, 2018)."), "</p>"
  )
  report_document("Network Accuracy and Stability Report", body,
                  subtitle = paste0("Generated ", format(Sys.Date(), "%d %B %Y")),
                  ref_keys = c("epskamp_bootnet", "burger_reporting_standards"))
}
