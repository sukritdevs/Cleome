# Module 5 — Centrality Analysis

# Human-readable strip titles for each measure key
CENT_LABELS <- c(
  "Strength"               = "Strength",
  "ExpectedInfluence"      = "Expected\nInfluence\n(1-step)",
  "ExpectedInfluence2step" = "Expected\nInfluence\n(2-step)",
  "Betweenness"            = "Betweenness",
  "Closeness"              = "Closeness"
)

# Expected-Influence-family measures — these share their OWN raw/z toggle
# (scale_z_ei), independent of the Strength/Betweenness/Closeness toggle
# (scale_z). See Burger et al. (2023) on reporting raw EI alongside z-scores.
EI_MEASURES <- c("ExpectedInfluence", "ExpectedInfluence2step")

# Writes/overwrites the "Centrality measure scaling" decision-log entry for
# the CURRENT scale_mode/scale_mode_ei input values. Top-level (not nested in
# centralityServer) so it can be called both right after Calculate Centrality
# runs AND from a separate observer that fires whenever the user toggles the
# raw/z/both display afterward — mod_decisionlog.R's compliance check reads
# this exact entry to decide whether "both raw and z-standardised Expected
# Influence" have been examined this session, so it must be kept in sync with
# every display toggle, not just the scaling active at compute time (that
# mismatch was the root cause of the check firing a false "Only one scaling
# considered" warning even after a user had viewed both).
log_centrality_scaling_choice <- function(rv, input) {
  mode_label <- function(m) switch(m, raw = "raw", z = "z-standardised",
                                    both = "both raw and z-standardised shown")
  scale_mode_now    <- input$scale_mode    %||% "raw"
  scale_mode_ei_now <- input$scale_mode_ei %||% "both"
  choice_txt <- paste0(
    "Strength/Betweenness/Closeness: ", mode_label(scale_mode_now),
    "; Expected Influence (1-step & 2-step): ", mode_label(scale_mode_ei_now)
  )
  log_decision(
    rv, step = "Centrality", decision = "Centrality measure scaling",
    choice = choice_txt,
    rationale = paste(
      "Z-scores allow direct visual comparison across measures with different scales;",
      "raw units preserve each measure's original metric. Expected Influence scaling is",
      "controlled independently from Strength/Betweenness/Closeness so raw Expected",
      "Influence can be reported alongside or instead of z-scores (Burger et al., 2023)."
    ),
    citation_keys = c("robinaugh_ei", "bringmann_centrality")
  )
}

# ── Shared helper: compute node order ─────────────────────────────────────────
# Returns a character vector of node names in the desired display order
# (bottom → top in the ladder plot, i.e. index 1 = bottom of chart).
compute_node_order <- function(nodes, df_wide,
                                sort_by, sort_dir,
                                community_membership, community_labels) {

  ascending <- (sort_dir %||% "asc") == "asc"

  if (sort_by == "community" &&
      !is.null(community_membership) && !is.null(community_labels) &&
      length(community_membership) == length(nodes)) {

    comm <- community_labels[community_membership]
    names(comm) <- nodes

    # Within each community sort by Strength (fallback to row order)
    primary <- if ("Strength" %in% colnames(df_wide)) df_wide$Strength else seq_along(nodes)
    names(primary) <- nodes

    ord <- order(comm[nodes],
                 if (ascending) primary[nodes] else -primary[nodes])
    return(nodes[ord])
  }

  if (sort_by == "alpha") {
    s <- sort(nodes)
    return(if (ascending) s else rev(s))
  }

  if (sort_by == "none") {
    return(if (ascending) nodes else rev(nodes))
  }

  # Sort by a specific measure column
  if (sort_by %in% colnames(df_wide)) {
    vals         <- setNames(as.numeric(df_wide[[sort_by]]), nodes)
    vals[is.na(vals)] <- 0
    sorted_names <- names(sort(vals, decreasing = !ascending))
    return(sorted_names)
  }

  nodes   # fallback
}

# ── Ladder plot builder (used by both renderPlot and download handlers) ────────
# `mode`    controls raw-vs-z-vs-both for Strength / Betweenness / Closeness.
# `mode_ei` controls raw-vs-z-vs-both for the Expected-Influence family
#           (ExpectedInfluence, ExpectedInfluence2step) independently.
# Each is one of "raw", "z", "both" — "both" renders TWO panels for that
# measure (one raw, one z-scored) side by side rather than forcing a choice.
# `cb_safe` when TRUE, colours points by sign (positive/negative) using
#           the Okabe-Ito colorblind-safe palette instead of the single
#           `line_colour` picker value.
build_centrality_ladder <- function(df_wide, measures, node_order,
                                     mode = c("z", "raw", "both"),
                                     mode_ei = c("z", "raw", "both"),
                                     text_size, point_size, line_width,
                                     line_colour = "black", cb_safe = FALSE) {
  mode    <- match.arg(mode)
  mode_ei <- match.arg(mode_ei)
  if (length(measures) == 0 || nrow(df_wide) == 0) return(NULL)

  node_order <- node_order[node_order %in% df_wide$Node]

  pos_colour <- unname(CB_SAFE_PALETTE["blue"])
  neg_colour <- unname(CB_SAFE_PALETTE["orange"])

  # Expand each requested measure into one or two "panel specs" depending on
  # its family's mode. "both" produces a raw spec AND a z spec for the same
  # measure so they render as separate side-by-side panels instead of
  # forcing a single either/or choice.
  panel_specs <- unlist(lapply(measures, function(m) {
    is_ei    <- m %in% EI_MEASURES
    fam_mode <- if (is_ei) mode_ei else mode
    if (fam_mode == "both") {
      list(list(col = m, is_z = FALSE), list(col = m, is_z = TRUE))
    } else {
      list(list(col = m, is_z = (fam_mode == "z")))
    }
  }), recursive = FALSE)

  panels <- lapply(panel_specs, function(spec) {
    m    <- spec$col
    vals <- df_wide[[m]]
    if (is.null(vals) || all(is.na(vals))) return(NULL)

    normalize_m <- isTRUE(spec$is_z)
    v <- as.numeric(vals)
    if (normalize_m) {
      s <- sd(v, na.rm = TRUE)
      v <- if (!is.na(s) && s > 0) (v - mean(v, na.rm = TRUE)) / s
           else v - mean(v, na.rm = TRUE)
    }

    panel_df <- data.frame(
      Node  = df_wide$Node,
      Value = v,
      stringsAsFactors = FALSE
    )
    panel_df$Node <- factor(panel_df$Node, levels = node_order)
    panel_df <- panel_df[order(as.integer(panel_df$Node)), ]
    panel_df$Sign <- ifelse(panel_df$Value >= 0, "Positive", "Negative")

    p <- ggplot(panel_df, aes(x = Value, y = Node, group = 1))

    if (isTRUE(cb_safe)) {
      p <- p +
        geom_path(colour = "grey45", linewidth = line_width) +
        geom_point(aes(colour = Sign), size = point_size) +
        scale_colour_manual(
          values = c(Positive = pos_colour, Negative = neg_colour),
          guide  = "none"
        )
    } else {
      p <- p +
        geom_path(colour = line_colour, linewidth = line_width) +
        geom_point(colour = line_colour, size = point_size)
    }

    p +
      geom_vline(xintercept = 0, colour = "grey55",
                 linewidth = 0.35, linetype = "dashed") +
      labs(x = NULL, y = NULL,
           title    = CENT_LABELS[m] %||% m,
           subtitle = if (normalize_m) "z-score" else "raw") +
      theme_bw(base_size = text_size) +
      theme(
        panel.grid.major   = element_blank(),
        panel.grid.minor   = element_blank(),
        plot.title         = element_text(face = "bold", size = text_size,
                                          hjust = 0.5, lineheight = 0.9),
        plot.subtitle      = element_text(size = max(6, text_size - 2), hjust = 0.5,
                                          colour = "grey40"),
        axis.text.y        = element_text(size = text_size - 1),
        # axis.text.x and the bottom plot margin were too tight for raw
        # (unstandardised) values — raw Expected Influence/Strength can run
        # to more digits or a wider numeric range than a z-score's -3..3,
        # and the previous 4pt bottom margin left the x-axis tick labels
        # (and, on the combined figure, the shared caption below) clipped
        # against the bottom edge of the plotting device specifically when
        # viewing raw units. Bottom margin increased and x-axis text given
        # its own top margin for breathing room.
        axis.text.x        = element_text(size = text_size - 1, margin = margin(t = 4)),
        plot.margin        = margin(t = 4, r = 8, b = 12, l = 4)
      )
  })

  panels <- Filter(Negate(is.null), panels)
  if (length(panels) == 0) return(NULL)

  any_z   <- any(vapply(panel_specs, function(s) isTRUE(s$is_z), logical(1)))
  any_raw <- any(vapply(panel_specs, function(s) !isTRUE(s$is_z), logical(1)))

  x_lab <- if (any_z && any_raw) {
    "Centrality (raw and z-standardised — see panel subtitles)"
  } else if (any_z) {
    "Standardised Centrality (z-score)"
  } else {
    "Centrality (raw)"
  }

  combined <- if (length(panels) == 1) panels[[1]]
              else patchwork::wrap_plots(panels, nrow = 1)

  combined +
    patchwork::plot_annotation(
      caption = x_lab,
      theme   = theme(
        plot.caption = element_text(hjust = 0.5, size = text_size - 1,
                                    colour = "grey40", margin = margin(t = 6)),
        # Reserves room at the bottom of the WHOLE combined figure for the
        # caption above — without this, a device height sized for the
        # per-panel content alone (see the fixed height = 700 / PNG height
        # below) can clip the caption's last line, which is what "bottom of
        # the image cut off" looked like in practice.
        plot.margin  = margin(t = 6, r = 10, b = 14, l = 10)
      )
    )
}

# ── UI ────────────────────────────────────────────────────────────────────────
centralityUI <- function(id) {
  ns <- NS(id)

  tagList(
    page_header("centrality"),
    uiOutput(ns("no_network_msg")),

    layout_sidebar(
      sidebar = sidebar(
        width = 280,
        open  = TRUE,

        # ── Manual trigger — mirrors Steps 5/7/9's explicit Run/Calculate
        # button pattern rather than firing silently whenever the network
        # changes, so it's unambiguous when centrality has (or hasn't) been
        # computed and any error surfaces as a visible notification.
        actionButton(ns("run_centrality"), "Calculate Centrality",
                     class = "btn-primary w-100", icon = icon("play")),
        uiOutput(ns("centrality_status")),
        tags$hr(),

        # ── Measure selection ─────────────────────────────────────────────
        tags$b("Measures to display:"),
        checkboxGroupInput(
          ns("measures"), NULL,
          choices = c(
            "Strength"                    = "Strength",
            "Expected Influence (1-step)" = "ExpectedInfluence",
            "Expected Influence (2-step)" = "ExpectedInfluence2step"
          ),
          selected = c("Strength", "ExpectedInfluence")
        ),

        div(
          class = "alert alert-danger p-2 small mt-1",
          checkboxInput(
            ns("show_advanced"),
            tags$span(tags$b("⚠ Show unstable measures"),
                      tags$br(),
                      tags$small("Betweenness & Closeness")),
            value = FALSE
          )
        ),

        conditionalPanel(
          condition = paste0("input['", ns("show_advanced"), "']"),
          checkboxGroupInput(
            ns("advanced_measures"), "Advanced (use with caution):",
            choices = c("Betweenness" = "Betweenness",
                        "Closeness"   = "Closeness")
          ),
          div(class = "alert alert-danger small p-2",
              "Only interpret if CS-coefficient ≥ 0.50 and N > 500.")
        ),

        tags$hr(),

        # ── Sort controls ─────────────────────────────────────────────────
        tags$b("Node ordering:"),
        selectInput(
          ns("sort_by"), "Sort by:",
          choices = c(
            "Strength"                    = "Strength",
            "Expected Influence (1-step)" = "ExpectedInfluence",
            "Expected Influence (2-step)" = "ExpectedInfluence2step",
            "Community / Scale"           = "community",
            "Alphabetical"                = "alpha",
            "Original variable order"     = "none"
          ),
          # Default to original variable order — matches the classic centrality-
          # plot style used in this researcher's published figures. Value-sorted
          # options remain available and are not removed.
          selected = "none"
        ),
        radioButtons(
          ns("sort_dir"), NULL,
          choices  = c("Highest at top ↑"  = "asc",
                       "Lowest at top ↓"   = "desc"),
          selected = "asc",
          inline   = TRUE
        ),

        tags$hr(),

        # ── Visual controls ───────────────────────────────────────────────
        tags$b("Visual options:"),
        radioButtons(
          ns("scale_mode"), "Strength/Betweenness/Closeness:",
          choices  = c("Raw"              = "raw",
                       "Standardised (z)" = "z",
                       "Both (side by side)" = "both"),
          selected = "raw", inline = TRUE
        ),
        radioButtons(
          ns("scale_mode_ei"), "Expected Influence (1-step & 2-step):",
          choices  = c("Raw"              = "raw",
                       "Standardised (z)" = "z",
                       "Both (side by side)" = "both"),
          selected = "both", inline = TRUE
        ),
        div(class = "small text-muted mb-2",
            "Raw scores are shown by default and Expected Influence is shown raw and standardised, following Burger et al. (2023). These two controls are independent — you can view raw Expected
             Influence alongside z-scored Strength, or vice versa. \"Both\"
             adds a second panel per measure so raw and z-scored versions
             appear side by side."),
        sliderInput(ns("axis_text"),   "Text size:",   6, 18, 11, 1),
        sliderInput(ns("point_size"),  "Point size:",  0.5, 5, 2, 0.5),
        sliderInput(ns("line_width"),  "Line width:",  0.2, 2.0, 0.7, 0.1),
        colourInput(ns("line_colour"), "Line colour:", value = "#000000"),
        checkboxInput(ns("cb_safe"),
                      "Colorblind-safe palette (Okabe-Ito) — overrides line colour",
                      value = FALSE)
      ),

      div(
        uiOutput(ns("stability_banner")),

        navset_card_tab(
          nav_panel(
            "Centrality Plot",
            icon = bsicons::bs_icon("graph-up"),
            # Static plotOutput — always in DOM
            # NOTE: height is intentionally a fixed pixel placeholder, not "auto".
            # renderPlot() below supplies a dynamic height = function(...) that
            # scales with node count; Shiny pushes that computed pixel height to
            # the client and overrides this initial value once the plot first
            # renders. Pairing a server-side dynamic height with UI-side
            # height = "auto" creates a client/server resize feedback loop
            # (the browser's CSS "auto" measurement triggers a new size report
            # to the server, which recomputes and resends a height, which
            # changes the "auto"-sized container again, forever) — this is what
            # caused the "cen-centrality_plot ... unexpected state" errors
            # flooding the browser console and starving other outputs from
            # updating. A fixed placeholder here avoids that loop entirely.
            # Height MUST match the renderPlot()'s own fixed `height = 760`
            # below exactly. This container also inherits the app-wide
            # `.shiny-plot-output { overflow: hidden; }` rule (www/custom.css)
            # — Shiny renders the underlying PNG at the server-side height
            # (760px) but only reserves this UI-side height for the visible
            # box; overflow:hidden then silently CROPS the bottom of the
            # image rather than scaling it down, which is exactly why the
            # plot looked cut off in the app but appeared complete when
            # opened directly (the raw 760px image itself was always fine).
            # A previous pass bumped the server height 700 -> 760 without
            # updating this placeholder to match, which reintroduced the
            # bug this comment is now warning against.
            plotOutput(ns("centrality_plot"), height = "760px"),
            div(
              class = "mt-2 d-flex gap-2",
              downloadButton(ns("dl_centrality_png"), "PNG",
                             class = "btn-sm btn-outline-secondary"),
              downloadButton(ns("dl_centrality_svg"), "SVG",
                             class = "btn-sm btn-outline-secondary"),
              downloadButton(ns("dl_centrality_csv"), "CSV",
                             class = "btn-sm btn-outline-secondary")
            )
          ),
          nav_panel(
            "Table",
            icon = bsicons::bs_icon("table"),
            DTOutput(ns("centrality_table")),
            downloadButton(ns("dl_centrality_xlsx"), "Excel",
                           class = "btn-sm btn-outline-secondary mt-2")
          )
        ),

        div(
          class = "mt-3",
          tags$h6("What the measures mean"),
          tags$dl(
            class = "cl-kv",
            tags$dt("Strength"),
            tags$dd("Sum of the absolute edge weights of a node. The most stable measure and the usual default for reporting (Opsahl et al., 2010)."),
            tags$dt("Expected Influence (1-step)"),
            tags$dd("Like strength but keeps the sign of each edge, so negative edges reduce it. Preferable when a network contains negative edges (Robinaugh, Millner, & McNally, 2016)."),
            tags$dt("Expected Influence (2-step)"),
            tags$dd("Extends 1-step EI to also count the influence a node has through its neighbours' own connections. Introduced together with 1-step EI by Robinaugh, Millner, & McNally (2016); it rests on stronger assumptions about how activation spreads, so interpret it more cautiously than 1-step EI."),
            tags$dt("Betweenness and Closeness"),
            tags$dd("Based on shortest paths. Often poorly stable in psychological data (Bringmann et al., 2019; Epskamp, Borsboom, & Fried, 2018), so only interpret them when their CS-coefficient supports it.")
          ),
          interpret_note(
            interpret = list(
              tags$p("A high value means a node is strongly connected within this network, not that it causes the others to change. Centrality is only worth interpreting when the case-dropping bootstrap on the Stability page gives CS \u2265 0.25 (preferably \u2265 0.50) for that measure."),
              tags$p(tags$b("Show raw scores, not only z-scores. "),
                     "z-scores (the qgraph default) rescale every measure to the same mean and spread, which can exaggerate the differences between indices and hides how much the raw values actually vary between nodes. Burger et al. (2023) therefore recommend reporting or plotting raw centrality scores, and warn in particular against z-scoring Expected Influence alone. Use the \u201cBoth\u201d option above to show the two side by side."),
              tags$p("Adjacent nodes in a ranking should not be assumed to differ reliably unless a bootstrapped difference test supports it (Burger et al., 2023).")
            ),
            report = "Expected influence was the centrality metric of record because the network contains negative edges (Robinaugh, Millner, & McNally, 2016). Node A had the highest expected influence (raw = 1.22), followed by node B (raw = 1.05); centrality stability was good (CS = 0.75; Epskamp, Borsboom, & Fried, 2018). Raw and standardised scores are shown in Figure X (Burger et al., 2023).",
            ref_keys = c("robinaugh_ei", "opsahl_centrality", "bringmann_centrality", "burger_reporting_standards", "hallquist_centrality")
          )
        )
      )
    )
  )
}

# ── Server ────────────────────────────────────────────────────────────────────
centralityServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Gate message ─────────────────────────────────────────────────────────
    output$no_network_msg <- renderUI({
      if (is.null(rv$network_object))
        div(class = "alert alert-info", icon("info-circle"),
            " Estimate a network in Estimate first.")
    })

    # ── Stability banner (also includes stale-result detection) ──────────────
    output$stability_banner <- renderUI({
      if (is.null(rv$network_object)) return(NULL)

      stale <- !is.null(rv$centrality_df) &&
               !is.null(rv$centrality_est_id) &&
               rv$centrality_est_id != (rv$estimation_id %||% 0L)

      cs_block <- if (is.null(rv$cs_coefficients)) {
        div(class = "alert alert-info d-flex gap-2 align-items-start py-2 mb-2",
            tags$i(class = "bi bi-info-circle-fill mt-1"),
            tags$small(tags$b("Tip: "),
                       "Run Bootstrap Stability before interpreting rankings."))
      } else {
        div(
          class = "alert alert-secondary d-flex gap-2 align-items-start py-2 mb-2",
          tags$i(class = "bi bi-shield-check mt-1"),
          div(class = "flex-grow-1",
              tags$small(tags$b("CS-coefficients: ")),
              lapply(names(rv$cs_coefficients), function(m)
                tags$span(class = "me-2",
                          tags$small(m, ": "),
                          stability_badge(rv$cs_coefficients[[m]]))))
        )
      }

      tagList(
        if (stale) stale_banner("Centrality results") else NULL,
        cs_block,
        mgm_unsigned_note(rv, "Expected Influence (1-step and 2-step)")
      )
    })

    outputOptions(output, "stability_banner", suspendWhenHidden = FALSE)

    # ── Compute centrality (button-triggered) ─────────────────────────────────
    # Previously an auto-firing reactive() that recomputed silently whenever
    # rv$network_object changed. Converted to the same explicit Run/Calculate
    # pattern already used by Steps 5, 7, and 9 (reactiveVal + observeEvent)
    # so it's unambiguous whether centrality has been computed yet, and any
    # failure surfaces as a visible notification + status message rather than
    # an invisible reactive that silently never fires or silently re-fires.
    # centrality_data() is still called exactly like a reactive() by every
    # downstream consumer (node_order_r, centrality_plot, centrality_table,
    # download handlers) — reactiveVal's getter has the same call syntax, so
    # no other code below needed to change.
    centrality_data <- reactiveVal(NULL)

    output$centrality_status <- renderUI({
      if (is.null(centrality_data())) {
        div(class = "text-muted small mt-2", "Not calculated yet.")
      } else {
        div(class = "alert alert-success small mt-2 p-2",
            icon("check"), " Centrality computed.")
      }
    })

    observeEvent(input$run_centrality, {
      req(rv$network_object)
      wm    <- rv$weight_matrix
      nodes <- rv$node_names %||% colnames(wm)

      tryCatch({
        # Use the already-extracted plain weight matrix (wm, above), NOT
        # rv$network_object directly. rv$network_object is the raw per-method
        # fitted object — a bootnet::estimateNetwork list for ebicglasso/
        # pcor/cor, an IsingFit list for ising, an mgm fit for mgm, a BGGM
        # fit for bggm (see mod_estimation.R's extract_weight_matrix(), which
        # already unpacks every one of these into a plain matrix). qgraph::
        # centrality_auto() expects a qgraph object or a plain adjacency
        # matrix — feeding it the raw fitted object instead of the matrix
        # that's already sitting in `wm` is why this could error or return
        # garbage depending on which estimation method was used, even though
        # the network itself estimated successfully.
        cen <- qgraph::centrality_auto(wm)
        nc  <- cen$node.centrality

        get_col <- function(nc, ...) {
          col <- intersect(names(nc), c(...))[1]
          if (length(col) == 1 && !is.na(col)) nc[[col]] else rep(NA_real_, length(nodes))
        }

        df <- data.frame(
          Node              = nodes,
          Strength          = get_col(nc, "Strength", "strength"),
          ExpectedInfluence = get_col(nc, "OutExpectedInfluence",
                                      "ExpectedInfluence", "expectedInfluence"),
          Betweenness       = get_col(nc, "Betweenness", "betweenness"),
          Closeness         = get_col(nc, "Closeness",   "closeness"),
          stringsAsFactors  = FALSE
        )

        # 2-step Expected Influence: not returned by centrality_auto — compute from
        # weight matrix directly.  EI2_i = sum_j w_{ij} * EI1_j = (W %*% EI1)[i]
        wm_loc <- rv$weight_matrix
        if (!is.null(wm_loc) && nrow(wm_loc) == length(nodes)) {
          ei1 <- df$ExpectedInfluence
          if (!all(is.na(ei1))) {
            df$ExpectedInfluence2step <- as.numeric(wm_loc %*% matrix(ei1, ncol = 1))
          } else {
            # fallback: compute 1-step from weight matrix too
            ei1_fb <- colSums(wm_loc, na.rm = TRUE)
            df$ExpectedInfluence      <- ei1_fb
            df$ExpectedInfluence2step <- as.numeric(wm_loc %*% matrix(ei1_fb, ncol = 1))
          }
        } else {
          df$ExpectedInfluence2step <- rep(NA_real_, length(nodes))
        }

        rv$centrality_df    <- df
        rv$centrality_est_id <- rv$estimation_id %||% 0L

        # Use isolate() so the COMPUTATION itself doesn't newly depend on
        # scale_mode / scale_mode_ei — it should only re-run on button click.
        # The decision-LOG entry, however, is re-written by the separate
        # observeEvent(list(input$scale_mode, input$scale_mode_ei), ...)
        # below every time the user toggles the raw/z/both display — not just
        # here at compute time — so the compliance check in mod_decisionlog.R
        # (which reads this exact log entry) reflects every scaling the user
        # has actually looked at in this session, not just whichever one was
        # selected the moment the Calculate button was last clicked.
        log_centrality_scaling_choice(rv, input)

        centrality_data(df)
        showNotification("Centrality computed.", type = "message")
      }, error = function(e) {
        showNotification(paste("Centrality error:", e$message), type = "error", duration = NULL)
        centrality_data(NULL)
      })
    })

    # Re-write the "Centrality measure scaling" decision-log entry every time
    # the user toggles the raw/z/both display, not just when Calculate
    # Centrality is (re-)run. Gated on centrality_data() already existing so
    # this never logs a scaling choice before there's any centrality to
    # describe. See log_centrality_scaling_choice()'s comment for why this
    # observer exists (root cause of the false "only one EI scaling
    # considered" compliance warning).
    observeEvent(list(input$scale_mode, input$scale_mode_ei), {
      req(centrality_data())
      log_centrality_scaling_choice(rv, input)
    }, ignoreInit = TRUE)

    # ── Resolved node order (reactive — depends on sort inputs) ───────────────
    node_order_r <- reactive({
      df <- centrality_data()
      req(df)
      nodes <- df$Node
      compute_node_order(
        nodes              = nodes,
        df_wide            = df,
        sort_by            = input$sort_by   %||% "none",
        sort_dir           = input$sort_dir  %||% "asc",
        community_membership = rv$community_membership,
        community_labels     = rv$community_labels
      )
    })

    # ── renderPlot ────────────────────────────────────────────────────────────
    output$centrality_plot <- renderPlot({
      df <- centrality_data()
      if (is.null(df)) {
        plot.new(); text(0.5, 0.5, "Click \"Calculate Centrality\" in the sidebar.", col = "grey50")
        return(invisible())
      }

      all_measures <- c(
        input$measures %||% c("Strength", "ExpectedInfluence"),
        if (isTRUE(input$show_advanced)) input$advanced_measures
      )
      all_measures <- intersect(all_measures, colnames(df))
      if (length(all_measures) == 0) all_measures <- "Strength"

      p <- tryCatch(
        build_centrality_ladder(
          df_wide      = df,
          measures     = all_measures,
          node_order   = node_order_r(),
          mode         = input$scale_mode     %||% "raw",
          mode_ei      = input$scale_mode_ei  %||% "both",
          text_size    = input$axis_text          %||% 11,
          point_size   = input$point_size         %||% 2,
          line_width   = input$line_width         %||% 0.7,
          line_colour  = input$line_colour        %||% "#000000",
          cb_safe      = isTRUE(input$cb_safe      %||% FALSE)
        ),
        error = function(e) {
          plot.new()
          text(0.5, 0.5, paste("Plot error:", conditionMessage(e)), cex = 0.9, col = "red")
          NULL
        }
      )

      # build_centrality_ladder() returns NULL when there's no plottable data
      # (e.g. no measures selected, or every value NA) — previously this left
      # renderPlot with literally nothing drawn (no plot.new(), no message),
      # which renders as a blank white panel indistinguishable from a broken
      # output. Always draw SOMETHING so "blank" only ever means "genuinely
      # nothing to show", never "silently failed".
      if (!is.null(p)) {
        print(p)
      } else {
        plot.new()
        text(0.5, 0.5, "No plottable data for the selected measure(s).", cex = 1, col = "grey40")
      }
    },
    # res = 96 matches screen DPI → sharp rendering.
    # NOTE: height is intentionally a fixed number, not a function(). A
    # server-side height=function(...) makes Shiny push a computed pixel
    # height to the client on every single render, regardless of what the
    # UI-side plotOutput() placeholder says. Combined with
    # suspendWhenHidden = FALSE (removed below) forcing this plot to keep
    # recalculating even while its tab is hidden/off-screen, the client's
    # output-state binding got wedged and every subsequent server message
    # for this output tripped a "sent a message ... but the output is in
    # an unexpected state" error, flooding the browser console and
    # starving other outputs (e.g. estimation_status) from applying their
    # updates. A fixed height removes this resize-message channel entirely.
    res    = 96,
    # Bumped from 700 — "Both" mode can add a second panel per measure and
    # the combined figure's caption now reserves its own margin (see
    # build_centrality_ladder()); the extra height keeps that caption from
    # competing with the per-panel plot area for space.
    height = 760)

    # Mirrors the current display settings into rv so mod_reporting.R's
    # figure bundle can reconstruct the EXACT plot shown here (same
    # measures, scaling mode, sort, colours, sizes) instead of a separately
    # hardcoded look — this is what caused downloaded bundle figures to not
    # match the live screen. Deliberately a plain observe(), not folded into
    # centrality_plot's own renderPlot, so a settings change alone doesn't
    # need to wait for/trigger a plot re-render to be captured, and vice versa.
    observe({
      rv$centrality_display_settings <- list(
        measures    = c(input$measures %||% c("Strength", "ExpectedInfluence"),
                         if (isTRUE(input$show_advanced)) input$advanced_measures),
        # Raw components of `measures` above, kept alongside the derived
        # combined vector so restore_ui_state() (below) can push each
        # checkbox-group widget back to its own exact saved selection
        # rather than guessing which entries of the combined list came from
        # which control.
        raw_measures          = input$measures %||% c("Strength", "ExpectedInfluence"),
        raw_advanced_measures = input$advanced_measures,
        show_advanced          = isTRUE(input$show_advanced),
        mode        = input$scale_mode     %||% "raw",
        mode_ei     = input$scale_mode_ei  %||% "both",
        sort_by     = input$sort_by  %||% "none",
        sort_dir    = input$sort_dir %||% "asc",
        text_size   = input$axis_text   %||% 11,
        point_size  = input$point_size  %||% 2,
        line_width  = input$line_width  %||% 0.7,
        line_colour = input$line_colour %||% "#000000",
        cb_safe     = isTRUE(input$cb_safe %||% FALSE)
      )
    })

    # Restores every sidebar control above from a loaded project/autosave —
    # see R/helpers/ui_state.R's header comment for why this is needed (the
    # observer above already made sure rv$centrality_display_settings holds
    # the exact saved values; without this, the actual widgets — and thus
    # the plot, including node ORDER — would silently revert to defaults on
    # reload even though the centrality computation itself was restored).
    observeEvent(rv$ui_restore_token, {
      # restore_ui_state() expects saved-VALUE names to match the spec's
      # names — the saved list uses raw_measures/raw_advanced_measures for
      # the two checkbox groups (to disambiguate from the derived `measures`
      # field above), so build the values list with matching names rather
      # than passing rv$centrality_display_settings straight through.
      vals <- rv$centrality_display_settings
      req(vals)
      restore_ui_state(session, ns, list(
        measures          = vals$raw_measures,
        show_advanced     = vals$show_advanced,
        advanced_measures = vals$raw_advanced_measures,
        sort_by           = vals$sort_by,
        sort_dir          = vals$sort_dir,
        scale_mode        = vals$mode,
        scale_mode_ei     = vals$mode_ei,
        axis_text         = vals$text_size,
        point_size        = vals$point_size,
        line_width        = vals$line_width,
        line_colour       = vals$line_colour,
        cb_safe           = vals$cb_safe
      ), list(
        measures          = "checkboxGroup",
        show_advanced     = "checkbox",
        advanced_measures = "checkboxGroup",
        sort_by           = "select",
        sort_dir          = "radio",
        scale_mode        = "radio",
        scale_mode_ei     = "radio",
        axis_text         = "slider",
        point_size        = "slider",
        line_width        = "slider",
        line_colour       = "colour",
        cb_safe           = "checkbox"
      ))
    }, ignoreInit = TRUE)

    # ── Table ─────────────────────────────────────────────────────────────────
    output$centrality_table <- renderDT({
      df <- centrality_data()
      req(df)

      all_measures <- c(
        input$measures %||% c("Strength", "ExpectedInfluence"),
        if (isTRUE(input$show_advanced)) input$advanced_measures
      )
      cols <- intersect(c("Node", all_measures), colnames(df))
      df_show <- df[, cols, drop = FALSE]

      # Apply same node order as plot
      ord <- node_order_r()
      df_show$Node <- factor(df_show$Node, levels = rev(ord))  # rev: table top = highest
      df_show <- df_show[order(df_show$Node, decreasing = FALSE), ]
      df_show$Node <- as.character(df_show$Node)
      df_show[, -1] <- round(df_show[, -1], 3)

      # Add community column if available
      nodes <- df$Node
      if (!is.null(rv$community_labels) && !is.null(rv$community_membership) &&
          length(rv$community_membership) == length(nodes)) {
        comm_map <- setNames(rv$community_labels[rv$community_membership], nodes)
        df_show$Community <- comm_map[df_show$Node]
      }

      datatable(df_show, rownames = FALSE,
                options = list(pageLength = 30, dom = "ft"),
                class = "compact stripe hover")
    })

    # ── Downloads ─────────────────────────────────────────────────────────────
    make_dl_centrality <- function() {
      df <- centrality_data()
      if (is.null(df)) return(NULL)

      all_measures <- c(
        input$measures %||% c("Strength", "ExpectedInfluence"),
        if (isTRUE(input$show_advanced)) input$advanced_measures
      )
      all_measures <- intersect(all_measures, colnames(df))
      if (length(all_measures) == 0) return(NULL)

      build_centrality_ladder(
        df_wide      = df,
        measures     = all_measures,
        node_order   = node_order_r(),
        mode         = input$scale_mode     %||% "raw",
        mode_ei      = input$scale_mode_ei  %||% "both",
        text_size    = input$axis_text          %||% 11,
        point_size   = input$point_size         %||% 2,
        line_width   = input$line_width         %||% 0.7,
        line_colour  = input$line_colour        %||% "#000000",
        cb_safe      = isTRUE(input$cb_safe      %||% FALSE)
      )
    }

    # Actual rendered panel count — "Both" mode draws TWO panels (raw + z)
    # for whichever measure(s) use it, so a plain length(input$measures)
    # undercounts panels whenever "Both" is active, which previously left
    # the downloaded PNG/SVG too narrow and squeezed/cut the extra panels.
    dl_panel_count <- function(all_measures) {
      sum(vapply(all_measures, function(m) {
        is_ei    <- m %in% EI_MEASURES
        fam_mode <- if (is_ei) (input$scale_mode_ei %||% "both") else (input$scale_mode %||% "raw")
        if (fam_mode == "both") 2L else 1L
      }, integer(1)))
    }

    output$dl_centrality_png <- downloadHandler(
      filename = function() fig_filename(rv, "centrality", "Centrality", "png"),
      content  = function(file) {
        p <- make_dl_centrality(); req(p)
        n  <- nrow(centrality_data())
        all_measures <- intersect(
          c(input$measures %||% c("Strength", "ExpectedInfluence"),
            if (isTRUE(input$show_advanced)) input$advanced_measures),
          colnames(centrality_data())
        )
        nm <- max(1L, dl_panel_count(all_measures))
        grDevices::png(file,
                       width  = 3.5 * nm + 2,
                       height = max(5, n * 0.25 + 2.2),
                       units  = "in", res = 300)
        print(p); grDevices::dev.off()
      }
    )
    output$dl_centrality_svg <- downloadHandler(
      filename = function() fig_filename(rv, "centrality", "Centrality", "svg"),
      content  = function(file) {
        p <- make_dl_centrality(); req(p)
        n  <- nrow(centrality_data())
        all_measures <- intersect(
          c(input$measures %||% c("Strength", "ExpectedInfluence"),
            if (isTRUE(input$show_advanced)) input$advanced_measures),
          colnames(centrality_data())
        )
        nm <- max(1L, dl_panel_count(all_measures))
        svglite::svglite(file,
                         width  = 3.5 * nm + 2,
                         height = max(5, n * 0.25 + 2.2))
        print(p); grDevices::dev.off()
      }
    )
    output$dl_centrality_csv <- downloadHandler(
      filename = function() table_filename(rv, "centrality", "Centrality", "csv"),
      content  = function(file) write.csv(centrality_data(), file, row.names = FALSE)
    )
    output$dl_centrality_xlsx <- downloadHandler(
      filename = function() table_filename(rv, "centrality", "Centrality", "xlsx"),
      content  = function(file) openxlsx::write.xlsx(centrality_data(), file)
    )

  })
}
