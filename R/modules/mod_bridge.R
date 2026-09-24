# Module 8 — Bridge Analysis

# Exact slot names returned by networktools::bridge() (verified empirically)
BRIDGE_SLOTS <- list(
  "bridge.strength"                  = "Bridge Strength",
  "bridge.expected.influence.1step"  = "Bridge Expected Influence (1-step)",
  "bridge.expected.influence.2step"  = "Bridge Expected Influence (2-step)",
  "bridge.betweenness"               = "Bridge Betweenness",
  "bridge.closeness"                 = "Bridge Closeness"
)

# Panel titles (short, two-line for compact display)
BRIDGE_STRIP_LABELS <- list(
  "bridge.strength"                  = "Bridge\nStrength",
  "bridge.expected.influence.1step"  = "Bridge\nEI (1-step)",
  "bridge.expected.influence.2step"  = "Bridge\nEI (2-step)",
  "bridge.betweenness"               = "Bridge\nBetweenness",
  "bridge.closeness"                 = "Bridge\nCloseness"
)

# Bridge Expected-Influence-family measures — these share their OWN raw/z/both
# control (bridge_scale_mode_ei), independent of the control used for Bridge
# Strength / Betweenness / Closeness (bridge_scale_mode).
BRIDGE_EI_MEASURES <- c("bridge.expected.influence.1step",
                        "bridge.expected.influence.2step")

# Shared node-ordering helper (same logic as centrality module)
bridge_node_order <- function(nodes, br, sort_by, sort_dir,
                               community_membership, community_labels) {
  ascending <- (sort_dir %||% "asc") == "asc"

  if (sort_by == "community" &&
      !is.null(community_membership) && !is.null(community_labels) &&
      length(community_membership) == length(nodes)) {

    comm <- setNames(community_labels[community_membership], nodes)
    primary_slot <- BRIDGE_SLOTS[["bridge.expected.influence.1step"]]
    primary_vals <- setNames(as.numeric(br[[primary_slot]] %||% seq_along(nodes)), nodes)

    ord <- order(comm[nodes],
                 if (ascending) primary_vals[nodes] else -primary_vals[nodes])
    return(nodes[ord])
  }

  if (sort_by == "alpha") {
    s <- sort(nodes)
    return(if (ascending) s else rev(s))
  }

  # Sort by a specific bridge measure (canonical key)
  if (sort_by %in% names(BRIDGE_SLOTS)) {
    slot_name <- BRIDGE_SLOTS[[sort_by]]
    vals      <- setNames(as.numeric(br[[slot_name]] %||% seq_along(nodes)), nodes)
    sorted    <- names(sort(vals, decreasing = !ascending))
    return(sorted)
  }

  if (ascending) nodes else rev(nodes)   # fallback: original order
}

# ── Plot builder (top-level — was previously nested inside bridgeServer,
# which meant mod_reporting.R's figure bundle could not actually call it
# despite comments claiming it did; "could not find function" would have
# been the real failure the first time that code path ran). Promoted here
# with community_membership/community_labels as explicit parameters instead
# of closing over rv directly, since a top-level function has no `rv` in
# scope. ──────────────────────────────────────────────────────────────────
# Ladder plot via patchwork: one ggplot per measure, combined side-by-side.
# Each panel has its own y-axis (node labels on EVERY panel).
# `mode`    controls raw-vs-z-vs-both for Bridge Strength/Betweenness/Closeness.
# `mode_ei` controls raw-vs-z-vs-both for Bridge EI (1-step & 2-step) independently.
# `cb_safe` when TRUE, colours points by sign using the Okabe-Ito
#           colorblind-safe palette instead of the hardcoded black.
build_bridge_ladder <- function(br, measures, nodes,
                                sort_by, sort_dir,
                                mode = c("z", "raw", "both"),
                                mode_ei = c("z", "raw", "both"),
                                text_size, point_size, line_width,
                                line_colour = "black", cb_safe = FALSE,
                                community_membership = NULL,
                                community_labels = NULL) {
  mode    <- match.arg(mode)
  mode_ei <- match.arg(mode_ei)
  node_order <- bridge_node_order(
    nodes                = nodes,
    br                   = br,
    sort_by              = sort_by,
    sort_dir             = sort_dir,
    community_membership = community_membership,
    community_labels     = community_labels
  )

  pos_colour <- unname(CB_SAFE_PALETTE["blue"])
  neg_colour <- unname(CB_SAFE_PALETTE["orange"])

  # Expand each requested measure into one or two panel specs — "both"
  # produces a raw spec AND a z spec for the same measure, rendered as
  # separate side-by-side panels instead of forcing a single choice.
  panel_specs <- unlist(lapply(measures, function(m) {
    is_ei    <- m %in% BRIDGE_EI_MEASURES
    fam_mode <- if (is_ei) mode_ei else mode
    if (fam_mode == "both") {
      list(list(col = m, is_z = FALSE), list(col = m, is_z = TRUE))
    } else {
      list(list(col = m, is_z = (fam_mode == "z")))
    }
  }), recursive = FALSE)

  panels <- lapply(panel_specs, function(spec) {
    m         <- spec$col
    slot_name <- BRIDGE_SLOTS[[m]]
    vals      <- br[[slot_name]]
    if (is.null(vals) || !is.numeric(vals) || length(vals) == 0) return(NULL)

    node_labels <- if (length(nodes) == length(vals)) nodes
                   else if (!is.null(names(vals))) names(vals)
                   else paste0("V", seq_along(vals))

    normalize_m <- isTRUE(spec$is_z)

    v <- as.numeric(vals)
    if (normalize_m) {
      s <- sd(v, na.rm = TRUE)
      v <- if (!is.na(s) && s > 0) (v - mean(v, na.rm = TRUE)) / s
           else v - mean(v, na.rm = TRUE)
    }

    panel_df <- data.frame(Node = node_labels, Value = v,
                           stringsAsFactors = FALSE)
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
           title    = BRIDGE_STRIP_LABELS[[m]] %||% m,
           subtitle = if (normalize_m) "z-score" else "raw") +
      theme_bw(base_size = text_size) +
      theme(
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        plot.title       = element_text(face = "bold", size = text_size,
                                        hjust = 0.5, lineheight = 0.9),
        plot.subtitle    = element_text(size = max(6, text_size - 2), hjust = 0.5,
                                        colour = "grey40"),
        axis.text.y      = element_text(size = text_size - 1),
        # Bottom margin widened and x-axis text given top breathing room
        # — raw (unstandardised) Bridge values can run to a wider/longer
        # numeric range than a z-score's -3..3, and the previous 4pt
        # bottom margin left tick labels (and the shared caption below)
        # clipped against the bottom of the device specifically in raw
        # mode. Same fix applied to mod_centrality.R's ladder plot.
        axis.text.x      = element_text(size = text_size - 1, margin = margin(t = 4)),
        plot.margin      = margin(t = 4, r = 8, b = 12, l = 4)
      )
  })

  panels <- Filter(Negate(is.null), panels)
  if (length(panels) == 0) return(NULL)

  any_z   <- any(vapply(panel_specs, function(s) isTRUE(s$is_z), logical(1)))
  any_raw <- any(vapply(panel_specs, function(s) !isTRUE(s$is_z), logical(1)))

  x_lab <- if (any_z && any_raw) {
    "Bridge Centrality (raw and z-standardised — see panel subtitles)"
  } else if (any_z) {
    "Standardised Bridge Centrality (z-score)"
  } else {
    "Bridge Centrality (raw)"
  }

  combined <- if (length(panels) == 1) panels[[1]]
              else patchwork::wrap_plots(panels, nrow = 1)

  combined +
    patchwork::plot_annotation(
      caption = x_lab,
      theme   = theme(
        plot.caption = element_text(hjust = 0.5, size = text_size - 1,
                                    colour = "grey40", margin = margin(t = 6)),
        plot.margin  = margin(t = 6, r = 10, b = 14, l = 10)
      )
    )
}

# ── UI ─────────────────────────────────────────────────────────────────────────
# plotOutput and DTOutput are STATIC (always in DOM) — never inside renderUI.
# This prevents the DOM teardown/rebind problem that caused blank plots.

bridgeUI <- function(id) {
  ns <- NS(id)

  tagList(
    page_header("bridge"),

    layout_sidebar(
      sidebar = sidebar(
        width = 280,
        uiOutput(ns("bridge_sidebar"))
      ),

      div(
        uiOutput(ns("bridge_banner")),

        navset_card_tab(
          nav_panel(
            "Bridge Plot",
            icon = bsicons::bs_icon("bar-chart-steps"),
            plotOutput(ns("bridge_plot"), height = "580px"),
            div(
              class = "mt-2 d-flex gap-2",
              downloadButton(ns("dl_bridge_png"), "PNG",
                             class = "btn-sm btn-outline-secondary"),
              downloadButton(ns("dl_bridge_svg"), "SVG",
                             class = "btn-sm btn-outline-secondary"),
              downloadButton(ns("dl_bridge_csv"), "CSV",
                             class = "btn-sm btn-outline-secondary")
            )
          ),
          nav_panel(
            "Table",
            icon = bsicons::bs_icon("table"),
            DTOutput(ns("bridge_table"))
          ),
          nav_panel(
            "Debug",
            icon = bsicons::bs_icon("bug"),
            verbatimTextOutput(ns("bridge_debug"))
          )
        ),

        uiOutput(ns("bridge_info"))
      )
    )
  )
}

# ── Server ─────────────────────────────────────────────────────────────────────
bridgeServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    bridge_result <- reactiveVal(NULL)

    # ── Sidebar ───────────────────────────────────────────────────────────────
    output$bridge_sidebar <- renderUI({
      if (is.null(rv$network_object))
        return(div(class = "alert alert-info small",
                   bsicons::bs_icon("info-circle"),
                   " Estimate a network in Estimate first."))

      if (is.null(rv$community_membership))
        return(div(class = "alert alert-warning small",
                   bsicons::bs_icon("exclamation-triangle"),
                   " Define communities in Communities first."))

      tagList(
        tags$b("Measures to display:"),
        checkboxGroupInput(
          ns("bridge_measures"), NULL,
          choices  = c(
            "Bridge Strength"      = "bridge.strength",
            "Bridge EI (1-step)"   = "bridge.expected.influence.1step",
            "Bridge EI (2-step)"   = "bridge.expected.influence.2step"
          ),
          selected = c("bridge.strength", "bridge.expected.influence.1step")
        ),
        div(
          class = "alert alert-secondary small p-2 mb-2",
          checkboxInput(
            ns("show_bridge_between"),
            tags$span(tags$b("Bridge Betweenness"),
                      tags$br(),
                      tags$small("Unstable — use with caution")),
            value = FALSE
          )
        ),

        tags$hr(),

        tags$b("Node ordering:"),
        selectInput(
          ns("bridge_sort"), "Sort by:",
          choices = c(
            "Bridge EI (1-step)"   = "bridge.expected.influence.1step",
            "Bridge Strength"      = "bridge.strength",
            "Bridge EI (2-step)"   = "bridge.expected.influence.2step",
            "Community / Scale"    = "community",
            "Alphabetical"         = "alpha",
            "Original order"       = "original"
          ),
          selected = "bridge.expected.influence.1step"
        ),
        radioButtons(
          ns("bridge_sort_dir"), NULL,
          choices  = c("Highest at top ↑" = "asc",
                       "Lowest at top ↓"  = "desc"),
          selected = "asc",
          inline   = TRUE
        ),

        tags$hr(),

        tags$b("Visual options:"),
        radioButtons(
          ns("bridge_scale_mode"), "Bridge Strength/Betweenness/Closeness:",
          choices  = c("Raw" = "raw", "Standardised (z)" = "z",
                       "Both (side by side)" = "both"),
          selected = "raw", inline = TRUE
        ),
        radioButtons(
          ns("bridge_scale_mode_ei"), "Bridge EI (1-step & 2-step):",
          choices  = c("Raw" = "raw", "Standardised (z)" = "z",
                       "Both (side by side)" = "both"),
          selected = "both", inline = TRUE
        ),
        div(class = "small text-muted mb-2",
            "Independent controls — raw Bridge EI can be viewed alongside
             z-scored Bridge Strength, or vice versa. \"Both\" adds a second
             panel per measure so raw and z-scored versions appear side by side."),
        sliderInput(ns("bridge_text_size"), "Text size:", 6, 18, 11, 1),
        sliderInput(ns("bridge_point_size"), "Point size:", 0.5, 5, 2, 0.5),
        sliderInput(ns("bridge_line_width"), "Line width:", 0.2, 2.0, 0.7, 0.1),
        colourInput(ns("bridge_line_colour"), "Line colour:", value = "#000000"),
        checkboxInput(ns("bridge_cb_safe"),
                      "Colorblind-safe palette (Okabe-Ito) — overrides line colour",
                      value = FALSE),

        tags$hr(),

        actionButton(ns("run_bridge"), "Compute Bridge Centrality",
                     class = "btn-primary w-100", icon = icon("play")),
        uiOutput(ns("run_status"))
      )
    })

    # ── Banner ─────────────────────────────────────────────────────────────────
    output$bridge_banner <- renderUI({
      if (is.null(rv$network_object) || is.null(rv$community_membership))
        return(NULL)

      stale <- !is.null(rv$bridge_result) &&
               !is.null(rv$bridge_est_id) &&
               rv$bridge_est_id != (rv$estimation_id %||% 0L)

      tagList(
        if (stale) stale_banner("Bridge centrality results") else NULL,
        mgm_unsigned_note(rv, "Bridge Expected Influence (1-step and 2-step)")
      )
    })

    # ── Run-status badge ───────────────────────────────────────────────────────
    output$run_status <- renderUI({
      br <- bridge_result()
      if (is.null(br)) return(
        if (!is.null(rv$network_object) && !is.null(rv$community_membership))
          skeleton_card(3, 22)
        else NULL
      )
      div(class = "alert alert-success small mt-2 py-1 mb-0",
          bsicons::bs_icon("check-circle"),
          paste0(" Computed — ", length(br[["Bridge Strength"]]), " nodes"))
    })

    # ── Info card ──────────────────────────────────────────────────────────────
    output$bridge_info <- renderUI({
      if (is.null(rv$network_object) || is.null(rv$community_membership))
        return(NULL)
      tagList(
        tags$h6(class = "mt-3", "What the measures capture"),
        tags$dl(
          class = "cl-kv",
          tags$dt("Bridge Strength"),
          tags$dd("Sum of the absolute weights of a node's edges to nodes in other communities. Always 0 or higher (Jones, Ma, & McNally, 2021)."),
          tags$dt("Bridge Expected Influence (1-step)"),
          tags$dd("Like Bridge Strength but keeps edge signs, so negative cross-community edges reduce the score. Usually the most informative when a network has negative edges."),
          tags$dt("Bridge Expected Influence (2-step)"),
          tags$dd("Also counts influence that reaches other communities through the node's neighbours."),
          tags$dt("Bridge Betweenness and Closeness"),
          tags$dd("Based on shortest paths between communities. Often unstable; only interpret them if the bootstrap supports it.")
        ),
        interpret_note(
          interpret = list(
            tags$p("A node with high bridge centrality is strongly connected to another community and is therefore a candidate pathway for comorbidity or activation spreading between the communities. It depends on your community definition, so change the communities and the values change."),
            tags$p("Bridge centrality is a property of the estimated network, not evidence that treating that symptom would reduce comorbidity: describe bridge nodes as hypothesis-generating (Jones, Ma, & McNally, 2021). ",
                   "As with ordinary centrality, show raw scores as well as z-scores and check stability with the bridge bootstrap (Burger et al., 2023).")
          ),
          report = "Bridge expected influence was highest for node A (raw = 0.41), followed by node B (raw = 0.33), indicating that these symptoms are the strongest connectors between the two communities (Jones, Ma, & McNally, 2021).",
          ref_keys = c("jones_bridge", "burger_reporting_standards", "jones_networktools")
        )
      )
    })

    # ── Compute bridge ─────────────────────────────────────────────────────────
    # ignoreInit = TRUE: prevents auto-fire when button first appears (value = 0)
    observeEvent(input$run_bridge, ignoreInit = TRUE, ignoreNULL = TRUE, {
      req(rv$weight_matrix, rv$community_membership)

      wm   <- rv$weight_matrix
      comm <- unname(as.character(rv$community_membership))

      if (length(comm) != ncol(wm)) {
        showNotification(
          paste0("Community vector length (", length(comm),
                 ") != network size (", ncol(wm), ")."),
          type = "error", duration = 10
        ); return()
      }
      if (length(unique(comm)) < 2) {
        showNotification("Bridge analysis needs at least 2 communities.",
                         type = "error", duration = 8
        ); return()
      }

      withProgress(message = "Computing bridge centrality…", value = 0.5, {
        result <- tryCatch(
          networktools::bridge(wm, communities = comm),
          error = function(e) {
            showNotification(paste("Bridge error:", e$message),
                             type = "error", duration = NULL)
            NULL
          }
        )
        if (!is.null(result)) {
          bridge_result(result)
          rv$bridge_result   <- result
          rv$bridge_est_id   <- rv$estimation_id %||% 0L
          incProgress(0.5)

          measure_names <- intersect(unlist(BRIDGE_SLOTS, use.names = FALSE), names(result))
          if (length(measure_names) == 0) measure_names <- setdiff(names(result), c("communities", "call"))

          bridge_mode_label <- function(m) switch(m, raw = "raw", z = "z-standardised",
                                                   both = "both raw and z-standardised shown")
          bridge_scale_now    <- input$bridge_scale_mode     %||% "raw"
          bridge_scale_ei_now <- input$bridge_scale_mode_ei  %||% "both"
          scale_txt <- paste0(
            "Bridge Strength/Betweenness/Closeness: ",
            bridge_mode_label(bridge_scale_now),
            "; Bridge EI (1-step & 2-step): ",
            bridge_mode_label(bridge_scale_ei_now)
          )

          log_decision(
            rv, step = "Bridge Analysis", decision = "Bridge centrality measure(s)",
            choice = paste0(paste(measure_names, collapse = ", "),
                            " (", length(unique(comm)), " communities, ", ncol(wm), " nodes). ",
                            "Scaling — ", scale_txt),
            rationale = paste(
              "Quantifies each node's connections to communities other than its own.",
              "Bridge Strength and Bridge Expected Influence scaling are controlled",
              "independently so raw Bridge EI can be reported alongside or instead of",
              "z-scores (Burger et al., 2023)."
            ),
            citation_keys = c("jones_bridge")
          )

          showNotification(
            paste0("Bridge centrality computed (",
                   length(unique(comm)), " communities, ", ncol(wm), " nodes)"),
            type = "message", duration = 5
          )
        }
      })
    })

    # build_bridge_ladder() is now top-level (module-file-level), defined
    # above bridgeUI() — promoted out of this closure so mod_reporting.R's
    # figure bundle can actually call it (a nested/local function is not
    # reachable from another module's file-level code).

    # ── renderPlot ─────────────────────────────────────────────────────────────
    output$bridge_plot <- renderPlot({
      br <- bridge_result()

      if (is.null(br)) {
        par(mar = c(0, 0, 0, 0), bg = "white")
        plot.new()
        text(0.5, 0.55, "Click  'Compute Bridge Centrality'",
             cex = 1.1, col = "grey50")
        text(0.5, 0.45, "to generate the plot.",
             cex = 0.95, col = "grey60")
        return(invisible())
      }

      measures <- c(
        input$bridge_measures %||%
          c("bridge.strength", "bridge.expected.influence.1step"),
        if (isTRUE(input$show_bridge_between)) "bridge.betweenness"
      )
      measures <- measures[measures %in% names(BRIDGE_SLOTS)]

      if (length(measures) == 0) {
        plot.new()
        text(0.5, 0.5, "Select at least one measure in the sidebar.",
             cex = 1, col = "grey40")
        return(invisible())
      }

      bs_slot <- BRIDGE_SLOTS[["bridge.strength"]]
      nodes   <- rv$node_names %||% names(br[[bs_slot]]) %||%
                 paste0("V", seq_along(br[[bs_slot]]))

      p <- tryCatch(
        build_bridge_ladder(
          br           = br,
          measures     = measures,
          nodes        = nodes,
          sort_by      = input$bridge_sort      %||% "bridge.expected.influence.1step",
          sort_dir     = input$bridge_sort_dir  %||% "asc",
          mode         = input$bridge_scale_mode     %||% "raw",
          mode_ei      = input$bridge_scale_mode_ei  %||% "both",
          text_size    = input$bridge_text_size  %||% 11,
          point_size   = input$bridge_point_size %||% 2,
          line_width   = input$bridge_line_width %||% 0.7,
          line_colour  = input$bridge_line_colour %||% "#000000",
          cb_safe      = isTRUE(input$bridge_cb_safe %||% FALSE),
          community_membership = rv$community_membership,
          community_labels     = rv$community_labels
        ),
        error = function(e) {
          plot.new()
          text(0.5, 0.5, paste("Plot error:", e$message),
               cex = 0.9, col = "red")
          NULL
        }
      )

      if (!is.null(p)) print(p)
    },
    res    = 96,
    # Fixed numeric height matching plotOutput(height="580px") in the UI —
    # NOT height=function(){...}. A server-side dynamic height paired with a
    # client-side FIXED plotOutput height creates a resize-message desync
    # (the client keeps getting told to resize an img tag whose CSS height
    # is already fixed, flooding Shiny's output-state message queue on every
    # render); this exact bug previously broke mod_centrality.R's
    # centrality_plot and mod_stability.R's ci_plot. Bumped from 520 to 580
    # alongside the UI placeholder to give the shared caption (added below
    # build_bridge_ladder()) and "Both" mode's extra panel room without
    # clipping.
    height = 580)

    # Mirrors the current display settings into rv so mod_reporting.R's
    # figure bundle can reconstruct the EXACT plot shown here instead of a
    # separately hardcoded look (same reasoning as mod_centrality.R's
    # identical observer).
    observe({
      rv$bridge_display_settings <- list(
        measures    = c(input$bridge_measures %||%
                           c("bridge.strength", "bridge.expected.influence.1step"),
                         if (isTRUE(input$show_bridge_between)) "bridge.betweenness"),
        # Raw components of `measures` above — see mod_centrality.R's
        # identical comment on its own raw_measures/raw_advanced_measures.
        raw_measures        = input$bridge_measures %||%
                                 c("bridge.strength", "bridge.expected.influence.1step"),
        show_bridge_between = isTRUE(input$show_bridge_between),
        mode        = input$bridge_scale_mode     %||% "raw",
        mode_ei     = input$bridge_scale_mode_ei  %||% "both",
        sort_by     = input$bridge_sort      %||% "bridge.expected.influence.1step",
        sort_dir    = input$bridge_sort_dir  %||% "asc",
        text_size   = input$bridge_text_size  %||% 11,
        point_size  = input$bridge_point_size %||% 2,
        line_width  = input$bridge_line_width %||% 0.7,
        line_colour = input$bridge_line_colour %||% "#000000",
        cb_safe     = isTRUE(input$bridge_cb_safe %||% FALSE)
      )
    })

    # Restores every sidebar control above from a loaded project/autosave —
    # same reasoning as mod_centrality.R's identical observer.
    observeEvent(rv$ui_restore_token, {
      vals <- rv$bridge_display_settings
      req(vals)
      restore_ui_state(session, ns, list(
        bridge_measures      = vals$raw_measures,
        show_bridge_between  = vals$show_bridge_between,
        bridge_sort          = vals$sort_by,
        bridge_sort_dir      = vals$sort_dir,
        bridge_scale_mode    = vals$mode,
        bridge_scale_mode_ei = vals$mode_ei,
        bridge_text_size     = vals$text_size,
        bridge_point_size    = vals$point_size,
        bridge_line_width    = vals$line_width,
        bridge_line_colour   = vals$line_colour,
        bridge_cb_safe       = vals$cb_safe
      ), list(
        bridge_measures      = "checkboxGroup",
        show_bridge_between  = "checkbox",
        bridge_sort          = "select",
        bridge_sort_dir      = "radio",
        bridge_scale_mode    = "radio",
        bridge_scale_mode_ei = "radio",
        bridge_text_size     = "slider",
        bridge_point_size    = "slider",
        bridge_line_width    = "slider",
        bridge_line_colour   = "colour",
        bridge_cb_safe       = "checkbox"
      ))
    }, ignoreInit = TRUE)

    # ── Table ──────────────────────────────────────────────────────────────────
    output$bridge_table <- renderDT({
      br <- bridge_result()

      if (is.null(br)) {
        return(datatable(
          data.frame(Status = "Click 'Compute Bridge Centrality' to populate."),
          rownames = FALSE, options = list(dom = "t")
        ))
      }

      bs_slot <- BRIDGE_SLOTS[["bridge.strength"]]
      bs_vals <- br[[bs_slot]]
      nodes   <- rv$node_names %||% names(bs_vals) %||%
                 paste0("V", seq_along(bs_vals))

      df <- data.frame(Node = nodes, stringsAsFactors = FALSE)

      col_labels <- c(
        "bridge.strength"                  = "Bridge Strength",
        "bridge.expected.influence.1step"  = "Bridge EI (1-step)",
        "bridge.expected.influence.2step"  = "Bridge EI (2-step)",
        "bridge.betweenness"               = "Bridge Betweenness",
        "bridge.closeness"                 = "Bridge Closeness"
      )

      for (canonical in names(BRIDGE_SLOTS)) {
        slot_name <- BRIDGE_SLOTS[[canonical]]
        vals      <- br[[slot_name]]
        if (!is.null(vals) && is.numeric(vals) && length(vals) == length(nodes))
          df[[ col_labels[[canonical]] ]] <- round(as.numeric(vals), 4)
      }

      if (!is.null(rv$community_labels) && !is.null(rv$community_membership) &&
          length(rv$community_membership) == length(nodes))
        df$Community <- rv$community_labels[rv$community_membership]

      datatable(
        df,
        rownames = FALSE,
        class    = "compact stripe hover",
        options  = list(
          pageLength = 30,
          dom        = "ft",
          order      = list(list(1L, "desc"))
        )
      )
    })

    # ── Debug ──────────────────────────────────────────────────────────────────
    output$bridge_debug <- renderText({
      br  <- bridge_result()
      wm  <- rv$weight_matrix
      cm  <- rv$community_membership
      paste0(
        "=== BRIDGE DEBUG ===\n",
        "rv$network_object:       ", if (is.null(rv$network_object)) "NULL"
                                     else class(rv$network_object), "\n",
        "rv$weight_matrix:        ", if (is.null(wm)) "NULL"
                                     else paste0(nrow(wm), "x", ncol(wm),
                                                 " matrix, class=", class(wm)[1]), "\n",
        "rv$community_membership: ", if (is.null(cm)) "NULL"
                                     else paste0("length=", length(cm),
                                                 " values=[", paste(cm, collapse=","),
                                                 "] class=", class(cm)), "\n",
        "rv$node_names:           ", if (is.null(rv$node_names)) "NULL"
                                     else paste0("length=", length(rv$node_names),
                                                 " [", paste(head(rv$node_names, 4),
                                                             collapse=","), "...]"), "\n\n",
        "bridge_result():         ", if (is.null(br)) "NULL — not yet computed"
                                     else paste0("SET — class=", class(br)), "\n",
        if (!is.null(br)) paste0(
          "  slot names: ", paste(names(br), collapse=" | "), "\n",
          "  Bridge Strength:    ", paste(round(br[["Bridge Strength"]], 3),     collapse=" "), "\n",
          "  Bridge EI (1-step): ", paste(round(br[["Bridge Expected Influence (1-step)"]], 3), collapse=" "), "\n"
        ) else "",
        "\n",
        "input$run_bridge:      ", input$run_bridge %||% "NULL (button not rendered yet)", "\n",
        "input$bridge_measures: ", paste(input$bridge_measures %||% "NULL", collapse=","), "\n",
        "input$bridge_scale_mode:", input$bridge_scale_mode %||% "raw", "\n",
        "input$bridge_scale_mode_ei:", input$bridge_scale_mode_ei %||% "both", "\n"
      )
    })

    # Actual rendered panel count — "Both" mode draws TWO panels (raw + z)
    # for whichever measure(s) use it, so length(measures) alone undercounts
    # panels whenever "Both" is active (same fix as mod_centrality.R).
    bridge_dl_panel_count <- function(measures) {
      sum(vapply(measures, function(m) {
        is_ei    <- m %in% BRIDGE_EI_MEASURES
        fam_mode <- if (is_ei) (input$bridge_scale_mode_ei %||% "both") else (input$bridge_scale_mode %||% "raw")
        if (fam_mode == "both") 2L else 1L
      }, integer(1)))
    }

    # ── Downloads ──────────────────────────────────────────────────────────────
    make_dl_plot <- function() {
      br <- bridge_result()
      if (is.null(br)) return(NULL)
      measures <- c(
        input$bridge_measures %||%
          c("bridge.strength", "bridge.expected.influence.1step"),
        if (isTRUE(input$show_bridge_between)) "bridge.betweenness"
      )
      measures <- measures[measures %in% names(BRIDGE_SLOTS)]
      if (length(measures) == 0) return(NULL)
      bs_slot <- BRIDGE_SLOTS[["bridge.strength"]]
      nodes   <- rv$node_names %||% names(br[[bs_slot]]) %||%
                 paste0("V", seq_along(br[[bs_slot]]))
      build_bridge_ladder(
        br = br, measures = measures, nodes = nodes,
        sort_by      = input$bridge_sort      %||% "bridge.expected.influence.1step",
        sort_dir     = input$bridge_sort_dir  %||% "asc",
        mode         = input$bridge_scale_mode     %||% "raw",
        mode_ei      = input$bridge_scale_mode_ei  %||% "both",
        text_size    = input$bridge_text_size  %||% 11,
        point_size   = input$bridge_point_size %||% 2,
        line_width   = input$bridge_line_width %||% 0.7,
        line_colour  = input$bridge_line_colour %||% "#000000",
        cb_safe      = isTRUE(input$bridge_cb_safe %||% FALSE),
        community_membership = rv$community_membership,
        community_labels     = rv$community_labels
      )
    }

    output$dl_bridge_png <- downloadHandler(
      filename = function() fig_filename(rv, "bridge", "Bridge_Centrality", "png"),
      content  = function(file) {
        p <- make_dl_plot(); req(p)
        n  <- length(rv$node_names %||% colnames(rv$weight_matrix))
        measures <- intersect(
          c(input$bridge_measures %||% c("bridge.strength", "bridge.expected.influence.1step"),
            if (isTRUE(input$show_bridge_between)) "bridge.betweenness"),
          names(BRIDGE_SLOTS)
        )
        nm <- max(1L, bridge_dl_panel_count(measures))
        grDevices::png(file,
                       width  = 3.5 * nm + 2,
                       height = max(5, n * 0.25 + 2.2),
                       units  = "in", res = 300)
        print(p); grDevices::dev.off()
      }
    )

    output$dl_bridge_svg <- downloadHandler(
      filename = function() fig_filename(rv, "bridge", "Bridge_Centrality", "svg"),
      content  = function(file) {
        p <- make_dl_plot(); req(p)
        n  <- length(rv$node_names %||% colnames(rv$weight_matrix))
        measures <- intersect(
          c(input$bridge_measures %||% c("bridge.strength", "bridge.expected.influence.1step"),
            if (isTRUE(input$show_bridge_between)) "bridge.betweenness"),
          names(BRIDGE_SLOTS)
        )
        nm <- max(1L, bridge_dl_panel_count(measures))
        svglite::svglite(file,
                         width  = 3.5 * nm + 2,
                         height = max(5, n * 0.25 + 2.2))
        print(p); grDevices::dev.off()
      }
    )

    output$dl_bridge_csv <- downloadHandler(
      filename = function() table_filename(rv, "bridge", "Bridge_Centrality", "csv"),
      content  = function(file) {
        br <- bridge_result(); req(br)
        bs_vals <- br[[ BRIDGE_SLOTS[["bridge.strength"]] ]]
        nodes   <- rv$node_names %||% names(bs_vals) %||%
                   paste0("V", seq_along(bs_vals))
        df <- data.frame(Node = nodes, stringsAsFactors = FALSE)
        for (canonical in names(BRIDGE_SLOTS)) {
          vals <- br[[ BRIDGE_SLOTS[[canonical]] ]]
          if (!is.null(vals) && is.numeric(vals))
            df[[ BRIDGE_SLOTS[[canonical]] ]] <- round(as.numeric(vals), 4)
        }
        write.csv(df, file, row.names = FALSE)
      }
    )

  })
}
