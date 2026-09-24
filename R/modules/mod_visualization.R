# Module 4 — Network Visualization
# Full aesthetic control: layout, node/edge sliders, color pickers, export

# ── UI ────────────────────────────────────────────────────────────────────────

visualizationUI <- function(id) {
  ns <- NS(id)

  # Sidebar is defined here (static UI) so inputs never reset on network re-render.
  # Evidence: preserving user state reduces frustration and re-work (Nielsen H#3:
  # User Control and Freedom; Norman 2013: consistency preserves mental models).
  tagList(
    page_header("visualize"),

    uiOutput(ns("no_network_msg")),

    layout_sidebar(
      sidebar = sidebar(
        width = 320,
        open  = TRUE,

        radioButtons(ns("view_mode"), "View mode:",
                     choices  = c("Interactive (explore)" = "interactive",
                                  "Publication (static)"  = "static"),
                     selected = "interactive", inline = TRUE),

        accordion(
          open = FALSE,

          accordion_panel(
            "Layout",
            icon = bsicons::bs_icon("grid-3x3"),
            selectInput(ns("layout_algo"), "Algorithm:",
                        choices = c("Fruchterman-Reingold (force-directed)" = "spring",
                                    "Circle (evenly spaced ring)"           = "circle",
                                    "Grid (rectangular rows)"               = "grid")),
            slider_tip(ns("repulsion"),  "Node repulsion:",
                       "How strongly nodes push each other apart. Increase to spread the network out.",
                       100, 5000, 800, 50),
            slider_tip(ns("attraction"), "Edge attraction:",
                       "How strongly connected nodes pull toward each other. Increase to cluster connected nodes.",
                       0.1, 5, 1, 0.1),
            slider_tip(ns("gravity"),    "Gravity (center pull):",
                       "Pulls all nodes toward the canvas center. Increase to prevent disconnected nodes drifting off.",
                       0, 2, 0.3, 0.05),
            slider_tip(ns("iterations"), "Layout iterations:",
                       "More iterations = more stable final layout, but slower rendering.",
                       50, 2000, 500, 50)
          ),

          accordion_panel(
            "Nodes",
            icon = bsicons::bs_icon("circle-fill"),
            div(
              style = "overflow: visible;",
              selectInput(ns("node_color_by"), "Color nodes by:",
                          choices = c("Uniform"         = "uniform",
                                      "Community"       = "community",
                                      "Variable group"  = "group")),
              selectInput(ns("node_shape"),   "Node shape:",
                          choices = c("Circle" = "circle",
                                      "Square" = "square",
                                      "Diamond" = "diamond")),
              selectInput(ns("node_size_by"), "Size nodes by:",
                          choices = c("Uniform"            = "none",
                                      "Strength"           = "strength",
                                      "Expected Influence" = "ei",
                                      "Predictability R²"  = "r2")),
              div(class = "small text-muted mb-2",
                  bsicons::bs_icon("info-circle"),
                  " Run centrality (Centrality) or predictability (Predictability) first to enable centrality/R² scaling."),
              colourInput(ns("node_color"),   "Node fill:", value = "#5B9BD5"),
              colourInput(ns("node_border"),  "Node border:", value = "#2E4057"),
              slider_tip(ns("node_size"),   "Base node size:", "Overall size of all nodes.", 5, 100, 30, 1),
              slider_tip(ns("node_scale"),  "Centrality scaling:", "Multiplier applied to centrality-based sizing.", 0.5, 5, 1, 0.1),
              slider_tip(ns("border_width"),"Border width:", "Width of the node border ring.", 0, 5, 1, 0.5),
              slider_tip(ns("label_size"),  "Label font size:", "Font size for node labels.", 6, 24, 12, 1),
              slider_tip(ns("label_dist"),  "Label distance:", "Distance between label and node centre.", 0, 20, 2, 1),
              checkboxInput(ns("label_inside"), "Labels inside nodes (static mode)", FALSE),
              tags$hr(),
              tags$b("Highlight nodes (optional):"),
              div(class = "small text-muted mb-1",
                  "Draws a bolder, distinctly-coloured outline ring on just the chosen nodes — e.g. to flag a ",
                  "specific symptom in a talk or figure — without changing every other node's styling. ",
                  "Publication mode only."),
              uiOutput(ns("highlight_nodes_ui")),
              colourInput(ns("highlight_color"), "Highlight ring color:", value = "#e74c3c"),
              slider_tip(ns("highlight_width"), "Highlight ring width:",
                         "Border width applied to the highlighted nodes only.", 1, 10, 4, 0.5)
            )
          ),

          accordion_panel(
            "Edges",
            icon = bsicons::bs_icon("bezier"),
            slider_tip(ns("edge_min_width"), "Min edge width:", "Minimum pixel width for any edge.", 0.5, 10, 1, 0.5),
            slider_tip(ns("edge_max_width"), "Max edge width:", "Maximum pixel width for the strongest edge.", 1, 30, 8, 0.5),
            slider_tip(ns("edge_opacity"),   "Edge opacity:", "Transparency of edges — 1 = fully opaque, 0 = invisible.", 0, 1, 0.8, 0.05),
            slider_tip(ns("edge_threshold"), "Hide edges below |w|:", "Edges smaller than this absolute weight are hidden.", 0, 0.5, 0, 0.01),
            slider_tip(ns("edge_curve"),     "Edge curvature:", "0 = straight lines; higher values curve the edges.", 0, 1, 0, 0.05),
            colourInput(ns("pos_color"), "Positive edge color:", value = "#2ecc71"),
            colourInput(ns("neg_color"), "Negative edge color:", value = "#e74c3c"),
            checkboxInput(ns("show_edge_labels"), "Show edge weight labels", value = FALSE)
          ),

          accordion_panel(
            "Global & Style",
            icon = bsicons::bs_icon("palette-fill"),
            colourInput(ns("bg_color"), "Background:", value = "#FFFFFF"),
            pickerInput(ns("palette"), "Community palette:",
                        choices = c("Pastel"                      = "Pastel1",
                                    "Colorblind-safe (Set2, approx.)" = "Set2",
                                    "Colorblind-safe (Okabe-Ito)"  = "okabe_ito",
                                    "Vivid"                        = "Set1",
                                    "Dark"                         = "Dark2",
                                    "Paired"                       = "Paired"),
                        selected = "Pastel1"),
            div(class = "small text-muted mb-2",
                "\"Colorblind-safe (Okabe-Ito)\" also overrides the positive/negative
                 edge colours below with the Okabe-Ito blue/orange pair."),
            checkboxInput(ns("high_contrast"), "High-contrast mode", value = FALSE),
            checkboxInput(ns("animate"), "Animate layout settling", value = TRUE),
            tags$hr(),
            selectInput(ns("preset"), "Style preset:",
                        choices = c("— none —"        = "none",
                                    "APA Publication" = "apa",
                                    "Dark Poster"     = "dark",
                                    "High Contrast"   = "hc")),
            actionButton(ns("apply_preset"),   "Apply Preset",
                         class = "btn-sm btn-outline-primary"),
            actionButton(ns("reset_defaults"), "Reset to Defaults",
                         class = "btn-sm btn-outline-secondary ms-1")
          )
        )
      ),

      div(uiOutput(ns("viz_canvas")))
    )
  )
}

# ── Server ────────────────────────────────────────────────────────────────────

# ── Palette helpers (top-level — see draw_static_network_plot()'s comment
# below for why these were promoted out of visualizationServer) ───────────
# Resolve n distinguishable colours for community/group coloring. When the
# user selects "okabe_ito", use the genuinely colorblind-safe Okabe-Ito
# palette (CB_SAFE_PALETTE, R/utils.R) instead of an RColorBrewer palette.
resolve_group_colors <- function(pal_name, n) {
  pal_name <- pal_name %||% "Pastel1"
  if (identical(pal_name, "okabe_ito")) {
    return(rep(unname(CB_SAFE_PALETTE), length.out = n))
  }
  tryCatch(
    RColorBrewer::brewer.pal(max(3, n), pal_name)[seq_len(n)],
    error = function(e) RColorBrewer::brewer.pal(max(3, n), "Pastel1")[seq_len(n)]
  )
}

# Resolve positive/negative edge colours. When the community palette is
# set to "okabe_ito", override the individual pos_color/neg_color pickers
# with the Okabe-Ito blue/orange pair so edge colouring is colorblind-safe
# too (not just node/community colouring).
resolve_edge_colors <- function(pal_name, pos_picker, neg_picker) {
  if (identical(pal_name %||% "Pastel1", "okabe_ito")) {
    list(pos = unname(CB_SAFE_PALETTE["blue"]), neg = unname(CB_SAFE_PALETTE["orange"]))
  } else {
    list(pos = pos_picker %||% "#2ecc71", neg = neg_picker %||% "#e74c3c")
  }
}

# Builds and draws the static/publication qgraph network plot exactly as
# shown in Step 4's "Publication (static)" mode. Promoted to top-level (was
# previously two nested closures — qgraph_plot()/draw_qgraph() — private to
# visualizationServer) so mod_reporting.R's figure bundle AND the APA docx
# export (which reuses build_report_figure_specs() as its own source of
# truth) can call this SAME rendering logic, driven by the SAME settings
# mirrored into rv$viz_display_settings, instead of a separately hardcoded
# qgraph::qgraph() call with fixed defaults that silently ignored every
# customization made in Step 4 (layout, colors, node/edge sizing,
# thresholding, curvature, etc.) — the exact bug reported: graphing
# parameter changes "not being reflected in the document."
draw_static_network_plot <- function(wm, nodes, community_membership = NULL,
                                       community_labels = NULL, community_colors = NULL,
                                       var_manifest = NULL, group_defs = NULL,
                                       settings = list()) {
  s <- settings
  wm_plot <- wm
  wm_plot[abs(wm_plot) <= (s$edge_threshold %||% 0)] <- 0

  color_by <- s$node_color_by %||% "uniform"

  groups <- if (!is.null(community_membership) && color_by == "community") {
    comm_labels <- community_labels %||%
      paste0("Community ", seq_len(max(community_membership, na.rm = TRUE)))
    factor(comm_labels[community_membership], levels = comm_labels)
  } else if (color_by == "group" && !is.null(var_manifest)) {
    # "Variable group" — the Step 1 "Groups" assignment (rv$var_manifest[[v]]$group),
    # a DIFFERENT grouping than Step 7's data-driven communities: this one is
    # whatever the user manually declared at import (e.g. DERS subscales,
    # anxiety vs. depression items), and can include variables that aren't
    # even network nodes. Previously a dead UI option — this branch, and the
    # matching one in the interactive visNetwork renderer below, didn't
    # exist at all, so picking "Variable group" silently fell through to
    # uniform colouring no matter what.
    grp_of <- function(v) {
      g <- var_manifest[[v]]$group
      if (is.null(g) || !nzchar(trimws(g))) "Ungrouped" else g
    }
    grp_labels <- vapply(nodes, grp_of, character(1))
    lvls <- unique(grp_labels)
    lvls <- c(setdiff(lvls, "Ungrouped"), intersect(lvls, "Ungrouped"))  # "Ungrouped" sorts last
    factor(grp_labels, levels = lvls)
  } else NULL

  group_colors <- if (!is.null(groups) && color_by == "community") {
    if (!is.null(community_colors) && !is.null(community_labels)) {
      community_colors[levels(groups)]
    } else {
      resolve_group_colors(s$palette, length(levels(groups)))
    }
  } else if (!is.null(groups) && color_by == "group") {
    # Prefer each group's own colour set in Step 1 (rv$group_defs, a list of
    # list(name=, color=) — see mod_import.R's "Groups" card); any level
    # without a matching custom colour (including the synthetic "Ungrouped"
    # bucket) falls back to the palette, same as the community branch.
    defined <- setNames(
      vapply(group_defs %||% list(), `[[`, character(1), "color"),
      vapply(group_defs %||% list(), `[[`, character(1), "name")
    )
    fallback <- resolve_group_colors(s$palette, length(levels(groups)))
    names(fallback) <- levels(groups)
    ifelse(levels(groups) %in% names(defined), defined[levels(groups)], fallback)
  } else NULL

  layout_arg <- switch(s$layout_algo %||% "spring",
    spring = "spring", circle = "circle", grid = "grid2", "spring"
  )

  color_arg      <- if (!is.null(groups) && !is.null(group_colors)) group_colors else (s$node_color %||% "#5B9BD5")
  label_prop_arg <- if (isTRUE(s$label_inside)) 0.9 else 0

  # qgraph uses its own unit system for vsize (% of plot area, default ~8) and
  # esize (max edge width, default ~5). The sliders are calibrated for the
  # interactive visNetwork view (pixel-based), so we scale down for
  # publication output — identical scaling to the on-screen static preview.
  vsize_scaled  <- max(2, (s$node_size %||% 30) * 0.28)
  esize_scaled  <- max(1, (s$edge_max_width %||% 8) * 0.60)
  lcex_scaled   <- max(0.4, (s$label_size %||% 12) / 15)
  edge_cols     <- resolve_edge_colors(s$palette, s$pos_color, s$neg_color)

  # Per-node border colour/width: every node gets the base "Node border"
  # colour/"Border width" slider values, except any node named in
  # "Highlight nodes", which gets the highlight colour/width instead — same
  # mechanism (and same reasoning) as mod_dag.R's .pn_dag_frame_vectors().
  base_border_color <- s$node_border   %||% "#2E4057"
  base_border_width <- max(0.5, (s$border_width %||% 1) * 0.5)
  hl_nodes <- s$highlight_nodes %||% character(0)
  if (length(hl_nodes) > 0 && !is.null(nodes)) {
    is_hl <- nodes %in% hl_nodes
    border_color_arg <- ifelse(is_hl, s$highlight_color %||% "#e74c3c", base_border_color)
    border_width_arg <- ifelse(is_hl, (s$highlight_width %||% 4) * 0.5, base_border_width)
  } else {
    border_color_arg <- base_border_color
    border_width_arg <- base_border_width
  }

  qgraph::qgraph(
    wm_plot,
    layout        = layout_arg,
    labels        = nodes,
    groups        = groups,
    color         = color_arg,
    vsize         = vsize_scaled,
    border.color  = border_color_arg,
    border.width  = border_width_arg,
    label.cex     = lcex_scaled,
    label.scale   = FALSE,
    label.prop    = label_prop_arg,
    posCol        = edge_cols$pos,
    negCol        = edge_cols$neg,
    esize         = esize_scaled,
    edge.labels   = isTRUE(s$show_edge_labels),
    curveAll      = (s$edge_curve %||% 0) > 0,
    curve         = s$edge_curve %||% 0,
    trans         = TRUE,
    node.width    = 1,
    node.height   = 1,
    bg            = s$bg_color %||% "white",
    mar           = c(3, 3, 3, 3)
  )
}

visualizationServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Gate: need an estimated network ──────────────────────────────────────
    output$no_network_msg <- renderUI({
      if (is.null(rv$network_object)) {
        div(class = "alert alert-info",
            icon("info-circle"),
            " Please estimate a network in Estimate before visualising.")
      }
    })

    # Canvas-only output (sidebar is static in UI; only canvas reacts to network changes)
    output$viz_canvas <- renderUI({
      req(rv$network_object)
      tagList(
      mgm_unsigned_note(rv, "Edge colours (positive / negative)"),
      navset_card_tab(
        nav_panel(
          "Network",
          icon = bsicons::bs_icon("diagram-3"),
          div(
            style = "position:relative;",
            conditionalPanel(
              condition = paste0("input['", ns("view_mode"), "'] == 'interactive'"),
              visNetworkOutput(ns("vis_network"), height = "580px")
            ),
            conditionalPanel(
              condition = paste0("input['", ns("view_mode"), "'] == 'static'"),
              plotOutput(ns("static_network"), height = "580px")
            )
          ),
          div(
            class = "mt-2 d-flex gap-2 flex-wrap",
            downloadButton(ns("dl_png_300"), "PNG 300 DPI", class = "btn-sm btn-outline-secondary"),
            downloadButton(ns("dl_png_600"), "PNG 600 DPI", class = "btn-sm btn-outline-secondary"),
            downloadButton(ns("dl_svg"),     "SVG",         class = "btn-sm btn-outline-secondary"),
            downloadButton(ns("dl_pdf"),     "PDF",         class = "btn-sm btn-outline-secondary")
          )
        ),

        nav_panel(
          "Weight Matrix",
          icon = bsicons::bs_icon("grid-fill"),
          uiOutput(ns("heatmap_controls")),
          plotOutput(ns("heatmap_plot"), height = "520px"),
          downloadButton(ns("dl_heatmap"), "Download Heatmap",
                         class = "btn-sm btn-outline-secondary mt-2"),
          div(class = "mt-3 small p-2 border-top",
            tags$p(tags$b("What the weight matrix shows: "),
                   "Each cell shows the partial correlation between two variables after
                    controlling for all other variables in the network. Blue = positive;
                    red = negative. White (near zero) = conditional independence."),
            tags$p("This is the same information as the network graph but in tabular form.
                    Use it to identify the exact magnitude of specific connections, or to
                    check for near-redundant variables (cells close to ±1.0).")
          )
        ),

        nav_panel(
          "Edge Legend",
          icon = bsicons::bs_icon("list-ul"),
          uiOutput(ns("edge_legend_ui"))
        )
      )
      )
    })

    # ── visNetworkProxy: apply appearance-only changes without full re-render ──
    # Empirical basis: avoiding full re-renders preserves scroll position and user
    # state (Nielsen H#3: User Control and Freedom); partial updates are faster
    # and reduce perceived latency (Lenz et al., 2014 — progressive rendering).
    observe({
      req(rv$network_object, input$node_size)
      base <- input$node_size %||% 30
      scl  <- input$node_scale %||% 1
      sz   <- base

      if (!is.null(rv$centrality_df) && (input$node_size_by %||% "none") != "none") {
        cen_col <- switch(input$node_size_by %||% "none",
          strength = "Strength", ei = "ExpectedInfluence", r2 = "R2", NULL)
        if (!is.null(cen_col) && cen_col %in% colnames(rv$centrality_df)) {
          vals <- rv$centrality_df[[cen_col]]
          vals <- (vals - min(vals)) / (max(vals) - min(vals) + 1e-8)
          sz   <- base + scl * vals * base
        }
      }
      visNetworkProxy(ns("vis_network")) %>%
        visNodes(size = if (length(sz) == 1) sz else NULL,
                 font  = list(size = input$label_size %||% 12),
                 borderWidth = input$border_width %||% 1)
    }) %>% bindEvent(input$node_size, input$node_scale, input$label_size,
                     input$border_width, ignoreInit = TRUE)

    observe({
      req(rv$network_object)
      visNetworkProxy(ns("vis_network")) %>%
        visEdges(smooth = list(enabled = (input$edge_curve %||% 0) > 0,
                               roundness = input$edge_curve %||% 0))
    }) %>% bindEvent(input$edge_curve, ignoreInit = TRUE)

    observe({
      req(rv$network_object)
      visNetworkProxy(ns("vis_network")) %>%
        visPhysics(
          repulsion  = list(nodeDistance = input$repulsion %||% 800),
          timestep   = input$attraction %||% 1,
          stabilization = list(iterations = input$iterations %||% 500)
        )
    }) %>% bindEvent(input$repulsion, input$attraction, input$gravity,
                     input$iterations, ignoreInit = TRUE)

    # ── Interactive network (visNetwork) ──────────────────────────────────────
    output$vis_network <- renderVisNetwork({
      req(rv$weight_matrix)
      wm    <- rv$weight_matrix
      nodes <- rv$node_names %||% colnames(wm)
      threshold <- input$edge_threshold %||% 0

      # Build nodes df
      node_df <- data.frame(
        id    = seq_along(nodes),
        label = nodes,
        title = nodes,
        stringsAsFactors = FALSE
      )

      # Node color by community, variable group, or uniform
      if (!is.null(rv$community_membership) && input$node_color_by == "community") {
        if (!is.null(rv$community_colors) && !is.null(rv$community_labels)) {
          # Use user-defined colors (manual communities)
          node_df$color.background <- rv$community_colors[rv$community_labels[rv$community_membership]]
        } else {
          pal <- resolve_group_colors(input$palette, length(unique(rv$community_membership)))
          node_df$color.background <- pal[rv$community_membership]
        }
      } else if (!is.null(rv$var_manifest) && input$node_color_by == "group") {
        # Same "Variable group" concept (rv$var_manifest[[v]]$group, from
        # Step 1) as draw_static_network_plot()'s "group" branch — see that
        # function's comment for why this is a separate concept from
        # community detection. Was previously a dead UI option: no branch
        # here handled "group" at all, so it silently fell to the "else"
        # uniform-colour case below regardless of what was picked.
        grp_of <- function(v) {
          g <- rv$var_manifest[[v]]$group
          if (is.null(g) || !nzchar(trimws(g))) "Ungrouped" else g
        }
        grp_labels <- vapply(nodes, grp_of, character(1))
        lvls <- unique(grp_labels)
        lvls <- c(setdiff(lvls, "Ungrouped"), intersect(lvls, "Ungrouped"))
        defined <- setNames(
          vapply(rv$group_defs %||% list(), `[[`, character(1), "color"),
          vapply(rv$group_defs %||% list(), `[[`, character(1), "name")
        )
        fallback <- setNames(resolve_group_colors(input$palette, length(lvls)), lvls)
        col_for_lvl <- ifelse(lvls %in% names(defined), defined[lvls], fallback)
        names(col_for_lvl) <- lvls
        node_df$color.background <- unname(col_for_lvl[grp_labels])
      } else {
        node_df$color.background <- input$node_color %||% "#5B9BD5"
      }
      node_df$color.border    <- input$node_border %||% "#2E4057"
      node_df$borderWidth     <- input$border_width %||% 1
      node_df$font.size       <- input$label_size %||% 12
      node_df$size            <- input$node_size %||% 30

      # Size by centrality
      if (!is.null(rv$centrality_df) && input$node_size_by != "none") {
        cen_col <- switch(input$node_size_by,
          strength = "Strength",
          ei       = "ExpectedInfluence",
          r2       = "R2",
          NULL
        )
        if (!is.null(cen_col) && cen_col %in% colnames(rv$centrality_df)) {
          vals <- rv$centrality_df[[cen_col]]
          vals <- (vals - min(vals)) / (max(vals) - min(vals) + 1e-8)
          base <- input$node_size %||% 30
          scl  <- input$node_scale %||% 1
          node_df$size <- base + scl * vals * base
        }
      }

      # Shape — use "circle" for label-inside, otherwise mapped from selectInput
      layout_algo <- input$layout_algo %||% "spring"
      use_circle  <- (layout_algo == "circle")
      use_grid    <- (layout_algo == "grid")
      label_inside <- isTRUE(input$label_inside)

      node_df$shape <- if (label_inside) {
        "circle"
      } else {
        switch(input$node_shape %||% "circle",
          circle  = "dot",
          square  = "square",
          diamond = "diamond",
          "dot"
        )
      }

      # Precompute positions for circle / grid layouts
      n_nodes <- nrow(node_df)
      if (use_circle) {
        angles <- seq(0, 2 * pi, length.out = n_nodes + 1)[-1]
        node_df$x     <- sin(angles) * 300
        node_df$y     <- cos(angles) * 300
        node_df$fixed <- TRUE
      } else if (use_grid) {
        cols <- ceiling(sqrt(n_nodes))
        node_df$x     <- ((seq_len(n_nodes) - 1) %% cols) * 120
        node_df$y     <- ((seq_len(n_nodes) - 1) %/% cols) * 120
        node_df$fixed <- TRUE
      }

      # Build edges df
      edge_cols  <- resolve_edge_colors(input$palette, input$pos_color, input$neg_color)
      opacity    <- input$edge_opacity %||% 0.8
      edges_list <- list()
      for (i in 1:(nrow(wm) - 1)) {
        for (j in (i + 1):ncol(wm)) {
          w <- wm[i, j]
          if (is.na(w) || abs(w) <= threshold) next
          base_col <- if (w > 0) edge_cols$pos else edge_cols$neg
          max_w <- max(abs(wm), na.rm = TRUE)
          width_range <- c(input$edge_min_width %||% 1, input$edge_max_width %||% 8)
          width <- width_range[1] + (abs(w) / max_w) * diff(width_range)
          edges_list[[length(edges_list) + 1]] <- data.frame(
            from     = i, to = j,
            width    = width,
            base_col = base_col,
            title    = paste0(nodes[i], " — ", nodes[j], ": ", round(w, 3)),
            label    = if (isTRUE(input$show_edge_labels)) as.character(round(w, 2)) else NA,
            smooth = list(type = if ((input$edge_curve %||% 0) > 0) "curvedCW" else "discrete",
                          roundness = input$edge_curve %||% 0),
            stringsAsFactors = FALSE
          )
        }
      }
      edge_df <- if (length(edges_list) > 0) do.call(rbind, edges_list) else
        data.frame(from = integer(0), to = integer(0))

      # vis.js edges only reliably respect per-edge opacity when it's supplied
      # as a NESTED color object (list(color=, opacity=)) rather than baked
      # into an 8-digit hex/rgba string via adjustcolor() — a plain colour
      # string is treated as fully opaque regardless of any alpha channel
      # encoded in it, which is why the opacity slider previously had no
      # visible effect. Building this as a list-column (one row = one list)
      # is the form visNetwork's underlying toJSON conversion turns into the
      # correct nested per-edge JS object.
      if (nrow(edge_df) > 0) {
        edge_df$color <- lapply(edge_df$base_col, function(bc) list(color = bc, opacity = opacity))
        edge_df$base_col <- NULL
      }

      use_physics <- !(use_circle || use_grid)

      visNetwork(node_df, edge_df) |>
        visOptions(highlightNearest = TRUE, nodesIdSelection = TRUE) |>
        visPhysics(
          solver = "forceAtlas2Based",
          forceAtlas2Based = list(
            gravitationalConstant = -(input$repulsion %||% 800),
            centralGravity        = input$gravity %||% 0.3,
            springLength          = 150,
            springConstant        = input$attraction %||% 1
          ),
          stabilization = list(iterations = input$iterations %||% 500),
          enabled = use_physics && isTRUE(input$animate)
        ) |>
        visLayout(randomSeed = 42) |>
        visInteraction(dragNodes = TRUE, dragView = TRUE, zoomView = TRUE) |>
        visEvents(stabilizationIterationsDone = "function() { this.setOptions({physics: {enabled: false}}); }")
    })

    # ── Static network (qgraph) ───────────────────────────────────────────────
    # Gathers the current sidebar settings into a plain list and delegates to
    # the top-level draw_static_network_plot() (defined above, outside this
    # moduleServer) so this on-screen render and mod_reporting.R's figure
    # bundle / the APA docx export are always pixel-for-pixel the same call.
    current_viz_settings <- function() {
      list(
        edge_threshold  = input$edge_threshold  %||% 0,
        node_color_by   = input$node_color_by   %||% "uniform",
        palette         = input$palette         %||% "Pastel1",
        layout_algo     = input$layout_algo      %||% "spring",
        node_color      = input$node_color       %||% "#5B9BD5",
        # Fixes a previously dead control: node_border was collected by the
        # sidebar's colourInput but never included here, so the static/
        # publication qgraph plot (and every figure exported from it) always
        # used qgraph's own default border colour regardless of what was
        # picked in "Node border" above.
        node_border     = input$node_border      %||% "#2E4057",
        label_inside    = isTRUE(input$label_inside),
        node_size       = input$node_size        %||% 30,
        edge_max_width  = input$edge_max_width   %||% 8,
        label_size      = input$label_size       %||% 12,
        pos_color       = input$pos_color        %||% "#2ecc71",
        neg_color       = input$neg_color        %||% "#e74c3c",
        border_width    = input$border_width     %||% 1,
        show_edge_labels = isTRUE(input$show_edge_labels),
        edge_curve      = input$edge_curve       %||% 0,
        bg_color        = input$bg_color         %||% "white",
        highlight_nodes = input$highlight_nodes  %||% character(0),
        highlight_color = input$highlight_color  %||% "#e74c3c",
        highlight_width = input$highlight_width  %||% 4
      )
    }

    # "Highlight nodes" choices depend on the current network's node names,
    # so — unlike the rest of this static sidebar — it has to be rendered
    # server-side rather than baked into visualizationUI().
    output$highlight_nodes_ui <- renderUI({
      selectizeInput(
        ns("highlight_nodes"), NULL,
        choices  = rv$node_names %||% character(0),
        selected = isolate(input$highlight_nodes),
        multiple = TRUE,
        options  = list(placeholder = "None selected")
      )
    })

    draw_qgraph <- function() {
      req(rv$weight_matrix)
      draw_static_network_plot(
        wm = rv$weight_matrix, nodes = rv$node_names %||% colnames(rv$weight_matrix),
        community_membership = rv$community_membership,
        community_labels     = rv$community_labels,
        community_colors     = rv$community_colors,
        var_manifest = rv$var_manifest,
        group_defs   = rv$group_defs,
        settings = current_viz_settings()
      )
    }

    output$static_network <- renderPlot({
      req(rv$weight_matrix)
      draw_qgraph()
    })

    # Mirrors the current Step 4 static-plot settings into rv so
    # mod_reporting.R's figure bundle AND the APA docx export can reconstruct
    # the EXACT plot shown here (same reasoning/pattern as mod_bridge.R /
    # mod_centrality.R / mod_predictability.R / mod_dag.R's identical
    # observers) — without this, every downloaded/reported network figure
    # silently reverted to qgraph's own defaults regardless of what the user
    # set with the Layout/Nodes/Edges/Global sliders and colour pickers.
    observe({
      rv$viz_display_settings <- current_viz_settings()
    })

    # Restores every sidebar control above from a loaded project/autosave —
    # same reasoning as mod_dag.R's identical observer. Field names in
    # current_viz_settings() already match their widget ids 1:1 (no prefix
    # mismatch to remap here), so the loaded list can be passed straight
    # through. `highlight_nodes` is excluded from the generic spec — a
    # selectizeInput(multiple = TRUE) needs updateSelectizeInput(), and its
    # choices are only populated once rv$node_names is available, i.e. after
    # highlight_nodes_ui above has rendered — so it's restored directly.
    observeEvent(rv$ui_restore_token, {
      vals <- rv$viz_display_settings
      req(vals)
      restore_ui_state(session, ns, vals, list(
        edge_threshold   = "slider",
        node_color_by    = "select",
        palette          = "picker",
        layout_algo      = "select",
        node_color       = "colour",
        node_border      = "colour",
        label_inside     = "checkbox",
        node_size        = "slider",
        edge_max_width   = "slider",
        label_size       = "slider",
        pos_color        = "colour",
        neg_color        = "colour",
        border_width     = "slider",
        show_edge_labels = "checkbox",
        edge_curve       = "slider",
        bg_color         = "colour",
        highlight_color  = "colour",
        highlight_width  = "slider"
      ))
      if (!is.null(vals$highlight_nodes)) {
        tryCatch(
          updateSelectizeInput(session, "highlight_nodes", selected = vals$highlight_nodes),
          error = function(e) NULL
        )
      }
    }, ignoreInit = TRUE)

    # ── Downloads ─────────────────────────────────────────────────────────────
    dl_network_handler <- function(dpi, fmt) {
      downloadHandler(
        # dpi is NA for vector formats (svg/pdf) — "300dpi"/"600dpi" only
        # makes sense for the two raster (PNG) variants, so it's omitted
        # from the description rather than printing a literal "NAdpi".
        filename = function() {
          desc <- if (is.na(dpi)) "Network_Plot" else paste0("Network_Plot_", dpi, "dpi")
          fig_filename(rv, "network", desc, fmt)
        },
        content  = function(file) {
          req(rv$weight_matrix)
          if (fmt == "svg") {
            svglite::svglite(file, width = 10, height = 8)
          } else if (fmt == "pdf") {
            grDevices::pdf(file, width = 10, height = 8)
          } else {
            grDevices::png(file, width = 10, height = 8, units = "in", res = dpi)
          }
          draw_qgraph()
          grDevices::dev.off()
        }
      )
    }

    output$dl_png_300 <- dl_network_handler(300, "png")
    output$dl_png_600 <- dl_network_handler(600, "png")
    output$dl_svg     <- dl_network_handler(NA,  "svg")
    output$dl_pdf     <- dl_network_handler(NA,  "pdf")

    # ── Heatmap ───────────────────────────────────────────────────────────────
    output$heatmap_controls <- renderUI({
      layout_columns(
        col_widths = c(4, 4, 4),
        selectInput(ns("hm_order"), "Variable ordering:",
                    choices = c("Original" = "original", "Hierarchical" = "hclust",
                                "Community" = "community")),
        checkboxInput(ns("hm_values"), "Show values in cells", FALSE),
        checkboxInput(ns("hm_borders"), "Cell borders", TRUE)
      )
    })

    output$heatmap_plot <- renderPlot({
      req(rv$weight_matrix)
      wm    <- rv$weight_matrix
      nodes <- rv$node_names %||% colnames(wm)
      rownames(wm) <- colnames(wm) <- nodes

      order_arg <- switch(input$hm_order %||% "original",
        hclust    = "hclust",
        community = if (!is.null(rv$community_membership)) "original" else "original",
        "original"
      )

      corrplot::corrplot(
        wm,
        is.corr     = FALSE,
        method      = "color",
        type        = "full",
        order       = order_arg,
        tl.cex      = 0.85,
        tl.col      = "black",
        addCoef.col = if (isTRUE(input$hm_values)) "black" else NULL,
        number.cex  = 0.65,
        col         = corrplot::COL2("RdBu", 200),
        addgrid.col = if (isTRUE(input$hm_borders)) "grey80" else NA,
        mar         = c(0, 0, 1, 0),
        title       = "Network Weight Matrix"
      )
    })

    output$dl_heatmap <- downloadHandler(
      filename = function() plain_filename("Edge_Weight_Heatmap", "png"),
      content  = function(file) {
        req(rv$weight_matrix)
        grDevices::png(file, width = 10, height = 9, units = "in", res = 300)
        wm    <- rv$weight_matrix
        nodes <- rv$node_names %||% colnames(wm)
        rownames(wm) <- colnames(wm) <- nodes
        corrplot::corrplot(wm, is.corr = FALSE, method = "color", type = "full",
                           tl.cex = 0.85, col = corrplot::COL2("RdBu", 200))
        grDevices::dev.off()
      }
    )

    # ── Edge legend ───────────────────────────────────────────────────────────
    output$edge_legend_ui <- renderUI({
      req(rv$weight_matrix)
      wm       <- rv$weight_matrix
      non_zero <- wm[upper.tri(wm)][abs(wm[upper.tri(wm)]) > (input$edge_threshold %||% 0)]
      if (length(non_zero) == 0) return(div("No visible edges."))

      sorted    <- sort(non_zero)
      n_pos     <- sum(sorted > 0)
      n_neg     <- sum(sorted < 0)
      max_abs   <- max(abs(sorted))

      tagList(
        div(class = "p-3",
          layout_columns(
            col_widths = c(4, 4, 4),
            div(class = "text-center border rounded p-2",
                div(class = "text-muted small", "Non-zero edges"),
                div(class = "fw-bold fs-4", length(non_zero))),
            div(class = "text-center border rounded p-2",
                div(class = "text-muted small", "Positive edges"),
                div(class = "fw-bold fs-4 text-success", n_pos)),
            div(class = "text-center border rounded p-2",
                div(class = "text-muted small", "Negative edges"),
                div(class = "fw-bold fs-4 text-danger", n_neg))
          ),
          tags$hr(),
          div(class = "small text-muted mb-1", "Edge weight distribution:"),
          plotOutput(ns("edge_dist_plot"), height = "200px"),
          div(class = "d-flex justify-content-between small text-muted mt-1",
              paste("Min:", round(min(sorted), 3)),
              paste("Max:", round(max(sorted), 3))),
          tags$hr(),
          div(class = "small p-2",
            tags$p(tags$b("How to read edge weights: "),
                   "In an EBICglasso network, edges are ", tags$b("partial correlations"),
                   " — the association between two variables after controlling for all other
                    variables. Values range roughly −1 to +1."),
            tags$ul(
              tags$li(tags$b("Positive edge (green): "), "two symptoms tend to co-occur
                after removing shared variance with all other symptoms."),
              tags$li(tags$b("Negative edge (red): "), "one symptom's presence is associated
                with absence of the other, controlling for everything else. Rare in
                psychopathology networks but theoretically meaningful."),
              tags$li(tags$b("No edge (zero): "), "the two symptoms are conditionally independent
                given all others — the LASSO regularisation set this connection to exactly zero.")
            ),
            tags$p("Edge width is proportional to |weight|. Thicker edges = stronger associations.
                    See ", tags$a("Epskamp & Fried (2018)", target = "_blank",
                    href = "https://doi.org/10.1037/met0000167"),
                   " for full interpretation guidance.")
          )
        )
      )
    })

    output$edge_dist_plot <- renderPlot({
      req(rv$weight_matrix)
      wm       <- rv$weight_matrix
      non_zero <- wm[upper.tri(wm)][abs(wm[upper.tri(wm)]) > (input$edge_threshold %||% 0)]
      if (length(non_zero) == 0) return(invisible())
      df_plot <- data.frame(w = non_zero)
      ggplot(df_plot, aes(x = w, fill = w > 0)) +
        geom_histogram(bins = 20, colour = "white", alpha = 0.85) +
        scale_fill_manual(values = c("TRUE" = "#2ecc71", "FALSE" = "#e74c3c"),
                          guide = "none") +
        geom_vline(xintercept = 0, linetype = "dashed", colour = "grey40") +
        labs(x = "Edge weight", y = "Count") +
        theme_minimal(base_size = 12)
    })

    # ── Preset handler ────────────────────────────────────────────────────────
    observeEvent(input$apply_preset, {
      req(input$preset)
      preset <- input$preset
      if (preset == "apa") {
        # APA publication style: light nodes, dark grey positive edges, light grey negative
        # vsize in qgraph terms will be 24*0.28 ≈ 6.7 — standard publication node size
        updateColourInput(session, "node_color",   value = "#E8E8E8")
        updateColourInput(session, "node_border",  value = "#333333")
        updateColourInput(session, "pos_color",    value = "#2C3E50")
        updateColourInput(session, "neg_color",    value = "#AAAAAA")
        updateColourInput(session, "bg_color",     value = "#FFFFFF")
        updateSliderInput(session, "node_size",    value = 24)
        updateSliderInput(session, "edge_max_width", value = 6)
        updateSliderInput(session, "edge_min_width", value = 1)
        updateSliderInput(session, "label_size",   value = 11)
        updateSliderInput(session, "border_width", value = 2)
        updateSliderInput(session, "edge_opacity", value = 0.9)
        showNotification("APA Publication preset applied.", type = "message")
      } else if (preset == "dark") {
        updateColourInput(session, "bg_color",    value = "#1a1a2e")
        updateColourInput(session, "node_color",  value = "#e94560")
        updateColourInput(session, "node_border", value = "#ffffff")
        updateColourInput(session, "pos_color",   value = "#00b4d8")
        updateColourInput(session, "neg_color",   value = "#ff6b6b")
        showNotification("Dark Poster preset applied.", type = "message")
      } else if (preset == "hc") {
        updateCheckboxInput(session, "high_contrast", value = TRUE)
        updateColourInput(session, "pos_color",   value = "#0000FF")
        updateColourInput(session, "neg_color",   value = "#FF0000")
        updateColourInput(session, "bg_color",    value = "#FFFFFF")
        showNotification("High-contrast preset applied.", type = "message")
      }
    })

    observeEvent(input$reset_defaults, {
      updateSliderInput(session, "node_size",      value = 30)
      updateSliderInput(session, "node_scale",     value = 1)
      updateSliderInput(session, "border_width",   value = 1)
      updateSliderInput(session, "label_size",     value = 12)
      updateSliderInput(session, "label_dist",     value = 2)
      updateSliderInput(session, "edge_min_width", value = 1)
      updateSliderInput(session, "edge_max_width", value = 8)
      updateSliderInput(session, "edge_opacity",   value = 0.8)
      updateSliderInput(session, "edge_threshold", value = 0)
      updateSliderInput(session, "edge_curve",     value = 0)
      updateSliderInput(session, "repulsion",      value = 800)
      updateSliderInput(session, "attraction",     value = 1)
      updateSliderInput(session, "gravity",        value = 0.3)
      updateSliderInput(session, "iterations",     value = 500)
      updateColourInput(session, "node_color",     value = "#5B9BD5")
      updateColourInput(session, "node_border",    value = "#2E4057")
      updateColourInput(session, "pos_color",      value = "#2ecc71")
      updateColourInput(session, "neg_color",      value = "#e74c3c")
      updateColourInput(session, "bg_color",       value = "#FFFFFF")
      showNotification("Reset to default settings.", type = "message")
    })

  })
}

