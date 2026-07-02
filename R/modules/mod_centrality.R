# Module 5 — Centrality Analysis

# Human-readable strip titles for each measure key
CENT_LABELS <- c(
  "Strength"               = "Strength",
  "ExpectedInfluence"      = "Expected\nInfluence",
  "ExpectedInfluence2step" = "Expected\nInfluence\n(2-step)",
  "Betweenness"            = "Betweenness",
  "Closeness"              = "Closeness"
)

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
build_centrality_ladder <- function(df_wide, measures, node_order,
                                     normalize, text_size, point_size, line_width,
                                     line_colour = "black") {
  if (length(measures) == 0 || nrow(df_wide) == 0) return(NULL)

  node_order <- node_order[node_order %in% df_wide$Node]

  panels <- lapply(measures, function(m) {
    vals <- df_wide[[m]]
    if (is.null(vals) || all(is.na(vals))) return(NULL)

    v <- as.numeric(vals)
    if (normalize) {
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

    ggplot(panel_df, aes(x = Value, y = Node, group = 1)) +
      geom_path(colour = line_colour, linewidth = line_width) +
      geom_point(colour = line_colour, size = point_size) +
      geom_vline(xintercept = 0, colour = "grey55",
                 linewidth = 0.35, linetype = "dashed") +
      labs(x = NULL, y = NULL,
           title = CENT_LABELS[m] %||% m) +
      theme_bw(base_size = text_size) +
      theme(
        panel.grid.major   = element_line(colour = "grey85", linewidth = 0.3),
        panel.grid.minor   = element_blank(),
        plot.title         = element_text(face = "bold", size = text_size,
                                          hjust = 0.5, lineheight = 0.9),
        axis.text.y        = element_text(size = text_size - 1),
        axis.text.x        = element_text(size = text_size - 1),
        plot.margin        = margin(4, 8, 4, 4)
      )
  })

  panels <- Filter(Negate(is.null), panels)
  if (length(panels) == 0) return(NULL)

  x_lab <- if (normalize) "Standardised Centrality (z-score)" else "Centrality"

  combined <- if (length(panels) == 1) panels[[1]]
              else patchwork::wrap_plots(panels, nrow = 1)

  combined +
    patchwork::plot_annotation(
      caption = x_lab,
      theme   = theme(
        plot.caption = element_text(hjust = 0.5, size = text_size - 1,
                                    colour = "grey40", margin = margin(t = 4))
      )
    )
}

# ── UI ────────────────────────────────────────────────────────────────────────
centralityUI <- function(id) {
  ns <- NS(id)

  tagList(
    h4("Step 6 — Centrality Analysis", class = "mb-3"),
    uiOutput(ns("no_network_msg")),

    layout_sidebar(
      sidebar = sidebar(
        width = 280,
        open  = TRUE,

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
          selected = "Strength"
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
        checkboxInput(ns("scale_z"), "Standardise values (z-scores)", TRUE),
        sliderInput(ns("axis_text"),   "Text size:",   6, 18, 11, 1),
        sliderInput(ns("point_size"),  "Point size:",  0.5, 5, 2, 0.5),
        sliderInput(ns("line_width"),  "Line width:",  0.2, 2.0, 0.7, 0.1),
        colourInput(ns("line_colour"), "Line colour:", value = "#000000")
      ),

      div(
        uiOutput(ns("stability_banner")),

        navset_card_tab(
          nav_panel(
            "Centrality Plot",
            icon = bsicons::bs_icon("graph-up"),
            # Static plotOutput — always in DOM
            plotOutput(ns("centrality_plot"), height = "auto"),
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
          card(
            card_header(tags$b("Centrality Measures — What they mean")),
            card_body(
              class = "small",
              tags$dl(
                tags$dt("Strength"),
                tags$dd("Sum of absolute edge weights for a node. The most stable
                         centrality measure and recommended default for reporting."),
                tags$dt("Expected Influence (1-step)"),
                tags$dd("Like strength, but signs are preserved: negative connections
                         reduce EI. Proposed by ",
                         tags$a("Robinaugh et al. (2016)",
                                href = "https://doi.org/10.1017/S0033291715002974",
                                target = "_blank"),
                         " as more clinically meaningful in networks with negative edges."),
                tags$dt("Expected Influence (2-step)"),
                tags$dd("Extends 1-step EI to include neighbours-of-neighbours.
                         Use with caution — propagation assumptions are strong."),
                tags$dt("Betweenness & Closeness (advanced)"),
                tags$dd(
                  tags$a("Bringmann et al. (2019)",
                         href = "https://doi.org/10.1177/0956797619867226",
                         target = "_blank"),
                  " showed these measures are poorly stable in typical psychology
                   datasets. Only use if CS ≥ 0.50 and N > 500.")
              ),
              div(class = "alert alert-warning p-2 mt-2 small",
                  tags$b("Interpretation caution: "),
                  "High centrality does not mean a variable is causal. Rankings require
                   bootstrap stability validation (CS ≥ 0.25) before being reported.")
            )
          ),
          next_step_card("Community Detection", "communities",
                         "Identify modules/clusters within your network using walktrap or EGA.")
        )
      )
    )
  )
}
