# Module 4 — Network Visualization
# Full aesthetic control: layout, node/edge sliders, color pickers, export

# ── UI ────────────────────────────────────────────────────────────────────────

visualizationUI <- function(id) {
  ns <- NS(id)

  # Sidebar is defined here (static UI) so inputs never reset on network re-render.
  # Evidence: preserving user state reduces frustration and re-work (Nielsen H#3:
  # User Control and Freedom; Norman 2013: consistency preserves mental models).
  tagList(
    h4("Step 4 — Visualise Your Network", class = "mb-3"),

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
                  " Run centrality (Step 6) or predictability (Step 9) first to enable centrality/R² scaling."),
              colourInput(ns("node_color"),   "Node fill:", value = "#5B9BD5"),
              colourInput(ns("node_border"),  "Node border:", value = "#2E4057"),
              slider_tip(ns("node_size"),   "Base node size:", "Overall size of all nodes.", 5, 100, 30, 1),
              slider_tip(ns("node_scale"),  "Centrality scaling:", "Multiplier applied to centrality-based sizing.", 0.5, 5, 1, 0.1),
              slider_tip(ns("border_width"),"Border width:", "Width of the node border ring.", 0, 5, 1, 0.5),
              slider_tip(ns("label_size"),  "Label font size:", "Font size for node labels.", 6, 24, 12, 1),
              slider_tip(ns("label_dist"),  "Label distance:", "Distance between label and node centre.", 0, 20, 2, 1),
              checkboxInput(ns("label_inside"), "Labels inside nodes (static mode)", FALSE)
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
                        choices = c("Pastel"          = "Pastel1",
                                    "Colorblind-safe" = "Set2",
                                    "Vivid"           = "Set1",
                                    "Dark"            = "Dark2",
                                    "Paired"          = "Paired"),
                        selected = "Pastel1"),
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

visualizationServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Gate: need an estimated network ──────────────────────────────────────
    output$no_network_msg <- renderUI({
      if (is.null(rv$network_object)) {
        div(class = "alert alert-info",
            icon("info-circle"),
            " Please estimate a network in Step 3 before visualising.")
      }
    })

    # Canvas-only output (sidebar is static in UI; only canvas reacts to network changes)
    output$viz_canvas <- renderUI({
      req(rv$network_object)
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
    })

    # ── Interactive network (visNetwork) ──────────────────────────────────────
    output$vis_network <- renderVisNetwork({
      req(rv$weight_matrix)
      wm    <- rv$weight_matrix
      nodes <- rv$node_names %||% colnames(wm)
      threshold <- input$edge_threshold %||% 0
      node_df$color.border    <- input$node_border %||% "#2E4057"
      node_df$borderWidth     <- input$border_width %||% 1
      node_df$font.size       <- input$label_size %||% 12
      node_df$size            <- input$node_size %||% 30

      # Shape — use "circle" for label-inside, otherwise mapped from selectInput
      layout_algo <- input$layout_algo %||% "spring"
      use_circle  <- (layout_algo == "circle")
      use_grid    <- (layout_algo == "grid")
      label_inside <- isTRUE(input$label_inside)

      # Precompute positions for circle / grid layouts
      n_nodes <- nrow(node_df)

      # Build edges df
      edges_list <- list()
      edge_df <- if (length(edges_list) > 0) do.call(rbind, edges_list) else
        data.frame(from = integer(0), to = integer(0))

      use_physics <- !(use_circle || use_grid)

    output$static_network <- renderPlot({
      req(rv$weight_matrix)
      draw_qgraph()
    })

    output$dl_png_300 <- dl_network_handler(300, "png")
    output$dl_png_600 <- dl_network_handler(600, "png")
    output$dl_svg     <- dl_network_handler(NA,  "svg")
    output$dl_pdf     <- dl_network_handler(NA,  "pdf")
    }
    )
  }
  )
}
