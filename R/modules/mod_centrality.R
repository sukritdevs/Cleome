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

# ── Server ────────────────────────────────────────────────────────────────────
centralityServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Gate message ─────────────────────────────────────────────────────────
    output$no_network_msg <- renderUI({
      if (is.null(rv$network_object))
        div(class = "alert alert-info", icon("info-circle"),
            " Estimate a network in Step 3 first.")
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
                       "Run Bootstrap Stability (Step 5) before interpreting rankings."))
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
        cs_block
      )
    })

    outputOptions(output, "stability_banner", suspendWhenHidden = FALSE)

    # ── Compute centrality (reactive, auto-runs when network changes) ─────────
    centrality_data <- reactive({
      req(rv$network_object)
      wm    <- rv$weight_matrix
      nodes <- rv$node_names %||% colnames(wm)

      tryCatch({
        cen <- qgraph::centrality_auto(rv$network_object)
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
        df
      }, error = function(e) {
        showNotification(paste("Centrality error:", e$message), type = "error", duration = NULL)
        NULL
      })
    })

    # ── Resolved node order (reactive — depends on sort inputs) ───────────────
    node_order_r <- reactive({
      df <- centrality_data()
      req(df)
      nodes <- df$Node
      compute_node_order(
        nodes              = nodes,
        df_wide            = df,
        sort_by            = input$sort_by   %||% "Strength",
        sort_dir           = input$sort_dir  %||% "asc",
        community_membership = rv$community_membership,
        community_labels     = rv$community_labels
      )
    })

    # ── renderPlot ────────────────────────────────────────────────────────────
    output$centrality_plot <- renderPlot({
      df <- centrality_data()
      if (is.null(df)) {
        plot.new(); text(0.5, 0.5, "No centrality data yet.", col = "grey50")
        return(invisible())
      }

      all_measures <- c(
        input$measures %||% c("Strength", "ExpectedInfluence"),
        if (isTRUE(input$show_advanced)) input$advanced_measures
      )
      all_measures <- intersect(all_measures, colnames(df))
      if (length(all_measures) == 0) all_measures <- "Strength"

      p <- build_centrality_ladder(
        df_wide     = df,
        measures    = all_measures,
        node_order  = node_order_r(),
        normalize   = isTRUE(input$scale_z  %||% TRUE),
        text_size   = input$axis_text        %||% 11,
        point_size  = input$point_size       %||% 2,
        line_width  = input$line_width       %||% 0.7,
        line_colour = input$line_colour      %||% "#000000"
      )

      if (!is.null(p)) print(p)
    },
    # res = 96 matches screen DPI → sharp rendering; height scales with node count
    res    = 96,
    height = function() {
      n <- length(rv$node_names %||% colnames(rv$weight_matrix %||% matrix()))
      max(420, n * 22 + 100)
    })

    outputOptions(output, "centrality_plot", suspendWhenHidden = FALSE)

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
        df_wide     = df,
        measures    = all_measures,
        node_order  = node_order_r(),
        normalize   = isTRUE(input$scale_z  %||% TRUE),
        text_size   = input$axis_text        %||% 11,
        point_size  = input$point_size       %||% 2,
        line_width  = input$line_width       %||% 0.7,
        line_colour = input$line_colour      %||% "#000000"
      )
    }

    output$dl_centrality_png <- downloadHandler(
      filename = function() paste0("centrality_", Sys.Date(), ".png"),
      content  = function(file) {
        p <- make_dl_centrality(); req(p)
        n  <- nrow(centrality_data())
        nm <- length(input$measures %||% 2)
        grDevices::png(file,
                       width  = 3.5 * nm + 2,
                       height = max(5, n * 0.25 + 1.5),
                       units  = "in", res = 300)
        print(p); grDevices::dev.off()
      }
    )
    output$dl_centrality_svg <- downloadHandler(
      filename = function() paste0("centrality_", Sys.Date(), ".svg"),
      content  = function(file) {
        p <- make_dl_centrality(); req(p)
        n  <- nrow(centrality_data())
        nm <- length(input$measures %||% 2)
        svglite::svglite(file,
                         width  = 3.5 * nm + 2,
                         height = max(5, n * 0.25 + 1.5))
        print(p); grDevices::dev.off()
      }
    )
    output$dl_centrality_csv <- downloadHandler(
      filename = function() paste0("centrality_", Sys.Date(), ".csv"),
      content  = function(file) write.csv(centrality_data(), file, row.names = FALSE)
    )
    output$dl_centrality_xlsx <- downloadHandler(
      filename = function() paste0("centrality_", Sys.Date(), ".xlsx"),
      content  = function(file) openxlsx::write.xlsx(centrality_data(), file)
    )

  })
}
