
    # ── Gate: need an estimated network ──────────────────────────────────────
    output$no_network_msg <- renderUI({
      if (is.null(rv$network_object)) {
        div(class = "alert alert-info",
            icon("info-circle"),
            " Please estimate a network in Estimate before visualising.")
      }
    })

    # ── Highlight selector (needs node names, so it is rendered server-side) ──
    output$highlight_nodes_ui <- renderUI({
      selectizeInput(
        ns("highlight_nodes"), NULL,
        choices  = unname(as.character(rv$node_names %||% character(0))),
        selected = isolate(input$highlight_nodes),
        multiple = TRUE,
        options  = list(placeholder = "None selected")
      )
    })

    # ── Mirror the FULL spec into rv (report, APA export, replication script,
    # project save) and restore it from a loaded project ──────────────────────
    observe({
      rv$viz_display_settings <- spec_now()
    })

    # ── Heatmap ───────────────────────────────────────────────────────────────
    output$heatmap_controls <- renderUI({
      layout_columns(
        col_widths = c(4, 4, 4),
        selectInput(ns("hm_order"), "Variable ordering:",
                    choices = c("Original" = "original", "Hierarchical cluster" = "hclust",
                                "By community" = "community"),
                    selected = isolate(input$hm_order) %||% "original"),
        checkboxInput(ns("hm_values"), "Show values in cells", isolate(input$hm_values) %||% FALSE),
        checkboxInput(ns("hm_borders"), "Cell borders", isolate(input$hm_borders) %||% TRUE)
      )
    })

    # ── Edge legend ───────────────────────────────────────────────────────────
    output$edge_legend_ui <- renderUI({
      req(rv$weight_matrix)
      wm       <- rv$weight_matrix
      thr      <- spec_d()$edge_threshold
      non_zero <- wm[upper.tri(wm)][abs(wm[upper.tri(wm)]) > thr]
      if (length(non_zero) == 0) return(div("No visible edges."))

      sorted    <- sort(non_zero)
      n_pos     <- sum(sorted > 0)
      n_neg     <- sum(sorted < 0)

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
          plotOutput(ns("edge_dist_plot"), height = "220px"),
          div(class = "d-flex justify-content-between small text-muted mt-1",
              paste("Min:", round(min(sorted), 3)),
              paste("Max:", round(max(sorted), 3))),
          tags$hr(),
          div(class = "small p-2",
            tags$p(tags$b("How to read edge weights: "),
                   "In an EBICglasso network, edges are ", tags$b("partial correlations"),
                   " — the association between two variables after controlling for all other ",
                   "variables. Values range roughly −1 to +1."),
            tags$ul(
              tags$li(tags$b("Positive edge: "), "two symptoms tend to co-occur after removing ",
                      "shared variance with all other symptoms."),
              tags$li(tags$b("Negative edge: "), "one symptom's presence is associated with absence ",
                      "of the other, controlling for everything else. Rare in psychopathology ",
                      "networks but theoretically meaningful."),
              tags$li(tags$b("No edge (zero): "), "the two symptoms are conditionally independent ",
                      "given all others — the regularisation set this connection to exactly zero.")
            ),
            tags$p("Edge width is proportional to |weight|. Thicker edges = stronger associations. ",
                   "See ", tags$a("Epskamp & Fried (2018)", target = "_blank",
                   href = "https://doi.org/10.1037/met0000167"), " for full interpretation guidance.")
          )
        )
      )
    })
