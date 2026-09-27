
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
