#' @include mod_relimp.R helpers_net_controls.R
NULL

# Module 4 — Network Visualization
#
# One figure spec (R/helpers_network_figure.R) drives the interactive view, the
# static preview, every download and the report figure, and node positions are
# computed once and cached on rv — so what you style and drag is exactly what
# you save. See that file's header for the history of why this page used to
# disagree with its own downloads.

# ── UI ────────────────────────────────────────────────────────────────────────

visualizationUI <- function(id) {
  ns <- NS(id)

  # The sidebar is static UI so inputs never reset when the network re-renders.
  tagList(
    page_header("visualize"),

    uiOutput(ns("no_network_msg")),

    layout_sidebar(
      sidebar = sidebar(
        width = 340,
        open  = TRUE,

        radioButtons(ns("view_mode"), "View mode:",
                     choices  = c("Interactive (drag nodes)" = "interactive",
                                  "Publication preview (exact export)" = "static"),
                     selected = "interactive", inline = FALSE),
        div(class = "small text-muted mb-2",
            "Both views draw from the same positions and the same style settings. Saved figures are ",
            "always rendered from the publication preview."),

        net_controls_ui(ns, "network")
      ),

      div(uiOutput(ns("viz_canvas")))
    )
  )
}

# ── Server ────────────────────────────────────────────────────────────────────


#' Everything needed to draw the undirected network figure from rv + a spec.
#'
#' The single entry point shared by the interactive view, the preview, the
#' downloads and the report/APA export (R/mod_reporting.R), so they cannot
#' disagree. Positions come from (and are written back to) rv$viz_layout.
#'
#' @param settings Raw spec list; defaults to the mirrored rv$viz_display_settings.
#' @param use_manual FALSE reads hand-dragged positions without a reactive
#'   dependency on them (so the interactive widget is not rebuilt mid-drag).
network_figure_prep <- function(rv, settings = NULL, use_manual = TRUE) {
  wm  <- rv$weight_matrix
  s   <- net_spec(settings %||% rv$viz_display_settings, "network")
  lbl <- unname(as.character(rv$node_names %||% colnames(wm)))
  raw <- names(rv$node_names) %||% colnames(wm)
  gi  <- net_group_info(s, lbl, raw,
                        community_membership = rv$community_membership,
                        community_labels     = rv$community_labels,
                        community_colors     = rv$community_colors,
                        var_manifest         = rv$var_manifest,
                        group_defs           = rv$group_defs)
  manual <- if (use_manual) rv$viz_manual_positions else isolate(rv$viz_manual_positions)
  res <- net_layout_cached(isolate(rv$viz_layout), wm, s$layout_algo, s$layout_seed,
                           nodes = lbl, groups = gi$groups, manual = manual)
  if (!identical(isolate(rv$viz_layout)$sig, res$store$sig)) rv$viz_layout <- res$store
  sv <- if (!identical(s$node_size_by, "none"))
    net_node_metric(s$node_size_by, lbl, wm, rv$centrality_df, rv$r2_values, raw) else NULL
  net_prepare(lbl, res$positions, net_edges_from_matrix(wm), s,
              groups = gi$groups, group_colors = gi$colors, size_values = sv)
}

# Names of the interactive widget's visNetwork "dragEnd" input.
.viz_vis_input <- "vis_positions"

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

    # ── Spec & data reactives ────────────────────────────────────────────────
    spec_now <- reactive(net_input_spec(input, "network"))
    spec_d   <- debounce(spec_now, 250)

    node_labels <- reactive({
      req(rv$weight_matrix)
      unname(as.character(rv$node_names %||% colnames(rv$weight_matrix)))
    })

    build_prep <- function(s, use_manual = TRUE) network_figure_prep(rv, s, use_manual)

    prep_static <- reactive({ req(rv$weight_matrix); build_prep(spec_d(), use_manual = TRUE) })
    # The interactive widget must NOT rebuild (losing the user's zoom/pan) each
    # time a drag updates the manual positions, so it reads them isolated.
    prep_vis    <- reactive({ req(rv$weight_matrix); build_prep(spec_d(), use_manual = FALSE) })

    # ── Canvas ───────────────────────────────────────────────────────────────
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
                visNetworkOutput(ns("vis_network"), height = "620px"),
                uiOutput(ns("vis_note"))
              ),
              conditionalPanel(
                condition = paste0("input['", ns("view_mode"), "'] == 'static'"),
                plotOutput(ns("static_network"), height = "auto")
              )
            ),
            div(
              class = "mt-3",
              figure_download_ui(ns, "dl_net"),
              div(class = "d-inline-flex gap-2 ms-2",
                  downloadButton(ns("dl_net_html"), "Interactive HTML",
                                 class = "btn-sm btn-outline-secondary",
                                 title = "Standalone page with the draggable network."),
                  downloadButton(ns("dl_net_edges"), "Edge list (CSV)",
                                 class = "btn-sm btn-outline-secondary")),
              div(class = "small text-muted mt-1", uiOutput(ns("export_note"), inline = TRUE))
            )
          ),

          nav_panel(
            "Weight Matrix",
            icon = bsicons::bs_icon("grid-fill"),
            uiOutput(ns("heatmap_controls")),
            plotOutput(ns("heatmap_plot"), height = "560px"),
            div(class = "mt-2", figure_download_ui(ns, "dl_heatmap", label = "Save heatmap:")),
            div(class = "mt-3 small p-2 border-top",
              tags$p(tags$b("What the weight matrix shows: "),
                     "Each cell shows the association between two variables after controlling for ",
                     "all other variables in the network. Blue = positive; red = negative. White ",
                     "(near zero) = conditional independence."),
              tags$p("This is the same information as the network graph but in tabular form. ",
                     "Use it to identify the exact magnitude of specific connections, or to ",
                     "check for near-redundant variables (cells close to ±1.0).")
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

    output$export_note <- renderUI({
      s <- spec_now()
      sprintf("Exports use a %s × %s in canvas at the “Figure export” resolution (%d dpi) set in the top bar.",
              format(s$fig_width), format(s$fig_height), export_dpi(rv))
    })

    output$vis_note <- renderUI({
      s <- spec_d()
      if (s$label_pos %in% c("above", "left", "right"))
        div(class = "small text-muted mt-1",
            bsicons::bs_icon("info-circle"),
            sprintf(" The interactive view draws labels %s the node; the preview and every export use your chosen “%s” position.",
                    "below", s$label_pos))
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

    # ── Interactive network (visNetwork) ─────────────────────────────────────
    output$vis_network <- renderVisNetwork({
      req(rv$weight_matrix)
      net_build_vis(prep_vis(), drag_input = ns(.viz_vis_input))
    })

    # Dragging in the interactive view stores the new positions as the
    # "manual" layout, so the preview, downloads and report match what is on
    # screen instead of silently reverting to the computed layout.
    observeEvent(input[[.viz_vis_input]], {
      pos <- input[[.viz_vis_input]]
      p <- length(node_labels())
      m <- matrix(NA_real_, p, 2)
      for (i in seq_len(p)) {
        e <- pos[[as.character(i)]]
        if (!is.null(e)) m[i, ] <- c(e$x, -e$y) / NET_VIS_SCALE
      }
      if (anyNA(m)) return()
      rv$viz_manual_positions <- m
      if (!identical(input$layout_algo, "manual")) {
        updateSelectInput(session, "layout_algo", selected = "manual")
      }
    })

    # ── Static publication preview (same drawing code as every export) ────────
    output$static_network <- renderPlot({
      req(rv$weight_matrix)
      net_render(prep_static())
    },
    height = function() {
      w <- session$clientData[[paste0("output_", ns("static_network"), "_width")]] %||% 800
      s <- spec_d()
      h <- round(w * s$fig_height / s$fig_width)
      max(300, min(1100, h))
    },
    res = 110)

    # ── Layout reset ─────────────────────────────────────────────────────────
    net_controls_server(input, session, "network", on_reset_layout = function() {
      rv$viz_manual_positions <- NULL
      rv$viz_layout <- NULL
      if (identical(input$layout_algo, "manual")) updateSelectInput(session, "layout_algo", selected = "spring")
      showNotification("Node positions reset to the computed layout.", type = "message")
    })

    # ── Mirror the FULL spec into rv (report, APA export, replication script,
    # project save) and restore it from a loaded project ──────────────────────
    observe({
      rv$viz_display_settings <- spec_now()
    })

    observeEvent(rv$ui_restore_token, {
      vals <- rv$viz_display_settings
      req(vals)
      net_update_inputs(session, net_spec(vals, "network"))
    }, ignoreInit = TRUE)

    # ── Downloads ─────────────────────────────────────────────────────────────
    register_figure_downloads(
      output, "dl_net", rv,
      filename = function(ext) fig_filename(rv, "network", "Network_Plot", ext),
      draw     = function() { req(rv$weight_matrix); net_render(build_prep(spec_now(), TRUE)) },
      width    = function() spec_now()$fig_width,
      height   = function() spec_now()$fig_height,
      bg       = function() { s <- spec_now(); if (isTRUE(s$bg_transparent)) "transparent" else s$bg_color },
      label    = "Network figure"
    )

    # A single self-contained .html needs pandoc; without it the page and its
    # JavaScript libraries are delivered together as a .zip instead.
    html_single <- function() isTRUE(tryCatch(rmarkdown::pandoc_available(), error = function(e) FALSE))
    output$dl_net_html <- downloadHandler(
      filename = function() fig_filename(rv, "network", "Network_Interactive", if (html_single()) "html" else "zip"),
      content  = safe_download(function(file) {
        req(rv$weight_matrix)
        widget <- net_build_vis(build_prep(spec_now(), TRUE), drag_input = NULL)
        if (html_single()) {
          htmlwidgets::saveWidget(widget, file, selfcontained = TRUE, title = "Cleome network")
        } else {
          d <- file.path(tempdir(), paste0("net_html_", as.integer(Sys.time())))
          dir.create(d, showWarnings = FALSE)
          htmlwidgets::saveWidget(widget, file.path(d, "network.html"), selfcontained = FALSE,
                                  title = "Cleome network", libdir = "lib")
          zip::zip(file, files = list.files(d, recursive = TRUE), root = d)
        }
      }, label = "Interactive HTML")
    )

    output$dl_net_edges <- downloadHandler(
      filename = function() plain_filename("Network_Edge_List", "csv"),
      content  = safe_download(function(file) {
        req(rv$weight_matrix)
        pr <- build_prep(spec_now(), TRUE)
        ed <- pr$edges
        out <- data.frame(
          From = pr$nodes$label[ed$from], To = pr$nodes$label[ed$to],
          Weight = round(ed$weight, 4), Sign = ifelse(ed$weight >= 0, "positive", "negative"),
          check.names = FALSE, stringsAsFactors = FALSE)
        out <- out[order(-abs(out$Weight)), , drop = FALSE]
        utils::write.csv(out, file, row.names = FALSE)
      }, label = "Edge list")
    )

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

    draw_heatmap <- function() {
      req(rv$weight_matrix)
      wm    <- rv$weight_matrix
      nodes <- unname(as.character(rv$node_names %||% colnames(wm)))
      rownames(wm) <- colnames(wm) <- nodes
      ord <- input$hm_order %||% "original"
      if (identical(ord, "community") && !is.null(rv$community_membership) &&
          length(rv$community_membership) == nrow(wm)) {
        o <- order(rv$community_membership, seq_len(nrow(wm)))
        wm <- wm[o, o, drop = FALSE]
        ord <- "original"
      } else if (identical(ord, "community")) ord <- "original"
      lim <- max(abs(wm), na.rm = TRUE); if (!is.finite(lim) || lim == 0) lim <- 1
      corrplot::corrplot(
        wm, is.corr = FALSE, method = "color", type = "full", order = ord,
        tl.cex = 0.85, tl.col = "black",
        addCoef.col = if (isTRUE(input$hm_values)) "black" else NULL, number.cex = 0.65,
        col = corrplot::COL2("RdBu", 200), col.lim = c(-lim, lim),
        addgrid.col = if (isTRUE(input$hm_borders %||% TRUE)) "grey80" else NA,
        mar = c(0, 0, 1, 0), title = "Network weight matrix"
      )
    }
    output$heatmap_plot <- renderPlot(draw_heatmap(), res = 110)
    register_figure_downloads(
      output, "dl_heatmap", rv,
      filename = function(ext) plain_filename("Edge_Weight_Heatmap", ext),
      draw = draw_heatmap,
      width = function() max(7, 0.45 * ncol(rv$weight_matrix) + 3),
      height = function() max(7, 0.45 * ncol(rv$weight_matrix) + 3),
      label = "Heatmap"
    )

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

    output$edge_dist_plot <- renderPlot({
      req(rv$weight_matrix)
      s        <- spec_d()
      wm       <- rv$weight_matrix
      non_zero <- wm[upper.tri(wm)][abs(wm[upper.tri(wm)]) > s$edge_threshold]
      if (length(non_zero) == 0) return(invisible())
      ec <- resolve_edge_colors(s$palette, s$pos_color, s$neg_color)
      df_plot <- data.frame(w = non_zero, sign = ifelse(non_zero > 0, "Positive", "Negative"))
      ggplot(df_plot, aes(x = w, fill = sign)) +
        geom_histogram(bins = 24, colour = "white", alpha = 0.9) +
        scale_fill_manual(values = c(Positive = ec$pos, Negative = ec$neg), guide = "none") +
        geom_vline(xintercept = 0, linetype = "dashed", colour = "grey40") +
        labs(x = "Edge weight", y = "Count") +
        theme_minimal(base_size = 12)
    }, res = 110)
  })
}
