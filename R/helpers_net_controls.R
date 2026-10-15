#' @include helpers_network_figure.R
NULL

# Shared styling controls for every network-like figure (Visualise + DAG).
#
# One UI builder and one reader, so the two pages cannot drift apart again and
# every control is guaranteed to be (a) wired into the figure spec, (b) restored
# from a saved project and (c) honoured by the on-screen preview, the
# downloads and the report. Sliders show a sensible range, but each has an
# "exact value" box beside it that accepts ANY value — typing a number beyond
# the slider's range widens the slider to include it (no arbitrary caps).

# id -> c(min, max, step) for the sliders; the numeric partner is unbounded.
NET_SLIDERS <- list(
  node_size       = c(4, 150, 1),
  node_size_max   = c(4, 250, 1),
  border_width    = c(0, 12, 0.25),
  node_alpha      = c(0, 1, 0.05),
  label_size      = c(4, 60, 1),
  label_dist      = c(0, 60, 1),
  edge_threshold  = c(0, 1, 0.005),
  edge_min_width  = c(0, 20, 0.25),
  edge_max_width  = c(0.5, 60, 0.5),
  edge_opacity    = c(0, 1, 0.05),
  edge_curve      = c(-1, 1, 0.05),
  arrow_size      = c(0, 5, 0.1),
  arrow_width     = c(0.2, 3, 0.1),
  edge_label_size = c(4, 30, 1),
  highlight_width = c(0, 20, 0.5)
)

# widget kind of every spec key (drives restore / presets / reset)
NET_CONTROL_KINDS <- c(
  layout_algo = "select", layout_seed = "numeric", layout_fill = "checkbox",
  node_color_by = "select", palette = "select", node_color = "colour", node_border = "colour",
  node_alpha = "slider", node_shape = "select", shape_by = "select",
  node_size = "slider", node_size_by = "select", node_size_max = "slider", border_width = "slider",
  label_size = "slider", label_color = "colour", label_pos = "select", label_dist = "slider",
  label_fit = "checkbox", label_wrap = "numeric", label_font = "select", label_bold = "checkbox",
  edge_threshold = "slider", edge_top_n = "numeric", edge_min_width = "slider",
  edge_max_width = "slider", edge_width_mode = "select", edge_opacity = "slider",
  edge_curve = "slider", pos_color = "colour", neg_color = "colour", neg_dashed = "checkbox",
  edge_color = "colour", undirected_color = "colour", arrow_size = "slider",
  arrow_width = "slider", arrow_type = "select", show_edge_labels = "checkbox",
  edge_label_digits = "numeric", edge_label_size = "slider",
  highlight_color = "colour", highlight_width = "slider",
  bg_color = "colour", bg_transparent = "checkbox", title = "text",
  legend_pos = "select", show_edge_legend = "checkbox",
  fig_width = "numeric", fig_height = "numeric", high_contrast = "checkbox"
)

#' A slider with an "exact value" box that can exceed the slider's range.
net_num_slider <- function(ns, id, label, tip = NULL, value, kind = "network") {
  rng <- NET_SLIDERS[[id]]
  div(
    class = "cl-numslider",
    slider_tip(ns(id), label, tip %||% "", rng[1], max(rng[2], value), value, rng[3]),
    div(
      class = "cl-numslider-exact",
      tags$span(class = "small text-muted", "exact:"),
      numericInput(ns(paste0(id, "_num")), NULL, value = value, step = rng[3], width = "110px")
    )
  )
}

#' The full styling panel. `kind` = "network" (undirected) or "dag".
net_controls_ui <- function(ns, kind = c("network", "dag"), base = NULL) {
  kind <- match.arg(kind)
  d <- net_default_spec(kind, base)
  dag <- identical(kind, "dag")
  sel <- function(id, label, choices, tip = NULL) {
    selectInput(ns(id), label, choices = choices, selected = d[[id]])
  }
  col <- function(id, label) colourpicker::colourInput(ns(id), label, value = d[[id]])
  chk <- function(id, label) checkboxInput(ns(id), label, value = isTRUE(d[[id]]))
  nsl <- function(id, label, tip) net_num_slider(ns, id, label, tip, d[[id]], kind)

  accordion(
    open = c("Layout"), multiple = TRUE,

    accordion_panel(
      "Layout", icon = bsicons::bs_icon("grid-3x3"),
      sel("layout_algo", "Algorithm:", if (dag) NET_DAG_LAYOUT_CHOICES else NET_LAYOUT_CHOICES),
      div(class = "d-flex gap-2 align-items-end",
          numericInput(ns("layout_seed"), "Seed:", value = d$layout_seed, step = 1, width = "100px"),
          actionButton(ns("reroll_layout"), "Re-roll", icon = icon("shuffle"),
                       class = "btn-sm btn-outline-secondary mb-3"),
          actionButton(ns("reset_layout"), "Reset positions", icon = icon("rotate-left"),
                       class = "btn-sm btn-outline-secondary mb-3")),
      chk("layout_fill", "Stretch layered / grid layouts to fill the canvas"),
      div(class = "small text-muted",
          "Positions are computed once and shared by the interactive view, the preview, every ",
          "download and the report. Drag nodes in the Interactive view to arrange them by hand ",
          "(switches to “Manual”); “Reset positions” clears that.")
    ),

    accordion_panel(
      "Nodes", icon = bsicons::bs_icon("circle-fill"),
      if (dag) sel("node_color_by", "Colour nodes by:",
                   c("Uniform" = "uniform", "Role in the DAG (root / mediator / terminal)" = "role",
                     "Variable group (from Import)" = "group"))
      else sel("node_color_by", "Colour nodes by:",
               c("Uniform" = "uniform", "Community" = "community", "Variable group (from Import)" = "group")),
      sel("palette", "Group palette:",
          c("Pastel" = "Pastel1", "Colour-blind safe (Okabe-Ito)" = "okabe_ito", "Set2" = "Set2",
            "Vivid (Set1)" = "Set1", "Dark (Dark2)" = "Dark2", "Paired" = "Paired")),
      col("node_color", "Node fill (uniform):"),
      col("node_border", "Node border:"),
      nsl("node_alpha", "Fill opacity:", "1 = solid, lower values make nodes see-through."),
      sel("node_shape", "Node shape:", NET_SHAPES),
      sel("shape_by", "Vary shape by:", c("Nothing (one shape)" = "none", "Colour group (helps B&W print)" = "group")),
      nsl("node_size", "Node size:", "Radius of a node. In size-by mode this is the smallest node."),
      if (dag) sel("node_size_by", "Size nodes by:",
                   c("Uniform" = "none", "Degree (all edges)" = "degree",
                     "In-degree (arrows into the node)" = "indegree",
                     "Out-degree (arrows out of the node)" = "outdegree"))
      else sel("node_size_by", "Size nodes by:",
               c("Uniform" = "none", "Strength" = "strength", "Expected influence" = "ei",
                 "Degree (edge count)" = "degree", "Closeness" = "closeness", "Betweenness" = "betweenness",
                 "Predictability R²" = "r2")),
      nsl("node_size_max", "Largest node (size-by):", "Size given to the node with the highest value."),
      nsl("border_width", "Border width:", "Width of the node outline.")
    ),

    accordion_panel(
      "Labels", icon = bsicons::bs_icon("fonts"),
      nsl("label_size", "Font size:", "Label size at the design canvas; scales with the figure."),
      col("label_color", "Label colour:"),
      sel("label_pos", "Position:", c("Inside node" = "center", "Below" = "below", "Above" = "above",
                                      "Right" = "right", "Left" = "left")),
      nsl("label_dist", "Distance from node:", "Gap between the node edge and an outside label."),
      chk("label_fit", "Shrink labels to fit inside nodes"),
      numericInput(ns("label_wrap"), "Wrap labels at (characters, 0 = off):", value = d$label_wrap, min = 0, step = 1),
      sel("label_font", "Font:", c("Sans-serif" = "sans", "Serif" = "serif", "Monospace" = "mono")),
      chk("label_bold", "Bold labels")
    ),

    accordion_panel(
      "Edges", icon = bsicons::bs_icon("bezier"),
      nsl("edge_threshold", if (dag) "Hide edges weaker than:" else "Hide edges below |w|:",
          "Edges with an absolute weight at or below this are not drawn. Does not move nodes."),
      numericInput(ns("edge_top_n"), "Show only the strongest N edges (0 = all):",
                   value = d$edge_top_n, min = 0, step = 1),
      nsl("edge_min_width", "Thinnest edge:", "Width of the weakest drawn edge."),
      nsl("edge_max_width", "Thickest edge:", "Width of the strongest drawn edge."),
      if (dag) sel("edge_width_mode", "Width scaling:",
                   c("Rescale weakest→strongest to the range" = "range", "Proportional to value" = "proportional")),
      nsl("edge_opacity", "Opacity:", "1 = solid; lower values make dense networks readable."),
      nsl("edge_curve", "Curvature:", "0 = straight; negative values curve the other way."),
      if (!dag) tagList(
        col("pos_color", "Positive edges:"), col("neg_color", "Negative edges:"),
        chk("neg_dashed", "Draw negative edges dashed (readable in B&W)")
      ) else tagList(
        col("edge_color", "Directed edges:"), col("undirected_color", "Unoriented (ambiguous) edges:"),
        sel("arrow_type", "Arrowhead:", c("Filled" = "filled", "Open (V)" = "open", "None" = "none")),
        nsl("arrow_size", "Arrowhead size:", "Length of the arrowhead."),
        nsl("arrow_width", "Arrowhead width:", "Width of the arrowhead relative to its length.")
      ),
      chk("show_edge_labels", if (dag) "Show the edge value on each edge" else "Show edge weights on edges"),
      numericInput(ns("edge_label_digits"), "Decimals on edge labels:", value = d$edge_label_digits, min = 0, max = 6, step = 1),
      nsl("edge_label_size", "Edge label size:", "Font size of the weight shown on edges.")
    ),

    accordion_panel(
      "Highlight", icon = bsicons::bs_icon("bullseye"),
      div(class = "small text-muted mb-1",
          "Gives just the chosen nodes a bolder, distinctly coloured outline — e.g. to flag one ",
          "symptom in a talk — without changing any other node."),
      uiOutput(ns("highlight_nodes_ui")),
      col("highlight_color", "Highlight colour:"),
      nsl("highlight_width", "Highlight width:", "Outline width of the highlighted nodes.")
    ),

    accordion_panel(
      "Canvas, legend & style", icon = bsicons::bs_icon("palette-fill"),
      textInput(ns("title"), "Figure title (optional):", value = d$title),
      col("bg_color", "Background:"),
      chk("bg_transparent", "Transparent background (PNG/SVG/PDF/TIFF)"),
      sel("legend_pos", "Group legend:", c("Right" = "right", "Bottom" = "bottom", "Hidden" = "none")),
      if (!dag) chk("show_edge_legend", "Show positive/negative edge key"),
      layout_columns(
        col_widths = c(6, 6),
        numericInput(ns("fig_width"),  "Width (in):",  value = d$fig_width,  min = 1, step = 0.5),
        numericInput(ns("fig_height"), "Height (in):", value = d$fig_height, min = 1, step = 0.5)
      ),
      div(class = "small text-muted mb-2",
          "The preview uses this exact canvas shape, and every export uses it too — text, nodes and ",
          "lines scale together, so the saved file matches what you see."),
      chk("high_contrast", "High-contrast mode (black outlines, bold labels, solid edges)"),
      tags$hr(),
      sel("preset", "Style preset:", NET_PRESETS),
      div(class = "d-flex gap-2",
          actionButton(ns("apply_preset"), "Apply preset", class = "btn-sm btn-outline-primary"),
          actionButton(ns("reset_defaults"), "Reset all styling", class = "btn-sm btn-outline-secondary"))
    )
  )
}

#' Read every styling control into a complete figure spec.
net_input_spec <- function(input, kind = "network", base = NULL) {
  out <- list()
  for (k in names(NET_CONTROL_KINDS)) {
    v <- input[[k]]
    if (!is.null(v)) out[[k]] <- v
  }
  hl <- input[["highlight_nodes"]]
  out$highlight_nodes <- if (is.null(hl)) character(0) else as.character(hl)
  net_spec(out, kind = kind, base = base)
}

#' Push values from `spec` (a list of spec keys) onto the live widgets. Used by
#' project restore, presets and "Reset". Slider ranges widen if a value is
#' outside them, so a restored out-of-range value is never silently clamped.
net_update_inputs <- function(session, spec, keys = NULL) {
  spec <- spec %||% list()
  keys <- keys %||% intersect(names(spec), names(NET_CONTROL_KINDS))
  for (k in keys) {
    v <- spec[[k]]
    if (is.null(v) || length(v) == 0) next
    kind <- NET_CONTROL_KINDS[[k]]
    tryCatch(switch(kind,
      slider   = {
        rng <- NET_SLIDERS[[k]]
        shiny::updateSliderInput(session, k, value = v, min = min(rng[1], v), max = max(rng[2], v))
        shiny::updateNumericInput(session, paste0(k, "_num"), value = v)
      },
      select   = shiny::updateSelectInput(session, k, selected = v),
      colour   = colourpicker::updateColourInput(session, k, value = v),
      checkbox = shiny::updateCheckboxInput(session, k, value = isTRUE(v)),
      numeric  = shiny::updateNumericInput(session, k, value = v),
      text     = shiny::updateTextInput(session, k, value = v),
      NULL), error = function(e) NULL)
  }
  if (!is.null(spec$highlight_nodes)) {
    tryCatch(shiny::updateSelectizeInput(session, "highlight_nodes", selected = spec$highlight_nodes),
             error = function(e) NULL)
  }
  invisible(NULL)
}

#' Server-side wiring shared by both pages: slider <-> exact-box sync (with
#' range widening), seed re-roll, presets and reset.
#'
#' @param on_reset_layout function() called by "Reset positions" (clears the
#'   page's cached/manual positions).
net_controls_server <- function(input, session, kind = "network", on_reset_layout = function() NULL,
                                base = NULL) {
  for (id in names(NET_SLIDERS)) {
    local({
      k <- id
      rng <- NET_SLIDERS[[k]]
      observeEvent(input[[paste0(k, "_num")]], {
        v <- suppressWarnings(as.numeric(input[[paste0(k, "_num")]]))
        if (length(v) != 1 || is.na(v)) return()
        lim <- NET_LIMITS[[k]]
        if (!is.null(lim)) v <- min(lim[2], max(lim[1], v))
        cur <- suppressWarnings(as.numeric(input[[k]]))
        if (length(cur) == 1 && !is.na(cur) && isTRUE(all.equal(cur, v))) return()
        shiny::updateSliderInput(session, k, value = v, min = min(rng[1], v), max = max(rng[2], v))
      }, ignoreInit = TRUE)
      observeEvent(input[[k]], {
        v <- suppressWarnings(as.numeric(input[[k]]))
        cur <- suppressWarnings(as.numeric(input[[paste0(k, "_num")]]))
        if (length(v) == 1 && !is.na(v) && !(length(cur) == 1 && !is.na(cur) && isTRUE(all.equal(cur, v))))
          shiny::updateNumericInput(session, paste0(k, "_num"), value = v)
      }, ignoreInit = TRUE)
    })
  }

  observeEvent(input$reroll_layout, {
    shiny::updateNumericInput(session, "layout_seed", value = sample.int(99999L, 1L))
  })
  observeEvent(input$reset_layout, on_reset_layout())

  observeEvent(input$apply_preset, {
    pr <- input$preset %||% "none"
    vals <- net_preset_spec(pr, kind)
    if (length(vals) == 0) {
      showNotification("Choose a style preset first.", type = "message")
      return()
    }
    net_update_inputs(session, vals)
    showNotification(sprintf("%s preset applied.", names(NET_PRESETS)[match(pr, NET_PRESETS)]), type = "message")
  })

  observeEvent(input$reset_defaults, {
    net_update_inputs(session, net_default_spec(kind, base))
    showNotification("Styling reset to defaults.", type = "message")
  })
  invisible(NULL)
}
