#' @include helpers_network_figure.R
NULL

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
