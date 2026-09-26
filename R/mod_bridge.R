#' @include mod_communities.R
NULL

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
        colourpicker::colourInput(ns("bridge_line_colour"), "Line colour:", value = "#000000"),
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
  }
  )
}
                                }
