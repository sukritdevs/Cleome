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

# ── UI ─────────────────────────────────────────────────────────────────────────
# plotOutput and DTOutput are STATIC (always in DOM) — never inside renderUI.
# This prevents the DOM teardown/rebind problem that caused blank plots.

bridgeUI <- function(id) {
  ns <- NS(id)

  tagList(
    h4("Step 8 — Bridge Analysis", class = "mb-3"),

    layout_sidebar(
      sidebar = sidebar(
        width = 280,
        uiOutput(ns("bridge_sidebar"))
      ),

      div(
        uiOutput(ns("bridge_banner")),

        navset_card_tab(
          nav_panel(
            "Bridge Plot",
            icon = bsicons::bs_icon("bar-chart-steps"),
            plotOutput(ns("bridge_plot"), height = "520px"),
            div(
              class = "mt-2 d-flex gap-2",
              downloadButton(ns("dl_bridge_png"), "PNG",
                             class = "btn-sm btn-outline-secondary"),
              downloadButton(ns("dl_bridge_svg"), "SVG",
                             class = "btn-sm btn-outline-secondary"),
              downloadButton(ns("dl_bridge_csv"), "CSV",
                             class = "btn-sm btn-outline-secondary")
            )
          ),
          nav_panel(
            "Table",
            icon = bsicons::bs_icon("table"),
            DTOutput(ns("bridge_table"))
          ),
          nav_panel(
            "Debug",
            icon = bsicons::bs_icon("bug"),
            verbatimTextOutput(ns("bridge_debug"))
          )
        ),

        uiOutput(ns("bridge_info"))
      )
    )
  )
}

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
                   " Estimate a network in Step 3 first."))

      if (is.null(rv$community_membership))
        return(div(class = "alert alert-warning small",
                   bsicons::bs_icon("exclamation-triangle"),
                   " Define communities in Step 7 first."))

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
        checkboxInput(ns("bridge_normalize"), "Standardise values (z-scores)", value = TRUE),
        sliderInput(ns("bridge_text_size"), "Text size:", 6, 18, 11, 1),
        sliderInput(ns("bridge_point_size"), "Point size:", 0.5, 5, 2, 0.5),
        sliderInput(ns("bridge_line_width"), "Line width:", 0.2, 2.0, 0.7, 0.1),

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
        div(
          class = "alert alert-warning d-flex gap-2 align-items-start mb-3",
          tags$i(class = "bi bi-info-circle-fill fs-5 mt-1"),
          div(
            tags$b("Interpretation note — "),
            tags$a("Jones et al. (2019)",
                   href = "https://doi.org/10.1080/00273171.2019.1614898",
                   target = "_blank"),
            tags$p(class = "mb-0 small mt-1",
                   "Bridge centrality is a statistical property of this model, not proof
                    that treating a bridge symptom reduces comorbidity. Treat bridge nodes
                    as hypothesis-generating, not confirmed intervention targets.")
          )
        )
      )
    })

    # ── Run-status badge ───────────────────────────────────────────────────────
    output$run_status <- renderUI({
      br <- bridge_result()
      if (is.null(br)) return(
        if (!is.null(rv$network_object) && !is.null(rv$community_membership))
          skeleton_card(3, 22)
        else NULL
      )
      div(class = "alert alert-success small mt-2 py-1 mb-0",
          bsicons::bs_icon("check-circle"),
          paste0(" Computed — ", length(br[["Bridge Strength"]]), " nodes"))
    })

    outputOptions(output, "bridge_plot", suspendWhenHidden = FALSE)

    outputOptions(output, "bridge_table", suspendWhenHidden = FALSE)

    outputOptions(output, "bridge_debug", suspendWhenHidden = FALSE)
  }
  )
}
