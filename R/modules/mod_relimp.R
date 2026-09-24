
# ── UI ──────────────────────────────────────────────────────────────────────

relimpUI <- function(id) {
  ns <- NS(id)
  tagList(
    page_header("relimp"),
    uiOutput(ns("gate_msg")),
    uiOutput(ns("relimp_content"))
  )
}

    output$gate_msg <- renderUI({
      if (is.null(rv$data))
        div(class = "alert alert-info", icon("info-circle"),
            " Import data in Import first.")
    })

    fit_result  <- reactiveVal(NULL)
    fit_error   <- reactiveVal(NULL)
    fit_running <- reactiveVal(FALSE)

    output$relimp_content <- renderUI({
      req(rv$data)
      df_all <- rv$analysis_data %||% rv$data
      num_cols <- colnames(df_all)[sapply(df_all, is.numeric)]
      req(length(num_cols) >= 3)

      tagList(
        info_panel(
          id = "relimp",
          title = "About relative importance networks",
          plain = tagList(
            tags$p(
              "EBICglasso and unregularised partial correlations ask: ", tags$em("how strong is the direct link between these two variables?"),
              " A relative importance network asks a related but different question: ",
              tags$em("of everything that predicts this variable, how much credit does each of the others get?"),
              " Each variable is predicted from all the others, and its explained variance (R\u00b2) is divided among the predictors. ",
              "The result is a network of arrows: the weight of an arrow from A to B is the share of B's explained variance that A accounts for."
            ),
            tags$dl(
              class = "cl-kv",
              tags$dt("When to use it"),
              tags$dd("When you want to show which variables carry the predictive weight for each symptom, rather than pin down one precise edge weight; when you want a directed, predictability-based view to sit next to an EBICglasso network; or when you want to justify that an edge should exist at all."),
              tags$dt("What it tells you"),
              tags$dd("How each node's predictability (its R\u00b2, the in-strength) is distributed across its neighbours, and how much of the rest of the network a node helps to predict (out-strength, a measure of influence)."),
              tags$dt("How to read it"),
              tags$dd("Arrows point from predictor to predicted variable. Thick arrows are large shares of the target's variance. An asymmetric pair (A \u2192 B strong, B \u2192 A weak) means A is a much better predictor of B than the reverse; that is a statement about prediction, not about causation.")
            )
          ),
          technical = tagList(
            tags$p(
              "Implemented with ", tags$code('bootnet::estimateNetwork(default = "relimp")'),
              ", which calls ", tags$code("relaimpo::calc.relimp()"),
              " to decompose each node's R\u00b2 (predicted from all other selected variables) into each predictor's relative contribution using the LMG metric (Lindeman, Merenda, & Gold, 1980; Gr\u00f6mping, 2006), the average of a predictor's contribution over all orders in which predictors can enter the model. ",
              "The edge structure comes from a re-fitted EBICglasso network. Relative importance analysis is described by Tonidandel & LeBreton (2011); dominance analysis (Budescu, 1993) is a closely related approach."
            ),
            tags$p(
              "Unlike every other network in this app the result is ", tags$b("directed"),
              " and generally asymmetric: the arrow A", HTML("&rarr;"), "B need not equal B", HTML("&rarr;"), "A. Because of this, results here are not fed into the Visualise, Stability, Centrality, Communities, Bridge, Predictability and Compare pages, which all assume a symmetric weight matrix."
            ),
            tags$p(
              tags$b("Papers using this kind of network: "),
              "Robinaugh et al. (2014) used relative importance networks to study persistent complex bereavement disorder symptoms, and the approach is available as a default in the bootnet package (Epskamp, Borsboom, & Fried, 2018)."
            )
          ),
          ref_keys = c("groemping_relaimpo", "robinaugh_2014_relimp", "tonidandel_relimp", "budescu_dominance", "epskamp_bootnet"),
          warning = "Relative importance is computed from the same cross-sectional, correlational data as the rest of this app. An arrow does not establish that one variable causes changes in another. Predictors that are strongly correlated share credit, so their individual shares can be unstable in small samples."
        ),

        card(
          class = "mt-3",
          card_header("Configure"),
          card_body(
            selectizeInput(ns("relimp_vars"), "Variables:",
                            choices = num_cols, selected = num_cols,
                            multiple = TRUE, options = list(plugins = list("remove_button"))),
            if (!requireNamespace("relaimpo", quietly = TRUE)) {
              div(class = "alert alert-warning",
                  bsicons::bs_icon("exclamation-triangle"),
                  " This tab requires the ", tags$code("relaimpo"), " package, which is not ",
                  "installed. Install it with ", tags$code('install.packages("relaimpo")'), ".")
            } else {
              actionButton(ns("run_relimp"), "Fit Relative Importance Network",
                           class = "btn-primary", icon = icon("play"))
            }
          )
        ),

        uiOutput(ns("relimp_progress_ui")),

        tags$details(
          class = "cl-guide-more mt-3",
          tags$summary("Plot settings (node size, arrows, transparency, colours)"),
          div(
            class = "p-3 mt-2 rounded",
            style = "border:1px solid var(--cl-border); background:var(--cl-surface);",
            layout_columns(
              col_widths = c(4, 4, 4),
              tagList(
                selectInput(ns("relimp_layout"), "Layout:", c("Circle" = "circle", "Spring (force-directed)" = "spring"), "circle"),
                sliderInput(ns("relimp_node_size"), "Node size:", 4, 20, 10, 1),
                sliderInput(ns("relimp_label_size"), "Label size:", 0.5, 2.5, 1, 0.1),
                colourInput(ns("relimp_node_col"), "Node colour:", value = "#ffffff")
              ),
              tagList(
                sliderInput(ns("relimp_edge_width"), "Maximum arrow width:", 1, 20, 8, 1),
                sliderInput(ns("relimp_arrow_size"), "Arrowhead size:", 1, 10, 5, 0.5),
                sliderInput(ns("relimp_arrow_angle"), "Arrowhead angle (degrees):", 10, 60, 23, 1),
                sliderInput(ns("relimp_curve"), "Arrow curvature:", 0, 1, 0, 0.05)
              ),
              tagList(
                sliderInput(ns("relimp_alpha"), "Arrow transparency (1 = solid):", 0.1, 1, 0.85, 0.05),
                sliderInput(ns("relimp_min_weight"), "Hide arrows lighter than:", 0, 0.3, 0, 0.01),
                colourInput(ns("relimp_pos_col"), "Arrow colour:", value = "#0072B2"),
                checkboxInput(ns("relimp_edge_labels"), "Show weights on arrows", FALSE)
              )
            )
          )
        ),
      )
    })

    output$relimp_progress_ui <- renderUI({
      if (!fit_running()) return(NULL)
      div(class = "alert alert-info d-flex align-items-center gap-2 py-2 mt-2",
          tags$span(class = "spinner-border spinner-border-sm flex-shrink-0"),
          "Fitting relative importance network — one regression per variable, so this can take a moment for larger variable sets.")
    })
