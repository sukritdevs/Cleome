
# ── Server ────────────────────────────────────────────────────────────────────

dagServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Explains whichever hill-climbing score function is CURRENTLY selected —
    # previously this text was hardcoded to describe BIC-Gaussian only, so
    # switching the dropdown to AIC/log-likelihood/BGe left the on-screen
    # explanation silently wrong (still describing BIC). Each entry is the
    # plain-language meaning of the score plus how it differs from BIC, with
    # its own citation.
    output$hc_score_explainer <- renderUI({
      score <- input$hc_score %||% "bic-g"
      switch(score,
        "bic-g" = div(class = "small text-muted mb-2",
          tags$b("BIC — Gaussian"), " (recommended): penalises model fit (log-likelihood) by ",
          tags$code("(k/2) * log(n)"), " per parameter — the standard, most conservative default for ",
          "continuous data, and the score used in the psychopathology DAG literature this app's ",
          "bootstrap-and-threshold defaults are modelled on. See ",
          tags$a(REFS$scutari_bnlearn[1], href = REFS$scutari_bnlearn[2], target = "_blank"), "."),
        "aic-g" = div(class = "small text-muted mb-2",
          tags$b("AIC — Gaussian"), ": penalises model fit by a flat 1 point per ",
          "parameter, regardless of sample size — a lighter penalty than BIC, so AIC tends to select ",
          "denser graphs (more edges) than BIC on the same data. Prefer this only if you have a specific ",
          "reason to favour sensitivity (fewer missed edges) over parsimony. See ",
          tags$a(REFS$scutari_bnlearn[1], href = REFS$scutari_bnlearn[2], target = "_blank"), "."),
        "loglik-g" = div(class = "small text-muted mb-2",
          tags$b("Log-likelihood — Gaussian"), ": raw model fit with ", tags$em("no"), " complexity penalty at ",
          "all — the search will keep adding edges as long as they improve fit even fractionally, and will ",
          "tend to converge on a near-fully-connected (badly overfit) graph. Included mainly for teaching/",
          "comparison purposes; not recommended for a reportable final DAG. See ",
          tags$a(REFS$scutari_bnlearn[1], href = REFS$scutari_bnlearn[2], target = "_blank"), "."),
        "bge" = div(class = "small text-muted mb-2",
          tags$b("Bayesian Gaussian equivalent (BGe)"), ": a fully Bayesian score — it integrates over the ",
          "model's parameters under a Gaussian-Wishart prior rather than penalising a single maximum-",
          "likelihood fit, so it naturally accounts for parameter uncertainty (useful with smaller samples) ",
          "instead of applying a fixed per-parameter penalty like BIC/AIC. Requires choosing implicit prior ",
          "hyperparameters (bnlearn uses sensible defaults) — see ",
          tags$a(REFS$geiger_heckerman_bge[1], href = REFS$geiger_heckerman_bge[2], target = "_blank"),
          " and ", tags$a(REFS$scutari_bnlearn[1], href = REFS$scutari_bnlearn[2], target = "_blank"), "."),
        div(class = "small text-muted mb-2", "Select a score function above for an explanation.")
      )
    })

    # ── Gate + main body ──────────────────────────────────────────────────────
    # DAG estimation is runnable independently of whether Step 3's GGM has
    # been run — it only needs imported data, not rv$network_object. Gate on
    # rv$data (set immediately on upload), not rv$data_processed (only set
    # once a missing-data strategy is explicitly applied in Step 1) — the
    # run_dag observer below already falls back to rv$data via
    # `rv$data_processed %||% rv$data`, so the gate must match that fallback
    # or it incorrectly blocks users who haven't run a missing-data step yet.
    output$dag_body <- renderUI({
      if (is.null(rv$data) && is.null(rv$data_processed)) {
        return(div(class = "alert alert-info",
                    bsicons::bs_icon("info-circle"),
                    " Please import data in Import before estimating a DAG."))
      }

      if (!pc_avail && !hc_avail) {
        return(div(
          class = "alert alert-warning",
          bsicons::bs_icon("exclamation-triangle-fill"),
          tags$b(" No DAG estimation package is installed. "),
          tags$p(class = "mb-1 mt-2",
            "Install at least one of the following to use this step:"),
          tags$ul(
            tags$li(tags$code('install.packages("bnlearn")'), " — Hill-climbing (score-based), installs trivially."),
            tags$li(
              "PC algorithm (constraint-based): ",
              tags$code('if (!requireNamespace("BiocManager", quietly = TRUE)) install.packages("BiocManager")'),
              tags$br(),
              tags$code('BiocManager::install("pcalg")')
            )
          )
        ))
      }

        # ── Right column: params + run + results ────────────────────────────────
        tagList(
          uiOutput(ns("dag_method_params")),
          card(
            class = "mt-3",
            card_body(
              class = "p-3",
              layout_columns(
                col_widths = c(5, 7),
                actionButton(ns("run_dag"), "Run DAG Estimation",
                             class = "btn-primary btn-lg w-100",
                             icon  = icon("play-circle")),
                uiOutput(ns("dag_status"))
              ),
              uiOutput(ns("dag_boot_progress_ui")),
              uiOutput(ns("dag_boot_cores_note"))
            )
          ),
          uiOutput(ns("dag_results")),
          uiOutput(ns("dag_node_structure_ui")),
          uiOutput(ns("dag_compare_ui"))
        )

    # Preview height follows the export canvas shape, so what you see has the
    # same proportions as the file you save.
    dag_plot_height <- function(out_id) {
      function() {
        w <- session$clientData[[paste0("output_", ns(out_id), "_width")]] %||% 800
        s <- spec_d()
        max(300, min(1300, round(w * s$fig_height / s$fig_width)))
      }
    }

    output$dag_results <- renderUI({
      req(rv$dag_adjacency)

      edge_list_card <- card(
        class = "mt-3",
        card_header(tags$b("Edge List")),
        card_body(DTOutput(ns("dag_edge_table")))
      )

      arrange_card <- card(
        class = "mt-3",
        card_header(tags$b("Arrange nodes (drag)")),
        card_body(
          div(class = "small text-muted mb-2",
              "Drag nodes to untangle the graph. Your arrangement is used by every figure below, by ",
              "every download and by the report. \u201cReset positions\u201d in Figure style restores the ",
              "computed layout."),
          visNetworkOutput(ns("dag_vis"), height = "460px")
        )
      )

      fig_card <- function(title, out_id, dl_id, note) {
        card(
          class = "mt-3",
          card_header(tags$b(title)),
          card_body(
            plotOutput(ns(out_id), height = "auto"),
            div(class = "small text-muted mt-2", bsicons::bs_icon("info-circle"), " ", note),
            div(class = "mt-2", figure_download_ui(ns, dl_id))
          )
        )
      }

      csv_card <- card(
        class = "mt-3",
        card_body(
          class = "p-2",
          downloadButton(ns("dl_dag_csv"), "Edge list CSV", class = "btn-sm btn-outline-secondary")
        )
      )

      if (isTRUE(rv$dag_hc_bootstrap)) {
        tagList(
          arrange_card,
          fig_card("Directed Acyclic Graph \u2014 Arc Importance (BIC)", "dag_plot_bic", "dl_dag_bic",
                   tagList(
                     "Arrow thickness indicates the importance of each arrow to the overall model fit \u2014 ",
                     "thicker arrows correspond to a larger BIC penalty from removing that arc, computed via ",
                     tags$code('bnlearn::arc.strength(criterion = "bic-g")'),
                     " on the final averaged network. Presentation follows ",
                     tags$a(REFS$ganai_autism_psychosis_dag[1], href = REFS$ganai_autism_psychosis_dag[2], target = "_blank"), ".")),
          fig_card("Directed Acyclic Graph \u2014 Directional Probability", "dag_plot_direction", "dl_dag_direction",
                   tagList(
                     "Arrow thickness indicates directional probability \u2014 thicker arrows correspond to a ",
                     "higher bootstrap-estimated probability (", tags$code("boot.strength()"), "'s ",
                     tags$code("direction"), " column) that the arc points the way shown, given that it exists. ",
                     "Presentation follows ",
                     tags$a(REFS$ganai_autism_psychosis_dag[1], href = REFS$ganai_autism_psychosis_dag[2], target = "_blank"), ".")),
          csv_card,
          edge_list_card
        )
      } else {
        tagList(
          arrange_card,
          fig_card("DAG Plot", "dag_plot", "dl_dag",
                   tagList("Arrowheads indicate directed edges (A \u2192 B). Plain lines without an arrowhead ",
                           "indicate edges the algorithm could not orient \u2014 the direction is genuinely ",
                           "indeterminate from the data, not omitted.")),
          csv_card,
          edge_list_card
        )
      }
    })

    output$dag_node_structure_ui <- renderUI({
      req(rv$dag_adjacency)
      res <- dag_node_structure_result()
      req(res)
      s <- res$summary

      boot_mode <- isTRUE(rv$dag_hc_bootstrap)
      chips <- function(x) if (length(x) == 0) tags$em("none") else
        paste(x, collapse = ", ")

      card(
        class = "mt-3",
        card_header(tags$b("Node Structure — Roots, Terminal Nodes, In/Out-Degree")),
        card_body(
          info_panel(
            ns("dag_node_structure_info"),
            plain = tagList(
              tags$p(
                "Every node in the DAG is classified by the direction of its arrows. A ",
                tags$b("root (source)"), " node has arrows only pointing out of it — nothing in the ",
                "model is estimated to influence it. A ", tags$b("terminal (sink)"), " node has arrows ",
                "only pointing into it — it is only ever an outcome. A ", tags$b("mediator"),
                " has both. ", tags$b("In-degree"), " counts arrows pointing in; ",
                tags$b("out-degree"), " counts arrows pointing out."
              ),
              tags$p(
                "These counts are the same for the two DAG figures above (Arc Importance and Directional ",
                "Probability) because both draw the same set of arrows — only the arrow ",
                tags$em("thickness"), " differs. The extra columns show how each figure's thickness ",
                "metric adds up at each node, split into inbound and outbound."
              ),
              if (!is.null(res$table[["Step 3 network degree"]])) tags$p(
                "The last column is each variable's total number of connections in the undirected ",
                "network from Estimate (which has no direction, so no in/out split), shown for the ",
                "variables the two analyses have in common."
              )
            ),
            technical = tagList(
              tags$p(
                "In/out-degree are computed on the directed part of the averaged adjacency ",
                "(", tags$code("adj[i,j] == 1 & adj[j,i] == 0"), "). An edge left unoriented by ",
                tags$code("bnlearn::averaged.network()"), " (direction probability ~0.5, or a PC-algorithm ",
                "CPDAG edge) is counted in a separate ", tags$b("Unoriented edges"), " column and does ",
                "not contribute to in- or out-degree; a node that would otherwise be a root, sink, or ",
                "isolated but has such an edge is marked ", tags$em("provisional"), ". ",
                "\"In-strength (BIC)\" / \"Out-strength (BIC)\" sum ", tags$code('|bnlearn::arc.strength(criterion = "bic-g")|'),
                " over inbound / outbound arcs; \"In / Out (Σ dir. prob.)\" sum ",
                tags$code("bnlearn::boot.strength()$direction"), " the same way. Both are only shown for ",
                "bootstrap-averaged fits, which are the only fits that produce those per-arc values."
              ),
              tags$p(
                tags$b("Which figure is reported in the literature? "),
                "In psychopathology DAG papers (which almost universally use ",
                tags$code("bnlearn"), " hill-climbing with ", tags$code("boot.strength()"),
                " averaging — e.g. McNally et al., 2017; Moffa et al., 2017; Bird et al., 2019; ",
                "Briganti, Scutari & McNally, 2023; Ganai, 2025), the ", tags$b("bootstrap arc metrics"),
                " are the headline: arc ", tags$em("strength"), " (how often the arc appears across resamples, ",
                "used both as the edge label / thickness and as the inclusion threshold via Scutari & ",
                "Nagarajan, 2013) and, as a secondary annotation, the ", tags$b("direction probability"),
                " for arcs that are kept. The ", tags$b("BIC arc-importance"), " metric (score drop when ",
                "an arc is removed) is reported far less often as the primary figure — it is usually a ",
                "supplementary table column or a robustness check, and is most common for single-fit ",
                "networks. Best practice is to report both together: the bootstrap strength/direction as ",
                "the main result (with the averaging procedure, R, and threshold stated), and BIC ",
                "arc-importance alongside as a sensitivity check on which arcs carry the model fit."
              )
            ),
            references = list(
              REFS$scutari_nagarajan_threshold,
              REFS$briganti_bayesian_networks_tutorial,
              REFS$mcnally_ocd_depression_bayesian,
              REFS$ganai_autism_psychosis_dag
            ),
            title = NULL
          ),
          div(
            class = "small mb-3",
            tags$span(class = "badge bg-primary me-1", sprintf("%d root", s$n_root)),
            tags$span(class = "badge bg-dark me-1", sprintf("%d terminal", s$n_terminal)),
            tags$span(class = "badge bg-secondary me-1", sprintf("%d mediator", s$n_mediator)),
            if (s$n_isolated > 0) tags$span(class = "badge bg-light text-dark me-1", sprintf("%d isolated", s$n_isolated)),
            tags$br(),
            tags$b("Root / upstream nodes: "), chips(s$root_nodes), tags$br(),
            tags$b("Terminal / downstream nodes: "), chips(s$terminal_nodes),
            if (!boot_mode) tagList(tags$br(), tags$em(
              "Single-fit DAG — the BIC and direction-probability columns need a bootstrap-averaged fit."
            ))
          ),
          DTOutput(ns("dag_node_structure_table")),
          div(class = "mt-2",
              downloadButton(ns("dl_dag_node_structure_csv"), "Download node structure (.csv)",
                             class = "btn-sm btn-outline-secondary"))
        )
      )
    })

    # ── Figures ───────────────────────────────────────────────────────────────
    # All figures are built by dag_figure_prep() (top level, below) so the
    # report/APA export calls the exact same code with the same mirrored spec.
    output$dag_plot <- renderPlot({
      req(rv$dag_adjacency)
      net_render(dag_figure_prep(rv, "none", spec_d()))
    }, height = dag_plot_height("dag_plot"), res = 110)

    # Interactive arrange view. Reads manual positions isolated so a drag does
    # not rebuild the widget (and reset the user's zoom) mid-gesture.
    output$dag_vis <- renderVisNetwork({
      req(rv$dag_adjacency)
      net_build_vis(dag_figure_prep(rv, "none", spec_d(), use_manual = FALSE),
                    drag_input = ns("dag_vis_positions"))
    })

    observeEvent(input$dag_vis_positions, {
      pos <- input$dag_vis_positions
      p <- ncol(rv$dag_adjacency %||% matrix(0, 0, 0))
      m <- matrix(NA_real_, p, 2)
      for (i in seq_len(p)) {
        e <- pos[[as.character(i)]]
        if (!is.null(e)) m[i, ] <- c(e$x, -e$y) / NET_VIS_SCALE
      }
      if (anyNA(m)) return()
      rv$dag_manual_positions <- m
      if (!identical(input$layout_algo, "manual")) updateSelectInput(session, "layout_algo", selected = "manual")
    })
    for (cfg in list(
      list(id = "dl_dag",           key = "dag",           desc = "DAG",                         metric = "none"),
      list(id = "dl_dag_bic",       key = "dag_bic",       desc = "DAG Arc Importance (BIC)",    metric = "bic"),
      list(id = "dl_dag_direction", key = "dag_direction", desc = "DAG Directional Probability", metric = "direction")
    )) {
      local({
        cf <- cfg
        register_figure_downloads(
          output, cf$id, rv,
          filename = function(ext) fig_filename(rv, cf$key, cf$desc, ext),
          draw     = function() {
            req(rv$dag_adjacency)
            if (cf$metric != "none") req(isTRUE(rv$dag_hc_bootstrap))
            net_render(dag_figure_prep(rv, cf$metric, spec_now()))
          },
          width  = function() spec_now()$fig_width,
          height = function() spec_now()$fig_height,
          bg     = bg_of,
          label  = cf$desc
        )
      })
    }

#' Per-node role in the DAG (root / mediator / terminal ...), as a factor.
dag_role_groups <- function(adj) {
  directed <- (adj == 1) & (t(adj) == 0)
  unor     <- (adj == 1) & (t(adj) == 1)
  indeg <- colSums(directed); outdeg <- rowSums(directed); un <- rowSums(unor)
  role <- ifelse(indeg == 0 & outdeg == 0 & un == 0, "Isolated",
          ifelse(indeg == 0 & outdeg == 0,           "Unoriented only",
          ifelse(indeg == 0,                         "Root (source)",
          ifelse(outdeg == 0,                        "Terminal (sink)", "Mediator"))))
  lv <- c("Root (source)", "Mediator", "Terminal (sink)", "Unoriented only", "Isolated")
  factor(role, levels = intersect(lv, unique(role)))
}

DAG_ROLE_COLORS <- c("Root (source)" = "#56B4E9", "Mediator" = "#F0E442", "Terminal (sink)" = "#E69F00",
                     "Unoriented only" = "#CC79A7", "Isolated" = "#CCCCCC")

#' Everything needed to draw a DAG figure, from rv + the figure spec.
#'
#' The single entry point used by the on-screen figures, the downloads and the
#' report/APA export, so they cannot disagree. Node positions come from (and
#' are written back to) rv$dag_layout_store, so repeated calls — and the BIC
#' and Directional-Probability figures — share one arrangement.
#'
#' @param metric "none" (plain DAG), "bic" (arc importance) or "direction"
#'   (bootstrap directional probability) — what drives edge thickness.
#' @param settings Raw spec list; defaults to the mirrored rv$dag_display_settings.
#' @param use_manual FALSE reads hand-placed positions without taking a
#'   reactive dependency on them (used by the interactive arrange widget).
dag_figure_prep <- function(rv, metric = c("none", "bic", "direction"), settings = NULL,
                            use_manual = TRUE) {
  metric <- match.arg(metric)
  adj <- rv$dag_adjacency
  raw <- colnames(adj)
  lbl_map <- rv$dag_node_names
  lbl <- if (!is.null(lbl_map)) unname(as.character(lbl_map[raw])) else raw
  lbl[is.na(lbl)] <- raw[is.na(lbl)]
  s <- net_spec(settings %||% rv$dag_display_settings, "dag")

  tbl <- tryCatch(
    build_dag_edge_list(adj, lbl_map, arc_str = rv$dag_arc_strength, boot_strength = rv$dag_boot_strength),
    error = function(e) NULL)
  vals <- if (metric == "bic" && !is.null(tbl)) abs(tbl$BIC)
          else if (metric == "direction" && !is.null(tbl)) tbl[["Directional Probability"]]
          else NULL
  edges <- net_edges_from_adjacency(adj, vals)
  edge_labels <- if (is.null(vals)) rep("", nrow(edges)) else
    ifelse(is.na(vals), "", formatC(vals, digits = s$edge_label_digits, format = "f"))
  if (metric == "none") s$edge_width_mode <- "proportional"

  # node colour groups
  by <- s$node_color_by
  groups <- NULL; gcols <- NULL
  if (identical(by, "role")) {
    groups <- dag_role_groups(adj)
    gcols  <- DAG_ROLE_COLORS[levels(groups)]
  } else if (identical(by, "group")) {
    gi <- net_group_info(s, lbl, raw, var_manifest = rv$var_manifest, group_defs = rv$group_defs)
    groups <- gi$groups; gcols <- gi$colors
  }

  manual <- if (use_manual) rv$dag_manual_positions else isolate(rv$dag_manual_positions)
  res <- net_layout_cached(isolate(rv$dag_layout_store), adj, s$layout_algo, s$layout_seed,
                           nodes = lbl, groups = groups, manual = manual, directed = TRUE)
  if (!identical(isolate(rv$dag_layout_store)$sig, res$store$sig)) rv$dag_layout_store <- res$store

  size_values <- if (!identical(s$node_size_by, "none")) net_node_metric(s$node_size_by, lbl, wm = adj) else NULL
  net_prepare(lbl, res$positions, edges, s, groups = groups, group_colors = gcols,
              size_values = size_values, edge_ref = if (metric == "none") 1 / 0.35 else NULL,
              edge_labels = edge_labels, directed = TRUE)
}
    }
    )
  }
  )
}
