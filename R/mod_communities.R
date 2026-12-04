#' @include mod_stability.R
NULL

# Module 7 — Community Detection
# Manual definition + Walktrap, EGA, Louvain, Leiden, Spinglass

# ── UI ────────────────────────────────────────────────────────────────────────

communitiesUI <- function(id) {
  ns <- NS(id)

  tagList(
    page_header("communities"),

    uiOutput(ns("no_network_msg")),
    uiOutput(ns("communities_content"))
  )
}

# ── Server ────────────────────────────────────────────────────────────────────

communitiesServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$no_network_msg <- renderUI({
      if (is.null(rv$network_object))
        div(class = "alert alert-info", icon("info-circle"),
            " Estimate a network in Estimate before running community detection.")
    })

    # (Misconception dialog removed per user request)

    output$communities_content <- renderUI({
      req(rv$network_object)

      stale <- !is.null(rv$community_membership) &&
               !is.null(rv$communities_est_id) &&
               rv$communities_est_id != (rv$estimation_id %||% 0L)

      tagList(
        if (stale) stale_banner("Community detection results") else NULL,

        # ── Mode selector ─────────────────────────────────────────────────────
        card(
          card_body(
            radioButtons(
              ns("community_mode"),
              "How would you like to define communities?",
              choices = c(
                "Define communities manually (based on theory or known subscales)" = "manual",
                "Detect communities algorithmically (data-driven)"                 = "algorithmic"
              ),
              selected = "algorithmic",
              inline   = FALSE
            )
          )
        ),

        # ── Manual community definition ──────────────────────────────────────
        conditionalPanel(
          condition = paste0("input['", ns("community_mode"), "'] == 'manual'"),
          uiOutput(ns("manual_community_ui"))
        ),

        # ── Algorithmic community detection ──────────────────────────────────
        conditionalPanel(
          condition = paste0("input['", ns("community_mode"), "'] == 'algorithmic'"),
          uiOutput(ns("algorithmic_ui"))
        ),

        # ── Results (shared) ─────────────────────────────────────────────────
        uiOutput(ns("community_results"))
      )
    })

    # ── MANUAL COMMUNITY DEFINITION — two-step redesign ──────────────────────
    # Step 1: define community names + colors
    # Step 2: assign each node to a community via selectInput

    comm_defs <- reactiveVal(list())  # list of list(name, color)

    # Assignments are synced into rv$manual_communities as they are made and the
    # communities are applied automatically once every variable has one, so
    # there is no Apply button. The widgets are rebuilt only when definitions
    # change or an assignment is made in bulk (assign_epoch), never for a
    # single dropdown change.
    assign_epoch <- reactiveVal(0L)
    bump_assign  <- function() assign_epoch(assign_epoch() + 1L)

    output$manual_community_ui <- renderUI({
      assign_epoch()
      mc_now     <- isolate(rv$manual_communities)
      nodes      <- rv$node_names %||% colnames(rv$weight_matrix)
      defs       <- comm_defs()
      comm_names <- sapply(defs, `[[`, "name")

      tagList(

        # ── CSS: picker contrast + color card overflow ─────────────────────────
        tags$style(HTML("
.comm-card-step1 { overflow: visible !important; }
.comm-card-step1 .card-body { overflow: visible !important; }
.comm-batch-picker .bootstrap-select .btn {
  background-color: var(--cl-surface);
  border: 1px solid var(--cl-border-strong);
  color: var(--cl-text);
}
.comm-batch-picker .bootstrap-select .dropdown-menu { background-color: var(--cl-surface); }
.comm-batch-picker .bootstrap-select .dropdown-menu .selected a {
  background-color: var(--cl-primary-soft) !important;
  color: var(--cl-text-strong) !important;
}
")),

        # Step 1: Define communities
        card(
          class = "comm-card-step1",
          card_header(
            layout_columns(
              col_widths = c(7, 5),
              tags$b("Define communities"),
              div(
                class = "text-end",
                actionButton(ns("import_group_defs"), "Import from Variable Groups",
                             class = "btn-sm btn-outline-primary"),
                actionButton(ns("clear_all_defs"), "Clear All",
                             class = "btn-sm btn-outline-secondary ms-1")
              )
            )
          ),
          card_body(
            style = "overflow: visible;",
            uiOutput(ns("comm_def_list")),
            tags$hr(class = "my-2"),
            div(
              class = "p-3 rounded",
              style = "border:1px dashed var(--cl-border-strong); background:var(--cl-surface-2);",
              div(class = "fw-semibold mb-1", bsicons::bs_icon("plus-circle"), " Create a new community"),
              div(class = "small text-muted mb-2",
                  "Adds one more, empty community to the list above. Communities imported from your variable groups are already listed there \u2014 use this only if you need an extra one."),
              div(
                class = "d-flex gap-2 align-items-end flex-wrap",
                div(style = "flex:1; min-width:180px;",
                    textInput(ns("new_comm_name"), "Name of the new community",
                              placeholder = "e.g. Anxiety")),
                div(colourpicker::colourInput(ns("new_comm_color"), "Colour", value = "#3B4C77")),
                div(class = "pb-3",
                    actionButton(ns("add_comm_def"), tagList(bsicons::bs_icon("plus-lg"), " Add new community"),
                                 class = "btn-primary btn-sm"))
              )
            )
          )
        ),

        # Step 2: Assign nodes (with batch assignment at top)
        card(
          class = "mt-3",
          card_header(tags$b("Assign variables to communities")),
          card_body(
            if (length(defs) > 0) div(
              class = "mb-3 p-2 bg-white rounded border",
              tags$b("Batch assignment", class = "small d-block mb-2"),
              layout_columns(
                col_widths = c(6, 4, 2),
                # Variable checklist
                div(
                  class = "vcl-wrap",
                  div(
                    class = "vcl-header",
                    tags$input(
                      type = "text", class = "form-control form-control-sm vcl-search",
                      placeholder = "Search…",
                      `data-target` = ns("batch_vars")
                    ),
                    tags$button("All", type = "button", class = "btn btn-outline-secondary btn-sm",
                                onclick = sprintf("vclAll('%s')", ns("batch_vars"))),
                    tags$button("None", type = "button", class = "btn btn-outline-secondary btn-sm",
                                onclick = sprintf("vclNone('%s')", ns("batch_vars")))
                  ),
                  div(
                    class = "vcl-body", id = ns("batch_vars"),
                    lapply(nodes, function(v) {
                      cur_comm <- mc_now[[v]] %||% ""
                      lbl      <- if (nchar(cur_comm) > 0) paste0(v, " [", cur_comm, "]") else v
                      tags$label(
                        class = "vcl-item",
                        `data-val` = v,
                        tags$input(type = "checkbox"),
                        tags$span(lbl, title = lbl)
                      )
                    })
                  )
                ),
                selectInput(ns("batch_target_comm"), NULL,
                            choices = c("— pick community —" = "",
                                        setNames(comm_names, comm_names))),
                div(class = "d-flex align-items-end pb-1",
                    actionButton(ns("do_batch_assign"), "Assign",
                                 class = "btn-primary btn-sm w-100"))
              )
            ),
            uiOutput(ns("node_assignment_rows")),
            tags$hr(),
            uiOutput(ns("manual_status"))
          )
        ),

        # Save / Load configuration
        card(
          class = "mt-3",
          card_header(tags$b("Save / Load Configuration")),
          card_body(
            tags$p(class = "small text-muted mb-2",
                   "Export your community definitions and variable assignments as a JSON file to reuse across datasets without re-entering everything."),
            div(
              class = "d-flex gap-2 flex-wrap align-items-start",
              downloadButton(ns("dl_comm_config"), "Export Config (.json)",
                             class = "btn-sm btn-outline-secondary"),
              div(
                style = "margin-bottom: 0;",
                fileInput(ns("load_comm_config"), NULL,
                          accept      = ".json",
                          buttonLabel = "Import Config…",
                          placeholder = "")
              )
            )
          )
        )
      )
    })

    # Render community definitions list
    output$comm_def_list <- renderUI({
      defs <- comm_defs()
      if (length(defs) == 0)
        return(div(class = "text-muted small", "No communities defined yet. Add some below."))
      tagList(lapply(seq_along(defs), function(i) {
        d <- defs[[i]]
        div(
          class = "d-flex align-items-center gap-2 mb-1",
          div(style = paste0("width:16px;height:16px;border-radius:50%;background:", d$color, ";flex-shrink:0;")),
          tags$span(class = "fw-semibold small flex-grow-1", d$name),
          actionButton(ns(paste0("rm_comm_", i)), "",
                       icon = icon("times"), class = "btn-sm btn-outline-danger p-1",
                       style = "line-height:1;")
        )
      }))
    })

    # Add community definition
    observeEvent(input$add_comm_def, {
      nm <- trimws(input$new_comm_name %||% "")
      if (nchar(nm) == 0) {
        showNotification("Enter a community name.", type = "warning"); return()
      }
      defs <- comm_defs()
      if (any(sapply(defs, function(d) d$name == nm))) {
        showNotification("Community name already exists.", type = "warning"); return()
      }
      defs <- c(defs, list(list(name = nm, color = input$new_comm_color %||% "#3B4C77")))
      comm_defs(defs)
      updateTextInput(session, "new_comm_name", value = "")
    })

    # Remove community definition (dynamic observers)
    observe({
      defs <- comm_defs()
      lapply(seq_along(defs), function(i) {
        local({
          idx <- i
          btn_id <- paste0("rm_comm_", idx)
          observeEvent(input[[btn_id]], {
            d <- comm_defs()
            comm_defs(d[-idx])
          }, ignoreInit = TRUE)
        })
      })
    })

    # Import from variable groups defined in Step 1
    observeEvent(input$import_group_defs, {
      gd <- rv$group_defs
      if (is.null(gd) || length(gd) == 0) {
        showNotification("No variable groups defined in Import.", type = "warning"); return()
      }
      new_defs <- lapply(gd, function(g) list(name = g$name, color = g$color))
      comm_defs(new_defs)

      # Auto-assign nodes based on var_manifest group assignments
      nodes <- rv$node_names %||% (if (!is.null(rv$var_manifest)) names(rv$var_manifest) else NULL)
      if (!is.null(nodes) && !is.null(rv$var_manifest)) {
        group_names <- sapply(new_defs, `[[`, "name")
        auto_assign <- setNames(lapply(nodes, function(v) {
          grp <- rv$var_manifest[[v]]$group %||% ""
          if (nchar(grp) > 0 && grp %in% group_names) grp else ""
        }), nodes)
        rv$manual_communities <- auto_assign
        bump_assign()
        n_assigned <- sum(sapply(auto_assign, nchar) > 0)
        showNotification(
          paste0("Imported ", length(new_defs), " communities; auto-assigned ",
                 n_assigned, "/", length(nodes), " variables."),
          type = "message"
        )
      } else {
        showNotification("Imported community definitions from variable groups.", type = "message")
      }
    })

    observeEvent(input$clear_all_defs, {
      comm_defs(list())
    })

    # Batch assignment
    observeEvent(input$do_batch_assign, {
      vars <- input$batch_vars
      comm <- input$batch_target_comm
      if (is.null(vars) || length(vars) == 0) {
        showNotification("Select at least one variable.", type = "warning"); return()
      }
      if (is.null(comm) || comm == "") {
        showNotification("Select a community to assign to.", type = "warning"); return()
      }
      mc <- rv$manual_communities
      if (is.null(mc)) mc <- list()
      sync_assignments()
      mc <- rv$manual_communities %||% list()
      for (v in vars) mc[[v]] <- comm
      rv$manual_communities <- mc
      bump_assign()
      apply_manual_communities()
      showNotification(
        paste0("Assigned ", length(vars), " variable(s) to '", comm, "'."),
        type = "message"
      )
    })

    # Export configuration
    output$dl_comm_config <- downloadHandler(
      filename = function() plain_filename("Community_Configuration", "json"),
      content  = function(file) {
        config <- list(
          community_definitions = comm_defs(),
          variable_assignments  = rv$manual_communities,
          var_manifest_labels   = if (!is.null(rv$var_manifest))
            lapply(rv$var_manifest, function(v) list(label = v$label, group = v$group, type = v$type))
          else list()
        )
        jsonlite::write_json(config, file, auto_unbox = TRUE, pretty = TRUE)
      }
    )

    # Import configuration
    observeEvent(input$load_comm_config, {
      req(input$load_comm_config)
      tryCatch({
        config <- jsonlite::read_json(input$load_comm_config$datapath, simplifyVector = FALSE)
        if (!is.null(config$community_definitions)) {
          comm_defs(lapply(config$community_definitions, function(d)
            list(name = d$name, color = d$color %||% "#3B4C77")))
        }
        if (!is.null(config$variable_assignments)) {
          mc <- as.list(config$variable_assignments)
          rv$manual_communities <- mc
          bump_assign()
        }
        # Restore labels if present and var_manifest exists
        if (!is.null(config$var_manifest_labels) && !is.null(rv$var_manifest)) {
          for (v in names(config$var_manifest_labels)) {
            if (v %in% names(rv$var_manifest)) {
              lbl <- config$var_manifest_labels[[v]]
              if (!is.null(lbl$label)) rv$var_manifest[[v]]$label <- lbl$label
              if (!is.null(lbl$group)) rv$var_manifest[[v]]$group <- lbl$group
            }
          }
        }
        showNotification("Configuration imported successfully.", type = "message")
      }, error = function(e) {
        showNotification(paste("Import failed:", e$message), type = "error", duration = NULL)
      })
    })

    # Render per-node selectInput using defined communities
    output$node_assignment_rows <- renderUI({
      assign_epoch()
      mc_now <- isolate(rv$manual_communities)
      nodes <- rv$node_names %||% colnames(rv$weight_matrix)
      defs  <- comm_defs()
      if (length(defs) == 0)
        return(div(class = "text-muted small", "Define communities in Import above first."))

      choices <- c("— Unassigned —" = "", setNames(sapply(defs, `[[`, "name"), sapply(defs, `[[`, "name")))

      lapply(nodes, function(v) {
        cur_val <- mc_now[[v]] %||% ""
        # get color for current assignment
        def_match <- Filter(function(d) d$name == cur_val, defs)
        bg <- if (length(def_match) > 0) hex_alpha(def_match[[1]]$color, 0.15) else "transparent"
        div(
          class = "d-flex align-items-center gap-2 mb-1 p-1 rounded",
          style = paste0("background:", bg, ";"),
          div(class = "small fw-semibold", style = "min-width:140px; max-width:200px;", v),
          selectInput(ns(paste0("assign_", v)), label = NULL,
                      choices  = choices,
                      selected = cur_val,
                      width    = "220px")
        )
      })
    })

    # Pull the per-variable dropdown values into rv$manual_communities
    sync_assignments <- function() {
      nodes <- isolate(rv$node_names) %||% colnames(isolate(rv$weight_matrix))
      mc    <- isolate(rv$manual_communities) %||% list()
      changed <- FALSE
      for (v in nodes) {
        val <- isolate(input[[paste0("assign_", v)]])
        if (!is.null(val) && !identical(val, mc[[v]] %||% "")) { mc[[v]] <- val; changed <- TRUE }
      }
      if (changed) rv$manual_communities <- mc
      invisible(changed)
    }

    # Apply manual communities as soon as they are complete and consistent.
    apply_manual_communities <- function() {
      nodes <- isolate(rv$node_names) %||% colnames(isolate(rv$weight_matrix))
      defs  <- comm_defs()
      if (length(defs) == 0 || is.null(nodes)) return(invisible(FALSE))
      mc <- isolate(rv$manual_communities) %||% list()
      labels <- vapply(nodes, function(v) as.character(mc[[v]] %||% ""), "")
      if (any(!nzchar(labels))) return(invisible(FALSE))
      unique_comms <- vapply(defs, `[[`, "", "name")
      membership   <- match(labels, unique_comms)
      if (anyNA(membership)) return(invisible(FALSE))
      cols <- setNames(vapply(defs, `[[`, "", "color"), unique_comms)

      unchanged <- identical(isolate(rv$community_source), "manual") &&
        identical(isolate(rv$community_membership), membership) &&
        identical(isolate(rv$community_labels), unique_comms) &&
        identical(isolate(rv$community_colors), cols)
      if (unchanged) return(invisible(TRUE))

      rv$community_membership <- membership
      rv$community_labels     <- unique_comms
      rv$community_colors     <- cols
      rv$community_source     <- "manual"
      rv$communities_est_id   <- isolate(rv$estimation_id) %||% 0L
      rv$manual_communities   <- as.list(setNames(labels, nodes))

      log_decision(
        rv, step = "Community Detection", decision = "Algorithm",
        choice = sprintf("Manual (a priori) assignment \u2014 %d communities", length(unique_comms)),
        rationale = "Communities defined a priori from theory/prior research rather than detected algorithmically.",
        citation_keys = character(0)
      )
      invisible(TRUE)
    }

    assign_inputs <- reactive({
      nodes <- rv$node_names %||% colnames(rv$weight_matrix)
      lapply(nodes, function(v) input[[paste0("assign_", v)]])
    })
    assign_inputs_d <- debounce(assign_inputs, 300)

    observeEvent(list(assign_inputs_d(), comm_defs()), {
      if (!identical(input$community_mode, "manual")) return()
      sync_assignments()
      apply_manual_communities()
    }, ignoreInit = TRUE)

    observeEvent(input$community_mode, {
      if (identical(input$community_mode, "manual")) apply_manual_communities()
    }, ignoreInit = TRUE)

    output$manual_status <- renderUI({
      nodes <- rv$node_names %||% colnames(rv$weight_matrix)
      mc    <- rv$manual_communities %||% list()
      n_assigned <- sum(vapply(nodes, function(v) nzchar(as.character(mc[[v]] %||% "")), TRUE))
      applied <- identical(rv$community_source, "manual") && !is.null(rv$community_membership)
      if (length(comm_defs()) == 0) {
        div(class = "small text-muted", "Create at least one community above, then assign variables to it.")
      } else if (applied && n_assigned == length(nodes)) {
        div(class = "alert alert-success py-2 mb-0 small",
            bsicons::bs_icon("check-circle-fill"), " Applied automatically: ",
            tags$b(length(rv$community_labels)), " communities covering all ", length(nodes), " variables.")
      } else {
        div(class = "small text-muted",
            bsicons::bs_icon("hourglass-split"), sprintf(" %d of %d variables assigned. ", n_assigned, length(nodes)),
            "Communities are applied automatically as soon as every variable belongs to one.")
      }
    })

    # ── ALGORITHMIC COMMUNITY DETECTION ──────────────────────────────────────
    output$algorithmic_ui <- renderUI({
      tagList(
        layout_sidebar(
          sidebar = sidebar(
            width = 280,
            selectInput(
              ns("algo"),
              "Algorithm:",
              choices = c(
                "Walktrap (recommended)"              = "walktrap",
                "Exploratory Graph Analysis (EGA)"   = "ega",
                "Louvain (large networks)"            = "louvain",
                if (requireNamespace("leiden", quietly = TRUE))
                  c("Leiden (advanced)" = "leiden"),
                "Infomap (flow-based, large/dense networks)" = "infomap",
                "Spinglass (expert — fully connected only)" = "spinglass"
              ),
              selected = "walktrap"
            ),
            if (!requireNamespace("leiden", quietly = TRUE))
              div(class = "text-muted small mt-1",
                  bsicons::bs_icon("info-circle"),
                  " Leiden community detection unavailable — install the ",
                  tags$code("leiden"), " package to enable it."),
            uiOutput(ns("algo_params")),
            actionButton(ns("run_detection"), "Detect Communities",
                         class = "btn-primary w-100 mt-2", icon = icon("play")),
            tags$hr(),
            # Bootstrap EGA option
            conditionalPanel(
              condition = paste0("input['", ns("algo"), "'] == 'ega'"),
              sliderInput(ns("ega_boots"), "Bootstrap EGA iterations:", 500, 2000, 1000, 100),
              actionButton(ns("run_boot_ega"), "Run Bootstrap EGA (Stability)",
                           class = "btn-outline-primary w-100 btn-sm mt-1")
            )
          ),
          div(
            uiOutput(ns("algo_info")),
            uiOutput(ns("detection_status"))
          )
        )
      )
    })

    output$algo_params <- renderUI({
      switch(input$algo,
        walktrap  = numericInput(ns("walktrap_steps"), "Random walk steps:", 4, 2, 10),
        louvain   = numericInput(ns("louvain_runs"), "Runs (modal solution used):", 100, 10, 500),
        leiden    = numericInput(ns("leiden_res"), "Resolution parameter:", 1, 0.1, 5),
        infomap   = numericInput(ns("infomap_trials"), "Number of trials (best solution used):", 10, 1, 100),
        spinglass = div(
          critical_warning("Spinglass requires a fully connected network. It will fail
                           if any edges are zero (which is common after EBICglasso
                           regularisation). Only use with unregularised networks."),
          numericInput(ns("spinglass_spins"), "Number of spins:", 25, 5, 100)
        ),
        NULL
      )
    })

    output$algo_info <- renderUI({
      switch(input$algo,
        walktrap = div(class = "alert alert-secondary small p-2 mt-2",
          tags$b("Walktrap: "), "Simulates random walks through the network — nodes visited
          together frequently are grouped into a community. Recommended default for psychological networks.",
          " (", tags$a("Pons & Latapy, 2005", href = "https://doi.org/10.1007/11569596_31",
                       target = "_blank"), ")"
        ),
        ega = tagList(
          div(class = "alert alert-secondary small p-2 mt-2",
            tags$b("EGA: "), "Exploratory Graph Analysis estimates dimensions of your scale
            by applying walktrap to a GGM. Best for questionnaire dimensionality — similar to
            factor analysis but based on network structure. (",
            tags$a("Golino & Epskamp, 2017", href = "https://doi.org/10.1371/journal.pone.0174035",
                   target = "_blank"), ")"
          ),
          div(class = "alert alert-warning small p-2",
              bsicons::bs_icon("flag-fill"),
              " EGA recovers latent psychological dimensions. It is not the same as
               finding meaningful symptom clusters — be explicit about which goal you are pursuing.")
        ),
        louvain = div(class = "alert alert-secondary small p-2 mt-2",
          tags$b("Louvain: "), "Fast greedy algorithm suited to large networks (p > 30).
          Non-deterministic — runs ", code(input$louvain_runs %||% 100), " times and returns
          the modal solution. (",
          tags$a("Blondel et al., 2008", href = "https://doi.org/10.1088/1742-5468/2008/10/P10008",
                 target = "_blank"), ")"
        ),
        leiden = div(class = "alert alert-secondary small p-2 mt-2",
          tags$b("Leiden: "), "Improved version of Louvain that guarantees well-connected
          communities. Recommended when Louvain gives unstable or fragmented results. (",
          tags$a("Traag et al., 2019", href = "https://doi.org/10.1038/s41598-019-41695-z",
                 target = "_blank"), ")"
        ),
        infomap = div(class = "alert alert-secondary small p-2 mt-2",
          tags$b("Infomap: "), "Models information flow (random walks) across the network and
          finds the community structure that best compresses a description of that flow —
          a different theoretical basis than Walktrap/Louvain/Leiden's direct optimisation of
          a modularity-style score, and sometimes better suited to denser or larger networks. Runs ",
          code(input$infomap_trials %||% 10), " trials and keeps the best (lowest description length). (",
          tags$a("Rosvall & Bergstrom, 2008", href = "https://doi.org/10.1073/pnas.0706851105",
                 target = "_blank"), ")"
        ),
        NULL
      )
    })

    observeEvent(input$run_detection, {
      req(rv$network_object, rv$weight_matrix)
      wm    <- rv$weight_matrix
      nodes <- rv$node_names %||% colnames(wm)

      withProgress(message = "Detecting communities…", {
        tryCatch({
          result <- switch(input$algo,

            walktrap = {
              g <- igraph::graph_from_adjacency_matrix(
                abs(wm), mode = "undirected", weighted = TRUE, diag = FALSE
              )
              igraph::cluster_walktrap(g, steps = input$walktrap_steps %||% 4)
            },

            ega = {
              if (isTRUE((rv$network_method %||% "") == "mgm")) {
                showNotification(
                  "EGA fits its own Gaussian graphical model from the raw data — it does not use your MGM estimate from Estimate. Walktrap or Louvain operate directly on the MGM weight matrix.",
                  type = "warning", duration = 10
                )
              }
              ega_res <- EGAnet::EGA(
                rv$analysis_data %||% as.data.frame(rv$weight_matrix),
                model  = "glasso",
                plot.EGA = FALSE,
                verbose  = FALSE
              )
              list(ega = ega_res, membership = ega_res$wc)
            },

            louvain = {
              g <- igraph::graph_from_adjacency_matrix(
                abs(wm), mode = "undirected", weighted = TRUE, diag = FALSE
              )
              raw_runs <- lapply(seq_len(input$louvain_runs %||% 100), function(i)
                igraph::cluster_louvain(g)$membership)
              # Louvain community labels are arbitrary/unaligned between
              # independent runs (label-switching problem) — a naive per-node
              # mode over raw integer labels does not reconstruct a valid
              # consensus partition. Align every run to the first run's
              # labeling via max-overlap matching before pooling.
              ref_labels   <- raw_runs[[1]]
              aligned_runs <- lapply(raw_runs, function(run)
                align_labels_to_reference(run, ref_labels))
              modal <- apply(do.call(rbind, aligned_runs), 2, function(x)
                as.integer(names(sort(table(x), decreasing = TRUE)[1])))
              list(membership = modal)
            },

            leiden = {
              if (!requireNamespace("leiden", quietly = TRUE)) {
                showNotification(
                  "Leiden community detection requires the 'leiden' package, which is not installed. Install it with install.packages('leiden') or choose a different algorithm.",
                  type = "error"
                )
                return()
              }
              g <- igraph::graph_from_adjacency_matrix(
                abs(wm), mode = "undirected", weighted = TRUE, diag = FALSE
              )
              res <- leiden::leiden(
                g,
                resolution_parameter = input$leiden_res %||% 1
              )
              list(membership = res)
            },

            infomap = {
              g <- igraph::graph_from_adjacency_matrix(
                abs(wm), mode = "undirected", weighted = TRUE, diag = FALSE
              )
              # cluster_infomap() already runs nb.trials internally and keeps
              # the best (lowest description length) solution itself, unlike
              # cluster_louvain() above — no separate label-alignment/modal-
              # voting step is needed here.
              igraph::cluster_infomap(g, nb.trials = input$infomap_trials %||% 10)
            },

            spinglass = {
              g <- igraph::graph_from_adjacency_matrix(
                abs(wm), mode = "undirected", weighted = TRUE, diag = FALSE
              )
              if (!igraph::is.connected(g)) {
                showNotification(
                  "Network is not fully connected. Spinglass cannot run. Use Walktrap instead.",
                  type = "error"
                )
                return()
              }
              igraph::cluster_spinglass(g, spins = input$spinglass_spins %||% 25)
            }
          )

          # Extract membership vector
          membership <- if (is.list(result) && "membership" %in% names(result)) {
            result$membership
          } else if (inherits(result, "communities")) {
            igraph::membership(result)
          } else {
            result
          }

          n_comms <- max(as.integer(membership), na.rm = TRUE)
          rv$community_membership <- as.integer(membership)
          rv$community_labels     <- paste0("Community ", seq_len(n_comms))
          pal <- tryCatch({
            if (n_comms > 9) {
              grDevices::colorRampPalette(RColorBrewer::brewer.pal(9, "Pastel1"))(n_comms)
            } else {
              RColorBrewer::brewer.pal(max(3, n_comms), "Pastel1")[seq_len(n_comms)]
            }
          }, error = function(e) RColorBrewer::brewer.pal(3, "Pastel1")[seq_len(n_comms)])
          rv$community_colors     <- setNames(pal, rv$community_labels)
          rv$community_source     <- input$algo
          record_analysis(rv, "communities", list(
            algo = input$algo, walktrap_steps = input$walktrap_steps, louvain_runs = input$louvain_runs,
            leiden_res = input$leiden_res, infomap_trials = input$infomap_trials, spinglass_spins = input$spinglass_spins))
          rv$ega_result           <- if (input$algo == "ega") result$ega else NULL
          rv$communities_est_id   <- rv$estimation_id %||% 0L

          algo_label <- switch(input$algo,
            walktrap  = sprintf("Walktrap (steps=%d)", input$walktrap_steps %||% 4),
            ega       = "Exploratory Graph Analysis (EGA, glasso model)",
            louvain   = sprintf("Louvain (%d runs, modal solution)", input$louvain_runs %||% 100),
            leiden    = sprintf("Leiden (resolution=%s)", input$leiden_res %||% 1),
            infomap   = sprintf("Infomap (%d trials, best solution)", input$infomap_trials %||% 10),
            spinglass = sprintf("Spinglass (spins=%d)", input$spinglass_spins %||% 25),
            input$algo
          )
          algo_citations <- switch(input$algo,
            walktrap  = c("pons_walktrap"),
            ega       = c("golino_ega"),
            louvain   = c("blondel_louvain"),
            leiden    = c("traag_leiden"),
            infomap   = c("rosvall_infomap"),
            spinglass = character(0),
            character(0)
          )
          log_decision(
            rv, step = "Community Detection", decision = "Algorithm",
            choice = paste0(algo_label, " — ", n_comms, " communities detected"),
            rationale = "Data-driven community detection on the estimated network.",
            citation_keys = algo_citations
          )

          showNotification(
            paste0("Detected ", length(unique(membership)), " communities via ", input$algo, "."),
            type = "message"
          )
        }, error = function(e) {
          showNotification(paste("Community detection error:", e$message), type = "error", duration = NULL)
        })
      })
    })

    # ── Bootstrap EGA ─────────────────────────────────────────────────────────
    observeEvent(input$run_boot_ega, {
      req(rv$analysis_data)
      withProgress(message = "Running Bootstrap EGA…", {
        tryCatch({
          boot_ega <- EGAnet::bootEGA(
            rv$analysis_data,
            iter     = input$ega_boots %||% 1000,
            type     = "resampling",
            ncores   = rv$n_cores %||% 1L,
            verbose  = FALSE
          )
          rv$boot_ega <- boot_ega
          showNotification("Bootstrap EGA complete.", type = "message")
        }, error = function(e) {
          showNotification(paste("Bootstrap EGA error:", e$message), type = "error")
        })
      })
    })

    output$detection_status <- renderUI({
      m <- rv$community_membership
      if (is.null(m)) return(if (!is.null(rv$network_object)) skeleton_card(4, 22) else NULL)

      n_comms <- length(unique(m))
      sizes   <- table(m)

      tagList(
        div(
          class = "alert alert-success",
          icon("check"), " ",
          tags$b(n_comms, " communities detected"),
          " via ", tags$em(rv$community_source %||% "unknown"),
          tags$br(),
          tags$small("Sizes: ",
                     paste(sapply(seq_along(sizes), function(i)
                       paste0("C", i, "=", sizes[i])), collapse = " | "))
        ),

        # Bootstrap EGA stability (if run)
        if (!is.null(rv$boot_ega)) {
          card(
            card_header(tags$b("Bootstrap EGA Item Stability")),
            card_body(
              plotOutput(ns("boot_ega_plot"), height = "300px"),
              div(class = "small text-muted mt-2",
                  "Items with stability < 0.75 (grey) may not belong reliably
                   to a single community.")
            )
          )
        }
      )
    })

    output$boot_ega_plot <- renderPlot({
      req(rv$boot_ega)
      tryCatch(
        EGAnet::itemStability(rv$boot_ega),
        error = function(e) {
          plot.new(); text(0.5, 0.5, "Item stability plot failed.", cex = 1.2)
        }
      )
    })

    # ── Community results (shared between manual and algorithmic) ─────────────
    output$community_results <- renderUI({
      m <- rv$community_membership
      if (is.null(m)) return(NULL)

      nodes <- rv$node_names %||% paste0("V", seq_along(m))

      comm_df <- data.frame(
        Variable  = nodes,
        Community = rv$community_labels[m],
        ID        = m,
        stringsAsFactors = FALSE
      )

      tagList(
        card(
          card_header(tags$b("Community Membership")),
          card_body(
            div(
              class = "alert alert-info small py-2 mb-3",
              bsicons::bs_icon("info-circle"),
              " Go to Visualise Visualise → 'Color nodes by: Community' to see communities on the network."
            ),
            layout_columns(
              col_widths = c(7, 5),
              DTOutput(ns("community_table")),
              div(
                class = "small text-muted",
                tags$p("Community assignments are now available for:"),
                tags$ul(
                  tags$li("Network visualisation (Visualise) — color nodes by community"),
                  tags$li("Bridge analysis (Bridge) — cross-community connections")
                ),
                downloadButton(ns("dl_community_csv"), "Download CSV",
                               class = "btn-sm btn-outline-secondary"),
                div(class = "alert alert-warning small p-2 mt-3",
                    "Communities reflect statistical clustering — not necessarily meaningful
                     psychological dimensions or clinical subtypes. Validate against theory.")
              )
            )
          )
        )
      )
    })

    output$community_table <- renderDT({
      m <- rv$community_membership
      req(m)
      nodes   <- rv$node_names %||% paste0("V", seq_along(m))
      comm_df <- data.frame(
        Variable  = nodes,
        Community = rv$community_labels[m],
        stringsAsFactors = FALSE
      )
      datatable(comm_df, rownames = FALSE,
                options = list(dom = "ft", pageLength = 30),
                class = "compact stripe")
    })

    output$dl_community_csv <- downloadHandler(
      filename = function() table_filename(rv, "communities", "Community_Membership", "csv"),
      content  = function(file) {
        m     <- rv$community_membership
        nodes <- rv$node_names %||% paste0("V", seq_along(m))
        write.csv(
          data.frame(Variable  = nodes, Community = rv$community_labels[m]),
          file, row.names = FALSE
        )
      }
    )

  })
}


# Aligns community labels from one Louvain run to a reference run's labels
# using maximum-overlap (contingency table) matching. Community-detection
# labels are arbitrary and unaligned between independent runs (the
# label-switching problem), so simply taking the per-node mode of raw
# integer labels across runs does not reconstruct a valid consensus
# partition. This performs a simple greedy max-overlap relabeling: reference
# communities are matched (largest overlap first) to whichever new-run label
# overlaps them the most, so that after alignment the labels are comparable
# across runs and a per-node mode is meaningful.
align_labels_to_reference <- function(new_labels, ref_labels) {
  new_labels <- as.integer(new_labels)
  ref_labels <- as.integer(ref_labels)

  ref_ids <- sort(unique(ref_labels))
  new_ids <- sort(unique(new_labels))

  tab <- table(
    factor(ref_labels, levels = ref_ids),
    factor(new_labels, levels = new_ids)
  )

  mapping <- setNames(rep(NA_integer_, length(new_ids)), as.character(new_ids))
  remaining_ref <- as.character(ref_ids)
  remaining_new <- as.character(new_ids)

  while (length(remaining_new) > 0 && length(remaining_ref) > 0) {
    sub  <- tab[remaining_ref, remaining_new, drop = FALSE]
    best <- which(sub == max(sub), arr.ind = TRUE)[1, , drop = FALSE]
    best_ref <- remaining_ref[best[1, "row"]]
    best_new <- remaining_new[best[1, "col"]]
    mapping[best_new] <- as.integer(best_ref)
    remaining_ref <- setdiff(remaining_ref, best_ref)
    remaining_new <- setdiff(remaining_new, best_new)
  }

  # New-run communities with no reference counterpart (e.g. this run found
  # more communities than the reference run) get fresh labels beyond the
  # highest reference id, so they are never silently merged into an
  # unrelated existing community.
  next_id <- max(ref_ids, na.rm = TRUE) + 1L
  for (nm in names(mapping)) {
    if (is.na(mapping[nm])) {
      mapping[nm] <- next_id
      next_id <- next_id + 1L
    }
  }

  unname(mapping[as.character(new_labels)])
}


hex_alpha <- function(hex, alpha = 0.2) {
  rgb_vals <- grDevices::col2rgb(hex) / 255
  sprintf("rgba(%d,%d,%d,%.2f)",
          round(rgb_vals[1] * 255),
          round(rgb_vals[2] * 255),
          round(rgb_vals[3] * 255),
          alpha)
}
