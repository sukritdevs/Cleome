# Module 7 — Community Detection
# Manual definition + Walktrap, EGA, Louvain, Leiden, Spinglass

# ── UI ────────────────────────────────────────────────────────────────────────

communitiesUI <- function(id) {
  ns <- NS(id)

  tagList(
    h4("Step 7 — Community Detection", class = "mb-3"),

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
            " Estimate a network in Step 3 before running community detection.")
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

    output$manual_community_ui <- renderUI({
      nodes      <- rv$node_names %||% colnames(rv$weight_matrix)
      defs       <- comm_defs()
      comm_names <- sapply(defs, `[[`, "name")

      tagList(

        # ── CSS: picker contrast + color card overflow ─────────────────────────
        tags$style(HTML("
.comm-card-step1 { overflow: visible !important; }
.comm-card-step1 .card-body { overflow: visible !important; }
.comm-batch-picker .bootstrap-select .btn {
  background-color: #ffffff;
  border: 1px solid #6c757d;
  color: #212529;
}
.comm-batch-picker .bootstrap-select .dropdown-menu { background-color: #ffffff; }
.comm-batch-picker .bootstrap-select .dropdown-menu .selected a {
  background-color: #cfe2ff !important;
  color: #052c65 !important;
}
")),

        # Step 1: Define communities
        card(
          class = "comm-card-step1",
          card_header(
            layout_columns(
              col_widths = c(7, 5),
              tags$b("Step 1 — Define Communities"),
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
              class = "d-flex gap-2 align-items-end",
              div(style = "flex:1;",
                  textInput(ns("new_comm_name"), NULL, placeholder = "Community name (e.g. Depression)")),
              div(colourInput(ns("new_comm_color"), NULL, value = "#3498db")),
              div(class = "pb-1",
                  actionButton(ns("add_comm_def"), "Add",
                               class = "btn-primary btn-sm"))
            )
          )
        ),

        # Step 2: Assign nodes (with batch assignment at top)
        card(
          class = "mt-3",
          card_header(tags$b("Step 2 — Assign Variables to Communities")),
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
                      cur_comm <- rv$manual_communities[[v]] %||% ""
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
            actionButton(ns("apply_manual"), "Apply Communities",
                         class = "btn-primary", icon = icon("check")),
            uiOutput(ns("manual_feedback"))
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
      defs <- c(defs, list(list(name = nm, color = input$new_comm_color %||% "#3498db")))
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
        showNotification("No variable groups defined in Step 1.", type = "warning"); return()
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
      for (v in vars) mc[[v]] <- comm
      rv$manual_communities <- mc
      showNotification(
        paste0("Assigned ", length(vars), " variable(s) to '", comm, "'."),
        type = "message"
      )
    })

    # Export configuration
    output$dl_comm_config <- downloadHandler(
      filename = function() paste0("community_config_", Sys.Date(), ".json"),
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
            list(name = d$name, color = d$color %||% "#3498db")))
        }
        if (!is.null(config$variable_assignments)) {
          mc <- as.list(config$variable_assignments)
          rv$manual_communities <- mc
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
      nodes <- rv$node_names %||% colnames(rv$weight_matrix)
      defs  <- comm_defs()
      if (length(defs) == 0)
        return(div(class = "text-muted small", "Define communities in Step 1 above first."))

      choices <- c("— Unassigned —" = "", setNames(sapply(defs, `[[`, "name"), sapply(defs, `[[`, "name")))

      lapply(nodes, function(v) {
        cur_val <- rv$manual_communities[[v]] %||% ""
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

    # Apply manual communities
    observeEvent(input$apply_manual, {
      nodes <- rv$node_names %||% colnames(rv$weight_matrix)
      defs  <- comm_defs()
      if (length(defs) == 0) {
        showNotification("Define communities first.", type = "warning"); return()
      }

      labels <- sapply(nodes, function(v) {
        val <- input[[paste0("assign_", v)]]
        if (is.null(val) || val == "") "Unassigned" else val
      })

      if (any(labels == "Unassigned")) {
        showNotification(paste0(sum(labels == "Unassigned"),
                                " variable(s) unassigned."), type = "warning")
        return()
      }

      unique_comms    <- sapply(defs, `[[`, "name")
      comm_membership <- match(labels, unique_comms)
      rv$community_membership <- comm_membership
      rv$community_labels     <- unique_comms
      rv$community_colors     <- setNames(sapply(defs, `[[`, "color"), unique_comms)
      rv$community_source     <- "manual"
      rv$communities_est_id   <- rv$estimation_id %||% 0L
      rv$manual_communities   <- as.list(setNames(labels, nodes))
      showNotification(paste0("Applied ", length(unique_comms), " communities."), type = "message")
    })

    output$manual_feedback <- renderUI({
      req(rv$community_source == "manual")
      div(
        class = "alert alert-success mt-2 small",
        icon("check"), " Manual communities applied: ",
        tags$b(length(rv$community_labels)), " communities."
      )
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
                "Leiden (advanced)"                  = "leiden",
                "Spinglass (expert — fully connected only)" = "spinglass"
              ),
              selected = "walktrap"
            ),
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

          n_comms <- max(as.integer(membership), na.rm = TRUE)
          rv$community_membership <- as.integer(membership)
          rv$community_labels     <- paste0("Community ", seq_len(n_comms))
          pal <- tryCatch(
            RColorBrewer::brewer.pal(max(3, n_comms), "Pastel1")[seq_len(n_comms)],
            error = function(e) RColorBrewer::brewer.pal(3, "Pastel1")[seq_len(n_comms)]
          )
          rv$community_colors     <- setNames(pal, rv$community_labels)
          rv$community_source     <- input$algo
          rv$ega_result           <- if (input$algo == "ega") result$ega else NULL
          rv$communities_est_id   <- rv$estimation_id %||% 0L

          showNotification(
            paste0("Detected ", length(unique(membership)), " communities via ", input$algo, "."),
            type = "message"
          )
  }
  )
}
