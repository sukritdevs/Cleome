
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
  }
  )
}
