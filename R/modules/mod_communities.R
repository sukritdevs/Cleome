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
  }
  )
}
