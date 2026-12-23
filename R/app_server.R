#' @include app_ui.R
NULL

# Use logical (hyperthreaded) core count; keep 2 threads for OS + main session.
.n_cores_logical  <- parallel::detectCores(logical = TRUE)
.n_cores_physical <- parallel::detectCores(logical = FALSE)
.n_cores          <- max(1L, .n_cores_logical - 2L)

#' The application server-side
#'
#' @param input,output,session Internal parameters for {shiny}.
#' @noRd
app_server <- function(input, output, session) {

  message(sprintf("[Cleome] CPU: %d physical / %d logical cores -> using %d workers",
                  .n_cores_physical, .n_cores_logical, .n_cores))

  # ── Global shared reactive state ─────────────────────────────────────────
  rv <- reactiveValues(
    # Data
    data              = NULL,
    data_name         = NULL,
    data_processed    = NULL,
    var_manifest      = NULL,
    variable_presets  = list(),
    analysis_data     = NULL,
    missing_method    = "pairwise",
    mice_m            = 5,
    mice_imp_list     = NULL,
    mice_imp_obj      = NULL,
    mi_pool_mode      = "dataset1",
    mi_pooled_sd      = NULL,
    request_example   = NULL,   # set by Home's example cards; consumed by mod_import.R

    # Network
    network_object    = NULL,
    weight_matrix     = NULL,
    node_names        = NULL,
    network_method    = NULL,
    estimation_params = NULL,
    mgm_edge_colors   = NULL,

    # DAG — parallel analysis, not consumed by the undirected-network pages
    dag_object        = NULL,
    dag_adjacency     = NULL,
    dag_method        = NULL,
    dag_node_names    = NULL,
    dag_hc_bootstrap  = FALSE,
    dag_boot_strength = NULL,
    dag_arc_strength  = NULL,
    dag_layout        = NULL,
    dag_layout_store  = NULL,        # cached node positions {sig, positions} (R/helpers_network_figure.R)
    dag_manual_positions = NULL,     # hand-placed positions from the arrange view
    dag_display_settings = NULL,     # full figure spec, mirrored from the DAG page
    dag_seed_used     = NULL,
    dag_cores_used    = NULL,

    # Undirected network figure (Visualise): cached positions + full figure spec
    viz_layout            = NULL,
    viz_manual_positions  = NULL,
    viz_display_settings  = NULL,

    # Batch networks — one per preset
    batch_networks    = list(),

    # Centrality
    centrality_df     = NULL,
    r2_values         = NULL,

    # Parallel
    n_cores           = .n_cores,

    # Bootstrap
    boot_accuracy     = NULL,
    boot_stability    = NULL,
    cs_coefficients   = NULL,
    boot_ci           = NULL,

    # Communities
    community_membership  = NULL,
    community_labels      = NULL,
    community_colors      = NULL,
    community_source      = NULL,
    communities_preset    = NULL,
    manual_communities    = list(),
    boot_ega              = NULL,
    psy_result            = NULL,   # scale-validation workflow (mod_psychometrics.R)
    psy_est_id            = 0L,
    ega_result            = NULL,

    # Bridge
    bridge_result     = NULL,
    goldbricker       = NULL,

    # Group definitions (from import module)
    group_defs        = list(),

    # Alerts
    shown_alerts      = list(),

    # Decision log
    decision_log      = list(),

    # Per-key APA export tier overrides
    importance_tier_overrides = list(),

    # Single-level "Undo Last Estimation" snapshot
    estimation_undo_snapshot = NULL,

    # Stale-result tracking
    estimation_id        = 0L,
    stability_est_id     = 0L,
    centrality_est_id    = 0L,
    communities_est_id   = 0L,
    bridge_est_id        = 0L,
    predictability_est_id = 0L,

    # Shell state
    dark_mode    = FALSE,
    project_name = NULL,
    temporal_result = NULL, confirm_result = NULL,   # Networks over time / Confirm a network
    export_moderation = NULL, export_relimp = NULL, export_nct = NULL, export_psy = NULL,   # result tables offered by Report & Export
    analysis_params = list(),   # settings each analysis was run with (drives the replication script)
    visited      = character(0),   # pages the user has opened (drives the green status dots)

    # Figure export resolution (dpi) chosen in the top bar; see R/helpers_figure_export.R
    export_dpi = FIG_DEFAULT_DPI,

    # i18n groundwork
    app_language = "en"
  )

  # Top-bar "Figure export" selector -> rv$export_dpi (read by every download).
  observeEvent(input$export_dpi, {
    d <- suppressWarnings(as.integer(input$export_dpi))
    if (length(d) == 1 && !is.na(d)) rv$export_dpi <- d
  }, ignoreInit = TRUE)
  # ...and back again when a saved project restores a different resolution.
  observeEvent(rv$ui_restore_token, {
    updateSelectInput(session, "export_dpi", selected = as.character(export_dpi(rv)))
  }, ignoreInit = TRUE)

  # ── Navigation ─────────────────────────────────────────────────────────────
  active_page <- reactiveVal("home")

  observeEvent(input$main_nav, active_page(input$main_nav), ignoreInit = TRUE)

  # Remember which pages the user has actually opened (while they were unlocked):
  # pages that are views rather than stored results turn green once reviewed.
  observeEvent(active_page(), {
    pg <- active_page()
    st <- isolate(status())
    if (!is.null(st[pg]) && !is.na(st[pg]) && st[[pg]] != "locked" &&
        !(pg %in% (isolate(rv$visited) %||% character(0)))) {
      rv$visited <- c(isolate(rv$visited) %||% character(0), pg)
    }
  }, ignoreInit = TRUE)

  # Triggered by the sidebar, command palette, Home cards and "Go there" buttons.
  observeEvent(input$pn_navigate_to, {
    target <- resolve_nav_target(input$pn_navigate_to)
    if (is.na(target)) {
      showNotification(sprintf("Unknown page: %s", input$pn_navigate_to), type = "warning")
      return()
    }
    nav_select("main_nav", target)
    active_page(target)
    session$sendCustomMessage("cl_active_page", target)
  }, ignoreInit = TRUE, ignoreNULL = TRUE)

  observeEvent(input$home_example, {
    rv$request_example <- list(key = input$home_example, nonce = runif(1))
  }, ignoreInit = TRUE)

  # ── Sidebar ────────────────────────────────────────────────────────────────
  status <- reactive(nav_status(rv))

  output$sidebar_nav <- renderUI({
    st     <- status()
    active <- active_page()
    home_item <- list(value = "home", label = "Home", icon = "house", needs = "none",
                      desc = "Overview, examples and workflow progress.")
    tagList(
      div(class = "mt-2", sidebar_button(home_item, "ready", active)),
      lapply(NAV_GROUPS, function(g) {
        tagList(
          div(class = "cl-nav-group-label", g$label),
          lapply(g$items, function(it) sidebar_button(it, st[[it$value]], active))
        )
      })
    )
  })

  # ── Context bar: what is loaded / estimated / trustworthy ──────────────────
  output$context_bar <- renderUI({
    st <- status()

    data_chip <- if (is.null(rv$data)) {
      tags$span(class = "cl-chip cl-chip-empty", bsicons::bs_icon("database"), "No data — import to begin")
    } else {
      n_inc <- if (!is.null(rv$var_manifest))
        sum(vapply(rv$var_manifest, function(v) isTRUE(v$include), logical(1))) else NA
      tags$span(class = "cl-chip", title = "Loaded dataset (rows × columns; variables included in the network)",
                bsicons::bs_icon("database"),
                tags$b(rv$data_name %||% "data"),
                sprintf("%s × %s", format(nrow(rv$data), big.mark = ","), ncol(rv$data)),
                if (!is.na(n_inc)) sprintf("· %d included", n_inc))
    }

    net_chip <- if (is.null(rv$network_object)) {
      tags$span(class = "cl-chip cl-chip-empty", bsicons::bs_icon("diagram-3"), "No network yet")
    } else {
      wm <- rv$weight_matrix
      p  <- if (!is.null(wm)) ncol(wm) else NA
      e  <- if (!is.null(wm)) sum(wm[upper.tri(wm)] != 0, na.rm = TRUE) else NA
      method_lbl <- switch(rv$network_method %||% "", ebicglasso = "EBICglasso", pcor = "Partial corr.",
                           ising = "Ising", mgm = "MGM", cor = "Correlation", bggm = "Bayesian GGM",
                           rv$network_method %||% "network")
      tags$span(class = "cl-chip cl-chip-ok", title = "Current network",
                bsicons::bs_icon("diagram-3"), tags$b(method_lbl),
                if (!is.na(p)) sprintf("%d nodes · %d edges", p, e))
    }

    cs_chip <- if (!is.null(rv$cs_coefficients)) {
      cs <- rv$cs_coefficients
      val <- suppressWarnings(as.numeric(unlist(cs[["strength"]] %||% cs[["Strength"]] %||% cs[[1]]))[1])
      if (!is.na(val)) {
        cls <- if (val >= 0.5) "cl-chip-ok" else if (val >= 0.25) "cl-chip-warn" else "cl-chip-bad"
        tags$span(class = paste("cl-chip", cls),
                  title = "Correlation-stability coefficient for strength. ≥0.25 is the minimum for interpreting centrality; ≥0.5 is good.",
                  bsicons::bs_icon("shield-check"), sprintf("CS = %.2f", val))
      }
    }

    stale_names <- names(st)[st == "stale"]
    stale_chip <- if (length(stale_names) > 0) {
      tags$span(class = "cl-chip cl-chip-warn",
                title = paste("Re-run:", paste(NAV_ITEMS[stale_names] |> vapply(`[[`, "", "label"), collapse = ", ")),
                bsicons::bs_icon("exclamation-triangle"), sprintf("%d result(s) out of date", length(stale_names)))
    }

    tagList(data_chip, net_chip, cs_chip, stale_chip)
  })

  # ── Unsaved-changes tracking ───────────────────────────────────────────────
  state_sig <- reactive({
    paste(rv$data_name, rv$estimation_id, !is.null(rv$centrality_df), !is.null(rv$community_membership),
          !is.null(rv$bridge_result), !is.null(rv$r2_values), !is.null(rv$boot_accuracy),
          !is.null(rv$cs_coefficients), !is.null(rv$dag_object), length(rv$batch_networks),
          length(rv$decision_log), length(rv$variable_presets), sep = "|")
  })
  saved_sig <- reactiveVal(NULL)
  is_dirty  <- reactive(!is.null(rv$data) && !identical(state_sig(), saved_sig()))

  output$topbar_actions <- renderUI({
    tagList(
      if (!is.null(rv$data))
        tags$button(type = "button", class = "btn btn-primary btn-sm",
                    onclick = "Shiny.setInputValue('pipeline_open', Math.random(), {priority:'event'})",
                    `data-cl-tip-text` = "Run estimation, centrality, communities, bridge and predictability in one go.",
                    bsicons::bs_icon("play-fill"), tags$span(class = "cl-btn-text", " Run standard analysis")),
      if (!is.null(rv$data))
        tags$button(type = "button",
                    class = paste("btn btn-sm", if (is_dirty()) "btn-outline-primary" else "btn-outline-secondary"),
                    onclick = "Shiny.setInputValue('quick_save', Math.random(), {priority:'event'})",
                    `data-cl-tip-text` = "Saves the WHOLE PROJECT (data, settings and every result) so you can reopen it later (Ctrl/Cmd + S). Variable setup on the Import page is applied automatically and does not need this button.",
                    bsicons::bs_icon(if (is_dirty()) "floppy" else "check2"),
                    tags$span(class = "cl-btn-text", if (is_dirty()) " Save project" else " Project saved"))
    )
  })

  output$project_chip <- renderUI({
    div(class = "cl-project-chip",
        if (is.null(rv$project_name)) "Unsaved project" else tagList("Project: ", tags$b(rv$project_name)))
  })

  # ── Auto-save (private per browser; ISO 9241-110 robustness) ──────────────
  # Keyed by a random per-browser id (localStorage) so that, on a shared
  # server, one user's autosave can never be offered to another user.
  autosave_path <- reactive({
    req(input$client_id)
    id <- gsub("[^A-Za-z0-9-]", "", input$client_id)
    file.path(project_store_dir(), paste0("autosave_", substr(id, 1, 60), ".rds"))
  })

  autosave_timer <- reactiveTimer(120000)
  # The timer is the ONLY dependency. Everything else is isolated: an un-isolated
  # reactiveValuesToList(rv) subscribes this observer to every field of rv, so it
  # re-serialised the whole project to disk (synchronously, blocking R) on every
  # state change — each variable-setup edit, each batch assignment — instead of
  # every two minutes, which made the app appear stuck in a "save loop".
  observe({
    autosave_timer()
    isolate({
      path <- tryCatch(autosave_path(), error = function(e) NULL)
      if (!is.null(path) && !(is.null(rv$network_object) && is.null(rv$data))) {
        snap <- reactiveValuesToList(rv)
        snap$shown_alerts <- NULL
        tryCatch(saveRDS(snap, path), error = function(e) NULL)
        shinyjs::runjs("var ind = document.getElementById('pn-autosave-text'); if(ind){ ind.style.opacity='1'; setTimeout(function(){ ind.style.opacity='0'; }, 3000); }")
      }
    })
  })

  # Offer restore once, and only when a non-empty autosave exists.
  observeEvent(input$client_id, {
    path <- autosave_path()
    if (!file.exists(path)) return()
    snap <- tryCatch(readRDS(path), error = function(e) NULL)
    if (is.null(snap) || is.null(snap$data)) return()
    showModal(modalDialog(
      title = tags$span(bsicons::bs_icon("cloud-arrow-up"), " Restore previous session?"),
      tags$p("An autosaved session was found:"),
      tags$ul(
        tags$li(tags$b(snap$data_name %||% "dataset"), sprintf(" — %d rows × %d columns", nrow(snap$data), ncol(snap$data))),
        if (!is.null(snap$network_object)) tags$li("A fitted network and its downstream results")
      ),
      footer = tagList(
        actionButton("restore_session", "Restore session", class = "btn-primary"),
        actionButton("delete_autosave", "Start fresh", class = "btn-outline-secondary")
      ),
      easyClose = FALSE
    ))
  }, once = TRUE, ignoreInit = TRUE)

  apply_snapshot <- function(snap) {
    for (nm in names(snap)) {
      tryCatch(rv[[nm]] <- snap[[nm]], error = function(e) NULL)
    }
    # Push restored display settings back onto module widgets (R/helpers_ui_state.R)
    rv$ui_restore_token <- (isolate(rv$ui_restore_token) %||% 0) + 1
  }

  observeEvent(input$restore_session, {
    removeModal()
    tryCatch({
      apply_snapshot(readRDS(autosave_path()))
      saved_sig(isolate(state_sig()))
      showNotification("Session restored.", type = "message", duration = 5)
    }, error = function(e) {
      showNotification("Could not restore the session — starting fresh.", type = "warning", duration = 8)
    })
  }, ignoreInit = TRUE)

  observeEvent(input$delete_autosave, {
    removeModal()
    tryCatch(file.remove(autosave_path()), error = function(e) NULL)
  }, ignoreInit = TRUE)

  # ── Named projects ─────────────────────────────────────────────────────────
  projects_version <- reactiveVal(0L)

  save_project_as <- function(name) {
    snap <- reactiveValuesToList(rv)
    snap$shown_alerts <- NULL
    snap$project_name <- name
    tryCatch({
      save_project_snapshot(snap, name, dir = project_store_dir())
      rv$project_name <- name
      saved_sig(isolate(state_sig()))
      projects_version(projects_version() + 1L)
      TRUE
    }, error = function(e) {
      showNotification(paste("Could not save project:", conditionMessage(e)), type = "error", duration = NULL)
      FALSE
    })
  }

  show_projects_modal <- function() {
    showModal(modalDialog(
      title = tags$span(bsicons::bs_icon("folder2-open"), " Projects"),
      size = "l", easyClose = TRUE,
      div(
        class = "d-flex gap-2 mb-2 align-items-start",
        textInput("new_project_name", NULL, value = rv$project_name %||% "",
                  placeholder = 'Project name (e.g. "Depression Study")', width = "100%"),
        actionButton("save_project_btn", "Save current session", class = "btn-primary text-nowrap",
                     icon = icon("floppy-disk"))
      ),
      div(class = "small text-muted mb-2",
          "Projects keep your data, settings and every result, and survive app restarts. ",
          "Saving under an existing name overwrites that project."),
      div(class = "small text-muted mb-3",
          bsicons::bs_icon("hdd"), " Saved projects are stored on this computer in ",
          tags$code(project_store_dir()), "."),
      div(
        class = "p-3 mb-3 rounded", style = "border:1px dashed var(--cl-border-strong); background:var(--cl-surface-2);",
        div(class = "fw-semibold mb-1", bsicons::bs_icon("file-earmark-arrow-down"), " Keep a copy as a file"),
        div(class = "small text-muted mb-2",
            "Download the current project as a single .cleome file to back it up, move it to another computer or share it. ",
            "Open it again later with the upload box below."),
        div(class = "d-flex gap-3 flex-wrap align-items-start",
            downloadButton("dl_current_project", "Download current project (.cleome)", class = "btn-outline-primary btn-sm"),
            fileInput("upload_project_file", NULL, buttonLabel = "Open a project file…", placeholder = ".cleome",
                      accept = c(".cleome", ".rds"), width = "320px"))
      ),
      tags$hr(),
      uiOutput("saved_projects_table"),
      footer = modalButton("Close")
    ))
  }

  observeEvent(input$open_projects_modal, show_projects_modal(), ignoreInit = TRUE)

  observeEvent(input$quick_save, {
    if (is.null(rv$data)) {
      showNotification("Nothing to save yet — import data first.", type = "warning", duration = 4)
      return()
    }
    if (is.null(rv$project_name)) {
      show_projects_modal()
    } else if (save_project_as(rv$project_name)) {
      showNotification(sprintf('Saved "%s".', rv$project_name), type = "message", duration = 3)
    }
  }, ignoreInit = TRUE)

  observeEvent(input$save_project_btn, {
    name <- trimws(input$new_project_name %||% "")
    if (nchar(name) == 0) {
      showNotification("Enter a project name before saving.", type = "warning", duration = 5)
      return()
    }
    if (save_project_as(name)) {
      showNotification(sprintf('Saved as "%s".', name), type = "message", duration = 4)
    }
  }, ignoreInit = TRUE)

  output$saved_projects_table <- renderUI({
    projects_version()
    projects <- tryCatch(list_saved_projects(project_store_dir()), error = function(e) NULL)
    if (is.null(projects) || nrow(projects) == 0) {
      return(div(class = "text-muted small", "No saved projects yet — name and save your current session above."))
    }
    register_project_downloads(projects)
    tags$table(
      class = "table table-sm table-hover align-middle",
      tags$thead(tags$tr(tags$th("Name"), tags$th("Saved"), tags$th("Size"), tags$th(""))),
      tags$tbody(lapply(seq_len(nrow(projects)), function(i) {
        p <- projects[i, ]
        tags$tr(
          tags$td(tags$b(p$Name)),
          tags$td(class = "small text-muted", format(p$SavedAt, "%Y-%m-%d %H:%M")),
          tags$td(class = "small text-muted", sprintf("%.1f MB", p$SizeBytes / 1024^2)),
          tags$td(class = "text-end",
            tags$button(type = "button", class = "btn btn-sm btn-outline-primary me-1",
                        onclick = sprintf("Shiny.setInputValue('project_action', 'load:%s', {priority: 'event'});", p$Slug),
                        "Open"),
            downloadButton(paste0("dl_proj_", p$Slug), "File", class = "btn-sm btn-outline-secondary me-1"),
            tags$button(type = "button", class = "btn btn-sm btn-outline-danger",
                        onclick = sprintf("Shiny.setInputValue('project_action', 'askdelete:%s', {priority: 'event'});", p$Slug),
                        "Delete"))
        )
      }))
    )
  })

  observeEvent(input$project_action, {
    parts  <- strsplit(input$project_action, ":", fixed = TRUE)[[1]]
    action <- parts[1]
    slug   <- paste(parts[-1], collapse = ":")

    if (action == "load") {
      snap <- load_project_snapshot(slug, dir = project_store_dir())
      if (is.null(snap)) {
        showNotification("Could not open that project — it may have been deleted.", type = "error", duration = 8)
        return()
      }
      apply_snapshot(snap)
      lst <- tryCatch(list_saved_projects(project_store_dir()), error = function(e) NULL)
      nm  <- if (!is.null(lst)) lst$Name[match(slug, lst$Slug)] else NA
      rv$project_name <- if (!is.na(nm)) nm else snap$project_name
      saved_sig(isolate(state_sig()))
      removeModal()
      showNotification("Project opened.", type = "message", duration = 4)
    } else if (action == "askdelete") {
      lst <- tryCatch(list_saved_projects(project_store_dir()), error = function(e) NULL)
      nm  <- if (!is.null(lst)) lst$Name[match(slug, lst$Slug)] else slug
      showModal(modalDialog(
        title = "Delete project?",
        sprintf('"%s" will be permanently deleted. This cannot be undone.', nm),
        footer = tagList(
          actionButton("confirm_delete_project", "Delete", class = "btn-danger"),
          actionButton("cancel_delete_project", "Keep it", class = "btn-secondary")
        )
      ))
      session$userData$pending_delete <- slug
    } else if (action == "delete") {
      ok <- tryCatch(delete_project(slug, dir = project_store_dir()), error = function(e) FALSE)
      if (isTRUE(ok)) {
        showNotification("Project deleted.", type = "message", duration = 4)
        projects_version(projects_version() + 1L)
      } else {
        showNotification("Could not delete that project.", type = "warning", duration = 6)
      }
    }
  }, ignoreInit = TRUE)

  observeEvent(input$confirm_delete_project, {
    slug <- session$userData$pending_delete
    session$userData$pending_delete <- NULL
    ok <- tryCatch(delete_project(slug, dir = project_store_dir()), error = function(e) FALSE)
    showNotification(if (isTRUE(ok)) "Project deleted." else "Could not delete that project.",
                     type = if (isTRUE(ok)) "message" else "warning", duration = 4)
    projects_version(projects_version() + 1L)
    show_projects_modal()
  }, ignoreInit = TRUE)
  observeEvent(input$cancel_delete_project, show_projects_modal(), ignoreInit = TRUE)

  # ── Project files: download the current project / open one from disk ───────
  output$dl_current_project <- downloadHandler(
    filename = function() sprintf("%s (%s).cleome", rv$project_name %||% "Cleome project", format(Sys.Date(), "%Y-%m-%d")),
    content = function(file) {
      snap <- reactiveValuesToList(rv)
      snap$shown_alerts <- NULL
      saveRDS(project_file_wrap(snap, rv$project_name), file)
    }
  )

  observeEvent(input$upload_project_file, {
    up <- input$upload_project_file
    req(up)
    res <- project_file_read(up$datapath)
    if (!is.null(res$error)) {
      showNotification(res$error, type = "error", duration = 8)
      return()
    }
    apply_snapshot(res$snapshot)
    nm <- res$name
    rv$project_name <- if (!is.null(nm) && nzchar(nm)) nm else tools::file_path_sans_ext(up$name)
    saved_sig(isolate(state_sig()))
    removeModal()
    showNotification(sprintf('Opened project "%s".', rv$project_name), type = "message", duration = 5)
  }, ignoreInit = TRUE)

  # One download handler per stored project (registered when the list renders)
  registered_project_dl <- character()
  register_project_downloads <- function(projects) {
    for (i in seq_len(nrow(projects))) local({
      sl <- projects$Slug[i]; nm <- projects$Name[i]
      id <- paste0("dl_proj_", sl)
      if (!(id %in% registered_project_dl)) {
        registered_project_dl <<- c(registered_project_dl, id)
        output[[id]] <- downloadHandler(
          filename = function() sprintf("%s.cleome", nm),
          content = function(file) {
            snap <- load_project_snapshot(sl, dir = project_store_dir())
            req(snap)
            saveRDS(project_file_wrap(snap, nm), file)
          }
        )
      }
    })
  }

  output$autosave_indicator <- renderUI({
    tags$span(
      class = "pn-autosave-indicator", style = "opacity:0;", id = "pn-autosave-text",
      bsicons::bs_icon("cloud-check"), " Autosaved"
    )
  })

  observeEvent(input$dark_mode_state, rv$dark_mode <- isTRUE(input$dark_mode_state), ignoreInit = TRUE)

  # ── Module servers ────────────────────────────────────────────────────────
  homeServer(          "home",    rv)
  importServer(        "import",  rv)
  diagnosticsServer(   "diag",    rv)
  powercalcServer(     "powercalc", rv)
  estimationServer(    "est",     rv)
  dagServer(           "dag",     rv)
  batchServer(         "batch",   rv)
  moderationServer(    "moderation", rv)
  relimpServer(        "relimp",  rv)
  temporalServer(      "temporal", rv)
  confirmServer(       "confirm", rv)
  visualizationServer( "viz",     rv)
  centralityServer(    "cen",     rv)
  stabilityServer(     "stab",    rv)
  communitiesServer(   "comm",    rv)
  bridgeServer(        "bridge",  rv)
  predictabilityServer("pred",    rv)
  psychometricsServer( "psy",     rv)
  comparisonServer(    "comp",    rv)
  reportingServer(     "rep",     rv)
  decisionlogServer(   "decisionlog", rv)
  pipelineServer(      "pipeline", rv, root = session)
}
