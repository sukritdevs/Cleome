#' @include mod_home.R
NULL

# One-click "standard analysis" runner.
#
# Every analysis in Cleome is button-driven and lives in its own module, so
# running several of them means visiting six tabs and clicking six buttons.
# This runner automates exactly that: for each step it navigates to the page,
# waits for the page's Run button to exist, clicks it, and waits for the
# result to land in `rv`. The user watches each page fill in and can cancel.
# It uses each page's *current* settings (module defaults if never opened),
# so nothing about the statistics is hidden or different from doing it by hand.

PIPELINE_STEPS <- list(
  estimate = list(
    label = "Estimate network", page = "estimation", btn = "est-run_estimation",
    needs = "data", timeout = 300,
    prep = function(rv) NULL,
    base = function(rv) rv$estimation_id %||% 0L,
    done = function(rv, base) (rv$estimation_id %||% 0L) > base && !is.null(rv$network_object)
  ),
  centrality = list(
    label = "Centrality", page = "centrality", btn = "cen-run_centrality",
    needs = "network", timeout = 120,
    prep = function(rv) { rv$centrality_df <- NULL },
    done = function(rv, base) !is.null(rv$centrality_df)
  ),
  communities = list(
    label = "Communities (algorithmic)", page = "communities", btn = "comm-run_detection",
    needs = "network", timeout = 180,
    skip_if = function(rv) identical(rv$community_source, "manual"),
    skip_msg = "using your manually defined communities",
    prep = function(rv) { rv$community_membership <- NULL },
    done = function(rv, base) !is.null(rv$community_membership)
  ),
  bridge = list(
    label = "Bridge centrality", page = "bridge", btn = "bridge-run_bridge",
    needs = "communities", timeout = 180,
    prep = function(rv) { rv$bridge_result <- NULL },
    done = function(rv, base) !is.null(rv$bridge_result)
  ),
  predictability = list(
    label = "Predictability (R²)", page = "predictability", btn = "pred-run_pred",
    needs = "network", timeout = 240,
    prep = function(rv) { rv$r2_values <- NULL },
    done = function(rv, base) !is.null(rv$r2_values)
  ),
  accuracy = list(
    label = "Edge bootstrap (slow)", page = "stability", btn = "stab-run_accuracy",
    needs = "network", timeout = 3600,
    prep = function(rv) { rv$boot_accuracy <- NULL },
    done = function(rv, base) !is.null(rv$boot_accuracy)
  ),
  stability = list(
    label = "Case-dropping bootstrap (slow)", page = "stability", btn = "stab-run_stability",
    needs = "network", timeout = 3600,
    prep = function(rv) { rv$cs_coefficients <- NULL },
    done = function(rv, base) !is.null(rv$cs_coefficients)
  )
)

pipeline_choices <- function() {
  c("Estimate network (uses the method chosen on the Estimate page)" = "estimate",
    "Centrality"                          = "centrality",
    "Communities (Walktrap by default)"   = "communities",
    "Bridge centrality"                   = "bridge",
    "Predictability (R²)"            = "predictability",
    "Edge bootstrap — accuracy (slow)"             = "accuracy",
    "Case-dropping bootstrap — CS-coefficient (slow)" = "stability")
}

pipeline_prereq_ok <- function(rv, needs) {
  switch(needs,
    none = TRUE,
    data = !is.null(rv$data),
    network = !is.null(rv$network_object),
    communities = !is.null(rv$network_object) && !is.null(rv$community_membership),
    TRUE)
}

pipelineServer <- function(id, rv, root) {
  moduleServer(id, function(input, output, session) {

    pl <- reactiveValues(
      running = FALSE, finished = FALSE, queue = character(0), idx = 0L,
      status = list(), note = list(), phase = "idle", token = 0L,
      step_t0 = NULL, run_t0 = NULL, base = NULL
    )

    # ── Options dialog ───────────────────────────────────────────────────────
    observeEvent(root$input$pipeline_open, {
      if (isTRUE(pl$running)) return()
      if (is.null(rv$data)) {
        showNotification("Import a dataset first (or load an example from Home).", type = "warning")
        return()
      }
      showModal(modalDialog(
        title = tagList(bsicons::bs_icon("play-circle"), " Run standard analysis"),
        easyClose = TRUE,
        p("Runs the selected analyses one after another, opening each page so you can watch. ",
          "Each analysis uses the settings currently shown on its page (defaults if you have not opened it)."),
        checkboxGroupInput(session$ns("steps"), NULL, choices = pipeline_choices(),
                           selected = c("estimate", "centrality", "communities", "bridge", "predictability")),
        div(class = "alert alert-info py-2 small",
            bsicons::bs_icon("info-circle"),
            " Make sure your variables are included and saved on the Import page first. ",
            "Bootstrap steps can take many minutes; leave them unticked for a quick pass."),
        footer = tagList(modalButton("Cancel"),
                         actionButton(session$ns("start"), "Start", class = "btn-primary", icon = icon("play")))
      ))
    })

    observeEvent(input$start, {
      sel <- input$steps
      if (length(sel) == 0) {
        showNotification("Tick at least one analysis.", type = "warning"); return()
      }
      removeModal()
      keys <- names(PIPELINE_STEPS)[names(PIPELINE_STEPS) %in% sel]   # canonical order
      pl$queue    <- keys
      pl$status   <- setNames(as.list(rep("pending", length(keys))), keys)
      pl$note     <- setNames(as.list(rep("", length(keys))), keys)
      pl$idx      <- 1L
      pl$phase    <- "start"
      pl$running  <- TRUE
      pl$finished <- FALSE
      pl$run_t0   <- Sys.time()
    })

    set_status <- function(key, status, note = "") {
      s <- pl$status; s[[key]] <- status; pl$status <- s
      n <- pl$note;   n[[key]] <- note;   pl$note   <- n
    }
    finish <- function() { pl$running <- FALSE; pl$finished <- TRUE; pl$phase <- "idle" }
    next_step <- function() { pl$idx <- pl$idx + 1L; pl$phase <- "start" }

    # ── State machine, ticked twice a second while running ───────────────────
    observe({
      req(pl$running)
      invalidateLater(500)
      isolate({
        if (pl$idx > length(pl$queue)) { finish(); return() }
        key  <- pl$queue[[pl$idx]]
        step <- PIPELINE_STEPS[[key]]

        if (pl$phase == "start") {
          if (!pipeline_prereq_ok(rv, step$needs)) {
            set_status(key, "skipped", "needs an earlier result")
            next_step(); return()
          }
          if (!is.null(step$skip_if) && isTRUE(step$skip_if(rv))) {
            set_status(key, "skipped", step$skip_msg %||% "not applicable")
            next_step(); return()
          }
          pl$base <- if (!is.null(step$base)) step$base(rv) else NULL
          step$prep(rv)
          set_status(key, "running")
          pl$token   <- pl$token + 1L
          pl$step_t0 <- Sys.time()
          bslib::nav_select("main_nav", step$page, session = root)
          root$sendCustomMessage("cl_active_page", step$page)
          root$sendCustomMessage("cl_click_when_ready",
                                 list(id = step$btn, token = pl$token, timeout = 10000, settle = 900))
          pl$phase <- "clicking"
          return()
        }

        if (pl$phase == "waiting") {
          if (isTRUE(step$done(rv, pl$base))) {
            set_status(key, "ok",
                       sprintf("%.0fs", as.numeric(difftime(Sys.time(), pl$step_t0, units = "secs"))))
            next_step(); return()
          }
          if (as.numeric(difftime(Sys.time(), pl$step_t0, units = "secs")) > step$timeout) {
            set_status(key, "failed", "timed out — check the page for an error message")
            if (key == "estimate") { finish() } else next_step()
          }
        }
      })
    })

    observeEvent(root$input$cl_click_ack, {
      ack <- root$input$cl_click_ack
      if (!isTRUE(pl$running) || pl$phase != "clicking") return()
      if (!identical(as.integer(ack$token), as.integer(pl$token))) return()
      key <- pl$queue[[pl$idx]]
      if (isTRUE(ack$ok)) {
        pl$phase <- "waiting"
      } else {
        set_status(key, "failed", "could not find the Run button (is a required setting missing?)")
        if (key == "estimate") finish() else next_step()
      }
    })

    observeEvent(input$cancel, {
      if (isTRUE(pl$running)) {
        key <- if (pl$idx <= length(pl$queue)) pl$queue[[pl$idx]] else NULL
        if (!is.null(key)) set_status(key, "skipped", "cancelled")
        for (k in pl$queue) if (identical(pl$status[[k]], "pending")) set_status(k, "skipped", "cancelled")
        finish()
      }
    })
    observeEvent(input$dismiss, { pl$finished <- FALSE; pl$queue <- character(0) })

    # ── Floating progress panel ──────────────────────────────────────────────
    output$panel <- renderUI({
      if (length(pl$queue) == 0 || !(pl$running || pl$finished)) return(NULL)
      rows <- lapply(pl$queue, function(k) {
        s <- pl$status[[k]] %||% "pending"
        cls <- switch(s, running = "running", ok = "ok", failed = "failed", skipped = "skipped", "")
        icon_html <- switch(s,
          ok = bsicons::bs_icon("check-circle-fill", class = "text-success"),
          failed = bsicons::bs_icon("x-circle-fill", class = "text-danger"),
          running = tags$span(class = "spinner-border spinner-border-sm text-primary"),
          skipped = bsicons::bs_icon("dash-circle", class = "text-muted"),
          tags$span(class = "cl-dot"))
        div(class = paste("cl-pipeline-step", cls),
            icon_html, tags$span(PIPELINE_STEPS[[k]]$label),
            tags$span(class = "text-muted small ms-auto", pl$note[[k]] %||% ""))
      })
      n_ok <- sum(vapply(pl$status, identical, logical(1), "ok"))
      div(class = "card shadow-lg cl-pipeline-panel",
        div(class = "card-header d-flex align-items-center justify-content-between",
            tags$span(bsicons::bs_icon("play-circle"),
                      if (pl$running) " Running analysis…" else " Analysis finished"),
            if (pl$running)
              actionButton(session$ns("cancel"), "Cancel", class = "btn-sm btn-outline-danger")
            else
              actionButton(session$ns("dismiss"), NULL, icon = icon("xmark"), class = "btn-sm btn-outline-secondary")),
        div(class = "card-body py-2", rows,
            if (pl$finished) div(class = "mt-2 small text-muted",
                                 sprintf("%d of %d steps completed.", n_ok, length(pl$queue))),
            if (pl$finished) div(class = "mt-2 d-flex gap-2",
              tags$button(type = "button", class = "btn btn-sm btn-primary", onclick = "Cleome.go('visualize')", "View network"),
              tags$button(type = "button", class = "btn btn-sm btn-outline-primary", onclick = "Cleome.go('report')", "Export"))))
    })

    list(running = reactive(pl$running))
  })
}
