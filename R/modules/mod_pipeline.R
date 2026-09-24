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
    observeEvent(input$dismiss, { pl$finished <- FALSE; pl$queue <- character(0) })

    list(running = reactive(pl$running))
  })
}

