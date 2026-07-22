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
    finish <- function() { pl$running <- FALSE; pl$finished <- TRUE; pl$phase <- "idle" }
    observeEvent(input$dismiss, { pl$finished <- FALSE; pl$queue <- character(0) })

    list(running = reactive(pl$running))
  })
}

