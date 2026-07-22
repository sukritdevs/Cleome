
# ── Server ──────────────────────────────────────────────────────────────────

powercalcServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Best-effort guess at the planned node count from whatever data has
    # already been imported (Step 1) — purely a starting value for the
    # numeric inputs below; the user can always override it, since this tool
    # is explicitly meant to be usable before any data is imported at all.
    guessed_p <- reactive({
      if (!is.null(rv$var_manifest) && length(rv$var_manifest) > 0) {
        length(rv$var_manifest)
      } else if (!is.null(rv$analysis_data) || !is.null(rv$data)) {
        df <- rv$analysis_data %||% rv$data
        sum(sapply(df, is.numeric))
      } else {
        10L
      }
    })

    # ── powerly: async run (mirrors the future()/promises pattern used for
    # bootstraps in mod_stability.R, since a powerly() call is exactly the
    # same shape of long-running, CPU-bound task) ───────────────────────────
    pc_running    <- reactiveVal(FALSE)
    pc_start_time <- reactiveVal(NULL)
    pc_error      <- reactiveVal(NULL)

    observeEvent(input$pc_run, {
      req(input$pc_nodes, input$pc_range_lower, input$pc_range_upper)
      if (input$pc_range_lower >= input$pc_range_upper) {
        showNotification("The lower end of the search range must be smaller than the upper end.",
                          type = "error")
        return()
      }
      nodes       <- input$pc_nodes
      range_lower <- input$pc_range_lower
      range_upper <- input$pc_range_upper
      n_cores     <- rv$n_cores %||% 1L

      pc_running(TRUE)
      pc_start_time(Sys.time())
      pc_error(NULL)
      shinyjs::disable("pc_run")
    }
    )
  }
  )
}
