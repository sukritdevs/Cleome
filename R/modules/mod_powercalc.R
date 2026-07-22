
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

      pc_running(TRUE)
  }
  )
}
