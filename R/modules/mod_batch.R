# Module — Batch Networks
#
# Estimates one network per selected variable preset (Step 1), all using a
# single shared estimation method + settings, so a researcher can compare
# several symptom subsets or scale variants from the same sample side by
# side without re-picking variables and re-running Step 3 by hand each time.
#
# Results are written to rv$batch_networks (a named list, one entry per
# successfully-estimated preset) and deliberately do NOT touch
# rv$network_object / rv$weight_matrix — the fields Steps 4-9's
# single-network pipeline reads from — so this step is a parallel/
# alternative analysis, not a replacement for Step 3.

# ── UI ────────────────────────────────────────────────────────────────────────

batchUI <- function(id) {
  ns <- NS(id)

  tagList(
    h4("Batch Networks — Estimate Multiple Presets at Once", class = "mb-3"),

    div(class = "small text-muted mb-2",
        "Estimates one network per saved variable preset (Step 1) using a single shared method and ",
        "settings, so you can compare symptom subsets or scale variants side by side without ",
        "re-running Step 3 for each one — it does not replace or overwrite your Step 3 network."),

    uiOutput(ns("batch_body"))
  )
}

# ── Server ────────────────────────────────────────────────────────────────────

batchServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    })

    # ── Run All ────────────────────────────────────────────────────────────────
    observeEvent(input$run_batch, {
      req(rv$data_processed %||% rv$data, input$batch_method)
    }
    )
}
