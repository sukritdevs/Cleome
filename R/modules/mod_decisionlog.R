
# ── Server ────────────────────────────────────────────────────────────────────

decisionlogServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

      # 3. Centrality stability (CS-coefficients) -------------------------------
      cs <- rv$cs_coefficients
  }
  )
}
