
# Module 6 — Stability and Accuracy Assessment
# Edge bootstrap (accuracy), difference testing, case-dropping (stability), CS-coefficients

# ── Shared helpers (top-level — reused by the live tabs AND
# mod_reporting.R's figure bundle, so bundle exports are pixel-consistent
# with what's shown on screen instead of a separately-hardcoded look) ──────

# Find CI column names robustly across bootnet versions.
ci_cols <- function(summ) {
  lo <- intersect(c("CI.lower", "CIlower", "q2.5%",  "quantile0.025"), colnames(summ))[1]
  hi <- intersect(c("CI.upper", "CIupper", "q97.5%", "quantile0.975"), colnames(summ))[1]
  list(lo = lo, hi = hi)
}

#' Shared bootnet "difference" plot wrapper (top-level — reused by the live
#' Tab 2 render AND mod_reporting.R's figure bundle). bootnet's
#' plot(b, plot="difference", ...) builds and returns a ggplot object rather
#' than drawing to the active device itself — callers MUST capture the
#' return value and print() it (see the live call site's comment for the
#' full story on why that matters). This wrapper additionally enlarges the
#' axis text and left margin, since the left-hand edge labels were reported
#' illegible at bootnet's own default sizing.
draw_bootnet_difference_plot <- function(b, text_size = 11) {
  p <- plot(b, plot = "difference", onlyNonZero = TRUE, order = "sample")
  if (inherits(p, "ggplot")) {
    p <- p + theme(
      axis.text.y = element_text(size = text_size),
      axis.text.x = element_text(size = text_size, angle = 45, hjust = 1),
      plot.margin = margin(t = 10, r = 10, b = 10, l = max(60, text_size * 6))
    )
  }
  p
}

# ── Server ────────────────────────────────────────────────────────────────────

stabilityServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
  }
  )
}
