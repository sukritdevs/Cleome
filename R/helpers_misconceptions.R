#' @include helpers_report_html.R
NULL

# Misconception alert system
# Alerts are shown once per session; state tracked in reactiveValues$shown_alerts

MISCONCEPTION_ALERTS <- list(

  centrality = list(
    title   = "Centrality ≠ Causation",
    message = "High centrality does not mean this variable causes the others.
               Networks are statistical models of association. A central node
               is strongly connected, not necessarily causally influential.
               Do not use centrality rankings to claim that targeting one symptom
               will automatically reduce all others.",
    type    = "warning"
  ),

  bridge = list(
    title   = "Bridge Centrality ≠ Transdiagnostic Causation",
    message = "Bridge centrality is a statistical property of this network model.
               Calling a node a 'bridge' does not prove it transmits activation
               between disorders. This interpretation is theoretically motivated
               and hypothesis-generating, not empirically established.",
    type    = "warning"
  ),

  community = list(
    title   = "Communities ≠ Psychological Subtypes",
    message = "Communities detected by algorithms reflect statistical clustering
               in your data — not necessarily meaningful psychological dimensions,
               clinical subtypes, or underlying causes. Validate community
               membership against theory and prior research.",
    type    = "info"
  ),

  low_n = list(
    title   = "Sample Size Warning",
    message = "Your sample has fewer than 100 participants. Network edge estimates
               at this sample size are highly unreliable and likely contain many
               false positives and false negatives. Bootstrap confidence intervals
               will be extremely wide. Interpret all results with great caution
               and report this limitation prominently.",
    type    = "danger"
  ),

  cs_poor = list(
    title   = "Centrality Stability Warning",
    message = "One or more centrality measures have a CS-coefficient below 0.25.
               This means these rankings are not stable — they could change
               dramatically with a slightly different sample. We strongly recommend
               NOT reporting or interpreting these rankings.",
    type    = "danger"
  ),

  correlation_network = list(
    title   = "Correlation Networks Are Not Partial Correlation Networks",
    message = "Correlation networks show raw associations. Two variables can appear
               connected simply because both correlate with a third variable.
               Most published psychological network studies use partial correlation
               networks (e.g., EBICglasso), which control for all other variables.
               Treat correlation networks as exploratory only.",
    type    = "warning"
  ),

  ebic_limits = list(
    title   = "EBICglasso Limitations",
    message = "EBICglasso is the most common method in the field but has known
               limitations: it can produce false positives at low N, regularisation
               shrinks edge weights (distorting their magnitudes), and the EBIC
               criterion selects one network from many possible solutions along
               the regularisation path. Bootstrap stability analysis is essential
               before interpretation.",
    type    = "info"
  )
)

#' Render a misconception alert modal
#' Call this inside an observeEvent when a tab/panel is first opened
show_misconception <- function(session, key, rv) {
  if (isTRUE(rv$shown_alerts[[key]])) return(invisible(NULL))
  alert <- MISCONCEPTION_ALERTS[[key]]
  if (is.null(alert)) return(invisible(NULL))

  btn_class <- switch(alert$type,
    danger  = "btn-danger",
    warning = "btn-warning text-dark",
    "btn-primary"
  )

  showModal(modalDialog(
    title = tags$span(
      tags$i(class = "bi bi-exclamation-triangle-fill me-2"),
      alert$title
    ),
    tags$p(alert$message),
    footer = tags$button(
      type = "button",
      class = paste("btn", btn_class),
      `data-bs-dismiss` = "modal",
      "I understand"
    ),
    easyClose = TRUE,
    size = "m"
  ), session = session)

  rv$shown_alerts[[key]] <- TRUE
}
