#' @include mod_bridge.R
NULL

predictabilityServer <- function(id, rv) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    pred_result <- reactiveVal(NULL)

    output$pred_plot <- renderPlot(draw_pred_plot())
  }
  )
}
