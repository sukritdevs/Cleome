#' @include app_server.R
NULL

#' Run the Shiny Application
#'
#' @param ... arguments to pass to `golem::with_golem_options()`.
#'
#' @export
#' @importFrom shiny shinyApp
#' @importFrom golem with_golem_options
run_app <- function(
  onStart = NULL,
  options = list(),
  enableBookmarking = NULL,
  uiPattern = "/",
  ...
) {
  # DataTables must not stretch to fill their container (it made download
  # buttons overlap the "Showing x of y entries" footer).
  base::options(DT.fillContainer = FALSE)

  # Render on-screen plots with ragg (anti-aliased, hi-DPI aware) when present;
  # the same engine writes the PNG/TIFF exports (R/helpers_figure_export.R).
  if (requireNamespace("ragg", quietly = TRUE)) base::options(shiny.useragg = TRUE)

  # One async worker is enough — bootstrap parallelism runs inside the worker
  # via bootnet's own nCores argument, keeping future's pool lightweight.
  future::plan(future::multisession, workers = 1L)

  with_golem_options(
    app = shinyApp(
      ui = app_ui,
      server = app_server,
      onStart = onStart,
      options = options,
      enableBookmarking = enableBookmarking,
      uiPattern = uiPattern
    ),
    golem_opts = list(...)
  )
}
