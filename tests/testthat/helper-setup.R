# Auto-sourced by testthat::test_dir()/test_file() before any test-*.R file
# runs (testthat convention: every helper*.R in tests/testthat/ loads first).
#
# Loads exactly the same packages and R/ source files app.R loads, in the
# same order, so every top-level function in the app (module UI/Server pairs,
# and the plain helper functions promoted to top level for reuse — see
# README.md's "Lexical scoping / top-level promotion" pattern) is available
# to tests exactly as it behaves inside the real app. This file deliberately
# stops short of sourcing app.R itself: app.R also builds the `ui` object and
# defines `server`, and past that point calls shinyApp(ui, server) — none of
# which tests should trigger. If a future test genuinely needs `ui`/`server`,
# source app.R's UI/server section directly in that test file, not here.
#
# Does NOT assume the working directory is the project root. testthat's
# test_dir()/test_check() change the working directory to tests/testthat
# while sourcing helper-*.R and test-*.R files (this is documented testthat
# behaviour, not a bug in the runner) - a plain source("R/utils.R") here would
# silently look in tests/testthat/R/utils.R and fail. Instead, search upward
# from the current working directory for app.R (the project root's marker
# file) and source everything relative to that, so this works no matter what
# testthat version/invocation set getwd() to.
.find_project_root <- function() {
  dir <- getwd()
  for (i in 1:10) {
    if (file.exists(file.path(dir, "app.R"))) return(dir)
    parent <- dirname(dir)
    if (parent == dir) break
    dir <- parent
  }
  stop(
    "Could not find the project root (a folder containing app.R) by ",
    "searching upward from getwd() = '", getwd(), "'. Run tests via ",
    "`Rscript tests/testthat.R` from the project root."
  )
}
.project_root <- .find_project_root()
.src <- function(rel_path) source(file.path(.project_root, rel_path))

.required_pkgs <- c(
  "shiny", "bslib", "shinyWidgets", "shinyjs", "shinyFeedback", "DT",
  "ggplot2", "visNetwork", "colourpicker", "corrplot", "qgraph", "bootnet",
  "EGAnet", "igraph", "networktools", "mgm", "IsingFit", "mice", "rio",
  "openxlsx", "rmarkdown", "glue", "patchwork", "svglite", "bsicons",
  "future", "promises"
)
.missing_pkgs <- .required_pkgs[!vapply(.required_pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(.missing_pkgs) > 0) {
  stop(
    "Missing package(s) required to run the test suite: ",
    paste(.missing_pkgs, collapse = ", "),
    ". Run `Rscript install_packages.R` first."
  )
}

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(shinyWidgets)
  library(shinyjs)
  library(shinyFeedback)
  library(DT)
  library(ggplot2)
  library(visNetwork)
  library(colourpicker)
  library(corrplot)
  library(qgraph)
  library(bootnet)
  library(EGAnet)
  library(igraph)
  library(networktools)
  library(mgm)
  library(IsingFit)
  library(mice)
  library(rio)
  library(openxlsx)
  library(rmarkdown)
  library(glue)
  library(patchwork)
  library(svglite)
  library(bsicons)
  library(future)
  library(promises)
})

# Same source order as app.R (see app.R's own source() block) minus app.R
# itself. Keeping this order identical is what guarantees a symbol a test
# calls behaves exactly like it does inside the running app.
.src("R/utils.R")
.src("R/helpers/layout_compat.R")
.src("R/helpers/ux_helpers.R")
.src("R/helpers/nav_config.R")
.src("R/helpers/tooltips.R")
.src("R/helpers/info_panels.R")
.src("R/helpers/citations.R")
.src("R/helpers/citation_links.R")
.src("R/helpers/report_html.R")
.src("R/helpers/misconceptions.R")
.src("R/helpers/decision_log.R")
.src("R/helpers/apa_export.R")
.src("R/helpers/replication_script.R")
.src("R/helpers/export_tables.R")
.src("R/helpers/methods_text.R")
.src("R/helpers/full_report.R")
.src("R/helpers/variable_presets.R")
.src("R/helpers/network_estimation_core.R")
.src("R/helpers/batch_core.R")
.src("R/helpers/download_naming.R")
.src("R/helpers/result_importance.R")
.src("R/helpers/project_store.R")
.src("R/helpers/ui_state.R")
.src("R/helpers/i18n.R")
.src("R/i18n/strings_en.R")
.src("R/i18n/strings_es.R")
.src("R/modules/mod_import.R")
.src("R/modules/mod_diagnostics.R")
.src("R/modules/mod_powercalc.R")
.src("R/modules/mod_estimation.R")
.src("R/modules/mod_dag.R")
.src("R/modules/mod_batch.R")
.src("R/modules/mod_moderation.R")
.src("R/modules/mod_relimp.R")
.src("R/modules/mod_visualization.R")
.src("R/modules/mod_centrality.R")
.src("R/modules/mod_stability.R")
.src("R/modules/mod_communities.R")
.src("R/modules/mod_bridge.R")
.src("R/modules/mod_predictability.R")
.src("R/modules/mod_comparison.R")
.src("R/modules/mod_reporting.R")
.src("R/modules/mod_decisionlog.R")
.src("R/modules/mod_home.R")
.src("R/modules/mod_pipeline.R")

rm(.required_pkgs, .missing_pkgs, .find_project_root, .project_root, .src)

# Available to every test file: the project root (folder containing app.R).
# (.project_root above is deliberately removed once sourcing is done.)
project_root <- function() {
  dir <- getwd()
  for (i in 1:10) {
    if (file.exists(file.path(dir, "app.R"))) return(dir)
    dir <- dirname(dir)
  }
  stop("project root not found")
}
