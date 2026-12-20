# Build a browser-only ("lite") copy of Cleome that can be exported with
# {shinylive} and hosted as static files (e.g. GitHub Pages).
#
# Usage (from the repo root):
#   Rscript dev/build_lite.R <output_dir>          # default: ../cleome-lite
#   Rscript -e 'shinylive::export("<output_dir>", "<site_dir>")'
#   # then serve <site_dir> with any static web server to test it
#
# The source in R/ is NOT modified; everything is copied into <output_dir>
# and patched there. Why each patch exists:
#   * golem package -> flat app: Shiny auto-sources an app's R/ folder
#     alphabetically, which breaks the collation order, so the files go in src/
#     and app.R sources them in DESCRIPTION's Collate order.
#   * Google Fonts: bslib cannot download fonts from inside the browser, so the
#     theme fonts are linked from the CDN instead (local = FALSE).
#   * Cores: parallel::detectCores() returns NA in the browser; use 1.
#   * requireNamespace(): for a package missing from the WebAssembly repo it
#     returns a non-logical value, so `!requireNamespace()` errors. Wrap it.
#   * deps_hint.R: names packages that are only reached through
#     requireNamespace(), so shinylive bundles them.
#
# Known limits of the browser build (see notes in the project docs):
#   * bnlearn, huge, Rglpk (needed by BGGM) are not in the WebAssembly repo.
#   * One thread only: bootstraps are slow. R's ~100 loaded-library limit is
#     close, so avoid adding startup library() calls.

args <- commandArgs(trailingOnly = TRUE)
repo <- normalizePath(getwd(), winslash = "/")
if (!file.exists(file.path(repo, "DESCRIPTION"))) stop("Run from the Cleome repo root.")
out <- if (length(args) >= 1) args[1] else file.path(dirname(repo), "cleome-lite")

unlink(out, recursive = TRUE)
dir.create(file.path(out, "src"), recursive = TRUE)

collate <- read.dcf(file.path(repo, "DESCRIPTION"), fields = "Collate")[1, 1]
files <- gsub("'", "", trimws(strsplit(collate, "\n")[[1]]))
files <- setdiff(files[nzchar(files)], c("app_config.R", "globals.R", "run_app.R"))
for (f in files) file.copy(file.path(repo, "R", f), file.path(out, "src", f))
file.copy(file.path(repo, "inst/app/www"), out, recursive = TRUE)
file.copy(file.path(repo, "inst/extdata"), out, recursive = TRUE)

# --- patches -----------------------------------------------------------------
ui <- file.path(out, "src", "app_ui.R")
x <- readLines(ui, warn = FALSE)
x <- sub('golem::add_resource_path\\("www", app_sys\\("app/www"\\)\\)', "invisible(NULL)", x)
x <- gsub('font_google\\("([^"]+)"', 'font_google("\\1", local = FALSE', x)
writeLines(x, ui)

for (f in list.files(file.path(out, "src"), full.names = TRUE)) {
  y <- readLines(f, warn = FALSE)
  writeLines(gsub("parallel::detectCores\\(", ".dc(", y), f)
}

# --- lite-only UI: banner, crossed-out options, dialogs ------------------------
# Options that cannot work in the browser are kept visible (instead of silently
# missing) so lite.js can cross them out and explain. Only the copy is edited.
full_url <- Sys.getenv("CLEOME_FULL_URL", "https://github.com/sukritdevs/Cleome")
patch_file <- function(name, fn) {
  p <- file.path(out, "src", name)
  txt <- paste(readLines(p, warn = FALSE), collapse = "\n")
  new <- fn(txt)
  if (identical(new, txt)) stop("lite patch changed nothing in ", name)
  writeLines(new, p)
}
bggm_choice <- 'if \\(requireNamespace\\("BGGM", quietly = TRUE\\)\\)\\s*c\\("Bayesian GGM \\(expert\\)" = "bggm"\\)'
bggm_note   <- 'if \\(!requireNamespace\\("BGGM", quietly = TRUE\\)\\)(\\s*div\\(class = "text-muted small mt-1")'
for (f in c("mod_estimation.R", "mod_batch.R")) {
  patch_file(f, function(t) {
    t <- gsub(bggm_choice, 'c("Bayesian GGM (expert)" = "bggm")', t)
    gsub(bggm_note, "if (FALSE)\\1", t)
  })
}
patch_file("mod_dag.R", function(t) {
  t <- sub('hc_avail\\s*<- requireNamespace\\("bnlearn", quietly = TRUE\\)', "hc_avail <- TRUE", t)
  sub('huge_avail\\s*<- requireNamespace\\("huge", quietly = TRUE\\)', "huge_avail <- TRUE", t)
})
patch_file("mod_batch.R", function(t) {
  t <- sub('if \\(requireNamespace\\("bnlearn", quietly = TRUE\\)\\) c\\("Hill-climbing \\(score-based\\)" = "hc"\\)',
           'c("Hill-climbing (score-based)" = "hc")', t)
  sub("selected = dag_methods\\[\\[1\\]\\]", 'selected = if ("pc" %in% dag_methods) "pc" else dag_methods[[1]]', t)
})
patch_file("app_ui.R", function(t) {
  sub('tags$link(rel = "stylesheet", href = "www/custom.css"),',
      paste0('tags$link(rel = "stylesheet", href = "www/custom.css"),\n',
             '    tags$link(rel = "stylesheet", href = "www/lite.css"),\n',
             '    tags$script(src = "www/lite.js"),'),
      t, fixed = TRUE)
})
lite_dir <- file.path(repo, "dev", "lite")
file.copy(file.path(lite_dir, "lite.css"), file.path(out, "www", "lite.css"), overwrite = TRUE)
js <- paste(readLines(file.path(lite_dir, "lite.js"), warn = FALSE), collapse = "\n")
writeLines(gsub("__FULL_URL__", full_url, js, fixed = TRUE), file.path(out, "www", "lite.js"))

# Same attach order as the desktop app, so masking behaves identically.
attach_order <- c(
  "shiny", "bslib", "shinyWidgets", "shinyjs", "shinyFeedback", "DT", "ggplot2",
  "visNetwork", "colourpicker", "corrplot", "qgraph", "bootnet", "EGAnet", "igraph",
  "networktools", "mgm", "IsingFit", "mice", "rio", "openxlsx", "rmarkdown", "glue",
  "patchwork", "svglite", "bsicons", "promises"
)
app <- c(
  "options(DT.fillContainer = FALSE)",
  "assign('requireNamespace', function(package, ..., quietly = FALSE) isTRUE(suppressWarnings(base::requireNamespace(package, ..., quietly = quietly))), envir = globalenv())",
  "assign('.dc', function(...) 1L, envir = globalenv())",
  sprintf("library(%s)", attach_order),
  "assign('app_sys', function(...) { a <- c(...); a <- sub('^app/', '', a); do.call(file.path, as.list(a)) }, envir = globalenv())",
  "addResourcePath('www', 'www')",
  sprintf("source('src/%s', local = FALSE)", files),
  "shinyApp(ui = app_ui, server = app_server)"
)
writeLines(app, file.path(out, "app.R"))

writeLines(c(
  "# Hints so shinylive bundles packages that are only reached via requireNamespace().",
  "if (FALSE) { library(plotly); library(threejs); library(NetworkComparisonTest); library(relaimpo); library(powerly); library(DiagrammeR); library(leiden) }"
), file.path(out, "deps_hint.R"))

cat("Built", length(files), "files into", out, "\n")
