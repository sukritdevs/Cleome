# Run this script ONCE to install all required packages before launching the app.

# Ensure a real CRAN mirror is set. Without this, a non-interactive R session
# (Rscript, or a fresh R install with no default mirror configured) can leave
# getOption("repos") pointing at the unconfigured "@CRAN@" placeholder, which
# makes install.packages() unable to fetch real version metadata — packages
# then get installed/reported as a bogus placeholder version like 0.0.0.
current_cran_repo <- unname(getOption("repos")["CRAN"])
if (is.na(current_cran_repo) || current_cran_repo == "@CRAN@") {
  options(repos = c(CRAN = "https://cloud.r-project.org"))
}

pkgs_cran <- c(
  # Core UI
  "shiny", "bslib", "bsicons", "shinyWidgets", "shinyjs", "shinyFeedback", "DT",
  # Visualization
  "ggplot2", "patchwork", "visNetwork", "colourpicker", "corrplot", "heatmaply",
  "svglite", "RColorBrewer",
  # Network estimation
  "qgraph", "bootnet", "EGAnet", "igraph", "networktools", "mgm", "IsingFit",
  "NetworkComparisonTest", "BGGM",
  # Data I/O
  "rio", "readxl", "haven", "MASS", "jsonlite",
  # Missing data
  "mice", "missForest", "naniar", "doParallel",
  # Community detection
  "leiden",
  # DAG estimation — hill-climbing (Step "DAG"); installs normally via CRAN.
  # pcalg (the PC-algorithm counterpart) is NOT listed here — it lives on
  # Bioconductor and is installed separately below via BiocManager.
  "bnlearn",
  # Nonparanormal transformation, optionally applied before DAG estimation
  # (Step "DAG", both PC and hill-climbing branches); normal CRAN package.
  "huge",
  # Decision log flow chart (optional enhancement — falls back to HTML/CSS boxes)
  "DiagrammeR",
  # Export
  "openxlsx", "officer", "flextable", "rmarkdown", "knitr", "glue", "zip",
  # Utilities
  "Cairo",
  # Normality tests (Anderson-Darling, Lilliefors/KS)
  "nortest",
  # Async / parallel bootstrap
  "future", "promises"
)

installed <- rownames(installed.packages())
to_install <- setdiff(pkgs_cran, installed)

if (length(to_install) > 0) {
  message("Installing ", length(to_install), " package(s): ",
          paste(to_install, collapse = ", "))
  install.packages(to_install, dependencies = TRUE)
} else {
  message("All packages already installed.")
}

message("\nDone. You can now run: shiny::runApp('app.R')")

# ── Pin package versions with renv (recommended for reproducibility) ──────────
# Run this block once after all packages are installed to create renv.lock,
# which records the exact version of every package. Commit renv.lock to version
# control so collaborators and reviewers reproduce the same environment.
#
#   if (!requireNamespace("renv", quietly = TRUE)) install.packages("renv")
#   renv::init()          # first time: creates renv.lock and renv/ directory
#   # renv::snapshot()    # subsequent times: update renv.lock after adding packages
#   # renv::restore()     # on a fresh machine: install exactly the locked versions
