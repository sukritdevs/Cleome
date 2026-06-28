# ── PsychoNet Studio — Package installer ──────────────────────────────────────
#
# Sourced at the very top of app.R before any library() call.
# Checks all required and optional packages; installs anything missing.
# Console output only (app hasn't launched yet).
# ──────────────────────────────────────────────────────────────────────────────

# ── Package manifest ──────────────────────────────────────────────────────────

.PN_REQUIRED <- c(
  # Shiny framework
  "shiny", "bslib", "bsicons",
  "shinyWidgets", "shinyjs", "shinyFeedback",

  # Tables & data display
  "DT",

  # Visualisation
  "ggplot2", "patchwork", "corrplot",
  "visNetwork", "qgraph", "RColorBrewer",

  # Network analysis — core
  "bootnet", "EGAnet", "mgm", "IsingFit", "networktools", "igraph",

  # Missing data
  "mice",

  # Data I/O
  "rio", "jsonlite",

  # UI extras
  "colourpicker",

  # Reporting & export
  "openxlsx", "zip", "svglite", "rmarkdown", "knitr", "officer",

  # Utility
  "glue", "nortest"
)

# Optional — app runs without these but with reduced / disabled features
.PN_OPTIONAL <- c(
  "missForest",              # alternative imputation method (Step 1)
  "naniar",                  # formal Little's MCAR chi-square test (Step 1)
  "doParallel",              # parallel missForest (Step 1)
  "NetworkComparisonTest",   # network comparison tests (Step 10)
  "BGGM",                    # Bayesian GGM estimation (Step 3)
  "leiden"                   # Leiden community detection (Step 7)
)

# ── Helpers ───────────────────────────────────────────────────────────────────

.pn_is_installed <- function(pkg) requireNamespace(pkg, quietly = TRUE)

.pn_install <- function(pkg) {
  tryCatch({
    install.packages(
      pkg,
      dependencies = TRUE,
      quiet        = TRUE,
      repos        = getOption("repos", default = "https://cloud.r-project.org/")
    )
    .pn_is_installed(pkg)   # TRUE = success
  }, error = function(e) FALSE)
}

.pn_check_and_install <- function(pkgs, label) {
  missing_pkgs <- pkgs[!vapply(pkgs, .pn_is_installed, logical(1))]

  if (length(missing_pkgs) == 0) {
    message(sprintf("[PsychoNet] All %s packages present.", label))
    return(invisible(character(0)))
  }

  message(sprintf(
    "[PsychoNet] Installing %d missing %s package(s): %s",
    length(missing_pkgs), label,
    paste(missing_pkgs, collapse = ", ")
  ))

  failed <- character(0)
  for (pkg in missing_pkgs) {
    message(sprintf("[PsychoNet]   ... %s", pkg), appendLF = FALSE)
    ok <- .pn_install(pkg)
    if (ok) {
      message(" ✓")
    } else {
      message(" ✗ (install failed)")
      failed <- c(failed, pkg)
    }
  }

  failed
}

# ── Run checks ────────────────────────────────────────────────────────────────

message("\n[PsychoNet] ── Package check ────────────────────────────────────")

failed_req <- .pn_check_and_install(.PN_REQUIRED, "required")
failed_opt <- .pn_check_and_install(.PN_OPTIONAL, "optional")

# ── Final status ──────────────────────────────────────────────────────────────

if (length(failed_req) > 0) {
  warning(
    "\n[PsychoNet] CRITICAL — required packages could not be installed:\n  ",
    paste(failed_req, collapse = ", "),
    "\n  The app will not function correctly. ",
    "Try installing manually: install.packages(c(",
    paste(sprintf('"%s"', failed_req), collapse = ", "), "))",
    call. = FALSE
  )
}

if (length(failed_opt) > 0) {
  message(sprintf(
    "[PsychoNet] Optional packages unavailable (features disabled): %s",
    paste(failed_opt, collapse = ", ")
  ))
}

if (length(failed_req) == 0 && length(failed_opt) == 0) {
  message("[PsychoNet] All packages ready.")
}

message("[PsychoNet] ─────────────────────────────────────────────────────\n")

# ── Clean up ──────────────────────────────────────────────────────────────────
rm(.PN_REQUIRED, .PN_OPTIONAL, .pn_is_installed, .pn_install, .pn_check_and_install,
   failed_req, failed_opt)
