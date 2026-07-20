# ── Cleome — Package installer ─────────────────────────────────────────────────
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
  # flextable's dedicated theme_apa() is what makes the Step 11 Word report's
  # tables genuinely APA 7-compliant (three-line borders — top rule, a rule
  # under the header row, bottom rule; no vertical lines; no cell shading;
  # non-bold header text) rather than officer's built-in "Table Grid" style,
  # which draws a full grid (vertical AND horizontal lines on every cell) —
  # that is explicitly NOT APA format. See R/helpers/apa_export.R.
  "flextable",

  # Utility
  "glue", "nortest",

  # Async / parallel bootstrap (Step 5)
  "future", "promises"
)

# Optional — app runs without these but with reduced / disabled features
# NOTE: pcalg is deliberately NOT listed here even though it's optional — it
# lives on Bioconductor, not CRAN, so a plain install.packages() call always
# fails for it silently. It gets its own dedicated Bioconductor install path
# below (mirroring install_packages.R's manual-install logic) instead.
.PN_OPTIONAL <- c(
  "missForest",              # alternative imputation method (Step 1)
  "naniar",                  # formal Little's MCAR chi-square test (Step 1)
  "doParallel",              # parallel missForest (Step 1)
  "NetworkComparisonTest",   # network comparison tests (Step 10)
  "BGGM",                    # Bayesian GGM estimation (Step 3)
  "leiden",                  # Leiden community detection (Step 7)
  "DiagrammeR",              # decision flow chart rendering (Decision Log tab)
  "bnlearn",                 # Hill-climbing — DAG estimation (Step DAG); normal CRAN package
  "huge"                     # Nonparanormal transformation (Step DAG); normal CRAN package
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
    message(sprintf("[Cleome] All %s packages present.", label))
    return(invisible(character(0)))
  }

  message(sprintf(
    "[Cleome] Installing %d missing %s package(s): %s",
    length(missing_pkgs), label,
    paste(missing_pkgs, collapse = ", ")
  ))

  failed <- character(0)
  for (pkg in missing_pkgs) {
    message(sprintf("[Cleome]   ... %s", pkg), appendLF = FALSE)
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
    "\n[Cleome] CRITICAL — required packages could not be installed:\n  ",
    paste(failed_req, collapse = ", "),
    "\n  The app will not function correctly. ",
    "Try installing manually: install.packages(c(",
    paste(sprintf('"%s"', failed_req), collapse = ", "), "))",
    call. = FALSE
  )
}

if (length(failed_opt) > 0) {
  message(sprintf(
    "[Cleome] Optional packages unavailable (features disabled): %s",
    paste(failed_opt, collapse = ", ")
  ))
}

if (length(failed_req) == 0 && length(failed_opt) == 0) {
  message("[Cleome] All packages ready.")
}

message("[Cleome] ─────────────────────────────────────────────────────\n")

# ── Clean up ──────────────────────────────────────────────────────────────────
rm(.PN_REQUIRED, .PN_OPTIONAL, .pn_is_installed, .pn_install, .pn_check_and_install,
   failed_req, failed_opt)
