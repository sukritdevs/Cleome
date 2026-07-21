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

# pcalg (PC algorithm — DAG estimation) lives on Bioconductor, not CRAN, and
# pulls in the Bioconductor 'graph'/'RBGL' packages as its own dependencies
# (BiocManager resolves these automatically). A plain install.packages("pcalg")
# always fails since CRAN doesn't host it, so it gets this dedicated path
# instead of going through .pn_check_and_install()'s generic CRAN loop.
# Mirrors install_packages.R's manual-install logic for the same package.
.pn_check_and_install_pcalg <- function() {
  if (.pn_is_installed("pcalg")) {
    message("[Cleome] 'pcalg' (optional, Bioconductor) already installed.")
    return(invisible(character(0)))
  }

  message("[Cleome] Installing 'pcalg' (optional, via Bioconductor)...")
  ok <- tryCatch({
    if (!.pn_is_installed("BiocManager")) {
      message("[Cleome]   ... installing BiocManager first", appendLF = FALSE)
      install.packages("BiocManager", quiet = TRUE,
                        repos = getOption("repos", default = "https://cloud.r-project.org/"))
      message(if (.pn_is_installed("BiocManager")) " ✓" else " ✗")
    }
    message("[Cleome]   ... pcalg", appendLF = FALSE)
    # force = TRUE: we already know requireNamespace("pcalg") failed above,
    # so if BiocManager's own version check thinks an install is already
    # present and "same or newer" and tries to skip it, that installed copy
    # is broken/incomplete (or belongs to a different R version's library) —
    # force a real (re)install rather than silently trusting a stale/corrupt
    # package directory. Without this, a partial prior install can get stuck
    # forever "already up to date" while requireNamespace keeps failing.
    BiocManager::install("pcalg", update = FALSE, ask = FALSE, quiet = TRUE, force = TRUE)
    ok <- .pn_is_installed("pcalg")
    message(if (ok) " ✓" else " ✗ (install failed)")
    ok
  }, error = function(e) {
    message(" ✗ (install failed: ", conditionMessage(e), ")")
    FALSE
  })

  if (isTRUE(ok)) character(0) else "pcalg"
}

# ── Run checks ────────────────────────────────────────────────────────────────

message("\n[Cleome] ── Package check ────────────────────────────────────")

failed_req <- .pn_check_and_install(.PN_REQUIRED, "required")
failed_opt <- c(
  .pn_check_and_install(.PN_OPTIONAL, "optional"),
  .pn_check_and_install_pcalg()
)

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
   .pn_check_and_install_pcalg, failed_req, failed_opt)
