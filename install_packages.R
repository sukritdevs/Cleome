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

# R's default 60-second download timeout is too short for a first install:
# R downloads hundreds of packages in parallel, and the big ones (stringi,
# BH, arrow, magick — tens of MB each) get cut off and silently skipped,
# especially on slower home connections.
options(timeout = max(1800, getOption("timeout")))

# Always prefer CRAN's ready-made Windows/macOS binaries over compiling a
# slightly newer source version. Without this, a non-interactive run on a
# machine that happens to have Rtools/Xcode on PATH compiles dozens of
# packages from source (much slower, and fails when a package's build-time
# dependency isn't installed yet), while a fresh machine silently uses
# binaries — so the same script behaved differently on different machines.
options(install.packages.compile.from.source = "never")

# Ensure packages go into a library this user can write to. On a fresh machine
# R is installed (by an administrator) under C:\Program Files, whose library is
# read-only for normal users, and R only adds the personal library
# (R_LIBS_USER) to .libPaths() if that folder already exists — which it never
# does on a fresh install. Non-interactive install.packages() then stops with
# "unable to install packages" instead of offering to create it. Only acts
# when the first library isn't writable, so an active renv library is left alone.
if (file.access(.libPaths()[1], 2) != 0) {
  user_lib <- strsplit(Sys.getenv("R_LIBS_USER"), .Platform$path.sep, fixed = TRUE)[[1]][1]
  if (!is.na(user_lib) && nzchar(user_lib)) {
    user_lib <- path.expand(user_lib)
    dir.create(user_lib, recursive = TRUE, showWarnings = FALSE)
    if (dir.exists(user_lib)) .libPaths(c(user_lib, .libPaths()))
  }
  if (file.access(.libPaths()[1], 2) != 0) {
    message("ERROR: no writable R package library found (tried: ",
            paste(.libPaths(), collapse = ", "), ").")
    quit(status = 1)
  }
  message("Installing packages into: ", .libPaths()[1])
}

pkgs_cran <- c(
  # Loads the app at launch (pkgload::load_all) — required to start Cleome.
  "pkgload",
  # golem packaging framework — a hard runtime dependency (app_sys(),
  # add_resource_path(), with_golem_options()), not just a dev tool.
  "golem",
  # Core UI
  "shiny", "bslib", "bsicons", "shinyWidgets", "shinyjs", "shinyFeedback", "DT",
  # Visualization
  "ggplot2", "patchwork", "visNetwork", "colourpicker", "corrplot", "heatmaply",
  "svglite", "RColorBrewer", "ragg", "htmlwidgets",
  # Network estimation
  "qgraph", "bootnet", "EGAnet", "igraph", "networktools", "mgm", "IsingFit",
  "NetworkComparisonTest", "BGGM",
  # EGA pipeline page (EFA, CFA, measurement invariance)
  "psych", "lavaan", "semTools",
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
  "future", "promises",
  # Simulation-based sample-size / power analysis (Power Check tab); normal
  # CRAN package. The app runs fine without it — that tab just falls back to
  # the quick N:p ratio heuristic and shows install instructions.
  "powerly",
  # Relative importance (LMG) decomposition, used internally by
  # bootnet::estimateNetwork(default = "relimp") for the Relative Importance
  # Network tab. The app runs fine without it — that tab shows install
  # instructions instead of the "Fit" button.
  "relaimpo",
  # PDF export of the Full Analysis Report (Step 11), via
  # pagedown::chrome_print(), which drives a locally installed Chrome/Edge/
  # Chromium browser through the Chrome DevTools Protocol to print the same
  # HTML report to PDF. Deliberately NOT using rmarkdown's LaTeX-based PDF
  # output (would need a full TinyTeX/LaTeX install — much heavier and more
  # failure-prone to provision on a non-technical user's machine than "a
  # browser is already installed," which is true almost universally). The
  # 'pagedown' package itself is small and installs from CRAN with no
  # compilation; the ONLY runtime requirement is that Chrome, Edge, or
  # Chromium is present on the machine running the app — if it isn't, the
  # PDF button shows a clear error and points the user at the always-working
  # HTML report (printable to PDF from any browser's own Print dialog) as a
  # fallback that needs no extra software at all.
  "pagedown",
  # End-to-end UI test runner (tests/testthat/test-shinytest2-workflow.R),
  # via shinytest2::AppDriver driving a headless Chrome/Chromium through
  # chromote. Installed unconditionally (not left as a dev-only Suggests::
  # extra) so `Rscript tests/testthat.R` exercises the real browser-driven
  # workflow tests on any machine that ran this script, instead of silently
  # skipping them. It still needs a Chrome/Edge/Chromium binary on the
  # machine (same requirement as 'pagedown' above) — if none is found, those
  # specific tests self-skip with a clear reason rather than erroring the
  # whole suite; everything else is unaffected either way.
  "shinytest2"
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

# ── Optional: pcalg (PC algorithm — DAG estimation, Step "DAG") ───────────────
# pcalg lives on Bioconductor, not CRAN, and pulls in the Bioconductor
# 'graph' and 'RBGL' packages as its own dependencies (BiocManager resolves
# these automatically — no need to list them separately). This is genuinely
# more friction than a normal CRAN install (sometimes needs a C++ toolchain),
# so it is kept as a distinct, clearly-optional block rather than mixed into
# the generic CRAN loop above. The DAG module works fine without it — it
# just hides the PC-algorithm option and shows this same install guidance
# in-app if pcalg isn't found.
if (!requireNamespace("pcalg", quietly = TRUE)) {
  message("\n[Optional] Installing 'pcalg' (PC algorithm for DAG estimation) via Bioconductor...")
  if (!requireNamespace("BiocManager", quietly = TRUE)) {
    install.packages("BiocManager")
  }
  tryCatch({
    # force = TRUE: requireNamespace("pcalg") already failed above, so if
    # BiocManager's version check thinks a "same or newer" copy is already
    # present and tries to skip the install, that copy is broken/incomplete
    # (or belongs to a different R version's library) — force a real
    # (re)install rather than silently trusting a stale/corrupt package dir.
    BiocManager::install(c("pcalg"), update = FALSE, ask = FALSE, force = TRUE)
  }, error = function(e) {
    message("  pcalg installation failed (this is optional — the app runs fine without it): ", e$message)
  })
} else {
  message("[Optional] 'pcalg' already installed.")
}

# ── Verify every package the app needs to start is really there ──────────────
# install.packages() only *warns* when a package fails (no binary for this R
# version, download error, ...), so check explicitly and fail loudly here
# instead of letting the app crash at launch with a cryptic load_all() error.
desc_imports <- read.dcf("DESCRIPTION", fields = "Imports")[1, "Imports"]
required <- trimws(sub("\\(.*$", "", strsplit(desc_imports, ",")[[1]]))
required <- unique(c(required[nzchar(required)], "pkgload"))
still_missing <- setdiff(required, rownames(installed.packages()))
if (length(still_missing) > 0) {
  message("\nERROR: these required packages could not be installed: ",
          paste(still_missing, collapse = ", "),
          "\nScroll up for the reason. Check your internet connection and run setup again.")
  quit(status = 1)
}

message("\nDone. All required packages are installed. You can now run: pkgload::load_all('.'); run_app()")

# ── Pin package versions with renv (recommended for reproducibility) ──────────
# Run this block once after all packages are installed to create renv.lock,
# which records the exact version of every package. Commit renv.lock to version
# control so collaborators and reviewers reproduce the same environment.
#
#   if (!requireNamespace("renv", quietly = TRUE)) install.packages("renv")
#   renv::init()          # first time: creates renv.lock and renv/ directory
#   # renv::snapshot()    # subsequent times: update renv.lock after adding packages
#   # renv::restore()     # on a fresh machine: install exactly the locked versions
