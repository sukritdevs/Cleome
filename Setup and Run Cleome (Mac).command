#!/bin/bash
# ============================================================
#  Setup and Run Cleome (macOS)
#
#  Double-click this file in Finder. It will:
#    1. Find R on your Mac, or offer to install it automatically
#       if it isn't there (via Homebrew if available, otherwise
#       by downloading the official installer from CRAN).
#    2. Install every R package the app needs (only the ones
#       that are missing — safe and fast to re-run any time).
#    3. Launch the app and open it in your web browser.
#
#  First run only: macOS may refuse to open this file with a
#  "cannot be opened because it is from an unidentified
#  developer" warning. If that happens, right-click (or
#  Control-click) the file in Finder, choose "Open", then
#  confirm "Open" in the dialog that appears. You only need to
#  do this once.
# ============================================================

set -uo pipefail

# Always operate from the folder this script lives in (the project root),
# regardless of where it was double-clicked from.
cd "$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

banner() {
    echo ""
    echo "============================================================"
    echo "  $1"
    echo "============================================================"
    echo ""
}

pause_and_exit() {
    echo ""
    read -r -p "Press Return to close this window..." _
    exit "$1"
}

banner "Cleome - One-Click Setup and Launch (macOS)"

# ── 1. Find Rscript ──────────────────────────────────────────────────────────
find_rscript() {
    if command -v Rscript >/dev/null 2>&1; then
        command -v Rscript
        return 0
    fi
    for candidate in \
        "/opt/homebrew/bin/Rscript" \
        "/usr/local/bin/Rscript" \
        "/Library/Frameworks/R.framework/Resources/bin/Rscript"; do
        if [ -x "$candidate" ]; then
            echo "$candidate"
            return 0
        fi
    done
    return 1
}

RSCRIPT="$(find_rscript || true)"

if [ -z "$RSCRIPT" ]; then
    echo "R was not found on this Mac."
    echo ""
    read -r -p "Download and install R automatically now? [Y/n] " ans
    ans=${ans:-Y}
    if [[ "$ans" =~ ^[Nn] ]]; then
        echo ""
        echo "Please install R from https://cran.r-project.org/bin/macosx/ and then run this script again."
        pause_and_exit 1
    fi

    echo ""
    if command -v brew >/dev/null 2>&1; then
        echo "Homebrew found — installing R via 'brew install --cask r'..."
        if ! brew install --cask r; then
            echo ""
            echo "Homebrew installation failed. Please install R from https://cran.r-project.org/bin/macosx/ and then run this script again."
            pause_and_exit 1
        fi
    else
        echo "Homebrew not found — downloading the official R installer from CRAN..."
        DOWNLOAD_PAGE=$(curl -fsSL "https://cran.r-project.org/bin/macosx/" 2>/dev/null || true)
        PKG_NAME=$(echo "$DOWNLOAD_PAGE" | grep -Eo 'R-[0-9][0-9.]*-(arm64|x86_64)\.pkg' | head -1)

        if [ -z "$PKG_NAME" ]; then
            echo ""
            echo "Could not automatically determine the latest R installer."
            echo "Opening the CRAN download page in your browser — please download and run the installer,"
            echo "then run this script again."
            open "https://cran.r-project.org/bin/macosx/"
            pause_and_exit 1
        fi

        TMP_PKG="/tmp/R-installer.pkg"
        echo "Downloading $PKG_NAME (this may take a few minutes)..."
        if ! curl -fsSL "https://cran.r-project.org/bin/macosx/base/$PKG_NAME" -o "$TMP_PKG" \
             && ! curl -fsSL "https://cran.r-project.org/bin/macosx/$PKG_NAME" -o "$TMP_PKG"; then
            echo ""
            echo "Download failed. Opening the CRAN download page instead — please download and run the installer,"
            echo "then run this script again."
            open "https://cran.r-project.org/bin/macosx/"
            pause_and_exit 1
        fi

        echo ""
        echo "Installing R — macOS will ask for your password (this installs system-wide)."
        if ! sudo installer -pkg "$TMP_PKG" -target /; then
            echo ""
            echo "Automatic installation failed. Please double-click $TMP_PKG to install it manually,"
            echo "then run this script again."
            pause_and_exit 1
        fi
        rm -f "$TMP_PKG"
    fi

    RSCRIPT="$(find_rscript || true)"
    if [ -z "$RSCRIPT" ]; then
        echo ""
        echo "R does not appear to be installed yet. If installation just finished, open a new"
        echo "Terminal window (so your PATH is refreshed) and run this script again."
        pause_and_exit 1
    fi
fi

echo "Using R at: $RSCRIPT"

# ── 2. Install/refresh all required (and optional) packages ─────────────────
banner "Checking packages (only missing ones will be installed)"
echo "This can take several minutes the first time — subsequent launches are fast."
echo ""

if ! "$RSCRIPT" install_packages.R; then
    echo ""
    echo "Package installation reported an error. Scroll up to see the R output above."
    echo "You can try re-running this script — installation resumes with whatever is still missing."
    pause_and_exit 1
fi

# Cleome is a golem-structured R package, dev-loaded with pkgload::load_all()
# rather than formally installed on every launch. install_packages.R covers
# the app's own dependencies; golem/pkgload/usethis/devtools are the
# dev-tooling layer load_all() itself needs, checked separately.
if ! "$RSCRIPT" -e "pkgs <- c('golem','pkgload','usethis','devtools'); missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]; if (length(missing)) install.packages(missing)"; then
    echo ""
    echo "Dev-tooling package installation reported an error. Scroll up to see the R output above."
    pause_and_exit 1
fi

# ── 3. Launch the app ─────────────────────────────────────────────────────────
banner "Setup complete — launching Cleome"
echo "Your web browser will open automatically."
echo "Keep this Terminal window open while you use the app."
echo "Close this window (or press Ctrl+C) to stop the app."
echo ""

"$RSCRIPT" -e "pkgload::load_all('.', quiet = TRUE); options(shiny.launch.browser = TRUE); run_app()"

echo ""
echo "App closed."
pause_and_exit 0
