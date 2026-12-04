#requires -Version 5.0
<#
    setup_and_run.ps1
    ------------------
    Helper script for "Setup and Run Cleome (Windows).bat".

    Does everything needed to go from "freshly downloaded project folder" to
    "app running in my browser" with no manual steps:
      1. Finds an existing R installation, or offers to download and install
         R automatically if none is found.
      2. Runs install_packages.R (idempotent - only installs what's missing).
      3. Launches the Shiny app and opens it in the default browser.

    You should not normally need to run this file directly - double-click
    "Setup and Run Cleome (Windows).bat" instead, which calls this script.
#>

$ErrorActionPreference = "Stop"
$ProgressPreference = "SilentlyContinue"   # Invoke-WebRequest is much faster with the progress bar off
# Older Windows 10 builds default Windows PowerShell 5.1 to TLS 1.0, which CRAN rejects.
[Net.ServicePointManager]::SecurityProtocol = [Net.ServicePointManager]::SecurityProtocol -bor [Net.SecurityProtocolType]::Tls12

function Write-Banner($text) {
    Write-Host ""
    Write-Host ("=" * 64)
    Write-Host "  $text"
    Write-Host ("=" * 64)
    Write-Host ""
}

function Pause-AndExit($code) {
    Write-Host ""
    Read-Host "Press Enter to close this window"
    exit $code
}

# Always operate from the folder this script lives in (the project root),
# regardless of where it was launched from.
$ProjectRoot = Split-Path -Parent $MyInvocation.MyCommand.Path
Set-Location $ProjectRoot

Write-Banner "Cleome - One-Click Setup and Launch (Windows)"

# --- 1. Find Rscript.exe -----------------------------------------------------
function Find-Rscript {
    # a) Already on PATH?
    $cmd = Get-Command Rscript.exe -ErrorAction SilentlyContinue
    if ($cmd) { return $cmd.Source }

    # b) Ask the registry (how the official R installer records itself)
    $regPaths = @(
        "HKLM:\SOFTWARE\R-core\R",
        "HKLM:\SOFTWARE\WOW6432Node\R-core\R",
        "HKCU:\SOFTWARE\R-core\R"
    )
    foreach ($regPath in $regPaths) {
        try {
            if (Test-Path $regPath) {
                $installPath = (Get-ItemProperty -Path $regPath -ErrorAction Stop).InstallPath
                if ($installPath) {
                    $candidate = Join-Path $installPath "bin\Rscript.exe"
                    if (Test-Path $candidate) { return $candidate }
                }
                # Multiple versions can live under subkeys. (A foreach statement,
                # not ForEach-Object: 'return' inside a ForEach-Object block only
                # ends that one iteration and leaks the value into the output.)
                foreach ($sub in @(Get-ChildItem $regPath -ErrorAction SilentlyContinue)) {
                    $ip = (Get-ItemProperty -Path $sub.PSPath -ErrorAction SilentlyContinue).InstallPath
                    if ($ip) {
                        $candidate = Join-Path $ip "bin\Rscript.exe"
                        if (Test-Path $candidate) { return $candidate }
                    }
                }
            }
        } catch { }
    }

    # c) Fall back to scanning common install folders, newest version first
    $roots = @("C:\Program Files\R", "C:\Program Files (x86)\R")
    foreach ($root in $roots) {
        if (Test-Path $root) {
            $versions = Get-ChildItem $root -Directory -ErrorAction SilentlyContinue |
                Sort-Object Name -Descending
            foreach ($v in $versions) {
                $candidate = Join-Path $v.FullName "bin\Rscript.exe"
                if (Test-Path $candidate) { return $candidate }
            }
        }
    }

    return $null
}

$Rscript = Find-Rscript

if (-not $Rscript) {
    Write-Host "R was not found on this computer."
    Write-Host ""
    $answer = Read-Host "Download and install R automatically now? [Y/n]"
    if ($answer -match '^[Nn]') {
        Write-Host ""
        Write-Host "Please install R from https://cran.r-project.org/bin/windows/base/ and then run this script again."
        Pause-AndExit 1
    }

    Write-Host ""
    Write-Host "Looking up the latest R release for Windows..."
    $installerUrl = $null
    try {
        # release.html is a redirect page: <META HTTP-EQUIV="Refresh" CONTENT="0; URL=R-x.y.z-win.exe">
        $releasePage = Invoke-WebRequest -UseBasicParsing -Uri "https://cran.r-project.org/bin/windows/base/release.html"
        $match = [regex]::Match($releasePage.Content, '(?:href="|URL=)(R-[0-9.]+-win\.exe)')
        if ($match.Success) {
            $installerUrl = "https://cran.r-project.org/bin/windows/base/" + $match.Groups[1].Value
        }
    } catch {
        Write-Host "  (Could not reach CRAN's release page: $($_.Exception.Message))"
    }
    if (-not $installerUrl) {
        try {
            $basePage = Invoke-WebRequest -UseBasicParsing -Uri "https://cran.r-project.org/bin/windows/base/"
            $match = [regex]::Match($basePage.Content, 'href="(R-[0-9.]+-win\.exe)"')
            if ($match.Success) {
                $installerUrl = "https://cran.r-project.org/bin/windows/base/" + $match.Groups[1].Value
            }
        } catch {
            Write-Host "  (Could not reach CRAN's download page: $($_.Exception.Message))"
        }
    }

    if (-not $installerUrl) {
        Write-Host ""
        Write-Host "Could not automatically determine the latest R installer."
        Write-Host "Please install R manually from https://cran.r-project.org/bin/windows/base/ and then run this script again."
        Pause-AndExit 1
    }

    $installerPath = Join-Path $env:TEMP "R-installer.exe"
    Write-Host "Downloading $installerUrl"
    Write-Host "(this is about 90 MB and may take a few minutes)..."
    try {
        Invoke-WebRequest -UseBasicParsing -Uri $installerUrl -OutFile $installerPath
    } catch {
        Write-Host ""
        Write-Host "Download failed: $($_.Exception.Message)"
        Write-Host "Please install R manually from https://cran.r-project.org/bin/windows/base/ and then run this script again."
        Pause-AndExit 1
    }

    Write-Host ""
    Write-Host "Installing R. Windows may ask for administrator permission - please approve it."
    try {
        Start-Process -FilePath $installerPath -ArgumentList "/VERYSILENT", "/NORESTART", "/SUPPRESSMSGBOXES" -Wait -Verb RunAs
    } catch {
        Write-Host "Installer could not be launched: $($_.Exception.Message)"
        Pause-AndExit 1
    }

    $Rscript = Find-Rscript
    if (-not $Rscript) {
        Write-Host ""
        Write-Host "R does not appear to be installed yet. If you just approved the installer,"
        Write-Host "it may still be finishing in the background - wait a moment and run this script again."
        Pause-AndExit 1
    }
}

Write-Host "Using R at: $Rscript"

# --- Put R on the user's PATH --------------------------------------------------
# The official R installer never does this, so "R"/"Rscript" don't work in a
# terminal afterwards. Adds R's bin folder to the *user* PATH (no admin needed),
# replacing any other R version's bin folder already there so PATH always
# points at the R Cleome is using. Read/written raw from the registry so
# %VARIABLE% references in the existing PATH aren't flattened. Never fatal.
function Add-RToUserPath($rscriptPath) {
    try {
        $rBin = Split-Path -Parent $rscriptPath
        $key = Get-Item -Path "HKCU:\Environment"
        $raw = [string]$key.GetValue("Path", "", [Microsoft.Win32.RegistryValueOptions]::DoNotExpandEnvironmentNames)
        $parts = @($raw -split ';' | Where-Object { $_ -ne '' })
        if ($parts | Where-Object { $_.TrimEnd('\') -ieq $rBin.TrimEnd('\') }) {
            Write-Host "R is already on your PATH."
            return
        }
        $kept = @($parts | Where-Object { $_ -notmatch '\\R\\R-[0-9][0-9.]*\\bin(\\x64)?\\?$' })
        $newPath = (@($kept) + $rBin) -join ';'
        $kind = if ($key.GetValueNames() -contains "Path") { $key.GetValueKind("Path") } else { "ExpandString" }
        Set-ItemProperty -Path "HKCU:\Environment" -Name "Path" -Value $newPath -Type $kind
        # Tell Windows the environment changed, so newly opened terminals see it.
        [Environment]::SetEnvironmentVariable("CLEOME_PATH_REFRESH", "1", "User")
        [Environment]::SetEnvironmentVariable("CLEOME_PATH_REFRESH", $null, "User")
        Write-Host "Added R to your PATH ($rBin) - new terminal windows can now run R and Rscript."
    } catch {
        Write-Host "(Could not add R to your PATH automatically: $($_.Exception.Message) - Cleome itself is unaffected.)"
    }
}
Add-RToUserPath $Rscript

# Cleome needs R 4.1 or newer (it uses the native |> pipe).
$rVersionText = (& $Rscript -e 'cat(as.character(getRversion()))') | Select-Object -Last 1
try { $rVersion = [version]$rVersionText } catch { $rVersion = $null }
if ($rVersion -and $rVersion -lt [version]"4.1.0") {
    Write-Host ""
    Write-Host "Your R is version $rVersionText, but Cleome needs R 4.1 or newer."
    Write-Host "Please install the latest R from https://cran.r-project.org/bin/windows/base/ and run this script again."
    Pause-AndExit 1
}
Write-Host "R version: $rVersionText"

# --- 2. Install/refresh all required (and optional) packages ----------------
Write-Banner "Checking packages (only missing ones will be installed)"
Write-Host "On a new computer this step installs several hundred packages and can take"
Write-Host "15-45 minutes. It may look stuck on one package for a while - that is normal,"
Write-Host "please keep this window open. Later launches skip this and are fast."
Write-Host ""

& $Rscript "install_packages.R"
if ($LASTEXITCODE -ne 0) {
    Write-Host ""
    Write-Host "Package installation reported an error. Scroll up to see the R output above."
    Write-Host "You can try re-running this script - installation resumes with whatever is still missing."
    Pause-AndExit 1
}

# Cleome is a golem-structured R package, dev-loaded with pkgload::load_all()
# rather than formally installed on every launch (faster - no reinstall step
# after every update). install_packages.R's manifest covers the app's own
# dependencies (DESCRIPTION Imports/Suggests); golem/pkgload/usethis/devtools
# are the dev-tooling layer that load_all() itself needs, checked separately.
& $Rscript -e "options(repos = c(CRAN = 'https://cloud.r-project.org'), timeout = max(1800, getOption('timeout'))); pkgs <- c('golem','pkgload','usethis','devtools'); missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]; if (length(missing)) install.packages(missing)"
if ($LASTEXITCODE -ne 0) {
    Write-Host ""
    Write-Host "Dev-tooling package installation reported an error. Scroll up to see the R output above."
    Pause-AndExit 1
}

# --- 3. Launch the app --------------------------------------------------------
Write-Banner "Setup complete - launching Cleome"
Write-Host "Your web browser will open automatically on the Home page."
Write-Host "  - Click 'Try an example dataset' to explore, or 'Upload my data'."
Write-Host "  - Ctrl+K jumps to any page; Ctrl+S saves your project."
Write-Host ""
Write-Host "Keep this window open while you use the app."
Write-Host "Close this window (or press Ctrl+C) to stop the app."
Write-Host ""

# A random free port avoids "address already in use" if another app (or a
# previous Cleome window) is still running.
& $Rscript -e "pkgload::load_all('.', quiet = TRUE); options(shiny.port = httpuv::randomPort(), shiny.launch.browser = TRUE); run_app()"
$appExit = $LASTEXITCODE

Write-Host ""
if ($appExit -ne 0) {
    Write-Host "The app stopped with an error (see the messages above)."
    Pause-AndExit $appExit
}
# Normal shutdown: the .bat wrapper shows the single "press any key" prompt.
Write-Host "App closed."
exit 0
