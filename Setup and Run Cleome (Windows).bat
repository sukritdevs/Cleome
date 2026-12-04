@echo off
REM ============================================================
REM  Setup and Run Cleome (Windows)
REM
REM  Cleome - a network analysis tool for psychology research.
REM  Double-click this file. It will:
REM    1. Find R on your computer, or offer to download and
REM       install it automatically if it isn't there.
REM    2. Check your R is new enough (4.1 or newer).
REM    3. Install every R package the app needs (only the ones
REM       that are missing - safe and fast to re-run any time).
REM    4. Launch the app and open it in your web browser.
REM
REM  All the real work happens in setup_and_run.ps1, which sits
REM  next to this file. You should not need to edit either file.
REM ============================================================

title Cleome - Setup and Launch
cd /d "%~dp0"

if not exist "%~dp0setup_and_run.ps1" (
    echo Could not find setup_and_run.ps1 next to this file.
    echo Please make sure both files stay together in the same folder.
    echo.
    pause
    exit /b 1
)

echo ================================================================
echo   PLEASE READ - FIRST-TIME SETUP CAN TAKE A WHILE
echo.
echo   The first time you run this on a computer, it downloads and
echo   installs R and several hundred R packages. Depending on your
echo   internet speed this can take 20-60 minutes, and the window may
echo   sit on one step for several minutes without visible progress.
echo   That is normal - please do not close this window.
echo.
echo   After the first run, launching Cleome takes under a minute.
echo ================================================================
echo.

powershell -NoProfile -ExecutionPolicy Bypass -File "%~dp0setup_and_run.ps1"

echo.
pause
