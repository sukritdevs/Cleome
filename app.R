# Root-level entrypoint kept for tools that expect a runnable app.R at the
# repo root (hosting setups that call `shiny::runApp()` on the folder, and
# shinytest2's callr-launched subprocess). Not used by normal package
# development — use pkgload::load_all(); run_app() directly, or dev/02_dev.R.
pkgload::load_all(".", quiet = TRUE)
run_app()
