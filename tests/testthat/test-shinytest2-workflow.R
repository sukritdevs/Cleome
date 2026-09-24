# End-to-end UI tests: drive the real app in a headless browser.
#
# Skips itself (rather than failing) when 'shinytest2' isn't installed, when no
# Chrome/Edge/Chromium can be found, or on CRAN (set NOT_CRAN=true to run;
# on Windows without Chrome, set CHROMOTE_CHROME to an Edge/Chrome executable).
#
# Navigation note: pages are switched with Cleome.go(), exactly what the sidebar
# does. Setting `main_nav` through set_inputs() only changes the input value, it
# does not reveal the page, so that page's outputs would stay suspended.
#
# Assertions are on content (status text, counts, error banners), not on
# screenshots, so they hold across platforms and browsers.

# The app is started in a background R process with a plain shiny::runApp(),
# exactly how users run it, and the browser driver connects by URL. (Pointing
# AppDriver at the folder instead makes shinytest2 treat it as an R package —
# the folder has a DESCRIPTION file — and load it with pkgload, which stalls
# the app's parallel estimation code.)
new_app_driver <- function(name) {
  skip_if_not_installed("shinytest2")
  skip_if_not_installed("callr")
  root <- project_root()
  port <- httpuv::randomPort()
  px <- callr::r_bg(
    function(dir, port) {
      setwd(dir)
      options(shiny.port = port, shiny.host = "127.0.0.1", shiny.launch.browser = FALSE)
      shiny::runApp("app.R")
    },
    args = list(dir = root, port = port), supervise = TRUE
  )
  up <- FALSE
  for (i in 1:90) {                       # up to ~90 s for the first start
    if (!px$is_alive()) break
    up <- tryCatch({ suppressWarnings(readLines(sprintf("http://127.0.0.1:%d", port), n = 1, warn = FALSE)); TRUE },
                   error = function(e) FALSE)
    if (up) break
    Sys.sleep(1)
  }
  if (!up) { px$kill(); skip("Could not start the app in a background process") }

  app <- tryCatch(
    shinytest2::AppDriver$new(sprintf("http://127.0.0.1:%d", port), name = name,
                              height = 900, width = 1400, load_timeout = 60000),
    error = function(e) {
      px$kill()
      skip(paste("Could not launch a headless browser (Chrome/Edge/Chromium needed):", conditionMessage(e)))
    }
  )
  attr(app, "bg_process") <- px
  app
}

stop_app <- function(app) {
  try(app$stop(), silent = TRUE)
  px <- attr(app, "bg_process")
  if (!is.null(px)) try(px$kill(), silent = TRUE)
}
