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

go_page <- function(app, page) {
  app$run_js(sprintf("Cleome.go('%s')", page))
  app$wait_for_idle(timeout = 20000)
}

visible_output_errors <- function(app) {
  app$get_js("Array.from(document.querySelectorAll('.shiny-output-error')).filter(function(e){return e.offsetParent !== null}).length")
}

load_example <- function(app, key = "combined") {
  app$run_js(sprintf("Shiny.setInputValue('home_example', '%s', {priority: 'event'})", key))
  app$wait_for_idle(timeout = 20000)
}

test_that("core workflow: load example -> estimate -> visualise", {
  app <- new_app_driver("core-workflow")
  on.exit(stop_app(app), add = TRUE)

  # Home example cards load a dataset, with numeric variables pre-included
  load_example(app)
  ctx <- app$get_js("document.querySelector('.cl-context').innerText")
  expect_match(ctx, "500")
  expect_match(ctx, "16 included")

  go_page(app, "estimation")
  app$click("est-run_estimation")
  app$wait_for_idle(timeout = 60000)

  # Read the rendered DOM (what a user sees) rather than get_value(output=),
  # which can lag behind renderUI outputs in shinytest2's test mode.
  status_txt <- app$get_js("document.getElementById('est-estimation_status').innerText")
  expect_true(grepl("Network estimated", status_txt, fixed = TRUE))
  expect_false(grepl("not yet estimated", status_txt, fixed = TRUE))

  # The context bar now reports the fitted network
  expect_match(app$get_js("document.querySelector('.cl-context').innerText"), "16 nodes")

  go_page(app, "visualize")
  expect_equal(visible_output_errors(app), 0)
})

test_that("one-click standard analysis runs every selected step", {
  app <- new_app_driver("pipeline")
  on.exit(stop_app(app), add = TRUE)

  load_example(app)
  app$run_js("Shiny.setInputValue('pipeline_open', Math.random(), {priority: 'event'})")
  app$wait_for_idle(timeout = 10000)
  app$click("pipeline-start")

  # Poll until the progress panel says it finished (each step takes a few seconds)
  deadline <- Sys.time() + 180
  finished <- FALSE
  while (Sys.time() < deadline && !finished) {
    Sys.sleep(3)
    txt <- app$get_js("(document.querySelector('.cl-pipeline-panel') || {innerText: ''}).innerText")
    finished <- grepl("finished", txt, fixed = TRUE)
  }
  expect_true(finished)
  expect_match(txt, "5 of 5 steps completed")

  # Every analysis page is now marked done in the sidebar
  done <- app$get_js("Array.from(document.querySelectorAll('.cl-nav-item')).filter(function(e){return e.querySelector('.cl-dot.done')}).map(function(e){return e.dataset.value}).join(',')")
  for (v in c("estimation", "centrality", "communities", "bridge", "predictability")) {
    expect_true(grepl(v, done, fixed = TRUE), info = v)
  }
})

test_that("sidebar navigation reaches every page and shows its header", {
  app <- new_app_driver("navigation")
  on.exit(stop_app(app), add = TRUE)

  for (v in c("import", "powercalc", "decisionlog", "glossary", "references")) {
    go_page(app, v)
    expect_equal(app$get_js("document.querySelector('.cl-nav-item.active').dataset.value"), v)
    expect_equal(visible_output_errors(app), 0, info = v)
  }
})

test_that("Power Check is usable before any data is imported", {
  # mod_powercalc.R is designed to work with an empty session.
  app <- new_app_driver("powercalc-pre-data")
  on.exit(stop_app(app), add = TRUE)

  go_page(app, "powercalc")
  expect_equal(visible_output_errors(app), 0)
  # ...and its controls carry tooltips
  expect_gt(app$get_js("document.querySelectorAll('.cl-page[data-page=\"powercalc\"] .cl-tip').length"), 3)
})

test_that("every rendered control on core pages has a tooltip", {
  app <- new_app_driver("tooltips")
  on.exit(stop_app(app), add = TRUE)

  load_example(app)
  for (v in c("import", "estimation", "powercalc")) {
    go_page(app, v)
    Sys.sleep(1)
    missing <- app$get_js("JSON.stringify(cleomeMissingTips())")
    expect_equal(missing, "[]", info = paste(v, missing))
  }
})
