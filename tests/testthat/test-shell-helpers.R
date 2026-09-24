test_that("round_numeric_cols rounds numbers and leaves character columns alone", {
  df <- data.frame(Node = c("A", "B"), x = c(1.23456, 2.34567), y = c(0.11111, 0.99999),
                   stringsAsFactors = FALSE)
  # regression: base::round(df) errors on a character column, which broke the
  # centrality CSV / Excel / LaTeX / ZIP exports
  expect_error(round(df, 2))
  out <- round_numeric_cols(df, 2)
  expect_equal(out$Node, c("A", "B"))
  expect_equal(out$x, c(1.23, 2.35))
  expect_equal(out$y, c(0.11, 1.00))
})

test_that("auto_detect_types includes numeric non-ID columns by default", {
  df <- data.frame(id = 1:20, PHQ1 = rep(0:3, 5), PHQ2 = rep(0:3, each = 5),
                   sex = rep(c("m", "f"), 10), const = 1, stringsAsFactors = FALSE)
  m <- auto_detect_types(df)
  expect_false(m$id$include)        # running index / identifier
  expect_true(m$PHQ1$include)
  expect_true(m$PHQ2$include)
  expect_false(m$sex$include)       # non-numeric
  expect_false(m$const$include)     # zero variance cannot enter a network
})

test_that("looks_like_id_column recognises common identifier columns", {
  expect_true(looks_like_id_column("participant_id", 1:10))
  expect_true(looks_like_id_column("x", 1:50))                    # plain running index
  expect_false(looks_like_id_column("PHQ1", c(0, 1, 2, 3, 1, 2, 0, 3, 1, 1)))
})

test_that("safe_download re-raises after reporting", {
  f <- safe_download(function(file) stop("boom"), "Test export")
  expect_error(suppressMessages(f(tempfile())), "boom")
  ok <- safe_download(function(file) writeLines("x", file), "Test export")
  tf <- tempfile(); ok(tf)
  expect_true(file.exists(tf))
})

test_that("restore_ui_state addresses widgets by un-prefixed id inside a module", {
  # regression: it used to pass ns(id), which the module session then
  # namespaced a second time ("mod-mod-id"), so nothing was ever restored.
  sent <- character()
  testthat::local_mocked_bindings(
    updateSliderInput = function(session, inputId, ...) { sent <<- c(sent, inputId); invisible() },
    .package = "shiny"
  )
  restore_ui_state(structure(list(), class = "fake"), function(x) paste0("mod-", x),
                   list(size = 3), list(size = "slider"))
  expect_equal(sent, "size")
})
