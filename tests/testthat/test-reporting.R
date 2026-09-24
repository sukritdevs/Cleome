# Unit tests for the pure/plain helpers in R/modules/mod_reporting.R that
# back the Step 11 "Full Analysis Report" HTML and PDF downloads.
#
# build_full_report_html() is shared by BOTH output$dl_full_report (HTML)
# and output$dl_full_report_pdf (PDF, via pagedown::chrome_print()) — see
# that function's comment in mod_reporting.R for why they must never
# diverge. Testing it here, once, covers the content of both downloads;
# the PDF handler's only additional untested logic is the pagedown/Chrome
# call itself, which (like other heavy-package calls in this suite) isn't
# exercised here — see .write_pdf_fallback_message()'s tests below for the
# one piece of that handler's logic that IS plain R and testable: the
# graceful fallback file written when pagedown/Chrome isn't available.
#
# These tests use a plain list() to stand in for `rv`, exactly like
# test-apa-export.R does for build_apa_report_docx()'s helpers — reading
# fields off a plain list behaves identically to reading them off a real
# reactiveValues object outside of a reactive context, which is all these
# functions ever do.

test_that("build_full_report_html() includes only the requested, available sections", {
  rv <- list(
    estimation_params = list(method = "EBICglasso", n = 500, p = 16, gamma = 0.5),
    weight_matrix = matrix(c(0, 0.3, 0.3, 0), nrow = 2, dimnames = list(c("A", "B"), c("A", "B"))),
    centrality_df = data.frame(Node = c("A", "B"), Strength = c(1.234567, -0.9), stringsAsFactors = FALSE),
    cs_coefficients = list(strength = 0.72, betweenness = 0.28),
    community_membership = c(1, 2),
    community_labels = c("Comm1", "Comm2"),
    node_names = c("A", "B")
  )

  html <- build_full_report_html(rv, c("summary", "centrality", "stability", "communities"))

  expect_type(html, "character")
  expect_equal(html[1], '<!DOCTYPE html><html><head>')
  expect_equal(html[length(html)], '</body></html>')
  expect_true(any(grepl("Network Summary", html, fixed = TRUE)))
  expect_true(any(grepl("Centrality Indices", html, fixed = TRUE)))
  expect_true(any(grepl("Centrality Stability", html, fixed = TRUE)))
  expect_true(any(grepl("Community Membership", html, fixed = TRUE)))
  # "methods" was not in the requested sections, even though it's cheap to
  # compute — must not appear.
  expect_false(any(grepl("<h2>Methods</h2>", html, fixed = TRUE)))
})

test_that("build_full_report_html() rounds numeric centrality columns without erroring on the non-numeric Node column", {
  # Regression test for the bug documented inline in build_full_report_html():
  # round() on a data.frame containing a character column ("Node") used to
  # throw "non-numeric argument to mathematical function" and abort the
  # whole downloadHandler with no file written. Confirm the fix still rounds
  # correctly (1.234567 -> 1.235 at 3 digits) rather than skipping rounding
  # or erroring.
  rv <- list(
    centrality_df = data.frame(Node = c("A", "B"), Strength = c(1.234567, -0.9), stringsAsFactors = FALSE)
  )
  html <- build_full_report_html(rv, "centrality")
  expect_true(any(grepl("1.235", html, fixed = TRUE)))
  expect_false(any(grepl("1.234567", html, fixed = TRUE)))
})

test_that("build_full_report_html() silently omits a requested section when its data isn't available yet", {
  rv <- list(estimation_params = list())
  html <- build_full_report_html(rv, c("summary", "centrality", "communities"))

  expect_true(any(grepl("Network Summary", html, fixed = TRUE)))  # works with no weight_matrix -> shows "?"
  expect_false(any(grepl("Centrality Indices", html, fixed = TRUE)))
  expect_false(any(grepl("Community Membership", html, fixed = TRUE)))
})

test_that("build_full_report_html() always includes the Software Versions section regardless of `sections`", {
  html <- build_full_report_html(list(), character(0))
  expect_true(any(grepl("Software Versions", html, fixed = TRUE)))
})

test_that("methods_estimation_sentence() describes an MGM with its k / rule / criterion", {
  rv <- list(estimation_params = list(
    method = "mgm", mgm_k = 2, mgm_rule = "AND", mgm_criterion = "EBIC", mgm_tuning = 0.25
  ))
  s <- methods_estimation_sentence(rv)
  expect_match(s, "mixed graphical model", ignore.case = TRUE)
  expect_match(s, "k = 2", fixed = TRUE)
  expect_match(s, "AND rule", fixed = TRUE)
  expect_match(s, "EBIC", fixed = TRUE)
  expect_match(s, "categorical", fixed = TRUE)   # unsigned-edge caveat
})

test_that("build_report_figure_specs() captions the network figure per method", {
  wm <- matrix(c(0, 0.3, 0.3, 0), 2, dimnames = list(c("A", "B"), c("A", "B")))

  mgm_specs <- build_report_figure_specs(list(
    weight_matrix = wm, estimation_params = list(method = "mgm")
  ))
  net_cap <- Filter(function(s) identical(s$key, "network"), mgm_specs)[[1]]$caption
  expect_match(net_cap, "mixed graphical model pairwise weights", fixed = TRUE)

  ggm_specs <- build_report_figure_specs(list(
    weight_matrix = wm, estimation_params = list(method = "ebicglasso")
  ))
  ggm_cap <- Filter(function(s) identical(s$key, "network"), ggm_specs)[[1]]$caption
  expect_match(ggm_cap, "partial correlations", fixed = TRUE)
})

test_that(".write_pdf_fallback_message() writes a real, non-empty, valid PDF", {
  tmp <- tempfile(fileext = ".pdf")
  on.exit(unlink(tmp))
  .write_pdf_fallback_message(tmp, "PDF report generation failed: no Chrome found.\n\nTry the HTML report instead.")

  expect_true(file.exists(tmp))
  expect_gt(file.info(tmp)$size, 500)
  first_bytes <- readBin(tmp, "raw", n = 5)
  expect_equal(rawToChar(first_bytes), "%PDF-")
})

test_that(".write_pdf_fallback_message() handles an empty message without erroring", {
  tmp <- tempfile(fileext = ".pdf")
  on.exit(unlink(tmp))
  expect_no_error(.write_pdf_fallback_message(tmp, ""))
  expect_true(file.exists(tmp))
})
