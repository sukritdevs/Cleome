test_that("linkify_citations hyperlinks known citations and leaves other text alone", {
  out <- linkify_citations("Following Epskamp, Borsboom, & Fried (2018) and Burger et al. (2023), we report raw scores.")
  expect_match(out, "<a ", fixed = TRUE)
  expect_equal(lengths(regmatches(out, gregexpr("<a ", out, fixed = TRUE))), 2L)
  expect_match(out, "doi.org", fixed = TRUE)
  expect_false(grepl("<a", linkify_citations("No citations here."), fixed = TRUE))
})

test_that("apa_table_string builds a copyable table with number, title and note", {
  html <- apa_table_string("1", "Edge accuracy", c("Statistic", "Value"),
                           list(c("Mean CI width", "0.12"), c("Range", "0.05-0.20")), note = "Note text.")
  expect_match(html, "<table", fixed = TRUE)
  expect_match(html, "Edge accuracy", fixed = TRUE)
  expect_match(html, "Mean CI width", fixed = TRUE)
  expect_match(html, "Note text.", fixed = TRUE)
})

test_that("nct_prepare_groups splits randomly into two similar halves and reports too-small samples", {
  df <- as.data.frame(matrix(rnorm(400), 100, 4, dimnames = list(NULL, paste0("V", 1:4))))
  res <- nct_prepare_groups(df, mode = "random", seed = 1)
  expect_null(res$error)
  expect_equal(nrow(res$d1) + nrow(res$d2), 100L)
  expect_lte(abs(nrow(res$d1) - nrow(res$d2)), 1L)
  expect_false(is.null(nct_prepare_groups(df[1:10, ], mode = "random", seed = 1)$error))
})

test_that("export table registry entries are well formed and unavailable on an empty project", {
  rv <- list()
  for (k in names(EXPORT_TABLE_SPECS)) {
    sp <- EXPORT_TABLE_SPECS[[k]]
    expect_true(all(c("label", "group", "description", "available", "build") %in% names(sp)), info = k)
    expect_false(isTRUE(export_table_available(rv, k)), info = k)
  }
  expect_true(all(c("moderation_edges", "relimp_strengths", "nct_results") %in% names(EXPORT_TABLE_SPECS)))
})

test_that("project files round-trip and reject foreign files", {
  snap <- list(data = data.frame(a = 1:3), project_name = "Demo")
  f <- tempfile(fileext = ".cleome")
  saveRDS(project_file_wrap(snap, "Demo"), f)
  res <- project_file_read(f)
  expect_null(res$error)
  expect_equal(res$name, "Demo")
  expect_equal(res$snapshot$data, snap$data)
  g <- tempfile(); saveRDS(list(foo = 1), g)
  expect_false(is.null(project_file_read(g)$error))
})
