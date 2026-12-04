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

# ── bulk label paste (Import > Variable Setup) ───────────────────────────────
test_that("parse_label_paste() reads one label per line in dataset order, skipping blanks", {
  vars <- c("q1", "q2", "q3", "q4")
  r <- parse_label_paste("Interest\nMood\n\nSleep", vars)
  expect_equal(r$mode, "positional")
  expect_equal(r$labels, c(q1 = "Interest", q2 = "Mood", q4 = "Sleep"))
})

test_that("parse_label_paste() reads two Excel columns (tab separated) by variable name, case-insensitively", {
  vars <- c("PHQ1", "PHQ2", "GAD1")
  r <- parse_label_paste("phq2\tLow mood\nGAD1\tWorry, a lot\nnope\tIgnored", vars)
  expect_equal(r$mode, "named")
  expect_equal(r$labels, c(PHQ2 = "Low mood", GAD1 = "Worry, a lot"))
  expect_equal(r$unmatched, "nope")
})

test_that("parse_label_paste() accepts '=' / ':' / ',' separators and a header row, and keeps commas inside labels", {
  vars <- c("a", "b")
  r <- parse_label_paste("variable,label\na, Feeling down, sad\nb = Anxious", vars)
  expect_equal(r$labels, c(a = "Feeling down, sad", b = "Anxious"))
})

test_that("parse_label_paste() honours scope (included variables only), header flag and counts extra lines", {
  vars <- c("a", "b", "c")
  r <- parse_label_paste("HEADER\nOne\nTwo\nThree", vars, mode = "positional", scope_vars = c("a", "c"), header = TRUE)
  expect_equal(r$labels, c(a = "One", c = "Two"))
  expect_equal(r$extra, 1L)
})

test_that("parse_label_paste() strips quotes and tolerates Windows line endings and empty input", {
  vars <- c("x", "y")
  r <- parse_label_paste("\"Alpha\"\r\n\"Beta\"\r\n", vars)
  expect_equal(unname(r$labels), c("Alpha", "Beta"))
  expect_length(parse_label_paste("", vars)$labels, 0)
})

test_that("refresh_display_labels() pushes edited manifest labels onto node_names, dag_node_names and centrality_df", {
  vm <- list(a = list(label = "Alpha"), b = list(label = ""), c = list(label = "Gamma"))
  rv <- shiny::reactiveValues(
    var_manifest = vm,
    node_names = c(a = "a", b = "b"), dag_node_names = c(a = "a", b = "b", c = "c"),
    centrality_df = data.frame(Node = c("a", "b"), Strength = c(1, 2), stringsAsFactors = FALSE)
  )
  shiny::isolate({
    expect_true(refresh_display_labels(rv))
    expect_equal(rv$node_names, c(a = "Alpha", b = "b"))       # blank label falls back to the variable name
    expect_equal(rv$dag_node_names[["c"]], "Gamma")
    expect_equal(rv$centrality_df$Node, c("Alpha", "b"))
    expect_false(refresh_display_labels(rv))                    # idempotent
  })
})
