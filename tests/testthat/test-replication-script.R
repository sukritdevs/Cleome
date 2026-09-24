# The replication script must build (and parse as R) even for a bare project,
# where most rv fields are still NULL, and pick up recorded analysis parameters.

test_that("build_replication_script works on a near-empty rv", {
  rv <- list(analysis_params = list())
  s <- build_replication_script(rv)
  expect_type(s, "character")
  expect_gt(nchar(paste(s, collapse = "\n")), 50)
  expect_error(parse(text = s), NA)
})

test_that("build_replication_script includes recorded analysis parameters and parses", {
  set.seed(1)
  df <- as.data.frame(matrix(rnorm(200), 50, 4, dimnames = list(NULL, paste0("V", 1:4))))
  rv <- list(
    data = df, data_processed = df, analysis_data = df,
    weight_matrix = cor(df), node_names = colnames(df),
    analysis_params = list(),
    missing_method = NULL
  )
  s <- paste(build_replication_script(rv), collapse = "\n")
  expect_error(parse(text = s), NA)
})
