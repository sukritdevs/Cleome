# Golden-file regression tests for R/helpers/apa_export.R.
#
# These lock down the exact strings/data.frames the APA Word (.docx) export
# produces from its table/text "builder" functions, so a future refactor that
# silently changes rounding, column names, leading-zero conventions, or
# sentence wording gets caught immediately rather than only being noticed by
# eyeballing a rendered .docx. officer/flextable (needed to actually assemble
# and print the .docx itself, build_apa_report_docx()) are NOT required for
# any test below - every function tested here returns a plain data.frame,
# character vector, or string, entirely independent of officer/flextable.

# ── Numeral formatting (APA 7, Section 6.36) ──────────────────────────────────

test_that("apa_num_noz() drops the leading zero for |x| <= 1, keeps it otherwise", {
  expect_equal(apa_num_noz(0.45), ".45")
  expect_equal(apa_num_noz(-0.45), "-.45")
  expect_equal(apa_num_noz(0), ".00")
  expect_equal(apa_num_noz(1), "1.00")
  expect_equal(apa_num_noz(-1), "-1.00")
  expect_equal(apa_num_noz(NA), "")
  expect_equal(apa_num_noz(0.3, digits = 3), ".300")
})

test_that("apa_num() always keeps the leading zero", {
  expect_equal(apa_num(0.45), "0.45")
  expect_equal(apa_num(-0.45), "-0.45")
  expect_equal(apa_num(0.6), "0.60")
  expect_equal(apa_num(NA), "")
  expect_equal(apa_num(0.10667, digits = 3), "0.107")
})

# ── Table-data builders ────────────────────────────────────────────────────────

test_that("build_edge_weight_apa_df() produces the exact lower-triangle table", {
  wm <- matrix(c(
     0.0,  0.3, -0.5,
     0.3,  0.0,  0.2,
    -0.5,  0.2,  0.0
  ), nrow = 3, byrow = TRUE)
  nodes <- c("Worry", "Fatigue", "Sad")

  df <- build_edge_weight_apa_df(wm, nodes)

  expected <- data.frame(
    Node    = nodes,
    Worry   = c("", "", ""),
    Fatigue = c("", "", ""),
    Sad     = c("", "", ""),
    stringsAsFactors = FALSE
  )
  expected$Worry   <- c("",     ".30",  "-.50")
  expected$Fatigue <- c("",     "",     ".20")
  expected$Sad     <- c("",     "",     "")

  expect_equal(df, expected)
})

test_that("build_edge_weight_apa_df() returns NULL when there is no weight matrix", {
  expect_null(build_edge_weight_apa_df(NULL))
})

test_that("build_community_apa_df() maps membership indices to labels per node", {
  df <- build_community_apa_df(
    membership = c(1, 1, 2),
    labels     = c("Anxiety", "Depression"),
    node_names = c("Worry", "Fatigue", "Sad")
  )
  expected <- data.frame(
    Node      = c("Worry", "Fatigue", "Sad"),
    Community = c("Anxiety", "Anxiety", "Depression"),
    stringsAsFactors = FALSE
  )
  expect_equal(df, expected)
})

test_that("build_stability_cs_apa_df() returns NULL for empty/NULL input", {
  expect_null(build_stability_cs_apa_df(NULL))
  expect_null(build_stability_cs_apa_df(numeric(0)))
})

test_that("build_predictability_apa_df() drops the leading zero and labels the column R²", {
  df <- build_predictability_apa_df(c(Worry = 0.45, Fatigue = 0.72, Sad = 0.05))
  expect_named(df, c("Node", "R²"))
  expect_equal(df$Node, c("Worry", "Fatigue", "Sad"))
  expect_equal(df[["R²"]], c(".45", ".72", ".05"))
})

test_that("build_bridge_apa_df() returns NULL when no known bridge measure is present", {
  expect_null(build_bridge_apa_df(list(SomeUnrelatedField = 1:3)))
  expect_null(build_bridge_apa_df(NULL))
})

test_that("build_bootstrap_summary_apa_df() computes B, edge count, non-zero count, and mean CI width correctly", {
  # A minimal stand-in for a bootnet corResults object: only needs a
  # summary() method and a $boots list, exactly what
  # build_bootstrap_summary_apa_df() actually reads. Defining our own S3
  # method here means this test needs no bootnet dependency at all.
  fake_summary <- data.frame(
    type     = c("edge", "edge", "edge", "node"),
    CI.lower = c(0.10, -0.05, 0.00, NA),
    CI.upper = c(0.30,  0.05, 0.02, NA),
    stringsAsFactors = FALSE
  )
  boot_accuracy <- structure(
    list(boots = vector("list", 500), fake_summary = fake_summary),
    class = "faux_boot_for_test"
  )
  summary.faux_boot_for_test <- function(object, ...) object$fake_summary
  registerS3method("summary", "faux_boot_for_test", summary.faux_boot_for_test)

  df <- build_bootstrap_summary_apa_df(boot_accuracy)

  expected <- data.frame(
    Statistic = c("Bootstrap resamples (B)", "Number of edges",
                  "Edges excluding zero (95% CI)", "Mean 95% CI width"),
    Value = c("500", "3", "1", "0.107"),
    stringsAsFactors = FALSE
  )
  expect_equal(df, expected)
})

test_that("build_bootstrap_summary_apa_df() returns NULL when there is no bootstrap object", {
  expect_null(build_bootstrap_summary_apa_df(NULL))
})

# ── Small formatting helper ────────────────────────────────────────────────────

test_that(".apa_desc_to_title() converts an underscore slug to a Title Case string", {
  expect_equal(.apa_desc_to_title("Estimated_Network"), "Estimated Network")
  expect_equal(.apa_desc_to_title(NULL), "Figure")
})

