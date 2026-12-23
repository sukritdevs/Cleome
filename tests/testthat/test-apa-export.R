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
  expect_equal(apa_num_noz(-0.45), "\u2212.45")   # minus sign (APA 7)
  expect_equal(apa_num_noz(0), ".00")
  expect_equal(apa_num_noz(1), "1.00")
  expect_equal(apa_num_noz(-1), "\u22121.00")
  expect_equal(apa_num_noz(NA), "")
  expect_equal(apa_num_noz(0.3, digits = 3), ".300")
})

test_that("apa_num() always keeps the leading zero", {
  expect_equal(apa_num(0.45), "0.45")
  expect_equal(apa_num(-0.45), "\u22120.45")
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
  expected$Worry   <- c("",     ".30",  "\u2212.50")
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

test_that("build_stability_cs_apa_df() applies the .50/.25 interpretation thresholds exactly", {
  df <- build_stability_cs_apa_df(c(strength = 0.60, closeness = 0.30, betweenness = 0.10))
  expected <- data.frame(
    Measure        = c("Strength", "Closeness", "Betweenness"),
    CS_Coefficient = c(".60", ".30", ".10"),
    Interpretation = c("Good", "Acceptable", "Insufficient (< .25)"),
    stringsAsFactors = FALSE
  )
  # ifelse() preserves the names attribute of `vals` onto the Interpretation
  # column, which data.frame() then adopts as row.names (a genuine base-R
  # quirk, not a bug in build_stability_cs_apa_df()) - row names carry no
  # information we want to lock down here, so both sides are stripped of
  # row.names before comparing.
  rownames(df) <- NULL
  rownames(expected) <- NULL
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

test_that("build_bridge_apa_df() only includes measures actually present, in BRIDGE_SLOTS order", {
  bridge_result <- list(
    "Bridge Strength" = c(Worry = 0.5, Fatigue = 1.2, Sad = 0.8),
    "Bridge Expected Influence (1-step)" = c(Worry = 0.30, Fatigue = -0.10, Sad = 0.55)
  )
  df <- build_bridge_apa_df(bridge_result, node_names = c("Worry", "Fatigue", "Sad"))

  # Note: gsub("[^A-Za-z0-9]+", "_", ...) treats "1" and "-" as separate runs
  # (the digit is alphanumeric so it doesn't merge with the following "_"
  # from the hyphen), so "(1-step)" becomes "_1_step_", not "_1step_".
  expect_named(df, c("Node", "Bridge_Strength", "Bridge_Expected_Influence_1_step"))
  expect_equal(df$Node, c("Worry", "Fatigue", "Sad"))
  expect_equal(df$Bridge_Strength, c("0.500", "1.200", "0.800"))
  expect_equal(df$Bridge_Expected_Influence_1_step, c("0.300", "\u22120.100", "0.550"))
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

# ── Methods paragraphs ─────────────────────────────────────────────────────────

test_that("build_apa_methods_paragraphs() prefers decision-log entries and combines both Stability/Accuracy bootstrap entries", {
  # A plain environment (not a list) is used for rv here because
  # log_decision() mutates rv$decision_log in place, exactly like the real
  # app's shiny::reactiveValues() - a plain list would silently discard the
  # log_decision() call's effect since lists are copied on write in R.
  rv <- new.env()
  rv$estimation_params <- list(n = 200, p = 15, method = "ebicglasso", gamma = 0.5)

  log_decision(rv, "Missing Data", "Handling method", "pairwise deletion",
               rationale = "Missingness was below 5% for all variables.")
  log_decision(rv, "Network Estimation", "Estimation method", "EBICglasso (gamma=0.5, correlation=spearman)",
               rationale = "Method chosen based on variable measurement level and missing-data strategy from Import.")
  log_decision(rv, "Centrality", "Centrality measure scaling",
               "Strength/Betweenness/Closeness: raw; Expected Influence (1-step & 2-step): both raw and z-standardised shown")
  log_decision(rv, "Community Detection", "Algorithm", "Walktrap")
  log_decision(rv, "Bridge Analysis", "Bridge centrality measure(s)",
               "Bridge Expected Influence (1-step) (3 communities, 15 nodes). Scaling \u2014 Bridge Strength/Betweenness/Closeness: raw; Bridge EI (1-step & 2-step): raw")
  # Two entries under the identical step/decision pair - the second marks the
  # first as superseded (see decision_log.R's idempotency rule), but
  # .apa_dlog_all() (used only for this exact step) deliberately reads both.
  log_decision(rv, "Stability/Accuracy", "Bootstrap type",
               "Non-parametric bootstrap (1,000 resamples) for edge-weight accuracy.")
  log_decision(rv, "Stability/Accuracy", "Bootstrap type",
               "Case-dropping bootstrap (1,000 resamples) for centrality stability.")
  log_decision(rv, "Network Comparison", "Comparison method",
               "Network Comparison Test (NCT), N permutations = 1000",
               rationale = "Formal permutation test of global strength, network structure, and (optionally) edge-level differences, rather than visual comparison alone.")

  paras <- build_apa_methods_paragraphs(rv)
  expect_length(paras, 4)

  expect_equal(paras[1], paste(
    "Psychological network analysis was employed to examine the structure of",
    "associations among 15 variables (N = 200).",
    "Missing data were handled using pairwise deletion. Missingness was below 5% for all variables.",
    "Networks were estimated using EBICglasso (\u03b3 = 0.5, correlation = spearman)."
  ))

  expect_equal(paras[2], paste(
    "Strength, betweenness and closeness are reported as raw scores, and expected influence as both raw and z-standardised scores.",
    "Community structure was determined using Walktrap.",
    "Bridge centrality (bridge expected influence [1-step]) was computed between the communities; bridge strength,",
    "betweenness and closeness are reported as raw scores, and bridge expected influence as raw scores."
  ))

  # The logged bootstrap choices become one sentence; the NCT choice keeps a single full stop.
  expect_equal(paras[3], paste0(
    "Edge-weight accuracy was assessed with a nonparametric bootstrap (B = 1,000) and the stability of the ",
    "centrality indices with a case-dropping subset bootstrap (B = 1,000; Epskamp et al., 2018). ",
    "Networks were compared between groups with the Network Comparison Test (van Borkulo et al., 2023), a permutation ",
    "test (1,000 permutations) of differences in network structure and global strength."
  ))

  # Paragraph 4 (package/version citation) is intentionally NOT matched
  # exactly - packageVersion("qgraph")/packageVersion("bootnet") legitimately
  # differ across machines (and read as "?" wherever those packages aren't
  # installed at all, e.g. this project's sandbox R build). Structure and
  # wording are still verified via pattern match.
  expect_match(paras[4], sprintf("^All analyses were conducted in R version [0-9.]+ \\(R Core Team, %s\\) using the qgraph", R.version$year))
  expect_match(paras[4], "through Cleome version [0-9.]+ \\(Bhatnagar, 2026\\), a point-and-click interface to these packages\\.$")
})

test_that("build_apa_methods_paragraphs() falls back to methods_estimation_sentence() with no decision log", {
  rv <- new.env()
  rv$estimation_params <- list(n = 50, p = 8, method = "ebicglasso", gamma = 0.5)
  paras <- build_apa_methods_paragraphs(rv)
  # No Missing Data / Centrality / Community / Bridge / Bootstrap / NCT
  # decision-log entries exist, so only paragraph 1 (opening + estimation
  # fallback sentence) and paragraph 4 (package citation) should be present.
  expect_length(paras, 2)
  expect_match(paras[1], "^Psychological network analysis was employed to examine the structure of associations among 8 variables \\(N = 50\\)\\.")
  expect_match(paras[1], "Extended Bayesian Information Criterion graphical LASSO")
})

# ── Small formatting helper ────────────────────────────────────────────────────

test_that(".apa_desc_to_title() converts an underscore slug to a Title Case string", {
  expect_equal(.apa_desc_to_title("Estimated_Network"), "Estimated Network")
  expect_equal(.apa_desc_to_title(NULL), "Figure")
})
