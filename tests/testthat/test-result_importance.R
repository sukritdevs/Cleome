test_that("result_importance_for() returns the correct tier for known keys", {
  expect_equal(result_importance_for("network")$tier, 1)
  expect_equal(result_importance_for("bridge")$tier, 2)
  expect_equal(result_importance_for("dag")$tier, 3)
})

test_that("dag/dag_bic/dag_direction main_text_stat return NULL when required rv$ fields are missing", {
  expect_null(result_importance_for("dag")$main_text_stat(list()))
  expect_null(result_importance_for("dag_bic")$main_text_stat(list()))
  expect_null(result_importance_for("dag_direction")$main_text_stat(list()))
})

test_that("dag_bic/dag_direction main_text_stat return NULL when the DAG isn't bootstrap-averaged", {
  rv <- list(dag_adjacency = matrix(0, 2, 2), dag_hc_bootstrap = FALSE)
  expect_null(result_importance_for("dag_bic")$main_text_stat(rv))
  expect_null(result_importance_for("dag_direction")$main_text_stat(rv))
})

test_that("dag main_text_stat names root/terminal nodes and reports arc counts", {
  nodes <- c("a", "b", "c")
  adj <- matrix(0, 3, 3, dimnames = list(nodes, nodes))
  adj["a", "b"] <- 1; adj["b", "c"] <- 1
  rv <- list(dag_adjacency = adj, dag_node_names = setNames(nodes, nodes),
             dag_method = "hc", dag_hc_bootstrap = FALSE)
  txt <- result_importance_for("dag")$main_text_stat(rv)
  expect_match(txt, "2 directed arc")
  expect_match(txt, "root/upstream")
  expect_match(txt, "terminal/outcome")
})

test_that("dag main_text_stat correctly pluralizes a single undirected PC edge (regression: 'edge' direction)", {
  nodes <- c("a", "b")
  adj <- matrix(0, 2, 2, dimnames = list(nodes, nodes))
  adj["a", "b"] <- 1; adj["b", "a"] <- 1  # one undirected/ambiguous pair
  rv <- list(dag_adjacency = adj, dag_node_names = setNames(nodes, nodes),
             dag_method = "pc", dag_hc_bootstrap = FALSE)
  txt <- result_importance_for("dag")$main_text_stat(rv)
  expect_match(txt, "1 edge's direction", fixed = TRUE)
  expect_false(grepl("edge' direction", txt, fixed = TRUE))
})

test_that("dag_bic/dag_direction main_text_stat report arc-importance range and B when bootstrap-averaged", {
  nodes <- c("a", "b", "c")
  adj <- matrix(0, 3, 3, dimnames = list(nodes, nodes))
  adj["a", "b"] <- 1; adj["b", "c"] <- 1
  labels <- setNames(nodes, nodes)
  arc_str <- data.frame(from = c("a", "b"), to = c("b", "c"), strength = c(0.5, 1.5))
  boot    <- data.frame(from = c("a", "b"), to = c("b", "c"), strength = c(0.9, 0.95),
                         direction = c(0.6, 0.99))
  rv <- list(dag_adjacency = adj, dag_node_names = labels, dag_method = "hc",
             dag_hc_bootstrap = TRUE, dag_arc_strength = arc_str, dag_boot_strength = boot,
             dag_n_boot = 1000)
  bic_txt <- result_importance_for("dag_bic")$main_text_stat(rv)
  expect_match(bic_txt, "B = 1000 resamples", fixed = TRUE)
  expect_match(bic_txt, "b → c", fixed = TRUE)  # the higher-BIC arc named as most important

  dir_txt <- result_importance_for("dag_direction")$main_text_stat(rv)
  expect_match(dir_txt, "99.0%", fixed = TRUE)
})

test_that("result_importance_for() defaults unclassified keys to tier 3 with a caveat", {
  res <- result_importance_for("some_future_key_not_yet_classified")
  expect_equal(res$tier, 3)
  expect_null(res$main_text_stat)
  expect_true(nzchar(res$no_precedent_note))
})

test_that("every FIGURE_KEYS/TABLE_KEYS entry has a RESULT_IMPORTANCE classification", {
  # Regression test for the exact cross-check that was previously only done
  # manually (via a one-off script) after adding the dag_bic/dag_direction
  # keys - a future key added to FIGURE_KEYS/TABLE_KEYS without a matching
  # RESULT_IMPORTANCE entry would silently fall through to the generic Tier-3
  # default in result_importance_for() instead of being caught here.
  all_keys <- union(FIGURE_KEYS, TABLE_KEYS)
  missing <- setdiff(all_keys, names(RESULT_IMPORTANCE))
  expect_equal(missing, character(0))
})

test_that("every RESULT_IMPORTANCE entry corresponds to a real figure/table key", {
  extra <- setdiff(names(RESULT_IMPORTANCE), union(FIGURE_KEYS, TABLE_KEYS))
  expect_equal(extra, character(0))
})

test_that("every RESULT_IMPORTANCE entry has a valid tier and required fields", {
  for (nm in names(RESULT_IMPORTANCE)) {
    entry <- RESULT_IMPORTANCE[[nm]]
    expect_true(entry$tier %in% c(1, 2, 3), info = nm)
    if (entry$tier == 3) {
      expect_true(!is.null(entry$no_precedent_note) && nzchar(entry$no_precedent_note), info = nm)
    } else {
      expect_true(!is.null(entry$note) && nzchar(entry$note), info = nm)
    }
    if (!is.null(entry$main_text_stat)) {
      expect_true(is.function(entry$main_text_stat), info = nm)
    }
  }
})

# ── Configurable importance tiers (FUTURE_PLANS.md item) ──────────────────

test_that("RESULT_IMPORTANCE is a plain alias for RESULT_IMPORTANCE_BURGER2023 (backward compatibility)", {
  expect_identical(RESULT_IMPORTANCE, RESULT_IMPORTANCE_BURGER2023)
})

test_that("result_importance_for() with no overrides behaves exactly as before", {
  expect_equal(result_importance_for("bridge")$tier, 2)
  expect_equal(result_importance_for("bridge", NULL)$tier, 2)
  expect_equal(result_importance_for("bridge", list())$tier, 2)
})

test_that("result_importance_for() applies a bare-number tier override and keeps the default note", {
  res <- result_importance_for("bridge", list(bridge = 1))
  expect_equal(res$tier, 1)
  # Only `tier` was overridden - `note` should still come from the default.
  expect_equal(res$note, RESULT_IMPORTANCE_BURGER2023$bridge$note)
})

test_that("result_importance_for() applies a partial-list override via modifyList semantics", {
  res <- result_importance_for("dag", list(dag = list(tier = 1, note = "Custom reason for this study.")))
  expect_equal(res$tier, 1)
  expect_equal(res$note, "Custom reason for this study.")
})

test_that("result_importance_for() overrides only affect the key they name", {
  overrides <- list(bridge = 1)
  expect_equal(result_importance_for("bridge", overrides)$tier, 1)
  # "communities" defaults to tier 2 and is NOT in `overrides` - must stay 2.
  expect_equal(result_importance_for("communities", overrides)$tier, 2)
  expect_equal(result_importance_for("dag", overrides)$tier, 3)
})
