# Unit tests for compare_dag_undirected_edges() in R/modules/mod_dag.R —
# the pure helper behind the DAG tab's "Comparison to Undirected Network"
# card (FUTURE_PLANS.md: "DAG <-> undirected network integration").
#
# Deliberately exercises node-order mismatches and an unmatched extra node,
# since the DAG and undirected-network pipelines are independent (see
# mod_dag.R's header comment) and can legitimately be fit on different
# variable subsets in a different order.

test_that("compare_dag_undirected_edges() correctly classifies concordant/DAG-only/undirected-only/neither edges", {
  # DAG on A,B,C,D: A->B, C->D directed; B<->C ambiguous (both directions).
  dag_nodes <- c("A", "B", "C", "D")
  dag_adj <- matrix(0, 4, 4, dimnames = list(dag_nodes, dag_nodes))
  dag_adj["A", "B"] <- 1
  dag_adj["C", "D"] <- 1
  dag_adj["B", "C"] <- 1; dag_adj["C", "B"] <- 1

  # Undirected network, DIFFERENT node order, plus an extra node "E" that
  # isn't in the DAG at all (must be excluded from the comparison entirely).
  undirected_nodes <- c("D", "C", "B", "A", "E")
  wm <- matrix(0, 5, 5, dimnames = list(undirected_nodes, undirected_nodes))
  wm["A", "B"] <- 0.4; wm["B", "A"] <- 0.4   # matches DAG's A->B -> concordant
  wm["A", "D"] <- 0.05; wm["D", "A"] <- 0.05 # DAG has no A-D edge -> undirected only
  wm["B", "C"] <- 0.3; wm["C", "B"] <- 0.3   # matches DAG's ambiguous B-C -> concordant
  # A-C and B-D: zero in both -> "Neither"; C-D: DAG has it, undirected doesn't -> "DAG only"

  res <- compare_dag_undirected_edges(dag_adj, dag_nodes, wm, undirected_nodes, weight_threshold = 0)

  expect_equal(nrow(res$table), 6)  # choose(4, 2) pairs among the 4 shared nodes
  expect_false("E" %in% c(res$table$Node1, res$table$Node2))

  row_ab <- res$table[res$table$Node1 == "A" & res$table$Node2 == "B", ]
  expect_equal(row_ab$Agreement, "Concordant (edge in both)")
  expect_equal(row_ab$DAG_Direction, "A → B")

  row_cd <- res$table[res$table$Node1 == "C" & res$table$Node2 == "D", ]
  expect_equal(row_cd$Agreement, "DAG only")
  expect_equal(row_cd$DAG_Direction, "C → D")

  row_bc <- res$table[res$table$Node1 == "B" & res$table$Node2 == "C", ]
  expect_equal(row_bc$Agreement, "Concordant (edge in both)")
  expect_equal(row_bc$DAG_Direction, "Undirected (ambiguous)")

  row_ad <- res$table[res$table$Node1 == "A" & res$table$Node2 == "D", ]
  expect_equal(row_ad$Agreement, "Undirected network only")

  expect_equal(res$summary$n_shared_nodes, 4)
  expect_equal(res$summary$n_concordant, 2)
  expect_equal(res$summary$n_dag_only, 1)
  expect_equal(res$summary$n_undirected_only, 1)
  expect_equal(res$summary$n_neither, 2)
  expect_equal(res$summary$concordance_index, 2 / 4)  # 2 concordant / (2+1+1 edges in either)
})

test_that("compare_dag_undirected_edges() respects weight_threshold", {
  dag_nodes <- c("A", "B")
  dag_adj <- matrix(0, 2, 2, dimnames = list(dag_nodes, dag_nodes))  # no DAG edge A-B
  wm <- matrix(0, 2, 2, dimnames = list(dag_nodes, dag_nodes))
  wm["A", "B"] <- 0.05; wm["B", "A"] <- 0.05

  res_default <- compare_dag_undirected_edges(dag_adj, dag_nodes, wm, dag_nodes, weight_threshold = 0)
  expect_equal(res_default$table$Agreement[1], "Undirected network only")

  res_strict <- compare_dag_undirected_edges(dag_adj, dag_nodes, wm, dag_nodes, weight_threshold = 0.1)
  expect_equal(res_strict$table$Agreement[1], "Neither")
})

test_that("compare_dag_undirected_edges() returns NULL when fewer than 2 nodes are shared", {
  dag_nodes <- c("A", "B", "C")
  dag_adj <- matrix(0, 3, 3, dimnames = list(dag_nodes, dag_nodes))
  wm <- matrix(1, 1, 1, dimnames = list("A", "A"))

  expect_null(compare_dag_undirected_edges(dag_adj, dag_nodes, wm, "A"))
})

test_that("compare_dag_undirected_edges() returns NULL when either matrix is missing", {
  dag_nodes <- c("A", "B")
  dag_adj <- matrix(0, 2, 2, dimnames = list(dag_nodes, dag_nodes))
  wm <- matrix(0, 2, 2, dimnames = list(dag_nodes, dag_nodes))

  expect_null(compare_dag_undirected_edges(NULL, dag_nodes, wm, dag_nodes))
  expect_null(compare_dag_undirected_edges(dag_adj, dag_nodes, NULL, dag_nodes))
})

test_that("compare_dag_undirected_edges() falls back to colnames() when node-name vectors are NULL", {
  dag_nodes <- c("A", "B", "C")
  dag_adj <- matrix(0, 3, 3, dimnames = list(dag_nodes, dag_nodes))
  dag_adj["A", "B"] <- 1
  wm <- matrix(0, 3, 3, dimnames = list(dag_nodes, dag_nodes))
  wm["A", "B"] <- 0.5; wm["B", "A"] <- 0.5

  res <- compare_dag_undirected_edges(dag_adj, NULL, wm, NULL)
  expect_equal(res$summary$n_shared_nodes, 3)
  row_ab <- res$table[res$table$Node1 == "A" & res$table$Node2 == "B", ]
  expect_equal(row_ab$Agreement, "Concordant (edge in both)")
})

test_that("compare_dag_undirected_edges() the concordance index is NA when no edges exist in either structure", {
  nodes <- c("A", "B", "C")
  dag_adj <- matrix(0, 3, 3, dimnames = list(nodes, nodes))
  wm <- matrix(0, 3, 3, dimnames = list(nodes, nodes))

  res <- compare_dag_undirected_edges(dag_adj, nodes, wm, nodes)
  expect_true(is.na(res$summary$concordance_index))
  expect_equal(res$summary$n_neither, 3)  # all 3 pairs among A,B,C
})
