# Unit tests for build_dag_node_structure() in R/modules/mod_dag.R — the
# per-node root / terminal / mediator + in/out-degree summary shown under the
# DAG figures. adj[i, j] == 1 means arc i -> j; adj[i,j] == adj[j,i] == 1 is
# an unoriented (ambiguous) edge.

mk_adj <- function(nodes) matrix(0, length(nodes), length(nodes),
                                 dimnames = list(nodes, nodes))

test_that("a simple chain A -> B -> C classifies root / mediator / terminal", {
  adj <- mk_adj(c("A", "B", "C"))
  adj["A", "B"] <- 1
  adj["B", "C"] <- 1

  res <- build_dag_node_structure(adj)
  tab <- res$table
  rownames(tab) <- tab$Node

  expect_equal(tab["A", "In-degree"], 0)
  expect_equal(tab["A", "Out-degree"], 1)
  expect_match(tab["A", "Role"], "^Root")
  expect_equal(tab["B", "In-degree"], 1)
  expect_equal(tab["B", "Out-degree"], 1)
  expect_equal(tab["B", "Role"], "Mediator")
  expect_equal(tab["C", "In-degree"], 1)
  expect_equal(tab["C", "Out-degree"], 0)
  expect_match(tab["C", "Role"], "^Terminal")

  expect_equal(res$summary$n_root, 1)
  expect_equal(res$summary$n_terminal, 1)
  expect_equal(res$summary$n_mediator, 1)
  expect_equal(res$summary$root_nodes, "A")
  expect_equal(res$summary$terminal_nodes, "C")
})

test_that("roots are listed first and rows sort by descending out-degree", {
  adj <- mk_adj(c("hub", "leaf1", "leaf2", "src2"))
  adj["hub", "leaf1"] <- 1
  adj["hub", "leaf2"] <- 1
  adj["src2", "leaf1"] <- 1

  res <- build_dag_node_structure(adj)
  # hub (out 2) before src2 (out 1); both roots; leaves last
  expect_equal(res$table$Node[1], "hub")
  expect_equal(res$table$Node[2], "src2")
  expect_setequal(res$summary$root_nodes, c("hub", "src2"))
  expect_setequal(res$summary$terminal_nodes, c("leaf1", "leaf2"))
})

test_that("an unoriented incident edge makes a root/terminal call provisional and is counted separately", {
  adj <- mk_adj(c("A", "B", "C"))
  adj["A", "C"] <- 1              # A -> C (directed)
  adj["A", "B"] <- 1; adj["B", "A"] <- 1   # A -- B (unoriented)

  res <- build_dag_node_structure(adj)
  tab <- res$table; rownames(tab) <- tab$Node

  expect_equal(tab["A", "Out-degree"], 1)
  expect_equal(tab["A", "In-degree"], 0)
  expect_equal(tab["A", "Unoriented edges"], 1)
  expect_match(tab["A", "Role"], "provisional")
  expect_equal(tab["B", "Role"], "Unoriented only")
})

test_that("isolated nodes are reported as Isolated", {
  adj <- mk_adj(c("A", "B", "C"))
  adj["A", "B"] <- 1
  res <- build_dag_node_structure(adj)
  tab <- res$table; rownames(tab) <- tab$Node
  expect_equal(tab["C", "Role"], "Isolated")
  expect_equal(res$summary$n_isolated, 1)
})

test_that("weighted BIC / direction columns appear only with the matching input and sum inbound vs outbound", {
  adj <- mk_adj(c("A", "B", "C"))
  adj["A", "B"] <- 1
  adj["B", "C"] <- 1

  # no strength inputs -> no weighted columns
  bare <- build_dag_node_structure(adj)
  expect_false("In-strength (BIC)" %in% names(bare$table))
  expect_false("In (Σ dir. prob.)" %in% names(bare$table))

  arc_str <- data.frame(from = c("A", "B"), to = c("B", "C"),
                        strength = c(-12, -4), stringsAsFactors = FALSE)
  boot_str <- data.frame(from = c("A", "B"), to = c("B", "C"),
                         strength = c(1, 1), direction = c(0.9, 0.7),
                         stringsAsFactors = FALSE)

  res <- build_dag_node_structure(adj, arc_str = arc_str, boot_strength = boot_str)
  tab <- res$table; rownames(tab) <- tab$Node

  expect_equal(tab["A", "Out-strength (BIC)"], 12)   # |−12|
  expect_equal(tab["A", "In-strength (BIC)"], 0)
  expect_equal(tab["B", "In-strength (BIC)"], 12)
  expect_equal(tab["B", "Out-strength (BIC)"], 4)
  expect_equal(tab["C", "In-strength (BIC)"], 4)

  expect_equal(tab["B", "In (Σ dir. prob.)"], 0.9)
  expect_equal(tab["B", "Out (Σ dir. prob.)"], 0.7)
  expect_true(res$summary$has_weighted_bic)
  expect_true(res$summary$has_weighted_dirp)
})

test_that("Step 3 undirected degree is joined by label, NA for non-shared nodes", {
  adj <- mk_adj(c("A", "B", "C"))
  adj["A", "B"] <- 1
  adj["B", "C"] <- 1

  ud <- c(A = 3, B = 5, Z = 9)   # C missing on purpose
  res <- build_dag_node_structure(adj, undirected_degree = ud)
  tab <- res$table; rownames(tab) <- tab$Node

  expect_equal(tab["A", "Step 3 network degree"], 3)
  expect_equal(tab["B", "Step 3 network degree"], 5)
  expect_true(is.na(tab["C", "Step 3 network degree"]))
})

test_that("returns NULL for an empty or missing adjacency", {
  expect_null(build_dag_node_structure(NULL))
  expect_null(build_dag_node_structure(matrix(numeric(0), 0, 0)))
})
