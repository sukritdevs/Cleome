# The reported bug: "when I save a network diagram my edits don't carry forward
# — I get the default network". These tests pin the guarantee that every
# consumer (preview, downloads, report figure bundle) draws from the SAME spec
# and the SAME cached node positions.

make_rv_network <- function(settings = NULL, manual = NULL) {
  set.seed(2)
  p <- 7
  m <- matrix(0, p, p)
  for (k in 1:12) { i <- sample(p, 1); j <- sample(p, 1); if (i != j) m[i, j] <- m[j, i] <- runif(1, -.5, .6) }
  nm <- paste0("V", seq_len(p)); dimnames(m) <- list(nm, nm)
  shiny::reactiveValues(
    weight_matrix = m, node_names = stats::setNames(paste("Item", seq_len(p)), nm),
    viz_display_settings = settings, viz_layout = NULL, viz_manual_positions = manual,
    estimation_params = list(method = "ebicglasso"), export_dpi = 600L,
    community_membership = NULL, var_manifest = NULL, group_defs = list()
  )
}

test_that("the report network figure uses the user's spec, not defaults", {
  rv <- make_rv_network(net_spec(list(node_shape = "square", node_size = 44, layout_algo = "circle",
                                      fig_width = 6, fig_height = 5, node_color = "#112233")))
  shiny::isolate({
    specs <- build_report_figure_specs(rv)
    expect_equal(specs[[1]]$key, "network")
    expect_equal(c(specs[[1]]$width, specs[[1]]$height), c(6, 5))
    pr <- network_figure_prep(rv)
    expect_true(all(pr$nodes$shape == "square"))
    expect_true(all(pr$nodes$size == 44))
    expect_true(all(pr$nodes$fill == "#112233"))
  })
})

test_that("preview and report share one cached layout (no re-roll between them)", {
  rv <- make_rv_network(net_spec(list(layout_algo = "spring")))
  shiny::isolate({
    a <- network_figure_prep(rv)
    b <- network_figure_prep(rv)
    expect_equal(a$nodes$x, b$nodes$x)
    expect_equal(a$nodes$y, b$nodes$y)
    expect_true(is.matrix(rv$viz_layout$positions))
  })
})

test_that("hand-dragged positions reach the report figure", {
  man <- cbind(seq(-1, 1, length.out = 7), rep(c(0.5, -0.5), length.out = 7))
  rv <- make_rv_network(net_spec(list(layout_algo = "manual")), manual = man)
  shiny::isolate({
    pr <- network_figure_prep(rv)
    expect_equal(unname(as.matrix(pr$nodes[, c("x", "y")])), man, ignore_attr = TRUE)
  })
})

test_that("styling-only changes never move nodes", {
  rv <- make_rv_network()
  shiny::isolate({
    a <- network_figure_prep(rv, net_spec(list(layout_algo = "spring", node_size = 20)))
    b <- network_figure_prep(rv, net_spec(list(layout_algo = "spring", node_size = 70, edge_threshold = 0.2,
                                               node_color = "#ff0000", label_size = 30)))
    expect_equal(a$nodes$x, b$nodes$x)
  })
})

test_that("DAG figures: all three variants share positions and honour the spec", {
  nm <- paste0("S", 1:6)
  adj <- matrix(0, 6, 6, dimnames = list(nm, nm))
  adj["S1", "S2"] <- adj["S1", "S3"] <- adj["S2", "S4"] <- adj["S3", "S4"] <- adj["S4", "S5"] <- 1
  adj["S5", "S6"] <- adj["S6", "S5"] <- 1
  arc <- data.frame(from = c("S1", "S1", "S2", "S3", "S4"), to = c("S2", "S3", "S4", "S4", "S5"),
                    strength = c(-30, -12, -22, -5, -18))
  boot <- data.frame(from = arc$from, to = arc$to, strength = 1, direction = c(.9, .8, .95, .6, .99))
  rv <- shiny::reactiveValues(
    dag_adjacency = adj, dag_node_names = stats::setNames(paste("Item", 1:6), nm),
    dag_hc_bootstrap = TRUE, dag_arc_strength = arc, dag_boot_strength = boot,
    dag_layout_store = NULL, dag_manual_positions = NULL, var_manifest = NULL, group_defs = list(),
    dag_display_settings = net_spec(list(node_color_by = "role", edge_max_width = 40, arrow_type = "open"), "dag")
  )
  shiny::isolate({
    none <- dag_figure_prep(rv, "none"); bic <- dag_figure_prep(rv, "bic"); dir <- dag_figure_prep(rv, "direction")
    expect_equal(none$nodes$x, bic$nodes$x)
    expect_equal(bic$nodes$y, dir$nodes$y)
    expect_equal(max(bic$edges$width), 40)           # no 15-px cap
    expect_true("Root (source)" %in% bic$legend$label)
    expect_equal(bic$spec$arrow_type, "open")
    # roots above their children in the hierarchical default
    expect_gt(bic$nodes$y[1], bic$nodes$y[4])
    # the report builds the same two bootstrap figures from the same spec
    keys <- vapply(build_report_figure_specs(shiny::reactiveValues(
      weight_matrix = NULL, dag_adjacency = adj, dag_node_names = rv$dag_node_names, dag_hc_bootstrap = TRUE,
      dag_arc_strength = arc, dag_boot_strength = boot, dag_layout_store = NULL, dag_manual_positions = NULL,
      var_manifest = NULL, group_defs = list(), dag_display_settings = rv$dag_display_settings)), `[[`, "", "key")
    expect_equal(keys, c("dag_bic", "dag_direction"))
  })
})

test_that("legacy DAG settings saved by the old controls still restore", {
  old <- list(vertex_size_scale = 1.5, vertex_label_cex = 0.9, edge_curved = 0.25, edge_arrow_size = 0.9,
              edge_width_range = c(2, 11), node_fill = "#ffffff", border_color = "#000000",
              highlight_nodes = "Item 2", highlight_width = 6)
  s <- net_spec(old, "dag")
  expect_equal(s$node_size, 57)
  expect_equal(s$edge_curve, 0.25)
  expect_equal(c(s$edge_min_width, s$edge_max_width), c(2, 11))
  expect_equal(s$highlight_nodes, "Item 2")
})
