# Unit tests for the pure/deterministic helpers in R/modules/mod_moderation.R
# (Moderated Networks tab). The actual mgm::mgm(moderators=...)/mgm::condition()
# calls in moderationServer()'s run_mod observer need the mgm package and real
# data and are not tested here — same reasoning as other optional/heavy
# package calls elsewhere in this suite. What IS tested is the pure logic:
# choosing which values to condition on, and ranking edges by how much they
# change across those conditioned networks.

test_that("moderator_condition_grid() returns -1/0/+1 SD (in mgm's rescaled space) for a continuous moderator", {
  grid <- moderator_condition_grid(is_continuous = TRUE)
  expect_equal(grid$label, c("-1 SD", "Mean", "+1 SD"))
  expect_equal(grid$value, c(-1, 0, 1))
})

test_that("moderator_condition_grid() returns each observed level for a categorical/binary moderator", {
  grid <- moderator_condition_grid(is_continuous = FALSE, levels = c(0, 1))
  expect_equal(grid$label, c("Level = 0", "Level = 1"))
  expect_equal(grid$value, c(0, 1))

  # Order-independence and de-duplication of the raw observed values.
  grid2 <- moderator_condition_grid(is_continuous = FALSE, levels = c(2, 1, 3, 1, 2))
  expect_equal(grid2$value, c(1, 2, 3))
})

test_that("moderator_condition_grid() returns NULL for a non-continuous moderator with no levels", {
  expect_null(moderator_condition_grid(is_continuous = FALSE, levels = NULL))
})

test_that("build_moderation_edge_table() ranks edges by max-min range across conditions and sorts descending", {
  nodes <- c("A", "B", "C")
  # A-B changes a lot (0.1 -> 0.6), A-C barely changes, B-C is constant.
  m_low <- matrix(c(0, 0.1, 0.2,
                     0.1, 0, 0.05,
                     0.2, 0.05, 0), nrow = 3, dimnames = list(nodes, nodes))
  m_high <- matrix(c(0, 0.6, 0.25,
                      0.6, 0, 0.05,
                      0.25, 0.05, 0), nrow = 3, dimnames = list(nodes, nodes))

  df <- build_moderation_edge_table(list("Low" = m_low, "High" = m_high), nodes)

  expect_equal(nrow(df), 3)  # 3 unique node pairs for 3 nodes
  # A-B has the largest range (0.6 - 0.1 = 0.5) and should be the top row.
  expect_equal(df$Node_1[1], "A")
  expect_equal(df$Node_2[1], "B")
  expect_equal(df$Range[1], 0.5)
  # Sorted descending by Range.
  expect_true(all(diff(df$Range) <= 0))
  # B-C is identical across both matrices -> range 0.
  bc_row <- df[df$Node_1 == "B" & df$Node_2 == "C", ]
  expect_equal(bc_row$Range, 0)
})

test_that("build_moderation_edge_table() returns NULL with fewer than 2 conditioning matrices", {
  nodes <- c("A", "B")
  m <- matrix(c(0, 0.3, 0.3, 0), nrow = 2, dimnames = list(nodes, nodes))
  expect_null(build_moderation_edge_table(list("Only" = m), nodes))
  expect_null(build_moderation_edge_table(list(), nodes))
})
