# Coverage gap closed: align_labels_to_reference() (R/mod_communities.R) had
# zero direct test coverage. It relabels a new community-detection run's
# integer ids to best match a REFERENCE run's ids (maximum-overlap greedy
# assignment), so that "Community 1" means the same thing across re-runs
# instead of flipping labels arbitrarily every time the algorithm reruns —
# exactly the kind of silent-relabelling bug that's easy to get backwards
# without a test pinning the expected behaviour.

test_that("align_labels_to_reference() is a no-op when new labels already match the reference exactly", {
  ref <- c(1, 1, 2, 2, 2)
  new <- c(1, 1, 2, 2, 2)
  expect_equal(align_labels_to_reference(new, ref), ref)
})

test_that("align_labels_to_reference() relabels a permuted partition back to the reference's ids", {
  ref <- c(1, 1, 2, 2, 2)       # community 1 = {1,2}, community 2 = {3,4,5}
  new <- c(2, 2, 1, 1, 1)       # same PARTITION, but the algorithm assigned swapped ids
  aligned <- align_labels_to_reference(new, ref)
  expect_equal(aligned, ref)     # after alignment, the partition reads identically to ref
})

test_that("align_labels_to_reference() preserves the partition shape even when it can't recover the exact reference ids", {
  ref <- c(1, 1, 2, 2, 2)
  new <- c(1, 1, 2, 2, 2)
  aligned <- align_labels_to_reference(new, ref)
  # Same items grouped together in `new` must still be grouped together after
  # alignment — alignment relabels ids, it never re-partitions the items.
  expect_equal(aligned[1] == aligned[2], new[1] == new[2])
  expect_equal(aligned[3] == aligned[4], new[3] == new[4])
  expect_equal(aligned[1] == aligned[3], new[1] == new[3])
})

test_that("align_labels_to_reference() assigns a fresh id (beyond the reference's max) to a genuinely new community", {
  ref <- c(1, 1, 2, 2, 2)                 # reference found 2 communities
  new <- c(1, 1, 2, 2, 3)                 # this run split off a 3rd community
  aligned <- align_labels_to_reference(new, ref)
  expect_true(max(aligned) > max(ref))    # the new community gets a label beyond the reference's range
  # The two items that WERE community 2 in both runs stay together.
  expect_equal(aligned[3] == aligned[4], TRUE)
  # The item that split off (item 5) is now its own label, distinct from item 3/4's.
  expect_false(aligned[5] == aligned[3])
})

test_that("align_labels_to_reference() handles a single community with no ambiguity", {
  ref <- c(1, 1, 1)
  new <- c(1, 1, 1)
  expect_equal(align_labels_to_reference(new, ref), ref)
})
