# Coverage gap closed: pipeline_choices() and pipeline_prereq_ok()
# (R/mod_pipeline.R) had zero direct test coverage. pipeline_prereq_ok()
# gates which steps the "Run standard analysis" one-click pipeline is allowed
# to run — a wrong gate here means the pipeline either silently skips a step
# it could have run, or attempts a step (e.g. centrality with no network yet)
# whose gate should have blocked it.

test_that("pipeline_choices() returns the 7 standard-analysis steps with stable, documented value codes", {
  ch <- pipeline_choices()
  expect_equal(unname(ch), c("estimate", "centrality", "communities", "bridge",
                             "predictability", "accuracy", "stability"))
})

test_that("pipeline_prereq_ok() 'none' is always satisfied, even with a totally empty rv", {
  expect_true(pipeline_prereq_ok(list(), "none"))
})

test_that("pipeline_prereq_ok() 'data' requires rv$data to be non-NULL", {
  expect_false(pipeline_prereq_ok(list(data = NULL), "data"))
  expect_true(pipeline_prereq_ok(list(data = data.frame(x = 1)), "data"))
})

test_that("pipeline_prereq_ok() 'network' requires rv$network_object to be non-NULL", {
  expect_false(pipeline_prereq_ok(list(network_object = NULL), "network"))
  expect_true(pipeline_prereq_ok(list(network_object = list()), "network"))
})

test_that("pipeline_prereq_ok() 'communities' requires BOTH a network and community membership", {
  expect_false(pipeline_prereq_ok(list(network_object = list(), community_membership = NULL), "communities"))
  expect_false(pipeline_prereq_ok(list(network_object = NULL, community_membership = c(1, 2)), "communities"))
  expect_true(pipeline_prereq_ok(list(network_object = list(), community_membership = c(1, 2)), "communities"))
})

test_that("pipeline_prereq_ok() defaults to TRUE for an unrecognised 'needs' value rather than blocking forever", {
  expect_true(pipeline_prereq_ok(list(), "something_unrecognised"))
})
