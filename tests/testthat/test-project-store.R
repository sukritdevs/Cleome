# Unit tests for R/helpers/project_store.R — the named multi-slot project
# save/load/delete system (FUTURE_PLANS.md: "Session/project management").
#
# Distinct from the app's existing single-slot autosave (app.R, tempdir()-
# based, session-scoped) — these tests exercise the NAMED, persistent,
# user-controlled save slots layered on top of it. Every file-touching
# function under test takes an explicit `dir` argument, so these tests
# point at a fresh tempdir() rather than the real cross-session
# project_store_dir() — never touching the actual user's saved projects.

test_that("slugify_project_name() produces safe, readable slugs and a sane fallback", {
  expect_equal(slugify_project_name("My First Analysis!!"), "my-first-analysis")
  expect_equal(slugify_project_name("  Depression Study 2024  "), "depression-study-2024")
  expect_equal(slugify_project_name(""), "project")
  expect_equal(slugify_project_name("!!!"), "project")
  expect_equal(slugify_project_name(NULL), "project")
})

test_that("unique_project_slug() avoids collisions by appending -2, -3, ...", {
  expect_equal(unique_project_slug("foo", c("bar", "baz")), "foo")
  expect_equal(unique_project_slug("foo", c("foo")), "foo-2")
  expect_equal(unique_project_slug("foo", c("foo", "foo-2")), "foo-3")
})

test_that("upsert_project_manifest() adds new rows and overwrites existing ones by slug", {
  empty <- data.frame(Name = character(0), Slug = character(0),
                       SavedAt = as.POSIXct(character(0)), SizeBytes = numeric(0),
                       stringsAsFactors = FALSE)
  t1 <- as.POSIXct("2026-01-01 10:00:00")
  t2 <- as.POSIXct("2026-01-02 10:00:00")

  m1 <- upsert_project_manifest(empty, "proj-a", "Project A", t1, 1000)
  expect_equal(nrow(m1), 1)

  m2 <- upsert_project_manifest(m1, "proj-b", "Project B", t2, 2000)
  expect_equal(nrow(m2), 2)
  expect_equal(m2$Slug[1], "proj-b")  # most-recently-saved first

  t3 <- as.POSIXct("2026-01-03 10:00:00")
  m3 <- upsert_project_manifest(m2, "proj-a", "Project A", t3, 1500)
  expect_equal(nrow(m3), 2)  # overwrite, not append
  expect_equal(m3$SizeBytes[m3$Slug == "proj-a"], 1500)
})

test_that("remove_project_from_manifest() removes only the targeted slug", {
  m <- data.frame(
    Name = c("A", "B"), Slug = c("a", "b"),
    SavedAt = as.POSIXct(c("2026-01-01", "2026-01-02")),
    SizeBytes = c(100, 200), stringsAsFactors = FALSE
  )
  m2 <- remove_project_from_manifest(m, "b")
  expect_equal(nrow(m2), 1)
  expect_equal(m2$Slug, "a")
})

test_that("save/list/load/delete round-trip correctly through real file I/O", {
  test_dir <- file.path(tempdir(), paste0("cleome_proj_test_", as.integer(Sys.time()), "_", sample(1e6, 1)))
  dir.create(test_dir)
  on.exit(unlink(test_dir, recursive = TRUE))

  snap_a <- list(data = data.frame(x = 1:3), network_method = "ebicglasso")
  res_a <- save_project_snapshot(snap_a, "Depression Study", dir = test_dir)
  expect_true(file.exists(res_a$path))
  expect_equal(res_a$slug, "depression-study")

  snap_b <- list(data = data.frame(x = 4:6), network_method = "ising")
  res_b <- save_project_snapshot(snap_b, "Anxiety Study", dir = test_dir)

  lst <- list_saved_projects(test_dir)
  expect_equal(nrow(lst), 2)
  expect_setequal(lst$Name, c("Depression Study", "Anxiety Study"))

  loaded_a <- load_project_snapshot(res_a$slug, test_dir)
  expect_equal(loaded_a$network_method, "ebicglasso")
  expect_equal(loaded_a$data, snap_a$data)

  # Re-saving under the SAME name overwrites in place (same slug, no duplicate row)
  snap_a2 <- list(data = data.frame(x = 100:102), network_method = "pcor")
  res_a2 <- save_project_snapshot(snap_a2, "Depression Study", dir = test_dir)
  expect_equal(res_a2$slug, res_a$slug)
  expect_equal(nrow(list_saved_projects(test_dir)), 2)
  expect_equal(load_project_snapshot(res_a$slug, test_dir)$network_method, "pcor")

  # Delete
  expect_true(delete_project(res_b$slug, test_dir))
  expect_false(file.exists(res_b$path))
  expect_equal(nrow(list_saved_projects(test_dir)), 1)

  # Deleting / loading a slug that was never saved fails gracefully
  expect_false(delete_project("nonexistent-slug", test_dir))
  expect_null(load_project_snapshot("nonexistent-slug", test_dir))
})

test_that("list_saved_projects() returns an empty, correctly-shaped data.frame when nothing has been saved", {
  test_dir <- file.path(tempdir(), paste0("cleome_proj_empty_", as.integer(Sys.time()), "_", sample(1e6, 1)))
  dir.create(test_dir)
  on.exit(unlink(test_dir, recursive = TRUE))

  lst <- list_saved_projects(test_dir)
  expect_equal(nrow(lst), 0)
  expect_setequal(colnames(lst), c("Name", "Slug", "SavedAt", "SizeBytes"))
})
