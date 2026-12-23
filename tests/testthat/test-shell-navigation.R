# Navigation config, status dots, and page routing (R/helpers/nav_config.R)

fake_rv <- function(...) {
  base <- list(data = NULL, network_object = NULL, community_membership = NULL,
               estimation_id = 1L, boot_accuracy = NULL, cs_coefficients = NULL,
               centrality_df = NULL, bridge_result = NULL, r2_values = NULL,
               dag_object = NULL, batch_networks = list(),
               stability_est_id = 0L, centrality_est_id = 0L, communities_est_id = 0L,
               bridge_est_id = 0L, predictability_est_id = 0L)
  args <- list(...)
  base[names(args)] <- args
  list2env(base)
}

test_that("every nav item has a unique value and a description", {
  vals <- vapply(NAV_ITEMS, `[[`, "", "value")
  expect_equal(anyDuplicated(vals), 0L)
  expect_true(all(nzchar(vapply(NAV_ITEMS, `[[`, "", "desc"))))
  expect_setequal(vals, c("import", "diagnostics", "powercalc", "estimation", "visualize",
                          "stability", "centrality", "communities", "bridge", "predictability",
                          "dag", "moderation", "relimp", "temporal", "confirm", "batch", "psychometrics", "comparison", "report",
                          "decisionlog", "glossary", "references"))
})

test_that("resolve_nav_target accepts real values and legacy aliases, rejects junk", {
  expect_equal(resolve_nav_target("estimation"), "estimation")
  # regression: Diagnostics' "next step" button used to target "estimate" (a dead tab id)
  expect_equal(resolve_nav_target("estimate"), "estimation")
  expect_equal(resolve_nav_target("viz"), "visualize")
  expect_equal(resolve_nav_target("home"), "home")
  expect_true(is.na(resolve_nav_target("nope")))
  expect_true(is.na(resolve_nav_target(NULL)))
})

test_that("nav_status locks, unlocks and marks stale correctly", {
  st <- nav_status(fake_rv())
  expect_equal(st[["import"]], "ready")
  expect_equal(st[["powercalc"]], "ready")
  expect_equal(st[["estimation"]], "locked")
  expect_equal(st[["centrality"]], "locked")

  st <- nav_status(fake_rv(data = data.frame(a = 1)))
  expect_equal(st[["import"]], "done")
  expect_equal(st[["estimation"]], "ready")
  expect_equal(st[["centrality"]], "locked")

  st <- nav_status(fake_rv(data = data.frame(a = 1), network_object = list(1)))
  expect_equal(st[["estimation"]], "done")
  expect_equal(st[["centrality"]], "ready")
  expect_equal(st[["bridge"]], "locked")          # needs communities too

  st <- nav_status(fake_rv(data = data.frame(a = 1), network_object = list(1),
                           community_membership = 1:2, bridge_result = list(1),
                           bridge_est_id = 1L, centrality_df = data.frame(x = 1),
                           centrality_est_id = 0L))
  expect_equal(st[["bridge"]], "done")
  expect_equal(st[["centrality"]], "stale")       # computed against an older estimation
})

test_that("page_header renders title and description", {
  html <- as.character(page_header("estimation"))
  expect_match(html, "Estimate")
  expect_match(html, "cl-page-desc")
})

test_that("layout_columns wrapper makes a tagList exactly one column", {
  ui <- layout_columns(col_widths = c(4, 8),
                       tagList(div("a"), div("b")),
                       div("c"))
  html <- as.character(ui)
  expect_equal(length(gregexpr("cl-col-stack", html, fixed = TRUE)[[1]]), 1)
})
