
test_that("export_dpi() defaults to 600 and accepts 1200", {
  expect_equal(export_dpi(list()), 600L)
  expect_equal(export_dpi(list(export_dpi = 1200)), 1200L)
  expect_equal(export_dpi(list(export_dpi = "garbage")), 600L)
})

