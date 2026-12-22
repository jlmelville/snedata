test_that("is_installed returns requireNamespace status", {
  expect_true(snedata:::is_installed("stats"))
  expect_false(snedata:::is_installed("snedata-package-that-does-not-exist"))
})
