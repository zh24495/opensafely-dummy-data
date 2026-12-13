test_that("the package loads and imports data.table", {
  expect_true("data.table" %in% loadedNamespaces())
})
