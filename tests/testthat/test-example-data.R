test_that("load_example_data returns a data frame", {
  x <- load_example_data()
  expect_s3_class(x, "data.frame")
  expect_gt(nrow(x), 0)
  expect_gt(ncol(x), 0)
})

test_that("load_example_data accepts explicit sheet argument", {
  x <- load_example_data(sheet = 1)
  expect_s3_class(x, "data.frame")
})
