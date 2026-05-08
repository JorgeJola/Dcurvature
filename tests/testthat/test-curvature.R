test_that("curvature returns numeric vector with expected size", {
  pts <- cbind(
    x = seq(0, 1, length.out = 10),
    y = sin(seq(0, pi, length.out = 10))
  )
  k <- curvature(pts)
  expect_type(k, "double")
  expect_length(k, nrow(pts))
  expect_equal(k[1], 0)
  expect_equal(k[length(k)], 0)
})

test_that("curvature handles short inputs with NA output", {
  pts <- cbind(x = c(0, 1), y = c(0, 1))
  k <- curvature(pts)
  expect_true(all(is.na(k)))
})

test_that("curvature fails for inputs with fewer than two columns", {
  pts <- matrix(seq_len(5), ncol = 1)
  expect_error(curvature(pts), "at least two columns")
})
