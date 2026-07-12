test_that("select_components returns the expected structure", {
  v <- c(35.2, 22.8, 15.1, 9.5, 6.2, 4.1, 2.8, 1.9, 1.3, 1.1)
  res <- select_components(v, type = "cumulative", tau = 90)
  expect_type(res, "list")
  expect_true(all(c("mstar", "order_used", "mstar_ext", "table") %in% names(res)))
  expect_s3_class(res$table, "data.frame")
  expect_equal(nrow(res$table), length(v))
  expect_true(res$mstar >= 1 && res$mstar <= length(v))
})

test_that("mstar matches the curvature / second-difference peak (no off-by-one)", {
  # On the bundled spectral example the elbow must coincide with the component
  # at which the (normalized) second difference peaks.
  d <- load_example_data()
  num <- d[, vapply(d, is.numeric, logical(1)), drop = FALSE]
  pca <- prcomp(num, center = TRUE, scale. = TRUE)
  vi  <- pca$sdev^2 / sum(pca$sdev^2) * 100

  res <- select_components(vi, type = "cumulative")
  peak <- res$table$component[which.max(res$table$d2_norm)]
  expect_equal(res$mstar, peak)        # selection == d2 peak
  expect_equal(res$mstar, 6L)          # value reported in the article
})

test_that("extended criterion respects the tau lower bound", {
  v <- c(60, 20, 8, 5, 3, 2, 1, 0.6, 0.3, 0.1)
  res <- select_components(v, type = "cumulative", tau = 99)
  expect_gte(res$mstar_ext, res$mstar)
})

test_that("select_components validates its input", {
  expect_error(select_components(5), "length >= 2")
  expect_error(select_components(c(1, NA, 3)), "no NA")
})
