test_that("run_curvature_app passes app path to runner", {
  seen_path <- NULL
  fake_runner <- function(app_dir, ...) {
    seen_path <<- app_dir
    invisible(TRUE)
  }

  out <- run_curvature_app(.runApp = fake_runner)

  expect_true(isTRUE(out))
  expect_true(is.character(seen_path))
  expect_true(file.exists(file.path(seen_path, "app.R")))
})
