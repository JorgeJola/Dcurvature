# Test script for Dcurvature package

if (!requireNamespace("devtools", quietly = TRUE)) {
  install.packages("devtools")
}
if (!requireNamespace("Rcpp", quietly = TRUE)) {
  install.packages("Rcpp")
}

devtools::install(upgrade = "never")

library(Dcurvature)

stopifnot(
  exists("run_curvature_app", where = as.environment("package:Dcurvature"), inherits = FALSE),
  exists("curvature", where = as.environment("package:Dcurvature"), inherits = FALSE),
  exists("load_example_data", where = as.environment("package:Dcurvature"), inherits = FALSE)
)

sample_data <- matrix(
  c(
    0, 0,
    1, 0.5,
    2, 1.4,
    3, 1.9,
    4, 2.2
  ),
  ncol = 2,
  byrow = TRUE
)

curv_res <- curvature(sample_data)

cat("curvature length: ", length(curv_res), "\n", sep = "")

stopifnot(length(curv_res) == nrow(sample_data))

df <- load_example_data()
stopifnot(is.data.frame(df), nrow(df) >= 1L)

cat("All package tests passed.\n")
