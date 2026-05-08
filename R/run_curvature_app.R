#' Run the curvature Shiny app
#'
#' Launches the discrete-curvature criterion app. You can start from an
#' explained-variance table (upload CSV/Excel or use the bundled example), or
#' from raw variables (Excel, then PCA). Elbow detection uses
#' \code{\link{curvature}} on the variance curves, with optional KMO in PCA mode.
#'
#' @param ... Optional arguments passed to \code{\link[shiny]{runApp}} (e.g.
#'   \code{port}, \code{launch.browser}, \code{host}).
#' @param .runApp Internal app runner used for testing. Defaults to
#'   \code{\link[shiny]{runApp}}.
#'
#' @return Invisibly returns the result of \code{shiny::runApp}. Called for its
#'   side effect of starting a Shiny app.
#'
#' @examples
#' if (interactive()) {
#'   run_curvature_app()
#' }
#' @export
run_curvature_app <- function(..., .runApp = shiny::runApp) {
  app_dir <- system.file("app", package = "Dcurvature")
  if (app_dir == "" || !file.exists(file.path(app_dir, "app.R"))) {
    stop(
      "Could not find the Shiny app. Reinstall the 'Dcurvature' package from source.",
      call. = FALSE
    )
  }
  .runApp(app_dir, ...)
}
