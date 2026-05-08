#' Load the bundled example data as a data frame
#'
#' Reads \file{data.xlsx} from the package via \code{\link[readxl]{read_excel}}.
#'
#' @param sheet Sheet to read; passed to \code{\link[readxl]{read_excel}}.
#'   Default is the first sheet.
#' @param ... Optional arguments passed to \code{\link[readxl]{read_excel}}.
#' @return A data frame.
#'
#' @examples
#' x <- load_example_data()
#' head(x)
#' @export
load_example_data <- function(sheet = NULL, ...) {
  path <- system.file("extdata", "data.xlsx", package = "Dcurvature")
  if (path == "" || !file.exists(path)) {
    stop(
      "Bundled example data not found. Reinstall the 'Dcurvature' package.",
      call. = FALSE
    )
  }
  if (is.null(sheet)) {
    readxl::read_excel(path, ...)
  } else {
    readxl::read_excel(path, sheet = sheet, ...)
  }
}
