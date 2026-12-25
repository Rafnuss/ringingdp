#' Write a Ringing Data Package to disk
#'
#' Writes a Ringing Data Package as a `datapackage.json` and one CSV file per table.
#'
#' Writing does not check the data. Use [validate_ringingdp()] for that.
#'
#' @inheritParams print.ringingdp
#' @param directory Path to local directory to write files to. Existing files with the same names
#'   are overwritten.
#' @param ... Further arguments, passed to [frictionless::write_package()], such as
#'   `compress = TRUE`.
#' @returns `x`, invisibly.
#' @family write functions
#' @export
#' @examples
#' x <- example_dataset()
#' directory <- file.path(tempdir(), "my_package")
#' write_ringingdp(x, directory)
#' list.files(directory)
#'
#' # Clean up (don't do this if you want to keep your files)
#' unlink(directory, recursive = TRUE)
write_ringingdp <- function(x, directory, ...) {
  check_ringingdp(x)
  package <- x
  # Write numbers and logical values as text, as the standard expects them
  for (i in seq_along(package$resources)) {
    if (is.data.frame(package$resources[[i]]$data)) {
      package$resources[[i]]$data <- table_as_text(package$resources[[i]]$data)
    }
  }
  frictionless::write_package(package, directory, ...)
  invisible(x)
}
