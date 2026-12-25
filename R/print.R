#' Print a Ringing Data Package
#'
#' Prints a human-readable summary of a Ringing Data Package object.
#'
#' @param x Ringing Data Package object, as returned by [read_ringingdp()] or
#'   [create_ringingdp()].
#' @param ... Not used.
#' @returns `x`, invisibly.
#' @family print functions
#' @export
#' @examples
#' x <- example_dataset()
#' print(x)
print.ringingdp <- function(x, ...) {
  n <- length(x$resources)
  cli::cat_line(cli::format_inline(
    "A Ringing Data Package {.val {version(x)}} with {n} table{?s}{cli::qty(n)}{?./:/:}"
  ))
  for (resource in x$resources) {
    size <- if (is.data.frame(resource$data)) {
      cli::format_inline("{nrow(resource$data)} row{?s}")
    } else {
      "not loaded"
    }
    cli::cat_bullet(resource$name, ": ", size)
  }
  invisible(x)
}
