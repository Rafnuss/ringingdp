#' Get Ringing DP version
#'
#' Gets the version of the [Ringing DP standard](https://raphaelnussbaumer.com/Ringing-DP/) that a
#' package follows, as declared in `x$"$schema"`.
#'
#' @inheritParams print.ringingdp
#' @returns Ringing DP version, such as `"v0.1.0-beta"`, or `NA` if the package declares none.
#' @family misc functions
#' @export
#' @examples
#' x <- example_dataset()
#' version(x)
version <- function(x) {
  url <- x[["$schema"]]
  pattern <- "^.*/Ringing-DP/(refs/tags/)?([^/]+)/ringing-dp-profile\\.json$"
  if (!is_string(url) || !grepl(pattern, url)) {
    return(NA_character_)
  }
  sub(pattern, "\\2", url)
}
