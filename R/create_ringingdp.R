#' Create a Ringing Data Package
#'
#' Creates an empty Ringing Data Package object. Add tables to it with the
#' [accessor functions][tables], such as `sites(x) <- df`.
#'
#' @param version Version of the Ringing DP standard to follow. By default, the latest release.
#'   `"main"` follows the unreleased changes copied into this version of the R package.
#' @param ... Metadata of the package, such as `title`, `description`, `contributors` or `licenses`.
#'   See the [Data Package standard](https://datapackage.org/standard/data-package/).
#' @returns A Ringing Data Package object without tables.
#' @family create functions
#' @export
#' @examples
#' x <- create_ringingdp(
#'   title = "Ringing at my station",
#'   licenses = list(list(name = "CC-BY-4.0"))
#' )
#' sites(x) <- data.frame(
#'   site_id = "reedbed",
#'   locality = "Test reedbed",
#'   latitude = 47,
#'   longitude = 8,
#'   coordinate_uncertainty = 500
#' )
#' x
create_ringingdp <- function(version = NULL, ...) {
  version <- version %||% latest_release
  check_version(version)
  descriptor <- list2(
    `$schema` = standard_url(version, "ringing-dp-profile.json"),
    ...,
    resources = list()
  )
  x <- frictionless::create_package(descriptor)
  class(x) <- c("ringingdp", class(x))
  x
}
