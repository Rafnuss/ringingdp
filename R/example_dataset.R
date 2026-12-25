#' Read the Ringing DP example dataset
#'
#' Reads a small package of invented records that fills every field of the Ringing DP standard. For
#' real data, see the [example](https://github.com/Rafnuss/Ringing-DP/tree/main/example) of the
#' standard.
#'
#' @returns A Ringing Data Package object.
#' @family sample data
#' @export
#' @examples
#' example_dataset()
example_dataset <- function() {
  read_ringingdp(standard_path(latest_release, "example", "datapackage.json"))
}
