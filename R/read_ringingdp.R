#' Read a Ringing Data Package
#'
#' Reads a [Ringing Data Package](https://raphaelnussbaumer.com/Ringing-DP/) into memory: its
#' metadata and its standard tables.
#'
#' Columns get the types of the standard. Dates and times stay text, because the standard allows
#' partial dates and intervals and requires the UTC offset. A column with a value that does not fit
#' its type stays text, with a warning, so that no value is lost.
#'
#' Reading does not check the data. Use [validate_ringingdp()] for that.
#'
#' Tables that are not part of the standard are not loaded. Read them with
#' [frictionless::read_resource()].
#'
#' @param file Path or URL to a `datapackage.json` file.
#' @returns A Ringing Data Package object.
#' @family read functions
#' @export
#' @examples
#' file <- system.file(
#'   "standard", "v0.2.0-beta", "example", "datapackage.json",
#'   package = "ringingdp"
#' )
#' x <- read_ringingdp(file)
#' x
read_ringingdp <- function(file) {
  x <- suppressMessages(frictionless::read_package(file))
  version <- version(x)
  if (is.na(version)) {
    cli::cli_abort(
      c(
        "{.file {file}} is not a Ringing Data Package.",
        "x" = "Its {.field $schema} is not the URL of a Ringing DP profile."
      ),
      class = "ringingdp_error_not_ringingdp"
    )
  }
  check_version(version)
  class(x) <- c("ringingdp", class(x))

  # Replace the path of each standard table by its data
  schemas <- standard_schemas(version)
  for (i in seq_along(x$resources)) {
    name <- x$resources[[i]]$name
    if (name %in% names(schemas) && !is.null(x$resources[[i]]$path)) {
      paths <- frictionless::resource(x, name)$path
      data <- suppressWarnings(readr::read_csv(
        paths,
        col_types = readr::cols(.default = readr::col_character()),
        na = "",
        trim_ws = FALSE,
        name_repair = "minimal",
        progress = FALSE
      ))
      parsing_problems <- readr::problems(data)
      if (nrow(parsing_problems) > 0) {
        cli::cli_warn(
          "{.field {name}}: {nrow(parsing_problems)} row{?s} with too many or too few cells, first
           at row {parsing_problems$row[1]}.",
          class = "ringingdp_warning_parsing"
        )
      }
      x <- set_table(x, name, data)
    }
  }
  x
}
