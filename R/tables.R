# Get and set the tables of a package. Data are stored in the `data` of each resource, so
# that frictionless functions keep working on the object.

get_table <- function(x, name, call = caller_env()) {
  check_ringingdp(x, call = call)
  resource <- Find(\(resource) resource$name == name, x$resources)
  if (is.null(resource)) {
    cli::cli_abort(
      c(
        "{.arg x} has no {.field {name}} table.",
        "i" = "Tables: {.field {frictionless::resource_names(x)}}."
      ),
      class = "ringingdp_error_no_table",
      call = call
    )
  }
  resource$data
}

set_table <- function(x, name, value, call = caller_env()) {
  check_ringingdp(x, call = call)
  if (!is.data.frame(value)) {
    cli::cli_abort(
      "{.arg value} must be a data frame, not {.obj_type_friendly {value}}.",
      class = "ringingdp_error_value_invalid",
      call = call
    )
  }
  version <- version(x)
  schemas <- standard_schemas(version)
  if (!name %in% names(schemas)) {
    cli::cli_abort(
      "Ringing DP {.val {version}} has no {.field {name}} table.",
      class = "ringingdp_error_unknown_table",
      call = call
    )
  }
  value <- cast_table(value, schemas[[name]], name)

  names <- vapply(x$resources, \(resource) resource$name, character(1))
  i <- match(name, names)
  if (is.na(i)) {
    resource <- list(
      `$schema` = "https://datapackage.org/profiles/2.0/dataresource.json",
      name = name,
      data = value,
      type = "table",
      schema = standard_url(version, paste0(name, "-table-schema.json"))
    )
    # Keep the tables in the order of the standard, before any custom resource
    order <- match(c(names, name), base::names(schemas), nomatch = length(schemas) + 1)
    x$resources <- c(x$resources, list(resource))[order(order)]
  } else {
    # Keep the other properties of the resource, except those of the file it came from
    resource <- x$resources[[i]]
    resource[c(
      "path",
      "data",
      "format",
      "mediatype",
      "encoding",
      "dialect",
      "bytes",
      "hash"
    )] <- NULL
    x$resources[[i]] <- append(resource, list(data = value), match("name", base::names(resource)))
  }
  x
}

#' Get or set the tables of a package
#'
#' `sites()`, `nets()`, `sessions()`, `captures()`, `measurements()`, `reports()`, `taxa()` and
#' `ringers()` get a table of a Ringing Data Package object.
#'
#' The assignment functions, such as `captures(x) <- df`, replace a table, or add it if the package
#' does not have it yet. They give columns the types of the standard and put them in its order.
#' Date-times (`POSIXct`) are written with their UTC offset. Extra columns are kept, after the
#' standard ones.
#'
#' Setting a table does not check its data. Use [validate_ringingdp()] for that. The
#' [table pages](https://raphaelnussbaumer.com/Ringing-DP/) of the standard describe each column.
#'
#' @inheritParams print.ringingdp
#' @param value A data frame with the columns of the table.
#' @returns A [tibble::tibble()] with the table, or for the assignment functions the updated
#'   Ringing Data Package object.
#' @family accessor functions
#' @name tables
#' @aliases sites
#' @examples
#' x <- example_dataset()
#' sites(x)
#'
#' # Keep only the captures with a mass
#' captures(x) <- subset(captures(x), !is.na(mass))
#' x
NULL

#' @rdname tables
#' @export
sites <- function(x) {
  get_table(x, "sites")
}

#' @rdname tables
#' @export
`sites<-` <- function(x, value) {
  set_table(x, "sites", value)
}

#' @rdname tables
#' @export
nets <- function(x) {
  get_table(x, "nets")
}

#' @rdname tables
#' @export
`nets<-` <- function(x, value) {
  set_table(x, "nets", value)
}

#' @rdname tables
#' @export
sessions <- function(x) {
  get_table(x, "sessions")
}

#' @rdname tables
#' @export
`sessions<-` <- function(x, value) {
  set_table(x, "sessions", value)
}

#' @rdname tables
#' @export
captures <- function(x) {
  get_table(x, "captures")
}

#' @rdname tables
#' @export
`captures<-` <- function(x, value) {
  set_table(x, "captures", value)
}

#' @rdname tables
#' @export
measurements <- function(x) {
  get_table(x, "measurements")
}

#' @rdname tables
#' @export
`measurements<-` <- function(x, value) {
  set_table(x, "measurements", value)
}

#' @rdname tables
#' @export
reports <- function(x) {
  get_table(x, "reports")
}

#' @rdname tables
#' @export
`reports<-` <- function(x, value) {
  set_table(x, "reports", value)
}

#' @rdname tables
#' @export
taxa <- function(x) {
  get_table(x, "taxa")
}

#' @rdname tables
#' @export
`taxa<-` <- function(x, value) {
  set_table(x, "taxa", value)
}

#' @rdname tables
#' @export
ringers <- function(x) {
  get_table(x, "ringers")
}

#' @rdname tables
#' @export
`ringers<-` <- function(x, value) {
  set_table(x, "ringers", value)
}
