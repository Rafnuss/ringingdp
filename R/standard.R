# Access to the copies of the Ringing DP standard in inst/standard/<version>/.
# These files are made by data-raw/sync_standard.R. The package defines no rule of its own.

# From oldest to newest release, then the main branch
supported_versions <- c("v0.1.0-beta", "v0.2.0-beta", "main")
latest_release <- "v0.2.0-beta"
repository_url <- "https://raw.githubusercontent.com/Rafnuss/Ringing-DP"

standard_path <- function(version, ...) {
  check_version(version)
  system.file("standard", version, ..., package = "ringingdp")
}

standard_url <- function(version, file) {
  paste(repository_url, version, file, sep = "/")
}

check_version <- function(version, call = caller_env()) {
  if (!is_string(version) || !version %in% supported_versions) {
    cli::cli_abort(
      c(
        "Ringing DP version {.val {version}} is not supported.",
        "i" = "Supported version{?s}: {.val {supported_versions}}."
      ),
      class = "ringingdp_error_unsupported_version",
      call = call
    )
  }
  invisible(version)
}

read_json <- function(path) {
  jsonlite::fromJSON(path, simplifyVector = FALSE)
}

# Table schemas of a version, named by table and in the order of the profile
standard_schemas <- function(version) {
  files <- list.files(standard_path(version), "-table-schema\\.json$", full.names = TRUE)
  schemas <- lapply(files, read_json)
  names(schemas) <- sub("-table-schema\\.json$", "", basename(files))
  profile <- read_json(standard_path(version, "ringing-dp-profile.json"))
  order <- profile$allOf[[2]]$properties$resources$items$allOf[[1]]$`if`$properties$name$enum
  schemas[unlist(order)]
}

field_names <- function(schema) {
  vapply(schema$fields, \(field) field$name, character(1))
}
