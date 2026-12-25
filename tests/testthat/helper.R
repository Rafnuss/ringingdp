# Can DuckDB load the JSON extension that some rules need?
json_available <- function() {
  !any(grepl("^not checked", validate_ringingdp(example_dataset(), quiet = TRUE)$message))
}

skip_without_json <- function() {
  skip_if_not(json_available(), "JSON extension of DuckDB")
}

small_package <- function(version = NULL) {
  x <- create_ringingdp(
    version,
    title = "Test",
    licenses = list(list(name = "CC0-1.0")),
    contributors = list(list(title = "Test"))
  )
  sites(x) <- data.frame(
    site_id = "a",
    locality = "A",
    latitude = -3.3,
    longitude = 40,
    coordinate_uncertainty = 100000
  )
  sessions(x) <- data.frame(
    session_id = "s",
    site_id = "a",
    start_datetime = as.POSIXct("2020-01-02 06:00", tz = "Africa/Nairobi")
  )
  x
}
