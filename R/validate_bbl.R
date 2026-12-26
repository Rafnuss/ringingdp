#' Check files of BBL records
#'
#' Checks each record of files of the North American Bird Banding Laboratory (BBL), from its public
#' data release or the Bander Portal, and lists every problem. It checks the band numbers, the
#' codes, the dates and coordinates, and fields that contradict each other.
#'
#' Level `error` is a record that breaks a rule of the BBL. Level `warning` is a record that is
#' allowed but probably wrong.
#'
#' The rules come from published guides and code pages. The Bander Portal has more checks.
#'
#' Apart from bands used twice and birds found dead twice, the checks look at one record at a time. To find contradictions
#' between the records of a bird, such as a recovery before the banding or another species, and
#' unusual wing lengths and masses, use [read_bbl()] and then [validate_ringingdp()].
#'
#' @inheritParams read_bbl
#' @param quiet If `TRUE`, do not print the summary.
#' @returns A [tibble::tibble()] with one row per problem, invisibly. `row` is the row in the file,
#'   where 1 is the header.
#' @family validation functions
#' @export
#' @examples
#' portal <- system.file("bbl", "example_banding.csv", package = "ringingdp")
#' locations <- system.file("bbl", "example_locations.csv", package = "ringingdp")
#' problems <- validate_bbl(portal, locations)
#' problems
validate_bbl <- function(file, locations = NULL, encoding = "UTF-8", quiet = FALSE) {
  # Without a list of locations, their IDs cannot be checked
  sites <- if (!is.null(locations)) bbl_locations(locations, encoding)
  problems <- bbl_problems(bbl_records(file, encoding), sites)
  if (!quiet) {
    if (nrow(problems) == 0) {
      cli::cli_alert_success("The BBL records are valid.")
    }
    groups <- interaction(
      problems$file, problems$level, problems$field, problems$message,
      drop = TRUE
    )
    for (group in split(problems, groups)) {
      rows <- unique(group$row)
      cli::cli_bullets(rlang::set_names(
        cli::format_inline(
          "{.file {group$file[1]}}, {.field {group$field[1]}}: {group$message[1]}
           (row{?s} {cli::cli_vec(rows, list('vec-trunc' = 5))})"
        ),
        if (group$level[1] == "error") "x" else "!"
      ))
    }
  }
  invisible(problems)
}

bbl_problems <- function(records, locations) {
  r <- records
  found <- list()
  add <- function(at, field, message, level = "error") {
    at <- which(at)
    found[[length(found) + 1]] <<- tibble::tibble(
      level = rep(level, length(at)),
      file = r$file[at],
      row = r$row[at],
      field = rep(field, length(at)),
      message = rep(message, length(at))
    )
  }
  is <- function(column, ...) r[[column]] %in% c(...)
  given <- function(column) !is.na(r[[column]])
  portal <- r$file_type != "public"
  banding <- r$file_type == "banding" | (!portal & is("event_type", "B"))
  no_bird <- is("disposition", "4", "8") | is("band_status", "5", "8")
  bird <- !no_bird & !is("disposition", "9") & !is("band_status", "6", "9", "F") &
    !is("how_obtained", "70", "96", "98")

  # Codes
  fields <- bbl_table("fields")
  for (i in which(!is.na(fields$codes))) {
    column <- fields$column[i]
    table <- translation_table("bbl", fields$codes[i], "main")
    known <- is.na(r[[column]]) | r[[column]] %in% table$code
    add(!known, column, "is not a code of the BBL")
    retired <- table$code[grepl("Retired code", table$note, fixed = TRUE)]
    add(
      portal & r[[column]] %in% retired,
      column,
      "is a code that the BBL no longer uses",
      "warning"
    )
  }
  add(bird & portal & !given("species"), "species", "is required")
  add(!portal & !is("event_type", "B", "E", "3"), "event_type", "must be B or E")
  add(!portal & given("record_source") & !is("record_source", "B", "E", "R"), "record_source",
    "must be B, E or R")

  # Band numbers
  band <- bbl_band(r$band)
  add(!given("band"), "band", "is required")
  foreign <- !is.na(bbl_foreign_ring(r))
  add(foreign, "band", "is read as a ring of another scheme", "warning")
  add(given("band") & is.na(band) & !foreign, "band", "must have 9 digits, or a hummingbird letter and 5 digits")
  new <- banding & !is.na(band)
  add(new & band %in% band[new][duplicated(band[new])], "band", "is used for several bandings")
  for (column in c("replaced_band", "original_band")) {
    unread <- grepl("?", r[[column]], fixed = TRUE)
    add(given(column) & !unread & is.na(bbl_band(r[[column]])), column, "is not a band number")
  }
  add(is("disposition", "5", "6") & !given("replaced_band"), "replaced_band",
    "is required when a band is replaced or added")
  add(r$file_type == "recapture" & is("disposition", "1", "D", "S", "4", "8"), "disposition",
    "is not for a recapture")
  add(r$file_type == "banding" & is("disposition", "R", "F"), "disposition",
    "is only for a recapture")
  add(
    no_bird & (given("species") | given("age") | given("status_code")),
    "disposition",
    "says that the band was never on a bird, but the record has a bird"
  )

  # Dates
  dates <- bbl_dates(r)
  unknown_year <- is("event_year", "0000", "9999")
  add(is.na(dates$text) & !unknown_year & bird, "event_date", "is not a valid date")
  start <- as.Date(ifelse(is.na(dates$date), NA, dates$text), optional = TRUE)
  add(start > Sys.Date() + 1, "event_date", "is in the future")
  whole <- bbl_dates(data.frame(
    event_year = NA, event_month = NA, event_day = NA, event_date = r$event_date
  ))
  add(whole$date != dates$date, "event_date", "is another day than year, month and day")
  parts <- grepl("^[0-9]{2}/[0-9]{2}/[0-9]{4}$", r$event_date) & given("event_year")
  add(
    parts & is.na(whole$date) & substr(r$event_date, 7, 10) != r$event_year,
    "event_date",
    "is another year than the year"
  )
  add(given("capture_time") & !grepl("^([01]?[0-9]|2[0-3]):?[0-5][0-9](:[0-5][0-9])?$", r$capture_time),
    "capture_time", "is not a time")

  # Age, sex and status
  month <- as.integer(format(dates$date, "%m"))
  add(is("age", "2", "HY", "4", "L") & month %in% 1:2, "age",
    "is a bird hatched this year, in January or February", "warning")
  add(is("age", "2", "HY") & month %in% 3 & r$latitude >= 0 | is("age", "2", "HY") & month %in% 3 & portal,
    "age", "is a flying bird hatched this year, in March", "warning")
  male <- is("sex", "4", "6", "M", "m")
  female <- is("sex", "5", "7", "F", "f")
  add(male & is("how_sexed", "BP", "B", "EG", "E"), "how_sexed", "is only for a female")
  add((male | female) & is("how_sexed", "NA", "IC", "X"), "how_sexed", "is only for sex unknown")
  add(is("status_code", "0") & !is("extra_code", "00"), "bird_status", "is not a code of the BBL")
  status <- translation_table("bbl", "bird_status", "main")$code
  add(given("status_code") & !r$status_code %in% status, "bird_status", "is not a code of the BBL")
  extra <- translation_table("bbl", "bird_status_extra_info", "main")$code
  add(given("extra_code") & !r$extra_code %in% extra, "extra_info", "is not a code of the BBL")
  rules <- bbl_table("extra_info_rules")
  rule <- match(r$extra_code, rules$code)
  allowed <- rules$bird_status[rule]
  fits <- mapply(\(one, all) is.na(one) || is.na(all) || grepl(one, all, fixed = TRUE),
    r$status_code, allowed, USE.NAMES = FALSE)
  add(!as.logical(fits), "extra_info", "is not allowed with this bird status")
  markers <- grep("^(release|capture)_marker_[1-3]_type$", names(r), value = TRUE)
  marked <- rowSums(!is.na(r[markers])) > 0
  add(portal & rules$marker[rule] %in% "yes" & !marked, "extra_info",
    "says that the bird has an auxiliary marker, but none is described")

  # Places
  if (!is.null(locations)) {
    add(portal & bird & given("location") & !r$location %in% locations$location, "location",
      "is not in the list of locations (capital letters matter)")
  }
  add(portal & bird & !given("location"), "location", "is required")
  latitude <- bbl_number(r$latitude)
  longitude <- bbl_number(r$longitude)
  add(abs(latitude) > 90, "latitude", "must be between -90 and 90")
  add(abs(longitude) > 180, "longitude", "must be between -180 and 180")
  # Only the end of the Aleutian Islands is in the east
  add(is("country", "US", "CA", "MX") & longitude > 0 & longitude < 170, "longitude",
    "is east of Greenwich, but the country is in America")

  # The history of a bird: its other contradictions are found by validate_ringingdp()
  dead <- which(!banding & is("present_condition", "03", "04", "05"))
  bird_id <- bbl_first_band(r)[dead]
  order <- order(bird_id, dates$text[dead])
  again <- dead[order][duplicated(bird_id[order]) & !is.na(bird_id[order])]
  add(seq_len(nrow(r)) %in% again, "present_condition", "is a dead bird that was already found dead",
    "warning")

  # Measurements
  measured <- c(
    "wing_chord", "tail_length", "tarsus_length", "culmen_length", "bill_length", "bill_width",
    "bill_height", "bird_weight"
  )
  for (column in measured) {
    value <- bbl_number(r[[column]])
    add(given(column) & (is.na(value) | value <= 0), column, "must be a number above 0")
  }

  problems <- do.call(rbind, found)
  problems[order(match(problems$file, unique(r$file)), problems$row), ]
}
