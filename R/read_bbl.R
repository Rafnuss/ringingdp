#' Read banding data of the US and Canada as a Ringing Data Package
#'
#' Reads files of the North American Bird Banding Laboratory (BBL) and converts their records into
#' the tables of the Ringing DP standard.
#'
#' The files are CSV files with the headers of:
#' * the public data release *North American Bird Banding Program Dataset*, with bandings,
#'   recaptures and encounters. It is very large: keep only the records that you need, for example
#'   of some species;
#' * the banding and the recapture templates of the Bander Portal. Save the Excel sheets as CSV
#'   files. These records have a location ID, so also give the list of `locations`.
#'
#' Give all files with records of the same birds together. The function sees the kind of each file
#' in its headers. Differences in capital letters, spaces and punctuation of the headers do not
#' matter, and unknown columns are kept in the `bbl` table.
#'
#' The headers of the Bander Portal come from published guides, as the template itself needs an
#' account. Please open an issue if a column of your file is not recognised.
#'
#' @section Captures and reports:
#' Bandings and the recaptures by banders are rows of `captures`. The encounters are rows of
#' `reports`, and so are bandings without an exact date, as the standard groups captures by day.
#'
#' The BBL does not know sessions. One session is made per location and day, and per permit in the
#' public data, without any effort. Do not calculate effort from these sessions.
#'
#' @section Conversion:
#' * `bird_id` comes from the first band of the bird, so that a bird keeps it when its band is
#'   replaced or when it gets a second one. This needs the record that links both bands.
#' * `ring_number` has no hyphen. The number of a hummingbird band has the letter that is on the
#'   band: `720012345` is `B12345`. The public data have another number than the band itself.
#' * A recaptured or reported bird with a ring of another country, such as `AR C 04123`, has
#'   `ring_scheme` `other`. The remarks give the ring as written in the record.
#' * A bird that gets two bands at once has one capture. `capture_remarks` gives the second band.
#' * Bird status and extra information give `vitality`, `released`, `manipulation` and, without
#'   details of the auxiliary markers, `marks`.
#' * The wing chord is not flattened: `wing_method` is `natural_chord`.
#' * *How Captured* is free text. Its words give `catching_method`.
#' * The BBL codes for inexact dates, such as a season, become an interval in `reports`. The day of
#'   a letter is not the day of the encounter: only the year is kept, with the letter in the remarks.
#' * Skull, cloacal protuberance and other values without a standard column are in `measurements`.
#' * Codes that the standard keeps are in the `verbatim_*` columns. See [translate_code()] for the
#'   translation of the others.
#'
#' Nothing is lost: the resource `bbl` of the package has all fields of all records as text, with
#' the `table` and `id` of the row made from it. It is written with the package.
#'
#' @section Records left out:
#' Some records cannot be a row of the standard: bands that were destroyed or lost, bands reported
#' without a bird, band numbers that are not complete, and records without a year. They stay in
#' `bbl`, with the reason in `left_out`, and a warning gives their number.
#'
#' @section Places without a location:
#' The standard needs a point and a radius for every place. BBL blocks of 1 or 10 minutes, or of
#' 1 degree, have a known size. For a town, a county, a state or a country, the BBL only gives the
#' centre. When a file has such places, or records without coordinates, `read_bbl()` stops and lists
#' them. Get them with [bbl_places()], fill in what is missing, and give them as `places`. The radius
#' can be that of a whole country.
#'
#' @param file Paths or URLs to one or several files.
#' @param locations The banding locations of the Bander Portal, needed for its files: path to a CSV
#'   file, or a data frame, with a column `Bander Location ID`, the coordinates and `Loc Precision`.
#'   Capital letters matter in the IDs.
#' @param tz Time zone of the capture times. Either a name, such as `"America/New_York"`, or a
#'   function of the latitudes and longitudes that returns the names, such as
#'   `\(lat, lon) lutz::tz_lookup_coords(lat, lon)`. By default the time zone is not known. The
#'   standard requires the UTC offset of a time, so then only the dates are kept.
#' @param species Avibase concepts for BBL species numbers or 4-letter codes, as a named vector such
#'   as `c("6270" = "avibase-01234567")`. They come before those of the
#'   [translation table](https://raphaelnussbaumer.com/Ringing-DP/crosswalk/#bbl-species-codes).
#' @param places Locations of the places that the files do not locate. Either:
#'   * a data frame made with [bbl_places()], where you filled in `coordinate_uncertainty`, the
#'     radius of the area in metres, and `latitude` and `longitude` where missing. The records of a
#'     place that you leave incomplete are left out;
#'   * a radius in metres, the same for all places that have coordinates;
#'   * `NA` to leave out all these records.
#'
#'   Locations known from the record are never changed.
#' @param fat_scale Scale of the fat scores, a value of the standard. By default the scale from 0 to
#'   7 of the MAPS programme, common in North America. Use `"other"` for another scale.
#' @param encoding Encoding of the files.
#' @param version Version of the Ringing DP standard to follow. The table of species codes is only
#'   in `"main"`, the unreleased changes copied into this version of the R package.
#' @param ... Metadata of the package, such as `title` or `licenses`. See [create_ringingdp()].
#' @returns A Ringing Data Package object.
#' @seealso [bbl_places()] for the places to complete, [validate_bbl()] to check the records before
#'   the conversion and [validate_ringingdp()] to check the result.
#' @family read functions
#' @export
#' @examples
#' # Public data: one bird is only known to be in its state, so give the radius of the area
#' file <- system.file("bbl", "example_public.csv", package = "ringingdp")
#' places <- bbl_places(file)
#' places
#' places$coordinate_uncertainty <- 300000
#' x <- read_bbl(file, places = places, title = "Invented BBL records")
#' x
#' reports(x)
#'
#' # Files of the Bander Portal
#' portal <- system.file(
#'   "bbl",
#'   c("example_banding.csv", "example_recapture.csv"),
#'   package = "ringingdp"
#' )
#' locations <- system.file("bbl", "example_locations.csv", package = "ringingdp")
#' y <- read_bbl(portal, locations, tz = "America/New_York")
#' captures(y)
#'
#' # The original fields
#' frictionless::read_resource(y, "bbl")
read_bbl <- function(
  file,
  locations = NULL,
  tz = NULL,
  species = NULL,
  places = NULL,
  fat_scale = "maps",
  encoding = "UTF-8",
  version = "main",
  ...
) {
  check_version(version)
  check_places(places, "bbl_places")
  records <- bbl_records(file, encoding)
  sites <- bbl_locations(locations, encoding)
  row <- bbl_rows(records, sites, tz, species, places, version)
  left_out <- bbl_left_out(records, row)
  check_bbl_locations(records, row, left_out, locations)
  missing <- missing_places(row$place_code, row, left_out)
  check_places_complete(places, missing, "bbl_places")
  used <- is.na(left_out)
  capture <- used & row$is_capture

  row$id <- bbl_ids(records)
  source <- records[attr(records, "columns")]
  source$row <- as.character(source$row)
  source$table <- ifelse(used, ifelse(capture, "captures", "reports"), NA)
  source$id <- ifelse(used, row$id, NA)
  source$left_out <- left_out

  x <- create_ringingdp(version, ...)
  if (any(capture)) {
    captured <- bbl_sessions(row[capture, ])
    sites(x) <- captured$sites
    sessions(x) <- captured$sessions
    captures(x) <- bbl_captures(records[capture, ], captured$rows, fat_scale)
    extra <- bbl_measurements(records[capture, ], row$id[capture])
    if (nrow(extra) > 0) {
      measurements(x) <- extra
    }
  }
  if (any(used & !capture)) {
    reports(x) <- bbl_reports(row[used & !capture, ])
  }
  taxa <- bbl_taxa(row$avibase_id[used], version)
  if (nrow(taxa) > 0) {
    taxa(x) <- taxa
  }
  x$resources <- c(x$resources, list(bbl_resource(source)))

  if (any(!used)) {
    reasons <- table(left_out)
    cli::cli_warn(
      c(
        "{sum(!used)} of {nrow(records)} record{?s} {cli::qty(sum(!used))}{?is/are} left out.",
        rlang::set_names(paste0(names(reasons), ": ", reasons), "x"),
        "i" = "See {.field left_out} in the {.field bbl} resource."
      ),
      class = "ringingdp_warning_left_out"
    )
  }
  unknown <- setdiff(unique(records$species[used & is.na(row$avibase_id)]), NA)
  if (length(unknown) > 0) {
    cli::cli_warn(
      c(
        "No Avibase concept for the species code{?s} {.val {unknown}}.",
        "i" = "Use {.arg species} to give one."
      ),
      class = "ringingdp_warning_species"
    )
  }
  problems <- bbl_problems(records, if (!is.null(locations)) sites)
  if (nrow(problems) > 0) {
    cli::cli_warn(
      c(
        "{nrow(unique(problems[c('file', 'row')]))} record{?s} break{?s/} the rules of the BBL, or
         look wrong.",
        "i" = "Use {.fun validate_bbl} to list the problems."
      ),
      class = "ringingdp_warning_bbl_problems"
    )
  }
  x
}

#' List the places of BBL files without a location
#'
#' Lists the places that [read_bbl()] cannot locate: those without coordinates, and towns, counties,
#' states and countries, for which the BBL only gives the centre and not the size.
#'
#' @inheritParams read_bbl
#' @returns A tibble with one row per place: `place_code` (a location ID of the Bander Portal, or a
#'   country, a state or province, with the coordinates of a smaller place), `locality` (what the
#'   place is), `records` (number of records), `latitude`, `longitude` and `coordinate_uncertainty`.
#'   Fill in the empty cells and give the table to [read_bbl()] as `places`.
#' @family read functions
#' @export
#' @examples
#' bbl_places(system.file("bbl", "example_public.csv", package = "ringingdp"))
bbl_places <- function(file, locations = NULL, encoding = "UTF-8") {
  records <- bbl_records(file, encoding)
  row <- bbl_rows(records, bbl_locations(locations, encoding), NULL, NULL, NULL, "main")
  missing_places(row$place_code, row, bbl_left_out(records, row))
}

# Files of the Bander Portal have no coordinates without the list of locations
check_bbl_locations <- function(records, row, left_out, locations, call = caller_env()) {
  if (is.null(locations) && any(left_out %in% no_location[1] & records$file_type != "public")) {
    cli::cli_abort(
      c(
        "The records of the Bander Portal only have the ID of their location.",
        "i" = "Give the list of your banding locations with {.arg locations}, or the coordinates of
               each one with {.arg places}, starting from {.fun bbl_places}."
      ),
      class = "ringingdp_error_locations",
      call = call
    )
  }
}

# Reason why a record cannot be a row of the standard, or missing
bbl_left_out <- function(records, row) {
  r <- records
  reason <- rep(NA_character_, nrow(r))
  because <- function(at, text) {
    reason[is.na(reason) & at %in% TRUE] <<- text
  }
  because(
    r$disposition %in% c("4", "8") | r$band_status %in% c("5", "8"),
    "Band destroyed or lost, no bird"
  )
  because(r$disposition %in% "9" | r$band_status %in% "6", "Record lost")
  because(r$band_status %in% c("9", "F"), "Not a banding record")
  because(row$is_second_band, "Second band of a bird, in the capture of its first band")
  because(r$how_obtained %in% c("70", "96", "98"), "Band reported without a bird")
  because(is.na(r$band), "No band number")
  because(is.na(row$ring_number), "Not a complete band number")
  because(is.na(row$datetime), "No valid date")
  because(is.na(row$latitude) | is.na(row$longitude), no_location[1])
  because(is.na(row$coordinate_uncertainty), no_location[2])
  reason
}

# The identifier of the public data, or the kind of file and the row
bbl_ids <- function(records) {
  id <- paste0("bbl-", records$file_type, "-", records$row)
  id <- ifelse(is.na(records$record_id), id, paste0("bbl-", records$record_id))
  make.unique(id, sep = "-")
}

bbl_translate <- function(code, concept, version) {
  # validate_bbl() reports the unknown codes
  withCallingHandlers(
    translate_code(code, concept, "bbl", version = version),
    ringingdp_warning_unknown_code = \(warning) rlang::cnd_muffle(warning)
  )
}

# The first value that is given
first_given <- function(...) {
  Reduce(\(a, b) ifelse(is.na(a), b, a), list(...))
}

# Several values in one cell, without repeats: "sampled,translocated"
join_values <- function(..., separator = ",") {
  # Add the values of one column after the other
  add <- function(text, value) {
    value <- as.character(value)
    there <- !is.na(text) & !is.na(value)
    repeated <- there
    repeated[there] <- vapply(
      which(there),
      \(i) value[i] %in% strsplit(text[i], separator, fixed = TRUE)[[1]],
      NA
    )
    ifelse(is.na(text), value, ifelse(there & !repeated, paste(text, value, sep = separator), text))
  }
  Reduce(add, list(...), rep(NA_character_, length(..1)))
}

# The columns shared by captures and reports, and those needed to make the tables
bbl_rows <- function(records, locations, tz, species, places, version) {
  r <- records
  public <- r$file_type == "public"
  translate <- function(column, concept = column) bbl_translate(r[[column]], concept, version)
  disposition <- translate("disposition")
  band_status <- translate("band_status")
  status <- translate("status_code", "bird_status")
  extra <- translate("extra_code", "bird_status_extra_info")
  obtained <- translate("how_obtained")
  condition <- translate("present_condition")
  age <- translate("age")
  sexed <- translate("sex")

  banding <- r$file_type == "banding" | (public & r$event_type %in% "B")
  recapture <- !banding & (r$file_type == "recapture" | r$record_source %in% "R")
  band <- bbl_band(r$band)
  first_band <- bbl_first_band(r)
  foreign <- bbl_foreign_ring(r)
  is_foreign <- !is.na(foreign)
  second_band <- r$disposition %in% "S" | r$band_status %in% "7"
  # Without the record of the first band, that of the second one is the capture
  has_first <- first_band != band & first_band %in% band[!second_band & banding]

  encounter_type <- first_given(
    ifelse(second_band, "marking", NA),
    ifelse(banding, first_given(disposition$encounter_type, band_status$encounter_type), NA),
    ifelse(banding, "marking", NA),
    # Read in the field, on a photo, or by a sensor
    ifelse(obtained$circumstances %in% "field_reading", "resighting", NA),
    obtained$encounter_type,
    ifelse(recapture, "recapture", "found")
  )
  is_capture <- banding | encounter_type %in% "recapture"
  dates <- bbl_dates(r)

  # A bird without a metal band: marked in another way, or dead before it was banded
  no_band <- r$band_type %in% c("98", "99") | grepl("^([0-9]V|N)$", r$band_size)
  ring_action <- ifelse(
    banding,
    ifelse(
      no_band,
      "none",
      first_given(disposition$ring_action, band_status$ring_action, "added")
    ),
    first_given(condition$ring_action, ifelse(is_capture, "present", "unknown"))
  )
  # The public data list the other bands without their order
  others <- bbl_other_bands(r)
  only_other <- vapply(others, \(bands) if (length(bands) == 1) bands else NA_character_, "")
  previous <- ifelse(
    ring_action %in% "replaced",
    first_given(bbl_band(r$replaced_band), only_other),
    NA
  )

  sampled <- rep(NA_character_, nrow(r))
  for (sample in c("blood_sample", "feather_sample", paste0(c("mouth", "tracheal", "cloacal"), "_swab"))) {
    sampled[grepl("^(y|yes|true|1)$", r[[sample]], ignore.case = TRUE)] <- "sampled"
  }
  manipulation <- join_values(
    status$manipulation,
    extra$manipulation,
    obtained$manipulation,
    sampled
  )
  # A bird killed in another way than by the banding also has the status of a dead bird
  manipulation[encounter_type %in% "found" & manipulation %in% "ringing_accident"] <- NA

  # Fate of the bird: at banding from its status, later from the condition that was reported
  known <- function(value) ifelse(value %in% "unknown", NA, value)
  vitality <- ifelse(
    banding,
    status$vitality,
    first_given(known(condition$vitality), obtained$vitality, status$vitality, condition$vitality)
  )
  released <- ifelse(banding, status$released, first_given(condition$released, status$released))
  # A bird found dead is not released
  released[vitality %in% "dead"] <- FALSE

  markers <- bbl_markers(r, version)

  # Species, or its name when the code is missing
  table <- translation_table("bbl", "species", version)
  avibase_id <- table$avibase_id[match(r$species, table$code)]
  named <- match(tolower(r$species_name), tolower(sub(";.*$", "", table$note)))
  avibase_id <- first_given(avibase_id, ifelse(is.na(r$species), table$avibase_id[named], NA))
  nobody_knows <- is.na(r$species) & grepl("^(unknown|unidentified)( bird)?$", r$species_name, TRUE)
  avibase_id[nobody_knows] <- table$avibase_id[match("0000", table$code)]
  own <- match(r$species, names(species))
  avibase_id[!is.na(own)] <- unname(species[own[!is.na(own)]])

  # Place: a location of the portal, or the point of the record
  site <- match(r$location, locations$location)
  number <- function(column) suppressWarnings(as.numeric(r[[column]]))
  latitude <- first_given(number("latitude"), locations$latitude[site])
  longitude <- first_given(number("longitude"), locations$longitude[site])
  wrong <- abs(latitude) > 90 | abs(longitude) > 180
  latitude[wrong %in% TRUE] <- NA
  longitude[wrong %in% TRUE] <- NA
  precision <- first_given(r$coordinate_precision, locations$coordinate_precision[site])
  uncertainty <- bbl_translate(precision, "coordinate_precision", version)$coordinate_uncertainty
  region <- first_given(r$subdivision, r$country)
  areas <- c("7" = "county", "11" = "town or area", "12" = "state or province", "72" = "country")
  area <- first_given(unname(areas[precision]), "area")
  # A state or a country has one centre, the other places are known by their point
  point <- paste0(first_given(region, "?"), " ", latitude, ",", longitude)
  place_code <- first_given(
    r$location,
    ifelse(precision %in% "72", r$country, NA),
    # Only the US and Canada have the code of their states
    ifelse(precision %in% "12", r$subdivision, NA),
    ifelse(is.na(latitude), region, point)
  )
  locality <- first_given(
    locations$locality[site],
    r$location,
    ifelse(is.na(uncertainty) & !is.na(region), paste(area, "in", region), NA),
    region
  )
  whole <- place_code %in% region
  locality[whole] <- region[whole]
  located <- fill_places(latitude, longitude, uncertainty, place_code, places)

  second <- bbl_second_bands(r, band, first_band, second_band)
  is_capture <- is_capture & !is.na(dates$date)
  time <- gsub(":", "", sub("^([0-9]{1,2}:[0-9]{2}):[0-9]{2}$", "\\1", r$capture_time), fixed = TRUE)
  time <- ifelse(grepl("^[0-9]{3}$", time), paste0("0", time), time)
  datetime <- euring_datetime(dates$date, time, tz, located$latitude, located$longitude)
  datetime[is.na(dates$date)] <- dates$text[is.na(dates$date)]

  tibble::tibble(
    bird_id = ifelse(
      is_foreign,
      paste0("other:", foreign),
      paste0("north_american_banding:", first_band)
    ),
    ring_scheme = ifelse(is_foreign, "other", "north_american_banding"),
    ring_number = ifelse(is_foreign, foreign, band),
    ring_action = ring_action,
    previous_ring_scheme = ifelse(is.na(previous), NA, "north_american_banding"),
    previous_ring_number = previous,
    encounter_type = encounter_type,
    date = dates$date,
    datetime = datetime,
    place_code = place_code,
    locality = locality,
    location = r$location,
    latitude = located$latitude,
    longitude = located$longitude,
    coordinate_uncertainty = located$coordinate_uncertainty,
    permit_id = r$permit,
    ringer_id = r$bander,
    avibase_id = avibase_id,
    vitality = vitality,
    released = released,
    circumstances = first_given(obtained$circumstances, ifelse(banding, "ringer_capture", NA)),
    catching_method = first_given(
      bbl_catching_method(r$how_captured),
      extra$catching_method,
      status$catching_method,
      obtained$catching_method
    ),
    manipulation = manipulation,
    life_stage = age$life_stage,
    calendar_year = age$calendar_year,
    calendar_year_exact = age$calendar_year_exact,
    age_method = translate("how_aged")$age_method,
    sex = sexed$sex,
    sex_method = first_given(translate("how_sexed")$sex_method, sexed$sex_method),
    # The extra information is less precise than the markers
    marks = first_given(markers$marks, extra$marks),
    colour_marks = markers$colour_marks,
    tag_id = markers$tag_id,
    code_system = "bbl",
    verbatim_encounter = first_given(r$how_obtained, r$disposition, r$band_status),
    verbatim_age = r$age,
    verbatim_sex = r$sex,
    verbatim_condition = first_given(
      ifelse(banding | is.na(r$present_condition), NA, r$present_condition),
      ifelse(is.na(r$status_code), NA, paste0(r$status_code, first_given(r$extra_code, "")))
    ),
    verbatim_marks = markers$types,
    remarks = join_values(
      r$remarks,
      ifelse(is_foreign, paste("Ring of another scheme:", r$band), NA),
      dates$remark,
      second,
      separator = ". "
    ),
    is_second_band = second_band & has_first,
    is_capture = is_capture
  )
}

# Remark on the capture of a bird that got two bands
bbl_second_bands <- function(records, band, first_band, second_band) {
  remark <- rep(NA_character_, nrow(records))
  at <- which(second_band & first_band != band)
  first <- match(first_band[at], ifelse(second_band, NA, band))
  remark[first[!is.na(first)]] <- paste("Second band:", band[at[!is.na(first)]])
  # The record of the second band can be in another file
  other <- bbl_band(records$replaced_band)
  alone <- records$disposition %in% "D" & is.na(remark) & !is.na(other)
  remark[alone] <- paste("Second band:", other[alone])
  added <- records$disposition %in% "6" & !is.na(other)
  remark[added] <- paste("Band added to a bird with band", other[added])
  unread <- records$disposition %in% "5" & is.na(other) & !is.na(records$replaced_band)
  remark[unread] <- paste("Old band not read in full:", records$replaced_band[unread])
  remark
}

# Marks on the bird when it was released, from the fields of the auxiliary markers
bbl_markers <- function(records, version) {
  marks <- texts <- tags <- types <- vector("list", 3)
  devices <- c("radio", "gps", "geolocator", "pit_tag")
  for (i in 1:3) {
    field <- function(name) records[[paste0("release_marker_", i, "_", name)]]
    type <- toupper(field("type"))
    marks[[i]] <- bbl_translate(type, "aux_marker", version)$marks
    device <- marks[[i]] %in% devices
    code <- field("code")
    text <- join_values(
      ifelse(is.na(type), NA, gsub("_", " ", marks[[i]])),
      field("color"),
      ifelse(is.na(code) | device, NA, paste0("code ", code)),
      ifelse(is.na(code) | device, NA, field("code_color")),
      field("leg_position"),
      separator = " "
    )
    texts[[i]] <- ifelse(is.na(type) | is.na(marks[[i]]) | device, NA, text)
    tags[[i]] <- ifelse(device, code, NA)
    types[[i]] <- type
  }
  # Two marks of the same type stay two marks
  paste_all <- function(values) {
    apply(do.call(cbind, values), 1, \(value) {
      value <- value[!is.na(value)]
      if (length(value) > 0) paste(value, collapse = ",") else NA_character_
    })
  }
  list(
    marks = do.call(join_values, marks),
    colour_marks = gsub(",", "; ", paste_all(texts), fixed = TRUE),
    tag_id = first_given(tags[[1]], tags[[2]], tags[[3]]),
    types = paste_all(types)
  )
}

# How Captured is text, such as "Trap in nest box": the first pattern that fits gives the method
bbl_catching_method <- function(text) {
  rules <- bbl_table("how_captured")
  method <- rep(NA_character_, length(text))
  for (i in seq_len(nrow(rules))) {
    fits <- is.na(method) & grepl(rules$pattern[i], text, ignore.case = TRUE, perl = TRUE)
    method[fits & !is.na(text)] <- rules$catching_method[i]
  }
  method
}

# One site per location of the portal or per point, one session per site, day and permit
bbl_sessions <- function(row) {
  position <- paste(row$location, row$latitude, row$longitude)
  first <- !duplicated(position)
  sites <- row[first, c("locality", "latitude", "longitude")]
  widest <- tapply(row$coordinate_uncertainty, position, max)
  sites$coordinate_uncertainty <- as.numeric(widest[position[first]])
  name <- first_given(row$location[first], sites$locality)
  sites$site_id <- make.unique(readable_id(name), sep = "-")
  row$site_id <- sites$site_id[match(position, position[first])]
  permit <- ifelse(is.na(row$permit_id), "", paste0("_", row$permit_id))
  row$session_id <- paste0(row$site_id, "_", row$date, permit)
  sessions <- row[!duplicated(row$session_id), c("session_id", "site_id", "permit_id")]
  sessions$start_datetime <- as.character(row$date[!duplicated(row$session_id)])
  list(sites = sites, sessions = sessions, rows = row)
}

bbl_number <- function(text) suppressWarnings(as.numeric(text))

bbl_captures <- function(records, row, fat_scale) {
  r <- records
  score <- function(column, pattern) {
    ifelse(grepl(paste0("^", pattern, "$"), r[[column]]), r[[column]], NA)
  }
  scale <- function(value, name) ifelse(is.na(value), NA, name)
  positive <- function(column) {
    value <- bbl_number(r[[column]])
    ifelse(value > 0, value, NA)
  }
  wing <- positive("wing_chord")
  bill <- first_given(positive("culmen_length"), positive("bill_length"))
  bill_method <- ifelse(is.na(positive("culmen_length")), "unknown", "to_feathers")
  brood_patch <- bbl_number(score("brood_patch", "[0-5]"))
  fat <- bbl_number(score("fat_score", "[0-9]"))
  body_moult <- score("body_molt", "[0-4]")
  net <- gsub("[, ]+", "-", r$net)
  tibble::tibble(
    capture_id = row$id,
    session_id = row$session_id,
    row[common_columns],
    row[c("previous_ring_scheme", "previous_ring_number", "age_method", "sex_method")],
    moult_cycle = score("molt_cycle", "[A-Z0-9]{2,4}"),
    wing = wing,
    wing_method = scale(wing, "natural_chord"),
    tarsus = positive("tarsus_length"),
    tarsus_method = scale(positive("tarsus_length"), "unknown"),
    bill = bill,
    bill_method = ifelse(is.na(bill), NA, bill_method),
    tail = positive("tail_length"),
    mass = positive("bird_weight"),
    fat_score = fat,
    fat_scale = scale(fat, fat_scale),
    brood_patch = brood_patch,
    brood_patch_scale = scale(brood_patch, "maps"),
    body_moult = body_moult,
    body_moult_scale = scale(body_moult, "maps"),
    net_id = net,
    row[c("colour_marks", "tag_id", "ringer_id")],
    capture_remarks = row$remarks
  )
}

# Values without a column in captures
bbl_measurements <- function(records, capture_id) {
  r <- records
  both <- !is.na(bbl_number(r$culmen_length))
  values <- list(
    bill_length = ifelse(both, r$bill_length, NA),
    bill_width = r$bill_width,
    bill_depth = r$bill_height,
    skull = r$skull,
    cloacal_protuberance = r$cloacal_protuberance,
    flight_feather_moult = r$flight_feather_molt,
    flight_feather_wear = r$flight_feather_wear,
    eye_colour = r$eye_color,
    ectoparasites = r$ectoparasites
  )
  tables <- lapply(names(values), \(type) {
    given <- !is.na(values[[type]])
    tibble::tibble(
      capture_id = capture_id[given],
      measurement_type = rep(type, sum(given)),
      value = as.character(values[[type]][given]),
      unit = rep(if (startsWith(type, "bill")) "mm" else NA_character_, sum(given))
    )
  })
  do.call(rbind, tables)
}

bbl_reports <- function(row) {
  tibble::tibble(
    report_id = row$id,
    row[common_columns],
    row[c("previous_ring_scheme", "previous_ring_number")],
    row[c("locality", "latitude", "longitude", "coordinate_uncertainty")],
    row[c("circumstances", "colour_marks", "tag_id", "ringer_id")],
    report_remarks = row$remarks
  )
}

bbl_taxa <- function(avibase_id, version) {
  table <- translation_table("bbl", "species", version)
  avibase_id <- unique(avibase_id[!is.na(avibase_id)])
  tibble::tibble(
    avibase_id = avibase_id,
    # The note starts with the BBL name
    vernacular_name = sub(";.*$", "", table$note[match(avibase_id, table$avibase_id)])
  )
}

# The original fields, as a resource that is not part of the standard
bbl_resource <- function(source) {
  fields <- bbl_table("fields")
  description <- gsub("|", " or ", fields$names[match(names(source), fields$column)], fixed = TRUE)
  description <- ifelse(is.na(description), NA, paste("Column", description))
  own <- c(
    file = "File of the record",
    row = "Row of the record in the file, where 1 is the header",
    file_type = "Public data release (public), or banding or recapture file of the Bander Portal",
    table = "Table with the row made from the record",
    id = "`capture_id` or `report_id` of this row",
    left_out = "Reason why no row was made from the record"
  )
  description <- first_given(unname(own[names(source)]), description, "Other column of the file")
  schema <- frictionless::create_schema(source)
  schema$fields <- lapply(seq_along(schema$fields), \(i) {
    list(name = schema$fields[[i]]$name, type = "string", description = description[i])
  })
  list(
    `$schema` = "https://datapackage.org/profiles/2.0/dataresource.json",
    name = "bbl",
    description = "Original records of the Bird Banding Laboratory, all fields as text",
    data = source,
    type = "table",
    schema = schema
  )
}
