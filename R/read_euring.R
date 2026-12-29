#' Read EURING records as a Ringing Data Package
#'
#' Reads a file in the EURING Exchange Code, version 2000+ or 2020, and converts its records into
#' the tables of the Ringing DP standard.
#'
#' The file has one record per line, with 60 fields (2000+) or 64 fields (2020) separated by `|`,
#' and no header or a header with the names of the fields. Records of older, fixed-width versions
#' must be converted to 2000+ first.
#'
#' @section Captures and reports:
#' A EURING file holds every kind of encounter. A bird that was caught and handled by a ringer is a
#' row of `captures`: a ring or mark was added or changed, the bird was released by a ringer, or it
#' died at ringing. All other records are rows of `reports`.
#'
#' The standard groups captures by session, which EURING does not know. One session is made per site
#' and day, without any effort. Do not calculate effort from these sessions. Records at the same
#' coordinates have the same site.
#'
#' @section Conversion:
#' * Species, sex and age are the *concluded* ones, checked by the scheme.
#' * `bird_id` and `ring_number` are the first ring of the bird, also after a ring change, as this
#'   is the only number in the record.
#' * A bird without a metal ring has `ring_action` `none`. Its `ring_number` is the number that the
#'   scheme gave the bird.
#' * A pullus without a catching method was taken in the nest: `catching_method` is `hand`.
#' * In the primary moult, the primary that the species does not have (`X`) is left out and an old
#'   primary of a suspended moult (`V`) is `0`.
#' * A date with an accuracy of up to 6 months becomes an interval in `reports`. A capture keeps its
#'   date, and `capture_remarks` gives the accuracy.
#' * Brood size, pullus age, the state of the moult and other values without a standard column are in
#'   `measurements`.
#' * Codes that the standard keeps are in the `verbatim_*` columns. See [translate_code()] for the
#'   translation of the others.
#'
#' Nothing is lost: the resource `euring` of the package has all fields of all records as text, with
#' the `table` and `id` of the row made from it. It is written with the package.
#'
#' @section Records left out:
#' Some records cannot be a row of the standard: the ring number is not readable in full, the ring
#' was lost before use, or you left out their place in `places`. They stay in `euring`, with the
#' reason in `left_out`, and a warning gives their number.
#'
#' @section Places without a location:
#' The standard needs a point and a radius for every place. The radius can be large, such as that of
#' a region or a country. EURING allows records known only to be in the area of their place code,
#' without the size of this area. When a file has such records, or records without coordinates,
#' `read_euring()` stops and lists their places. Get them with [euring_places()], fill in what is
#' missing, and give them as `places`.
#'
#' @param file Path or URL to the file.
#' @param tz Time zone of the times, which are local times in EURING. Either a name, such as
#'   `"Europe/Zurich"`, or a function of the latitudes and longitudes that returns the names, such
#'   as `\(lat, lon) lutz::tz_lookup_coords(lat, lon)`. By default the time zone is not known. The
#'   standard requires the UTC offset of a time, so then only the dates are kept.
#' @param species Avibase concepts for EURING species codes, as a named vector such as
#'   `c("11390" = "avibase-01234567")`. They come before those of the
#'   [translation table](https://raphaelnussbaumer.com/Ringing-DP/crosswalk/#euring-species-codes),
#'   where some codes have a wider concept, such as a genus for a rare hybrid.
#' @param places Locations of the places that the file does not locate. Either:
#'   * a data frame made with [euring_places()], where you filled in `coordinate_uncertainty`, the
#'     radius of the area in metres, and `latitude` and `longitude` where missing. The records of a
#'     place that you leave incomplete are left out;
#'   * a radius in metres, the same for all places that have coordinates;
#'   * `NA` to leave out all these records.
#'
#'   Locations known from the record are never changed.
#' @param encoding Encoding of the file.
#' @param version Version of the Ringing DP standard to follow. Most European ringing schemes are
#'   only in `"main"`, the unreleased changes copied into this version of the R package.
#' @param ... Metadata of the package, such as `title` or `licenses`. See [create_ringingdp()].
#' @returns A Ringing Data Package object.
#' @seealso [euring_places()] for the places to complete, [validate_euring()] to check the records before the conversion and
#'   [validate_ringingdp()] to check the result.
#' @family read functions
#' @export
#' @examples
#' file <- system.file("euring", "example.psv", package = "ringingdp")
#'
#' # One place is only known by its place code: give the radius of the area
#' places <- euring_places(file)
#' places
#' places$coordinate_uncertainty <- 50000
#'
#' x <- read_euring(file, tz = "Europe/Warsaw", places = places, title = "Invented EURING records")
#' x
#' captures(x)
#'
#' # The original fields
#' frictionless::read_resource(x, "euring")
read_euring <- function(
  file,
  tz = NULL,
  species = NULL,
  places = NULL,
  encoding = "UTF-8",
  version = "main",
  ...
) {
  check_version(version)
  check_places(places, "euring_places")
  records <- euring_records(file, encoding)
  source <- records[setdiff(names(records), "n_fields")]
  row <- euring_rows(records, tz, species, places, version)
  left_out <- euring_left_out(records, row)
  check_places_complete(places, missing_places(records$place_code, row, left_out), "euring_places")
  used <- is.na(left_out)
  capture <- used & row$is_capture

  source$table <- ifelse(used, ifelse(capture, "captures", "reports"), NA)
  source$id <- ifelse(used, paste0("euring-", records$row), NA)
  source$left_out <- left_out
  row$id <- source$id

  x <- create_ringingdp(version, ...)
  if (any(capture)) {
    captured <- euring_sessions(row[capture, ])
    sites(x) <- captured$sites
    sessions(x) <- captured$sessions
    captures(x) <- euring_captures(records[capture, ], captured$rows, version)
    extra <- euring_measurements(records[capture, ], row$id[capture])
    if (nrow(extra) > 0) {
      measurements(x) <- extra
    }
  }
  if (any(used & !capture)) {
    reports(x) <- euring_reports(row[used & !capture, ])
  }
  taxa <- euring_taxa(records$species_concluded[used], row$avibase_id[used], version)
  if (nrow(taxa) > 0) {
    taxa(x) <- taxa
  }
  x$resources <- c(x$resources, list(euring_resource(source)))

  if (any(!used)) {
    reasons <- table(left_out)
    cli::cli_warn(
      c(
        "{sum(!used)} of {nrow(records)} record{?s} {cli::qty(sum(!used))}{?is/are} left out.",
        rlang::set_names(paste0(names(reasons), ": ", reasons), "x"),
        "i" = "See {.field left_out} in the {.field euring} resource."
      ),
      class = "ringingdp_warning_left_out"
    )
  }
  unknown <- unique(records$species_concluded[used & is.na(row$avibase_id)])
  unknown <- setdiff(unknown, c("00000", NA))
  if (length(unknown) > 0) {
    cli::cli_warn(
      c(
        "No Avibase concept for the species code{?s} {.val {unknown}}.",
        "i" = "Use {.arg species} to give one."
      ),
      class = "ringingdp_warning_species"
    )
  }
  problems <- euring_problems(records)
  if (nrow(problems) > 0) {
    cli::cli_warn(
      c(
        "{length(unique(problems$row))} record{?s} break{?s/} the EURING code.",
        "i" = "Use {.fun validate_euring} to list the problems."
      ),
      class = "ringingdp_warning_euring_problems"
    )
  }
  x
}

# Reason why a record cannot be a row of the standard, or missing
euring_left_out <- function(records, row) {
  reason <- rep(NA_character_, nrow(records))
  because <- function(at, text) {
    reason[is.na(reason) & at %in% TRUE] <<- text
  }
  because(!is_euring_record(records), "Wrong number of fields")
  because(records$species_concluded == "99999", "Ring lost or destroyed, no bird")
  because(is.na(row$ring_scheme), "Unknown ringing scheme")
  because(!grepl("^[A-Z0-9]+$", row$ring_number), "Ring number not readable in full")
  because(is.na(row$date), "No valid date")
  because(is.na(row$latitude) | is.na(row$longitude), no_location[1])
  because(is.na(row$coordinate_uncertainty), no_location[2])
  reason
}

no_location <- c("No coordinates", "Accuracy of the coordinates not known")

#' List the places of a EURING file without a location
#'
#' Lists the places that [read_euring()] cannot locate: those without coordinates, and those only
#' known to be in the area of their place code, whose size is not in the file.
#'
#' @inheritParams read_euring
#' @returns A tibble with one row per place code: `place_code`, `locality` (one of the names used
#'   for it), `records` (number of records), `latitude`, `longitude` and `coordinate_uncertainty`.
#'   Fill in the empty cells and give the table to [read_euring()] as `places`. The coordinates are
#'   empty when the file has none, or several, for the place code.
#' @family read functions
#' @export
#' @examples
#' euring_places(system.file("euring", "example.psv", package = "ringingdp"))
euring_places <- function(file, encoding = "UTF-8") {
  records <- euring_records(file, encoding)
  row <- euring_rows(records, NULL, NULL, NULL, "main")
  missing_places(records$place_code, row, euring_left_out(records, row))
}

# The places of the records left out for their location, one row per place code
missing_places <- function(place_code, row, left_out) {
  at <- which(left_out %in% no_location)
  code <- place_code[at]
  codes <- unique(code)
  group <- factor(match(code, codes), seq_along(codes))
  # The coordinates of the place, when its records agree
  only <- function(value) {
    value <- unique(value[!is.na(value)])
    if (length(value) == 1) value else NA_real_
  }
  position <- split(at, group)
  one <- vapply(
    position,
    \(i) length(setdiff(unique(paste(row$latitude[i], row$longitude[i])), "NA NA")) == 1,
    NA,
    USE.NAMES = FALSE
  )
  coordinate <- function(column) {
    value <- vapply(position, \(i) only(row[[column]][i]), numeric(1), USE.NAMES = FALSE)
    ifelse(one, value, NA_real_)
  }
  tibble::tibble(
    place_code = codes,
    locality = row$locality[at][match(codes, code)],
    records = as.integer(table(group)),
    latitude = coordinate("latitude"),
    longitude = coordinate("longitude"),
    coordinate_uncertainty = rep(NA_real_, length(codes))
  )
}

check_places <- function(places, list_with, call = caller_env()) {
  if (is.null(places) || (length(places) == 1 && is.atomic(places) && is.na(places))) {
    return(invisible())
  }
  if (is.data.frame(places)) {
    fits <- all(c("place_code", "coordinate_uncertainty") %in% names(places)) &&
      !anyDuplicated(places$place_code) &&
      all(vapply(
        places[intersect(names(places), c("latitude", "longitude", "coordinate_uncertainty"))],
        \(value) is.numeric(value) || all(is.na(value)),
        NA
      )) &&
      all(places$coordinate_uncertainty >= 1, na.rm = TRUE)
  } else {
    fits <- is.numeric(places) && length(places) == 1 && places >= 1
  }
  if (!fits) {
    cli::cli_abort(
      c(
        "{.arg places} must be a data frame, a radius in metres of at least 1, or {.code NA}.",
        "i" = "A data frame has one row per {.field place_code}, with numbers in
               {.field coordinate_uncertainty} and, if given, {.field latitude} and
               {.field longitude}. Start from {.fun {list_with}}."
      ),
      class = "ringingdp_error_places",
      call = call
    )
  }
}

# Ask for the location of the places that `places` does not mention
check_places_complete <- function(places, missing, list_with, call = caller_env()) {
  if (is.data.frame(places)) {
    missing <- missing[!missing$place_code %in% places$place_code, ]
  } else if (!is.null(places) && is.na(places)) {
    return(invisible())
  }
  if (nrow(missing) == 0) {
    return(invisible())
  }
  lines <- paste0(
    ifelse(is.na(missing$place_code), "no place code", missing$place_code),
    ifelse(is.na(missing$locality), "", paste0(", ", missing$locality)),
    " (", missing$records, " record", ifelse(missing$records == 1, "", "s"), "): ",
    ifelse(is.na(missing$latitude), "no coordinates", "radius of the area not known")
  )
  # The names come from the file and may have braces
  shown <- gsub("}", "}}", gsub("{", "{{", utils::head(lines, 10), fixed = TRUE), fixed = TRUE)
  more <- length(lines) - length(shown)
  cli::cli_abort(
    c(
      "{sum(missing$records)} record{?s} {?has/have} no location: give it with {.arg places}.",
      rlang::set_names(shown, "x"),
      if (more > 0) c("x" = "{more} more place{?s}."),
      "i" = "List the places with {.fun {list_with}}, fill in the radius of each area in metres
             ({.field coordinate_uncertainty}) and the missing coordinates, and use the table as
             {.arg places}.",
      "i" = "Use {.code places = 50000} for a radius of 50 km everywhere, or {.code places = NA} to
             leave these records out."
    ),
    class = "ringingdp_error_places",
    places = missing,
    call = call
  )
}

# Complete the locations of the records with those given by the user
fill_places <- function(latitude, longitude, uncertainty, place_code, places) {
  if (is.data.frame(places)) {
    place <- match(place_code, places$place_code)
    without <- is.na(latitude) | is.na(longitude)
    if (all(c("latitude", "longitude") %in% names(places))) {
      latitude[without] <- places$latitude[place[without]]
      longitude[without] <- places$longitude[place[without]]
    }
    # The accuracy in the record is that of its own coordinates
    without <- without | is.na(uncertainty)
    uncertainty[without] <- places$coordinate_uncertainty[place[without]]
  } else if (is.numeric(places)) {
    uncertainty[is.na(uncertainty)] <- places
  }
  list(latitude = latitude, longitude = longitude, coordinate_uncertainty = uncertainty)
}

# The columns shared by captures and reports, and those needed to make the tables
euring_rows <- function(records, tz, species, places, version) {
  r <- records
  is <- function(column, ...) r[[column]] %in% c(...)
  # validate_euring() reports the unknown codes
  translate <- function(column, concept) {
    withCallingHandlers(
      translate_code(r[[column]], concept, "euring_2020", version = version),
      ringingdp_warning_unknown_code = \(warning) rlang::cnd_muffle(warning)
    )
  }
  scheme <- translate("ringing_scheme", "ringing_scheme")$ring_scheme
  ring <- gsub(".", "", r$identification_number, fixed = TRUE)
  condition <- translate("condition", "condition")
  age <- translate("age_concluded", "age")
  metal <- translate("metal_ring_information", "metal_ring_information")

  avibase_id <- translate("species_concluded", "species")$avibase_id
  own <- match(r$species_concluded, names(species))
  avibase_id[!is.na(own)] <- unname(species[own[!is.na(own)]])

  # A ring, or another mark, added or changed at this encounter
  marked <- is("metal_ring_information", 1:3, 7) | grepl("^.B$", r$other_marks_information)
  changed <- is("metal_ring_information", 5) | grepl("^.E$", r$other_marks_information)
  ringer <- marked | changed | is("condition", 8) | is("circumstances", "08")
  # A pullus in the nest has no catching method
  pullus <- is("age_concluded", 1) | is("age_mentioned", 1)
  handled <- pullus | !r$catching_method %in% c("-", NA)
  marking <- marked & grepl("^-+$", r$elapsed_time)
  catching_method <- translate("catching_method", "catching_method")$catching_method
  catching_method[pullus & ringer & is("catching_method", "-")] <- "hand"

  read_in_field <- is("circumstances", 28:29, 80:89) & condition$vitality != "dead"
  encounter_type <- ifelse(marking, "marking", "found")
  encounter_type[!marking & ringer & handled] <- "recapture"
  encounter_type[!marking & !handled & read_in_field] <- "resighting"

  circumstances <- translate("circumstances", "circumstances")$circumstances
  circumstances[is("circumstances", "00", "01") & condition$vitality == "dead"] <- "found_dead"
  # Taken on purpose, but not by a ringer
  circumstances[is("circumstances", 20) & !ringer] <- "trapped"

  coordinates <- euring_coordinates(r)
  use_old <- is.na(coordinates$latitude) | is.na(coordinates$longitude)
  # Four decimals are about 11 m, less than the second of arc of the old coordinates
  latitude <- ifelse(use_old, round(coordinates$old_latitude, 4), coordinates$latitude)
  longitude <- ifelse(use_old, round(coordinates$old_longitude, 4), coordinates$longitude)
  uncertainty <- translate("accuracy_of_coordinates", "accuracy_of_coordinates")
  uncertainty <- uncertainty$coordinate_uncertainty
  location <- fill_places(latitude, longitude, uncertainty, r$place_code, places)
  latitude <- location$latitude
  longitude <- location$longitude

  date <- euring_date(r)
  tibble::tibble(
    bird_id = paste0(scheme, ":", ring),
    ring_scheme = scheme,
    ring_number = ring,
    ring_action = metal$ring_action,
    encounter_type = encounter_type,
    date = date,
    datetime = euring_datetime(date, r$time, tz, latitude, longitude),
    accuracy_of_date = r$accuracy_of_date,
    locality = ifelse(is.na(r$place_name), r$place_code, r$place_name),
    latitude = latitude,
    longitude = longitude,
    coordinate_uncertainty = location$coordinate_uncertainty,
    avibase_id = avibase_id,
    vitality = condition$vitality,
    released = condition$released,
    circumstances = circumstances,
    circumstances_presumed = is("circumstances_presumed", 1),
    catching_method = catching_method,
    manipulation = translate("manipulated", "manipulated")$manipulation,
    life_stage = age$life_stage,
    calendar_year = age$calendar_year,
    calendar_year_exact = age$calendar_year_exact,
    sex = translate("sex_concluded", "sex")$sex,
    marks = euring_marks(r, version),
    code_system = "euring_2020",
    verbatim_encounter = r$circumstances,
    verbatim_age = r$age_concluded,
    verbatim_sex = r$sex_concluded,
    verbatim_condition = r$condition,
    verbatim_marks = r$other_marks_information,
    remarks = r$remarks,
    is_capture = ringer & handled
  )
}

# Local date and time with the UTC offset, or the date when the time or its zone is not known
euring_datetime <- function(date, time, tz, latitude, longitude) {
  result <- as.character(date)
  timed <- which(grepl("^([01][0-9]|2[0-3])[0-5][0-9]$", time) & !is.na(date))
  if (is.null(tz) || length(timed) == 0) {
    return(result)
  }
  zones <- if (is.function(tz)) tz(latitude[timed], longitude[timed]) else tz
  zones <- rep_len(zones, length(timed))
  for (zone in setdiff(unique(zones), NA)) {
    if (!zone %in% OlsonNames()) {
      cli::cli_abort(
        c(
          "Unknown time zone {.val {zone}}.",
          "i" = "See {.fun OlsonNames} for the names."
        ),
        class = "ringingdp_error_time_zone",
        call = caller_env(2)
      )
    }
    at <- timed[zones %in% zone]
    text <- paste(date[at], time[at])
    moment <- as.POSIXct(text, format = "%Y-%m-%d %H%M", tz = zone)
    # A time skipped by the change to summer time does not exist
    exists <- !is.na(moment) & format(moment, "%Y-%m-%d %H%M") == text
    result[at[exists]] <- as_text(moment[exists])
  }
  result
}

# Marks on the bird after the encounter
euring_marks <- function(records, version) {
  table <- translation_table("euring_2020", "other_marks_type", version)
  code <- records$other_marks_information
  several <- code %in% "MM"
  code[several] <- records$more_other_marks[several]
  code[code %in% c("ZZ", "MM")] <- NA
  unique_codes <- unique(code)
  marks <- vapply(
    unique_codes,
    \(codes) {
      if (is.na(codes)) {
        return(NA_character_)
      }
      starts <- seq(1, nchar(codes), 2)
      types <- substring(codes, starts, starts)
      states <- substring(codes, starts + 1, starts + 1)
      types <- types[states != "D"]
      # OM, OP and OT are other marks
      marks <- ifelse(types == "O", "other", table$marks[match(types, table$code)])
      marks <- unique(marks[!is.na(marks)])
      if (length(marks) > 0) paste(marks, collapse = ",") else NA_character_
    },
    character(1),
    USE.NAMES = FALSE
  )
  marks[match(code, unique_codes)]
}

# One site per position, one session per site and day
euring_sessions <- function(row) {
  position <- paste(row$latitude, row$longitude)
  first <- !duplicated(position)
  sites <- row[first, c("locality", "latitude", "longitude")]
  widest <- tapply(row$coordinate_uncertainty, position, max)
  sites$coordinate_uncertainty <- as.numeric(widest[position[first]])
  sites$site_id <- make.unique(readable_id(sites$locality), sep = "-")
  row$site_id <- sites$site_id[match(position, position[first])]
  row$session_id <- paste0(row$site_id, "_", row$date)
  sessions <- row[!duplicated(row$session_id), c("session_id", "site_id")]
  sessions$start_datetime <- as.character(row$date[!duplicated(row$session_id)])
  list(sites = sites, sessions = sessions, rows = row)
}

# Lower-case letters and hyphens, the same on every platform: "Wyspa Mewiarz" gives "wyspa-mewiarz"
readable_id <- function(text) {
  id <- chartr(letters_with_accent, letters_plain, tolower(enc2utf8(text)))
  id <- gsub("\u00df", "ss", gsub("\u00e6", "ae", gsub("\u0153", "oe", id)))
  id <- gsub("^-+|-+$", "", gsub("[^a-z0-9]+", "-", gsub("'", "", id)))
  ifelse(is.na(id) | id == "", "site", id)
}

letters_with_accent <- paste0(
  "\u00e0\u00e1\u00e2\u00e3\u00e4\u00e5\u00e7\u00e8\u00e9\u00ea\u00eb\u00ec\u00ed\u00ee",
  "\u00ef\u00f0\u00f1\u00f2\u00f3\u00f4\u00f5\u00f6\u00f8\u00f9\u00fa\u00fb\u00fc\u00fd",
  "\u00ff\u0101\u0103\u0105\u0107\u0109\u010b\u010d\u010f\u0111\u0113\u0115\u0117\u0119",
  "\u011b\u011d\u011f\u0121\u0123\u0125\u0127\u0129\u012b\u012d\u012f\u0131\u0135\u0137",
  "\u013a\u013c\u013e\u0140\u0142\u0144\u0146\u0148\u014d\u014f\u0151\u0155\u0157\u0159",
  "\u015b\u015d\u015f\u0161\u0163\u0165\u0167\u0169\u016b\u016d\u016f\u0171\u0173\u0175",
  "\u0177\u017a\u017c\u017e\u0219\u021b"
)
letters_plain <- paste0(
  "aaaaaaceeeeiii",
  "idnoooooouuuuy",
  "yaaaccccddeeee",
  "egggghhiiiiijk",
  "lllllnnnooorrr",
  "sssstttuuuuuuw",
  "yzzzst"
)

common_columns <- c(
  "bird_id",
  "ring_scheme",
  "ring_number",
  "ring_action",
  "encounter_type",
  "datetime",
  "avibase_id",
  "vitality",
  "released",
  "manipulation",
  "life_stage",
  "calendar_year",
  "calendar_year_exact",
  "sex",
  "catching_method",
  "marks",
  "code_system",
  "verbatim_encounter",
  "verbatim_age",
  "verbatim_sex",
  "verbatim_condition",
  "verbatim_marks"
)

euring_captures <- function(records, row, version) {
  r <- records
  translate <- function(column, concept = column) {
    withCallingHandlers(
      translate_code(r[[column]], concept, "euring_2020", version = version)[[2]],
      ringingdp_warning_unknown_code = \(warning) rlang::cnd_muffle(warning)
    )
  }
  # Primaries from the inside; the tenth does not exist in some species
  moult <- gsub("V", "0", sub("X$", "", r$primary_moult), fixed = TRUE)
  moult[!grepl("^[0-5]{9,10}$", moult)] <- NA
  brood_patch <- ifelse(r$brood_patch %in% as.character(0:5), r$brood_patch, NA)
  scale <- function(value, name) ifelse(is.na(value), NA, name)
  accuracy <- c("1 day", "3 days", "1 week", "2 weeks", "6 weeks", "3 months", "6 months")
  accuracy <- c(paste("accurate to", accuracy), "accurate to some years", "accuracy not known")
  accuracy <- accuracy[match(r$accuracy_of_date, 1:9)]
  remarks <- ifelse(is.na(accuracy), NA, paste0("Date: ", accuracy, "."))

  tibble::tibble(
    capture_id = row$id,
    session_id = row$session_id,
    row[common_columns],
    # How a sex was determined says nothing when the sex is unknown
    sex_method = ifelse(row$sex %in% c("male", "female"), translate("sexing_method"), NA),
    wing = r$wing_length,
    wing_method = scale(r$wing_length, "maximum_chord"),
    # The third primary from the outside is the eighth from the inside
    p8 = r$third_primary,
    tarsus = r$tarsus,
    tarsus_method = translate("tarsus_method"),
    bill = r$bill_length,
    bill_method = translate("bill_method"),
    head = r$total_head_length,
    tail = r$tail_length,
    mass = r$mass,
    fat_score = r$fat_score,
    fat_scale = translate("fat_score_method"),
    muscle_score = r$pectoral_muscle_score,
    muscle_scale = scale(r$pectoral_muscle_score, "euring"),
    brood_patch = brood_patch,
    brood_patch_scale = scale(brood_patch, "euring"),
    primary_moult = moult,
    capture_remarks = ifelse(
      is.na(remarks) | is.na(row$remarks),
      ifelse(is.na(remarks), row$remarks, remarks),
      paste(row$remarks, remarks)
    )
  )
}

# Values without a column in captures
euring_measurements <- function(records, capture_id) {
  r <- records
  brood_size <- suppressWarnings(as.integer(r$brood_size))
  # 50 is added when more than one female lays in the nest
  brood_size <- ifelse(brood_size > 50, brood_size - 50, brood_size)
  brood_size[brood_size %in% 0 | r$brood_size %in% "99"] <- NA
  pullus_age <- suppressWarnings(as.integer(r$pullus_age))
  pullus_age[pullus_age %in% 99] <- NA
  moult <- c(
    J = "juvenile_plumage",
    P = "partial_post_juvenile",
    M = "flight_feathers",
    B = "body",
    X = "none"
  )
  values <- list(
    moult = unname(moult[r$moult]),
    hind_claw = r$hind_claw,
    tail_difference = r$tail_difference,
    plumage_code = r$plumage_code,
    old_greater_coverts = r$old_greater_coverts,
    brood_size = brood_size,
    pullus_age = pullus_age
  )
  units <- c(hind_claw = "mm", tail_difference = "mm", pullus_age = "days")
  tables <- lapply(names(values), \(type) {
    given <- !is.na(values[[type]])
    tibble::tibble(
      capture_id = capture_id[given],
      measurement_type = rep(type, sum(given)),
      value = as.character(values[[type]][given]),
      unit = rep(unname(units[type]), sum(given))
    )
  })
  do.call(rbind, tables)
}

euring_reports <- function(row) {
  days <- c(1, 3, 7, 14, 42, 91, 182)[match(row$accuracy_of_date, 1:7)]
  interval <- !is.na(days)
  row$datetime[interval] <- paste0(row$date - days, "/", row$date + days)[interval]
  # Only the year when the date is wrong by some years
  vague <- row$accuracy_of_date %in% 8
  row$datetime[vague] <- format(row$date[vague], "%Y")
  tibble::tibble(
    report_id = row$id,
    row[common_columns],
    row[c("locality", "latitude", "longitude", "coordinate_uncertainty")],
    row[c("circumstances", "circumstances_presumed")],
    report_remarks = row$remarks
  )
}

euring_taxa <- function(code, avibase_id, version) {
  table <- translation_table("euring_2020", "species", version)
  first <- !duplicated(avibase_id) & !is.na(avibase_id)
  note <- table$note[match(code[first], table$code)]
  # The note starts with the EURING name, and gives the name in Clements when it is another one
  renamed <- grepl("; [^;]+ in Clements$", note)
  name <- ifelse(renamed, sub("^.*; ([^;]+) in Clements$", "\\1", note), sub(";.*$", "", note))
  # The name of a concept given by the user is not known
  name[!avibase_id[first] %in% table$avibase_id] <- NA
  tibble::tibble(
    avibase_id = avibase_id[first],
    scientific_name = name,
    checklist = ifelse(is.na(name), NA, "eBird/Clements v2026")
  )
}

# The original fields, as a resource that is not part of the standard
euring_resource <- function(source) {
  fields <- euring_fields()
  description <- c(
    fields$name[match(names(source), fields$column)]
  )
  description[names(source) == "row"] <- "Line of the record in the EURING file"
  description[names(source) == "table"] <- "Table with the row made from the record"
  description[names(source) == "id"] <- "`capture_id` or `report_id` of this row"
  description[names(source) == "left_out"] <- "Reason why no row was made from the record"
  source$row <- as.character(source$row)
  schema <- frictionless::create_schema(source)
  schema$fields <- lapply(seq_along(schema$fields), \(i) {
    field <- schema$fields[[i]]
    list(name = field$name, type = "string", description = description[i])
  })
  list(
    `$schema` = "https://datapackage.org/profiles/2.0/dataresource.json",
    name = "euring",
    description = "Original EURING records, all fields as text",
    data = source,
    type = "table",
    schema = schema
  )
}
