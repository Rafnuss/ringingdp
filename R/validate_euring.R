# Records of the EURING Exchange Code: read the file, and check each record against the code.
# The fields are in inst/euring/fields.csv, the code tables in inst/euring/codes/.

#' Check a file of EURING records
#'
#' Checks each record of a file in the EURING Exchange Code, version 2000+ or 2020, and lists every
#' problem. It checks the format of the fields, the codes, and fields that contradict each other.
#'
#' Level `error` is a record that breaks the code. Level `warning` is a record that is allowed but
#' probably wrong.
#'
#' The checks look at one record at a time. To find contradictions between the records of a bird,
#' such as a recovery before the ringing, and unusual wing lengths and masses, use
#' [read_euring()] and then [validate_ringingdp()].
#'
#' Place codes are checked for their format only.
#'
#' @inheritParams read_euring
#' @param quiet If `TRUE`, do not print the summary.
#' @returns A [tibble::tibble()] with one row per problem, invisibly. `row` is the line of the file.
#' @family validation functions
#' @export
#' @examples
#' file <- system.file("euring", "example.psv", package = "ringingdp")
#' problems <- validate_euring(file)
#' problems
validate_euring <- function(file, encoding = "UTF-8", quiet = FALSE) {
  problems <- euring_problems(euring_records(file, encoding))
  if (!quiet) {
    if (nrow(problems) == 0) {
      cli::cli_alert_success("The EURING records are valid.")
    }
    groups <- interaction(problems$level, problems$field, problems$message, drop = TRUE)
    for (group in split(problems, groups)) {
      rows <- unique(group$row)
      cli::cli_bullets(rlang::set_names(
        cli::format_inline(
          "{.field {group$field[1]}}: {group$message[1]} (row{?s} {cli::cli_vec(rows, list('vec-trunc' = 5))})"
        ),
        if (group$level[1] == "error") "x" else "!"
      ))
    }
  }
  invisible(problems)
}

euring_fields <- function() {
  readr::read_csv(
    system.file("euring", "fields.csv", package = "ringingdp"),
    col_types = readr::cols(.default = "c", required = "l"),
    progress = FALSE
  )
}

# The codes of the 2020 table of a name
euring_codes <- function(name) {
  codes <- readr::read_csv(
    system.file("euring", "codes", paste0(name, ".csv"), package = "ringingdp"),
    col_types = readr::cols(.default = "c"),
    na = "",
    progress = FALSE
  )
  codes$code[!is.na(codes$euring_2020) | !is.na(codes$euring_2000plus)]
}

# One row per record, as text, with `row` (the line of the file) and `n_fields`. The fields of a
# record with a wrong number of fields are not known, so they stay empty.
euring_records <- function(file, encoding = "UTF-8", call = caller_env()) {
  lines <- readr::read_lines(
    file,
    locale = readr::locale(encoding = encoding),
    na = character(),
    progress = FALSE
  )
  fields <- euring_fields()
  rows <- which(trimws(lines) != "")
  if (length(rows) > 0 && grepl("^\"?ringing[ _]scheme", lines[rows[1]], ignore.case = TRUE)) {
    rows <- rows[-1]
  }
  # strsplit() drops an empty last field
  cells <- strsplit(paste0(lines[rows], "|."), "|", fixed = TRUE)
  cells <- lapply(cells, \(cell) cell[-length(cell)])
  n_fields <- lengths(cells)
  if (length(rows) == 0 || !any(n_fields %in% c(60, 64))) {
    cli::cli_abort(
      c(
        "{.file {file}} has no records of the EURING Exchange Code 2000+ or 2020.",
        "i" = "A record has 60 fields (2000+) or 64 fields (2020), separated by {.val |}."
      ),
      class = "ringingdp_error_not_euring",
      call = call
    )
  }
  cells[!n_fields %in% c(60, 64)] <- list(character())
  text <- vapply(cells, \(cell) c(cell, rep("", 64 - length(cell))), character(64))
  text <- t(text)
  text[trimws(text) == ""] <- NA
  colnames(text) <- fields$column
  records <- tibble::as_tibble(text)
  records$row <- rows
  records$n_fields <- n_fields
  records
}

is_euring_record <- function(records) {
  records$n_fields %in% c(60, 64)
}

# Coordinates of both systems, in decimal degrees
euring_coordinates <- function(records) {
  text <- records$geographical_coordinates
  number <- function(first, last) suppressWarnings(as.numeric(substr(text, first, last)))
  sign <- function(position) ifelse(substr(text, position, position) == "-", -1, 1)
  decimal <- function(column) suppressWarnings(as.numeric(records[[column]]))
  tibble::tibble(
    latitude = decimal("latitude"),
    longitude = decimal("longitude"),
    old_latitude = sign(1) * (number(2, 3) + number(4, 5) / 60 + number(6, 7) / 3600),
    old_longitude = sign(8) * (number(9, 11) + number(12, 13) / 60 + number(14, 15) / 3600)
  )
}

euring_date <- function(records) {
  as.Date(records$date, format = "%d%m%Y")
}

euring_problems <- function(records) {
  fields <- euring_fields()
  found <- list()
  add <- function(at, field, message, level = "error") {
    rows <- records$row[which(at)]
    found[[length(found) + 1]] <<- tibble::tibble(
      level = rep(level, length(rows)),
      row = rows,
      field = rep(field, length(rows)),
      message = rep(message, length(rows))
    )
  }
  whole <- is_euring_record(records)
  add(!whole, "record", "must have 60 fields (2000+) or 64 fields (2020)")
  records <- records[whole, ]

  # Each field
  for (i in seq_len(nrow(fields))) {
    column <- fields$column[i]
    value <- records[[column]]
    fits <- rep(TRUE, length(value))
    if (fields$required[i]) {
      add(is.na(value), column, "is required")
    }
    if (!is.na(fields$pattern[i])) {
      fits <- is.na(value) | grepl(paste0("^(?:", fields$pattern[i], ")$"), value, perl = TRUE)
      add(!fits, column, "does not have the format of the field")
    }
    if (!is.na(fields$codes[i])) {
      known <- value %in% c(NA, euring_codes(fields$codes[i]))
      # A hyphen can mean that the field does not apply
      known <- known | (value %in% "-" & grepl("-", fields$pattern[i], fixed = TRUE))
      add(fits & !known, column, "is not a code of the field")
    }
  }

  r <- records
  is <- function(column, ...) r[[column]] %in% c(...)
  given <- function(column) !is.na(r[[column]])

  # Fields with a code of their own
  species <- translation_table("euring_2020", "species", "main")$code
  for (column in c("species_mentioned", "species_concluded")) {
    unknown <- grepl("^[0-9]{5}$", r[[column]]) & !r[[column]] %in% species
    add(unknown, column, "is not in the EURING species list")
  }
  marks <- r$other_marks_information
  known <- marks %in% c(NA, euring_codes("other_marks_special")) |
    (substr(marks, 1, 1) %in% euring_codes("other_marks_type") &
      substr(marks, 2, 2) %in% euring_codes("other_marks_state"))
  add(!known & grepl("^[A-Z][A-Z-]$", marks), "other_marks_information", "is not a code of the field")
  ring <- r$identification_number
  add(
    nchar(ring) %in% 10 & grepl("\\.[^.]+\\.", ring),
    "identification_number",
    "must have its dots in one place, before the last group of digits"
  )
  date <- euring_date(r)
  add(grepl("^[0-9]{8}$", r$date) & is.na(date), "date", "is not a real date")
  add(!is.na(date) & date > Sys.Date() + 1, "date", "is in the future")
  coordinates <- euring_coordinates(r)
  add(abs(coordinates$latitude) > 90, "latitude", "must be between -90 and 90")
  add(abs(coordinates$longitude) > 180, "longitude", "must be between -180 and 180")

  # Fields that contradict each other
  pullus <- is("age_mentioned", "1") | is("age_concluded", "1")
  add(pullus & !is("status", "-"), "status", "must be a hyphen for a pullus")
  for (column in c("brood_size", "pullus_age", "accuracy_of_pullus_age")) {
    add(!pullus & grepl("[^-]", r[[column]]) & given(column), column, "is only for a pullus")
  }
  # A bird first marked without a metal ring keeps its number `NMR...` when it gets one, and `A0`
  # is then used in all its records
  add(
    is("primary_identification_method", "A0") &
      is("metal_ring_information", "0") &
      !startsWith(r$identification_number, "NMR"),
    "metal_ring_information",
    "says that there is no metal ring, but the bird is identified by one"
  )
  add(
    given("latitude") & given("geographical_coordinates") & !grepl("^\\.+$", r$geographical_coordinates),
    "geographical_coordinates",
    "must be 15 dots when latitude and longitude are given"
  )
  add(
    abs(coordinates$latitude - coordinates$old_latitude) > 0.02 |
      abs(coordinates$longitude - coordinates$old_longitude) > 0.02,
    "geographical_coordinates",
    "is another place than latitude and longitude"
  )
  add(given("latitude") != given("longitude"), "latitude", "must be given together with longitude")
  add(
    is("circumstances", "28", 81:83) & !is("catching_method", "-"),
    "catching_method",
    "must be a hyphen for a mark read in the field",
    "warning"
  )
  measured <- list(
    bill_method = "bill_length",
    tarsus_method = "tarsus",
    fat_score_method = "fat_score"
  )
  for (method in names(measured)) {
    add(given(measured[[method]]) & !given(method), method, paste("is required with", measured[[method]]))
  }
  scores <- vapply(
    strsplit(gsub("[^0-9]", "", r$primary_moult), ""),
    \(score) sum(as.numeric(score)),
    numeric(1)
  )
  add(
    given("primary_moult") & suppressWarnings(as.numeric(r$primary_score)) != scores,
    "primary_score",
    "is not the sum of the primary moult"
  )

  problems <- do.call(rbind, found)
  problems[order(problems$row), ]
}
