# Records of the North American Bird Banding Laboratory (BBL): read the files of the public data
# release and of the Bander Portal as one table of text. The headers are in inst/bbl/fields.csv.

bbl_table <- function(name) {
  readr::read_csv(
    system.file("bbl", paste0(name, ".csv"), package = "ringingdp"),
    col_types = readr::cols(.default = "c"),
    na = "",
    progress = FALSE
  )
}

# The columns of a file, with the names used here. The headers of the Bander Portal change with the
# version of its template, so only their letters and digits count.
bbl_rename <- function(data, fields) {
  plain <- function(text) gsub("[^a-z0-9]", "", tolower(text))
  names <- strsplit(fields$names, "|", fixed = TRUE)
  known <- stats::setNames(rep(fields$column, lengths(names)), plain(unlist(names)))
  column <- unname(known[plain(names(data))])
  # Two headers with the same meaning: the second one stays as an unknown column
  column[duplicated(column)] <- NA
  other <- is.na(column)
  column[other] <- gsub("^_+|_+$", "", gsub("[^a-z0-9]+", "_", tolower(names(data)[other])))
  column[column == ""] <- "column"
  stats::setNames(data, make.unique(column, sep = "_"))
}

bbl_read_csv <- function(file, encoding) {
  data <- readr::read_csv(
    file,
    col_types = readr::cols(.default = "c"),
    locale = readr::locale(encoding = encoding),
    na = "",
    name_repair = "minimal",
    progress = FALSE
  )
  empty <- rowSums(!is.na(data)) == 0
  data$row_in_file <- seq_len(nrow(data)) + 1L
  data[!empty, ]
}

# One row per record, as text, with `file`, `row` (1 is the header) and `file_type`
bbl_records <- function(file, encoding = "UTF-8", call = caller_env()) {
  fields <- bbl_table("fields")
  tables <- lapply(file, \(path) {
    if (grepl("\\.xlsx?$", path, ignore.case = TRUE)) {
      cli::cli_abort(
        c("{.file {path}} is an Excel file.", "i" = "Save its sheet as CSV first."),
        class = "ringingdp_error_not_bbl",
        call = call
      )
    }
    data <- bbl_read_csv(path, encoding)
    row <- data$row_in_file
    data$row_in_file <- NULL
    headers <- names(data)
    data <- bbl_rename(data, fields)
    has <- function(...) all(c(...) %in% names(data))
    dated <- has("event_year") || has("event_date")
    type <- if (has("band", "event_type", "species") && dated) {
      "public"
    } else if (has("band", "disposition") && dated && any(grepl("^Recap", headers, TRUE))) {
      "recapture"
    } else if (has("band", "disposition") && dated) {
      "banding"
    }
    if (is.null(type)) {
      cli::cli_abort(
        c(
          "{.file {path}} is not a file of the BBL that {.pkg ringingdp} knows.",
          "i" = "It must be a CSV file of the public data release, with columns such as
                 {.field EVENT_TYPE} and {.field BAND}, or of the Bander Portal, with columns such as
                 {.field Band Number}, {.field Disposition} and {.field Banding Year}."
        ),
        class = "ringingdp_error_not_bbl",
        call = call
      )
    }
    tibble::tibble(file = rep(basename(path), nrow(data)), row = row, file_type = type, data)
  })
  extra <- unique(unlist(lapply(tables, names)))
  columns <- c("file", "row", "file_type", intersect(fields$column, extra))
  columns <- union(columns, extra)
  tables <- lapply(tables, \(data) {
    data[setdiff(columns, names(data))] <- NA_character_
    data[columns]
  })
  records <- do.call(rbind, tables)
  # The columns of the files. The others are added empty, to use them without a check.
  attr(records, "columns") <- columns
  records[setdiff(fields$column, columns)] <- NA_character_
  for (column in setdiff(names(records), c("row", "remarks"))) {
    value <- trimws(as.character(records[[column]]))
    value[value == ""] <- NA
    records[[column]] <- value
  }
  # Spreadsheets drop the zeros at the start of a code
  pad <- function(column, width) {
    value <- records[[column]]
    short <- grepl("^[0-9]+$", value) & nchar(value) < width
    value[short] <- formatC(as.integer(value[short]), width = width, flag = "0")
    records[[column]] <<- value
  }
  pad("species", 4)
  for (column in c("extra_info", "how_obtained", "present_condition", "event_month", "event_day")) {
    pad(column, 2)
  }
  pad("event_year", 4)
  for (column in grep("_marker_[1-3]_type$", names(records), value = TRUE)) {
    pad(column, 2)
  }
  portal <- records$file_type != "public"
  records$species <- toupper(records$species)
  # The portal has the status and the extra information in one field, such as 318
  status <- records$bird_status
  both <- portal & is.na(records$extra_info) & nchar(status) %in% 3
  records$status_code <- ifelse(both, substr(status, 1, 1), status)
  records$extra_code <- ifelse(both, substr(status, 2, 3), records$extra_info)
  records
}

# Locations of the Bander Portal, one row per location ID, or no row without a file
bbl_locations <- function(locations, encoding = "UTF-8", call = caller_env()) {
  fields <- bbl_table("location_fields")
  if (is.null(locations)) {
    data <- tibble::tibble(location = character())
  } else {
    data <- if (is.data.frame(locations)) {
      tibble::as_tibble(lapply(locations, as.character))
    } else {
      bbl_read_csv(locations, encoding)
    }
    data <- bbl_rename(data, fields)
    if (!"location" %in% names(data)) {
      cli::cli_abort(
        "{.arg locations} must have a column {.field Bander Location ID}.",
        class = "ringingdp_error_not_bbl",
        call = call
      )
    }
  }
  data[setdiff(fields$column, names(data))] <- NA_character_
  number <- function(column) suppressWarnings(as.numeric(data[[column]]))
  or_zero <- function(value) ifelse(is.na(value), 0, value)
  degrees <- function(axis, negative) {
    part <- function(name) number(paste0(axis, "_", name))
    value <- part("deg") + or_zero(part("min")) / 60 + or_zero(part("sec")) / 3600
    ifelse(toupper(data[[paste0(axis, "_hem")]]) %in% negative, -value, value)
  }
  latitude <- number("latitude")
  longitude <- number("longitude")
  without <- is.na(latitude) | is.na(longitude)
  latitude[without] <- round(degrees("lat", "S")[without], 5)
  longitude[without] <- round(degrees("lon", "W")[without], 5)
  name <- ifelse(is.na(data$description), data$nearest_place, data$description)
  tibble::tibble(
    location = data$location,
    latitude = latitude,
    longitude = longitude,
    coordinate_precision = data$coordinate_precision,
    locality = ifelse(is.na(name), data$location, name)
  )
}

# Band number as in the standard: without separator, and with the letter of a hummingbird band. A
# number that is not of this scheme, or not complete, is missing.
bbl_band <- function(text) {
  band <- toupper(gsub("[ -]", "", as.character(text)))
  letters <- bbl_table("hummingbird_prefix")
  letter <- letters$letter[match(substr(band, 1, 4), letters$prefix)]
  hummingbird <- grepl("^[0-9]{9}$", band) & !is.na(letter)
  band[hummingbird] <- paste0(letter, substr(band, 5, 9))[hummingbird]
  known <- grepl("^[0-9]{9}$", band) |
    (grepl("^[A-Z][0-9]{5}$", band) & substr(band, 1, 1) %in% letters$letter) |
    # The public data release has another number for each band
    grepl("^B[0-9]{11}$", band)
  band[!known] <- NA
  as.character(band)
}

# Ring of another scheme on a recaptured or reported bird, such as "AR C 04123", without separators.
# It has letters and digits, but is not a hummingbird band with a wrong letter. Other numbers can be
# bands with a typing error, so they stay missing.
bbl_foreign_ring <- function(records) {
  ring <- toupper(gsub("[ .-]", "", as.character(records$band)))
  encounter <- records$file_type == "recapture" | records$event_type %in% c("E", "3")
  foreign <- encounter & is.na(bbl_band(records$band)) &
    grepl("^[A-Z0-9]{4,}$", ring) & grepl("[A-Z]", ring) & grepl("[0-9]{3}", ring) &
    !grepl("^[A-Z][0-9]{1,5}$", ring)
  ring[!foreign] <- NA
  ring
}

# The other bands of a record, as a list
bbl_other_bands <- function(records) {
  bands <- strsplit(records$other_bands, "[;,| ]+")
  of <- rep(seq_along(bands), lengths(bands))
  band <- bbl_band(unlist(bands))
  known <- !is.na(band)
  unname(split(band[known], factor(of[known], seq_along(bands))))
}

# The first band of the bird of each record: a bird keeps its identity when its band is replaced, or
# when it gets a second one
bbl_first_band <- function(records) {
  r <- records
  band <- bbl_band(r$band)
  replaced <- bbl_band(r$replaced_band)
  original <- bbl_band(r$original_band)
  first_of_two <- r$disposition %in% "D"
  others <- bbl_other_bands(r)
  # `newer` was put on the bird after `older`
  older <- c(ifelse(first_of_two, band, replaced), original, rep(original, lengths(others)))
  newer <- c(ifelse(first_of_two, replaced, band), band, unlist(others))
  link <- !is.na(older) & !is.na(newer) & older != newer
  parent <- stats::setNames(older[link], newer[link])
  parent <- parent[!duplicated(names(parent))]
  first <- band
  # Longer chains are errors that go around in circles
  for (step in 1:20) {
    before <- unname(parent[first])
    change <- !is.na(before)
    if (!any(change)) break
    first[change] <- before[change]
  }
  first
}

# Dates, with the codes of the BBL for inexact dates: `date` when the day is known, `text` as in the
# standard and `remark`. All are missing when the date is not valid.
bbl_dates <- function(records) {
  part <- function(value) suppressWarnings(as.integer(value))
  year <- part(records$event_year)
  month <- part(records$event_month)
  day <- part(records$event_day)
  # One field with the whole date
  us <- "^([0-9]{1,2})/([0-9]{1,2})/([0-9]{4})$"
  iso <- "^([0-9]{4})-([0-9]{1,2})-([0-9]{1,2})$"
  whole <- is.na(records$event_year) & is.na(records$event_month) & is.na(records$event_day)
  at <- which(whole & grepl(us, records$event_date))
  month[at] <- part(sub(us, "\\1", records$event_date[at]))
  day[at] <- part(sub(us, "\\2", records$event_date[at]))
  year[at] <- part(sub(us, "\\3", records$event_date[at]))
  at <- which(whole & grepl(iso, records$event_date))
  year[at] <- part(sub(iso, "\\1", records$event_date[at]))
  month[at] <- part(sub(iso, "\\2", records$event_date[at]))
  day[at] <- part(sub(iso, "\\3", records$event_date[at]))

  known_year <- !year %in% c(NA, 0, 9999)
  in_year <- month %in% 1:12
  month_text <- sprintf("%04d-%02d", year, month)
  date <- as.Date(ifelse(
    known_year & in_year & day %in% 1:31,
    paste0(month_text, sprintf("-%02d", day)),
    NA
  ), format = "%Y-%m-%d")
  text <- as.character(date)
  put <- function(at, value) {
    at <- which(at & known_year)
    text[at] <<- rep_len(value, length(year))[at]
  }
  between <- function(start, end) paste0(year, start, "/", year, end)
  put(in_year & day %in% 41, paste0(month_text, "-01/", month_text, "-10"))
  put(in_year & day %in% 42, paste0(month_text, "-11/", month_text, "-20"))
  # The last day of the month
  next_month <- ifelse(in_year, year * 12 + month, NA)
  last <- as.Date(sprintf("%04d-%02d-01", next_month %/% 12, next_month %% 12 + 1), optional = TRUE)
  put(in_year & day %in% 43, paste0(month_text, "-21/", last - 1))
  put(in_year & day %in% c(45, 99), month_text)
  put(month %in% 99 | (in_year & day %in% 51:81), sprintf("%04d", year))
  put(month %in% 82, between("-06-21", "-09-21"))
  put(month %in% 83, between("-03-20", "-06-20"))
  put(month %in% 92, paste0(year - 1, "-12-21/", year, "-03-19"))
  put(month %in% 93, between("-09-22", "-12-20"))
  put(month %in% 94, paste0(year, "-09-01/", year + 1, "-03-31"))
  remark <- rep(NA_character_, length(year))
  letter <- in_year & day %in% 51:81
  remark[letter] <- paste0("Date of the letter: ", month_text, sprintf("-%02d", day - 50L))[letter]
  remark[in_year & day %in% 45] <- "In a special hunting season"
  tibble::tibble(date = date, text = text, remark = remark)
}
