example_file <- function() system.file("euring", "example.psv", package = "ringingdp")

# Read the first capture of the example with some fields changed
read_changed <- function(..., line = 1, read = read_euring) {
  changes <- list(...)
  records <- readr::read_lines(example_file())
  cells <- strsplit(paste0(records[line], "|."), "|", fixed = TRUE)[[1]][1:64]
  cells[match(names(changes), euring_fields()$column)] <- as.character(unlist(changes))
  file <- withr::local_tempfile(lines = enc2utf8(paste(cells, collapse = "|")))
  read(file)
}

source_records <- function(x) {
  x$resources[[match("euring", frictionless::resource_names(x))]]$data
}

test_that("read_euring() gives a valid package", {
  skip_without_json()
  expect_warning(
    x <- read_euring(
      example_file(),
      tz = "Europe/Warsaw",
      places = NA,
      title = "Test",
      licenses = list(list(name = "CC0-1.0")),
      contributors = list(list(title = "Test"))
    ),
    class = "ringingdp_warning_left_out"
  )
  expect_equal(nrow(validate_ringingdp(x, quiet = TRUE)), 0)
  # Every record is a row, or has a reason
  source <- source_records(x)
  expect_equal(nrow(source), 14)
  expect_setequal(na.omit(source$id), c(captures(x)$capture_id, reports(x)$report_id))
  expect_equal(is.na(source$id), !is.na(source$left_out))
})

test_that("the original records are written and read back", {
  directory <- withr::local_tempdir()
  x <- suppressWarnings(read_euring(example_file(), places = NA))
  write_ringingdp(x, directory)
  y <- read_ringingdp(file.path(directory, "datapackage.json"))
  source <- suppressMessages(frictionless::read_resource(y, "euring"))
  expect_equal(as.data.frame(source), as.data.frame(source_records(x)), ignore_attr = TRUE)
})

test_that("birds handled by a ringer are captures, the others reports", {
  # Field reading of a metal ring
  x <- read_changed(circumstances = "28", condition = "7", metal_ring_information = "4",
    other_marks_information = "ZZ", catching_method = "-", elapsed_time = "00010")
  expect_equal(reports(x)$encounter_type, "resighting")
  # Caught by someone else
  x <- read_changed(condition = "7", metal_ring_information = "4", other_marks_information = "ZZ",
    elapsed_time = "00010")
  expect_equal(reports(x)$encounter_type, "found")
  expect_equal(reports(x)$circumstances, "trapped")
  # Ringed, then caught again
  expect_equal(captures(read_changed())$encounter_type, "marking")
  x <- read_changed(metal_ring_information = "4", other_marks_information = "BC",
    elapsed_time = "00010")
  expect_equal(captures(x)$encounter_type, "recapture")
  # Found, without details
  x <- read_changed(circumstances = "01", condition = "2", metal_ring_information = "4",
    other_marks_information = "ZZ", catching_method = "-", elapsed_time = "00010")
  expect_equal(reports(x)$circumstances, "found_dead")
})

test_that("a pullus without a catching method was taken by hand", {
  x <- read_changed(age_mentioned = "1", age_concluded = "1", status = "-", catching_method = "-",
    brood_size = "54", pullus_age = "09")
  expect_equal(captures(x)$catching_method, "hand")
  expect_equal(captures(x)$life_stage, "pullus")
  values <- setNames(measurements(x)$value, measurements(x)$measurement_type)
  expect_equal(values[["brood_size"]], "4")
  expect_equal(values[["pullus_age"]], "9")
})

test_that("a bird without a metal ring keeps the number of the scheme", {
  x <- read_changed(primary_identification_method = "B0", identification_number = "NMR0000012",
    metal_ring_information = "0")
  expect_equal(captures(x)$ring_action, "none")
  expect_equal(captures(x)$ring_number, "NMR0000012")
})

test_that("the third primary is p8", {
  x <- read_changed(third_primary = "084.5")
  expect_equal(as.numeric(captures(x)$p8), 84.5)
  expect_false("third_primary" %in% measurements(x)$measurement_type)
})

test_that("the moult letter becomes a word", {
  moult <- function(letter) {
    x <- read_changed(moult = letter)
    if (!"measurements" %in% frictionless::resource_names(x)) {
      return(NULL)
    }
    values <- measurements(x)
    values$value[values$measurement_type == "moult"]
  }
  expect_equal(moult("P"), "partial_post_juvenile")
  expect_equal(moult("X"), "none")
  expect_length(moult("U"), 0)
})

test_that("primary moult is adapted to the standard", {
  moult <- function(value) {
    captures(read_changed(primary_moult = value, primary_score = ""))$primary_moult
  }
  expect_equal(moult("555543210X"), "555543210")
  expect_equal(moult("55VV432100"), "5500432100")
})

test_that("times need a time zone", {
  time <- function(..., tz = NULL) {
    captures(read_changed(..., read = \(file) read_euring(file, tz = tz)))$datetime
  }
  expect_equal(time(date = "01072020", time = "0730"), "2020-07-01")
  expect_equal(time(date = "01072020", time = "0730", tz = "Europe/Warsaw"), "2020-07-01T07:30:00+02:00")
  expect_equal(
    time(date = "01072020", time = "0730", tz = \(lat, lon) rep("Africa/Nairobi", length(lat))),
    "2020-07-01T07:30:00+03:00"
  )
  expect_equal(time(date = "01072020", time = "07--", tz = "Europe/Warsaw"), "2020-07-01")
  # Skipped by summer time
  expect_equal(time(date = "29032020", time = "0230", tz = "Europe/Warsaw"), "2020-03-29")
  expect_error(time(time = "0730", tz = "nowhere"), class = "ringingdp_error_time_zone")
})

test_that("an uncertain date is an interval in reports and a remark in captures", {
  x <- read_changed(accuracy_of_date = "3", date = "10072020", remarks = "")
  expect_equal(captures(x)$datetime, "2020-07-10")
  expect_equal(captures(x)$capture_remarks, "Date: accurate to 1 week.")
  x <- read_changed(accuracy_of_date = "3", date = "10072020", circumstances = "01",
    condition = "2", metal_ring_information = "4", other_marks_information = "ZZ",
    catching_method = "-")
  expect_equal(reports(x)$datetime, "2020-07-03/2020-07-17")
})

test_that("both systems of coordinates are read", {
  x <- read_changed(geographical_coordinates = "-013000-0003000")
  expect_equal(c(sites(x)$latitude, sites(x)$longitude), c(-1.5, -0.5))
  x <- read_changed(geographical_coordinates = strrep(".", 15), latitude = "52.48", longitude = "-0.15",
    accuracy_of_coordinates = "D")
  expect_equal(c(sites(x)$latitude, sites(x)$longitude), c(52.48, -0.15))
  expect_equal(sites(x)$coordinate_uncertainty, 50)
})

test_that("records that cannot be a row are kept with the reason", {
  reason <- function(...) {
    expect_warning(x <- read_changed(...), class = "ringingdp_warning_left_out")
    source_records(x)$left_out
  }
  expect_match(reason(identification_number = "DN...1-88-"), "Ring number")
  expect_match(reason(species_concluded = "99999", species_mentioned = "99999"), "no bird")
  expect_match(suppressWarnings(reason(date = "31062020")), "date")
  leave_out <- \(file) read_euring(file, places = NA)
  expect_match(reason(accuracy_of_coordinates = "Z", read = leave_out), "Accuracy")
})

test_that("the location of a place is asked for when the file does not have it", {
  expect_error(read_changed(accuracy_of_coordinates = "Z"), "radius", class = "ringingdp_error_places")
  expect_error(
    read_changed(geographical_coordinates = strrep(".", 15), place_name = "A {b} c"),
    "A \\{b\\} c.*no coordinates",
    class = "ringingdp_error_places"
  )
  # One radius for all, also a large one
  x <- read_changed(accuracy_of_coordinates = "Z", read = \(file) read_euring(file, places = 3e5))
  expect_equal(sites(x)$coordinate_uncertainty, 300000)
  # The location of the record is kept
  x <- read_changed(read = \(file) read_euring(file, places = 3e5))
  expect_equal(sites(x)$coordinate_uncertainty, 1000)

  places <- euring_places(example_file())
  expect_equal(places$place_code, "IA01")
  expect_equal(c(places$latitude, places$longitude, places$records), c(45.7, 9.68, 1))
  # A place left incomplete is left out
  expect_warning(read_euring(example_file(), places = places), class = "ringingdp_warning_left_out")
  places$coordinate_uncertainty <- 40000
  x <- read_euring(example_file(), places = places)
  expect_equal(sum(reports(x)$coordinate_uncertainty == 40000), 1)

  complete <- data.frame(
    place_code = "PLWI", latitude = 52.5, longitude = 17, coordinate_uncertainty = 1e5
  )
  x <- read_changed(
    geographical_coordinates = strrep(".", 15),
    read = \(file) read_euring(file, places = complete)
  )
  expect_equal(unlist(sites(x)[c("latitude", "coordinate_uncertainty")], use.names = FALSE), c(52.5, 1e5))
  expect_error(
    read_changed(accuracy_of_coordinates = "Z", read = \(file) read_euring(file, places = places)),
    "PLWI",
    class = "ringingdp_error_places"
  )
  for (wrong in list("50000", 0, data.frame(place_code = "PLWI"))) {
    expect_error(read_euring(example_file(), places = wrong), class = "ringingdp_error_places")
  }
})

test_that("every bird has a species concept, which can be replaced", {
  concept <- function(code, ...) {
    x <- read_changed(species_concluded = code, species_mentioned = code,
      read = \(file) read_euring(file, ...))
    captures(x)$avibase_id
  }
  # Unknown species: Aves sp.
  expect_equal(concept("00000"), "avibase-AF0D818A")
  # Before the split of the stonechats
  expect_equal(concept("11390"), "avibase-F5463F0D")
  expect_equal(concept("11390", species = c("11390" = "avibase-01234567")), "avibase-01234567")
  # Not a EURING code
  expect_warning(
    expect_warning(id <- concept("12519"), class = "ringingdp_warning_species"),
    class = "ringingdp_warning_euring_problems"
  )
  expect_equal(id, NA_character_)
})

test_that("records of 2000+ have 60 fields, other files are refused", {
  records <- readr::read_lines(example_file())[1]
  old <- paste(strsplit(records, "|", fixed = TRUE)[[1]][1:59], collapse = "|")
  file <- withr::local_tempfile(lines = enc2utf8(paste0(old, "|")))
  expect_equal(nrow(captures(read_euring(file))), 1)
  file <- withr::local_tempfile(lines = "a,b,c")
  expect_error(read_euring(file), class = "ringingdp_error_not_euring")
})

test_that("a header is not a record", {
  records <- c(paste(euring_fields()$name, collapse = "|"), readr::read_lines(example_file()))
  file <- withr::local_tempfile(lines = enc2utf8(records))
  expect_equal(suppressWarnings(source_records(read_euring(file, places = NA)))$row, as.character(2:15))
})

test_that("validate_euring() finds the mistakes of a record", {
  problems <- function(...) {
    found <- read_changed(..., read = \(file) validate_euring(file, quiet = TRUE))
    paste(found$level, unique(found$field))
  }
  expect_equal(nrow(validate_euring(example_file(), quiet = TRUE)), 0)
  expect_equal(problems(species_concluded = "12519"), "error species_concluded")
  expect_equal(problems(date = "31062020"), "error date")
  expect_equal(problems(sex_mentioned = "m"), "error sex_mentioned")
  expect_equal(problems(circumstances = "04"), "error circumstances")
  expect_equal(problems(identification_number = "AA2264...."), "error identification_number")
  expect_equal(problems(brood_size = "04"), "error brood_size")
  expect_equal(problems(metal_ring_information = "0"), "error metal_ring_information")
  expect_equal(problems(bill_length = "12", bill_method = ""), "error bill_method")
  expect_equal(problems(primary_moult = "5555000000", primary_score = "10"), "error primary_score")
  expect_equal(problems(circumstances = "28"), "warning catching_method")
  expect_equal(problems(latitude = "52.48", longitude = "16.94"), "error geographical_coordinates")
  expect_equal(problems(other_marks_information = "XB"), "error other_marks_information")
})

test_that("the unreleased translation tables go both ways", {
  result <- translate_code("PLG", "ringing_scheme", "euring_2020", version = "main")
  expect_equal(result$ring_scheme, "poland_gdansk")
  back <- translate_code(result, "ringing_scheme", "ringingdp", "euring_2020", version = "main")
  expect_equal(back$code, "PLG")
})
