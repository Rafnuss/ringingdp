bbl_file <- function(name) system.file("bbl", paste0("example_", name, ".csv"), package = "ringingdp")
portal_files <- function() bbl_file(c("banding", "recapture"))

# Read a row of an example file with some fields changed
bbl_changed <- function(name, ..., row = 1, read = read_bbl, locations = bbl_file("locations")) {
  data <- readr::read_csv(bbl_file(name), col_types = readr::cols(.default = "c"), na = "")[row, ]
  changes <- list(...)
  data[names(changes)] <- lapply(changes, as.character)
  file <- withr::local_tempfile(fileext = ".csv")
  readr::write_csv(data, file, na = "")
  read(file, locations = locations)
}

bbl_source <- function(x) {
  x$resources[[match("bbl", frictionless::resource_names(x))]]$data
}

metadata <- list(
  title = "Test",
  licenses = list(list(name = "CC0-1.0")),
  contributors = list(list(title = "Test"))
)

test_that("read_bbl() gives a valid package", {
  skip_without_json()
  files <- bbl_file(c("public", "banding", "recapture"))
  expect_warning(
    x <- do.call(
      read_bbl,
      c(list(files, bbl_file("locations"), tz = "America/New_York", places = 300000), metadata)
    ),
    class = "ringingdp_warning_left_out"
  )
  expect_equal(nrow(validate_ringingdp(x, quiet = TRUE)), 0)
  # Every record is a row, or has a reason
  source <- bbl_source(x)
  expect_equal(
    nrow(source),
    sum(vapply(files, \(file) length(readr::read_lines(file)) - 1L, integer(1)))
  )
  expect_setequal(na.omit(source$id), c(captures(x)$capture_id, reports(x)$report_id))
  expect_equal(is.na(source$id), !is.na(source$left_out))
})

test_that("the original BBL records are written and read back", {
  directory <- withr::local_tempdir()
  x <- suppressWarnings(read_bbl(portal_files(), bbl_file("locations")))
  write_ringingdp(x, directory)
  y <- read_ringingdp(file.path(directory, "datapackage.json"))
  source <- suppressMessages(frictionless::read_resource(y, "bbl"))
  expect_equal(as.data.frame(source), as.data.frame(bbl_source(x)), ignore_attr = TRUE)
})

test_that("band numbers are written in one way", {
  expect_equal(
    bbl_band(c("0841-45601", "084145601", "7200-12345", "b12345", "B00310050329")),
    c("084145601", "084145601", "B12345", "B12345", "B00310050329")
  )
  expect_equal(bbl_band(c("84145601", "0841-4560?", "Q12345", "AR C 04123", NA)), rep(NA_character_, 5))
})

test_that("a ring of another scheme is kept on an encounter", {
  read <- \(...) suppressWarnings(bbl_changed(...))
  x <- captures(read("recapture", `Band Number` = "AR C 04123"))
  expect_equal(x$ring_scheme, "other")
  expect_equal(x$ring_number, "ARC04123")
  expect_equal(x$bird_id, "other:ARC04123")
  expect_match(x$capture_remarks, "Ring of another scheme: AR C 04123", fixed = TRUE)
  # Not a typing error, and not a new band
  left_out <- \(x) bbl_source(x)$left_out
  for (band in c("Q12345", "0841-4560?", "0841-8800")) {
    expect_equal(left_out(read("recapture", `Band Number` = band)), "Not a complete band number")
  }
  expect_equal(
    left_out(read("banding", `Band Number` = "AR C 04123")),
    "Not a complete band number"
  )
})

test_that("a bird keeps its identity with a new or second band", {
  x <- suppressWarnings(read_bbl(bbl_file("public"), places = 300000))
  birds <- rbind(captures(x)[c("bird_id", "ring_number")], reports(x)[c("bird_id", "ring_number")])
  chain <- birds[birds$bird_id == "north_american_banding:B00328029434", ]
  expect_length(unique(chain$ring_number), 3)
  # The second band of a double-banded bird is not another capture
  expect_match(captures(x)$capture_remarks, "Second band: B00328462370", all = FALSE)
  expect_equal(
    birds$bird_id[birds$ring_number == "B00328462370"],
    "north_american_banding:B00328455294"
  )
  # Without the record of the first band, that of the second one is the capture
  second <- bbl_changed("banding", Disposition = "S", `Replaced Band Number` = "1098-00020")
  expect_equal(captures(second)$bird_id, "north_american_banding:109800020")
  expect_equal(captures(second)$encounter_type, "marking")
})

test_that("a replaced band is a recapture with the old number", {
  x <- captures(bbl_changed("banding", Disposition = "5", `Replaced Band Number` = "0831-33117"))
  expect_equal(x$encounter_type, "recapture")
  expect_equal(x$ring_action, "replaced")
  expect_equal(x$previous_ring_number, "083133117")
  x <- captures(bbl_changed("banding", Disposition = "5", `Replaced Band Number` = "0831-3311?"))
  expect_equal(x$previous_ring_number, NA_character_)
  expect_match(x$capture_remarks, "Old band not read in full: 0831-3311?", fixed = TRUE)
})

test_that("encounters are captures only when a bander caught the bird", {
  type <- function(...) {
    x <- bbl_changed("recapture", ...)
    if ("captures" %in% frictionless::resource_names(x)) "capture" else reports(x)$encounter_type
  }
  expect_equal(type(`How Obtained` = "66"), "capture")
  expect_equal(type(`How Obtained` = "29"), "resighting")
  expect_equal(type(`How Obtained` = "12", `Present Condition` = "05"), "found")
})

test_that("inexact dates are intervals", {
  date <- function(year, month, day) {
    bbl_dates(data.frame(event_year = year, event_month = month, event_day = day, event_date = NA))
  }
  expect_equal(date("1975", "94", "94")$text, "1975-09-01/1976-03-31")
  expect_equal(date("1975", "92", "92")$text, "1974-12-21/1975-03-19")
  expect_equal(date("2000", "02", "43")$text, "2000-02-21/2000-02-29")
  expect_equal(date("2000", "12", "43")$text, "2000-12-21/2000-12-31")
  expect_equal(date("2000", "05", "99")$text, "2000-05")
  expect_equal(date("2000", "99", "99")$text, "2000")
  expect_equal(date("2000", "05", "65")[c("text", "remark")] |> unlist(use.names = FALSE), c(
    "2000",
    "Date of the letter: 2000-05-15"
  ))
  expect_equal(date("2000", "02", "30")$text, NA_character_)
  expect_equal(date("2000", "13", "01")$text, NA_character_)
  expect_equal(date("0000", "05", "01")$text, NA_character_)
  # One field for the whole date
  whole <- bbl_dates(data.frame(
    event_year = NA, event_month = NA, event_day = NA, event_date = c("07/04/2001", "2001-07-04")
  ))
  expect_equal(whole$date, as.Date(c("2001-07-04", "2001-07-04")))
})

test_that("a banding without an exact date is a report", {
  x <- bbl_changed("banding", Disposition = "1", `Banding Day` = "99")
  expect_equal(reports(x)$encounter_type, "marking")
  expect_match(reports(x)$datetime, "^[0-9]{4}-[0-9]{2}$")
})

test_that("status, extra information and markers are converted", {
  x <- captures(bbl_changed(
    "banding",
    `Bird Status` = "218",
    `Release Aux Marker 1 Type` = "01A",
    `Release Aux Marker 1 Color` = "red",
    `Release Aux Marker 1 Leg Position` = "LB",
    `Release Aux Marker 2 Type` = "81H",
    `Release Aux Marker 2 Code` = "T12"
  ))
  expect_equal(x$manipulation, "translocated,sampled")
  expect_equal(x$marks, "colour_ring,radio")
  expect_equal(x$colour_marks, "colour ring red LB")
  expect_equal(x$tag_id, "T12")
  expect_equal(x$verbatim_condition, "218")
  expect_equal(x$verbatim_marks, "01A,81H")
  dead <- captures(bbl_changed("banding", `Bird Status` = "000"))
  expect_equal(dead$vitality, "dead")
  expect_false(dead$released)
})

test_that("How Captured gives the catching method", {
  expect_equal(
    bbl_catching_method(c(
      "Mist net", "Bow net", "Bal-chatri", "Trap in nest box/cavity/burrow", "Trap on nest",
      "Drive trap", "Airboat and spotlight", "Rocket net", "Hall trap", "Hand", "Drone", NA
    )),
    c(
      "mist_net", "clap_net", "snare", "trap", "nest",
      "round_up", "dazzling", "cannon_net", "trap", "hand", "other", NA
    )
  )
})

test_that("measurements have the North American methods", {
  x <- suppressWarnings(bbl_changed(
    "banding", `Wing Chord` = "76", `Culmen Length` = "", `Bill Length` = "12.5", `Fat Score` = "3",
    Skull = "6", `Bird Weight` = "0"
  ))
  row <- captures(x)
  expect_equal(row$wing_method, "natural_chord")
  expect_equal(row$bill_method, "unknown")
  expect_equal(row$fat_scale, "maps")
  expect_equal(row$mass, NA_real_)
  expect_equal(measurements(x)$value[measurements(x)$measurement_type == "skull"], "6")
})

test_that("species come from a number, a code, a name or the user", {
  species <- function(...) captures(bbl_changed("banding", ...))$avibase_id
  expect_equal(species(Species = "MALL"), species(Species = "1320"))
  # A spreadsheet drops the first zero
  expect_equal(species(Species = "10"), species(Species = "0010"))
  expect_warning(
    expect_warning(
      expect_equal(species(Species = "ZZZZ"), NA_character_),
      class = "ringingdp_warning_species"
    ),
    class = "ringingdp_warning_bbl_problems"
  )
  own <- \(file, locations) read_bbl(file, locations, species = c(MALL = "avibase-01234567"))
  expect_equal(captures(bbl_changed("banding", Species = "MALL", read = own))$avibase_id, "avibase-01234567")
  public <- captures(bbl_changed("public", SPECIES_ID = "", SPECIES_NAME = "Unknown"))
  expect_equal(public$avibase_id, "avibase-AF0D818A")
})

test_that("places without a size are asked for", {
  expect_error(read_bbl(bbl_file("public")), class = "ringingdp_error_places")
  places <- bbl_places(bbl_file("public"))
  expect_gt(nrow(places), 0)
  places$coordinate_uncertainty <- 250000
  x <- suppressWarnings(read_bbl(bbl_file("public"), places = places))
  expect_true(250000 %in% reports(x)$coordinate_uncertainty)
  expect_error(
    bbl_changed("banding", Location = "ELSEWHERE"),
    class = "ringingdp_error_places"
  )
  expect_error(read_bbl(portal_files()), class = "ringingdp_error_locations")
})

test_that("locations can be given in degrees and minutes", {
  locations <- bbl_locations(data.frame(
    `Bander Location ID` = "A", `Lat Deg` = "38", `Lat Min` = "30", `Lat Hem` = "N",
    `Lon Deg` = "76", `Lon Min` = "15", `Lon Hem` = "W", check.names = FALSE
  ))
  expect_equal(locations$latitude, 38.5)
  expect_equal(locations$longitude, -76.25)
})

test_that("other files are refused", {
  file <- withr::local_tempfile(lines = c("a,b", "1,2"), fileext = ".csv")
  expect_error(read_bbl(file), class = "ringingdp_error_not_bbl")
  expect_error(read_bbl("banding.xlsx"), class = "ringingdp_error_not_bbl")
})

test_that("validate_bbl() accepts the examples and finds errors", {
  expect_equal(nrow(validate_bbl(bbl_file("public"), quiet = TRUE)), 0)
  expect_equal(nrow(validate_bbl(portal_files(), bbl_file("locations"), quiet = TRUE)), 0)
  fields <- function(...) {
    problems <- bbl_changed(..., read = \(file, locations) validate_bbl(file, locations, quiet = TRUE))
    unique(problems$field)
  }
  expect_equal(fields("banding", `Band Number` = "0841-8800"), "band")
  expect_equal(fields("banding", Species = "ZZZZ"), "species")
  expect_equal(fields("banding", Age = "9"), "age")
  expect_equal(fields("banding", `How Aged` = "S"), "how_aged")
  expect_equal(fields("banding", Sex = "M", `How Sexed` = "BP"), "how_sexed")
  expect_equal(fields("banding", `Banding Month` = "2", `Banding Day` = "30"), "event_date")
  expect_equal(fields("banding", `Banding Year` = "2999"), "event_date")
  expect_equal(fields("banding", `Bird Status` = "340"), "extra_info")
  expect_equal(fields("banding", `Bird Status` = "301"), "extra_info")
  expect_equal(fields("banding", Location = "nowhere"), "location")
  expect_equal(fields("banding", `Capture Time` = "25:10"), "capture_time")
  expect_equal(fields("banding", `Bird Weight` = "-3"), "bird_weight")
  expect_equal(fields("banding", Disposition = "5", `Replaced Band Number` = ""), "replaced_band")
  expect_equal(fields("banding", Disposition = "4"), "disposition")
  expect_equal(fields("recapture", Disposition = "1"), "disposition")
  expect_equal(fields("public", LON_DD = "106.5"), "longitude")
  expect_equal(fields("public", EVENT_YEAR = "2010"), "event_date")
})

test_that("body moult has the MAPS scale", {
  x <- bbl_changed("banding", `Body Molt` = "2")
  expect_equal(captures(x)$body_moult, "2")
  expect_equal(captures(x)$body_moult_scale, "maps")
})
