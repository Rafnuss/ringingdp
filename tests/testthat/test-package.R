test_that("create_ringingdp() follows the latest release by default", {
  x <- create_ringingdp(title = "Test")
  expect_s3_class(x, c("ringingdp", "datapackage"), exact = FALSE)
  expect_equal(version(x), "v0.2.0-beta")
  expect_equal(version(create_ringingdp("main")), "main")
  expect_equal(x$title, "Test")
  expect_error(create_ringingdp("v9"), class = "rlang_error")
})

test_that("version() is NA for a package that is not a Ringing Data Package", {
  expect_equal(version(frictionless::create_package()), NA_character_)
})

test_that("read_ringingdp() refuses another kind of package", {
  directory <- withr::local_tempdir()
  path <- file.path(directory, "datapackage.json")
  writeLines('{"resources": [{"name": "a", "path": "a.csv"}]}', path)
  expect_error(read_ringingdp(path), class = "ringingdp_error_not_ringingdp")
})

test_that("a package is the same once written and read", {
  directory <- withr::local_tempdir()
  x <- example_dataset()
  expect_invisible(write_ringingdp(x, directory))
  y <- read_ringingdp(file.path(directory, "datapackage.json"))
  for (name in frictionless::resource_names(x)) {
    expect_equal(get_table(y, name), get_table(x, name))
  }
})

test_that("ring numbers keep their leading zeros", {
  directory <- withr::local_tempdir()
  x <- example_dataset()
  captures <- captures(x)
  captures$ring_number <- sprintf("%07d", seq_len(nrow(captures)))
  captures(x) <- captures
  write_ringingdp(x, directory)
  y <- read_ringingdp(file.path(directory, "datapackage.json"))
  expect_equal(captures(y)$ring_number, captures$ring_number)
})

test_that("tables have the types and column order of the standard, extra columns last", {
  x <- small_package()
  sites(x) <- data.frame(
    colour = "red",
    locality = "A",
    site_id = 1,
    latitude = "-3.3",
    longitude = 40L
  )
  expect_named(sites(x), c("site_id", "locality", "latitude", "longitude", "colour"))
  expect_identical(sites(x)$site_id, "1")
  expect_identical(sites(x)$latitude, -3.3)
})

test_that("a value that does not fit its type is kept, with a warning", {
  x <- small_package()
  sites <- sites(x)
  sites$latitude <- "3 S"
  expect_warning(sites(x) <- sites, class = "ringingdp_warning_type")
  expect_identical(sites(x)$latitude, "3 S")
})

test_that("tables are kept in the order of the standard", {
  x <- create_ringingdp()
  sessions(x) <- data.frame(session_id = "s")
  sites(x) <- data.frame(site_id = "a")
  expect_equal(frictionless::resource_names(x), c("sites", "sessions"))
})

test_that("accessors explain what is missing", {
  x <- small_package()
  expect_error(captures(x), class = "ringingdp_error_no_table")
  expect_error(sites(x) <- "a", class = "ringingdp_error_value_invalid")
  expect_error(sites(list()), class = "rlang_error")
  # The measurements table came after v0.1.0-beta
  x <- create_ringingdp("v0.1.0-beta")
  expect_error(measurements(x) <- data.frame(), class = "ringingdp_error_unknown_table")
})

test_that("times are written with their UTC offset", {
  directory <- withr::local_tempdir()
  write_ringingdp(small_package(), directory)
  y <- read_ringingdp(file.path(directory, "datapackage.json"))
  expect_equal(sessions(y)$start_datetime, "2020-01-02T06:00:00+03:00")
})
