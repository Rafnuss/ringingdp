test_that("validate_ringingdp() returns the problems invisibly", {
  skip_without_json()
  expect_invisible(problems <- validate_ringingdp(small_package(), quiet = TRUE))
  expect_named(problems, c("level", "rule", "table", "row", "id", "fields", "values", "message"))
  expect_equal(nrow(problems), 0)
  expect_message(validate_ringingdp(small_package()), "valid")
})

test_that("validate_ringingdp() gives the row as in the CSV file", {
  x <- small_package()
  sessions <- sessions(x)
  sessions$site_id <- "elsewhere"
  sessions(x) <- sessions
  problems <- validate_ringingdp(x, quiet = TRUE)
  link <- problems[problems$message == "site_id missing from sites", ]
  expect_equal(link$table, "sessions")
  expect_equal(link$row, 2)
  expect_equal(link$level, "error")
  expect_equal(link$id, sessions$session_id[1])
  expect_equal(link$values, "site_id elsewhere")
})

test_that("a rule that cannot run is reported, not skipped silently", {
  local_mocked_bindings(load_json_extension = function(db) FALSE)
  problems <- validate_ringingdp(example_dataset(), quiet = TRUE)
  expect_true(any(problems$level == "warning" & grepl("^not checked", problems$message)))
})

test_that("json_problems() stops at a keyword it does not know", {
  expect_error(json_problems(list(a = 1), list(unevaluatedItems = FALSE)))
})

test_that("validate_ringingdp() shows the values to look at", {
  skip_without_json()
  folder <- test_path("fixtures", "main", "full_package")
  x <- read_ringingdp(file.path(folder, "datapackage.json"))
  x$`$schema` <- standard_url("main", "ringing-dp-profile.json")
  x$resources <- lapply(x$resources, \(resource) {
    resource$schema <- sub("Ringing-DP/[^/]+/", "Ringing-DP/main/", resource$schema)
    resource
  })
  captures <- captures(x)
  captures$bill[1] <- 35
  captures$mass[2] <- 117
  captures$wing_method[3] <- NA
  captures(x) <- captures
  problems <- validate_ringingdp(x, quiet = TRUE)
  expect_setequal(problems$rule, c("bill-not-below-head", "measurement-outlier", "method-missing"))
  bill <- problems[problems$rule == "bill-not-below-head", ]
  expect_equal(bill$id, "C1")
  expect_equal(bill$values, "bill 35, head 33.2")
  expect_match(problems$values[problems$level == "warning"], "^mass 117 \\(median ")

  # Notes are only counted, unless asked for
  output <- cli::cli_fmt(validate_ringingdp(x))
  expect_true(any(grepl("bill 35, head 33.2", output, fixed = TRUE)))
  expect_false(any(grepl("method-missing", output, fixed = TRUE)))
  output <- cli::cli_fmt(validate_ringingdp(x, notes = TRUE))
  expect_true(any(grepl("method-missing", output, fixed = TRUE)))
})
