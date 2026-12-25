test_that("validate_ringingdp() returns the problems invisibly", {
  skip_without_json()
  expect_invisible(problems <- validate_ringingdp(small_package(), quiet = TRUE))
  expect_named(problems, c("level", "rule", "table", "row", "message"))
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
})

test_that("a rule that cannot run is reported, not skipped silently", {
  local_mocked_bindings(load_json_extension = function(db) FALSE)
  problems <- validate_ringingdp(example_dataset(), quiet = TRUE)
  expect_true(any(problems$level == "warning" & grepl("^not checked", problems$message)))
})

test_that("json_problems() stops at a keyword it does not know", {
  expect_error(json_problems(list(a = 1), list(unevaluatedItems = FALSE)))
})
