test_that("validate_ringingdp() gives the expected rules for each case of v0.1.0-beta", {
  skip_without_json()
  result <- run_cases("v0.1.0-beta")
  expect_gt(length(result$found), 50)
  # The validator of this release had no note on extra columns
  result$found <- sub("^extra-column$", "", result$found)
  expect_equal(result$found, result$expected)
})
