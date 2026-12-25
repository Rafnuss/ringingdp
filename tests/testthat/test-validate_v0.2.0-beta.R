test_that("validate_ringingdp() gives the expected rules for each case of v0.2.0-beta", {
  skip_without_json()
  result <- run_cases("v0.2.0-beta")
  expect_gt(length(result$found), 70)
  expect_equal(result$found, result$expected)
})
