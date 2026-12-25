test_that("validate_ringingdp() gives the expected rules for each case of the main branch", {
  skip_without_json()
  result <- run_cases("main")
  expect_gt(length(result$found), 70)
  expect_equal(result$found, result$expected)
})
