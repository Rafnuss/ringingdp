test_that("the same code is translated with the table of its own scheme", {
  expect_equal(translate_code("3", "age", "afring")$life_stage, "immature")
  euring <- translate_code("3", "age", "euring_2020")
  expect_equal(euring$life_stage, "full_grown")
  expect_identical(euring$calendar_year, 1L)
  expect_identical(euring$calendar_year_exact, TRUE)
})

test_that("results keep the order and length of the codes", {
  result <- translate_code(c("5", NA, "3", "5"), "age", "euring_2020")
  expect_equal(result$code, c("5", NA, "3", "5"))
  expect_equal(result$calendar_year[c(1, 3, 4)], c(2, 1, 2))
})

test_that("an unknown code gives missing values and a warning", {
  expect_warning(
    result <- translate_code("nope", "age", "afring"),
    class = "ringingdp_warning_unknown_code"
  )
  expect_equal(result$life_stage, NA_character_)
})

test_that("values are translated back to a code when only one matches exactly", {
  birds <- data.frame(life_stage = "full_grown", calendar_year = 2, calendar_year_exact = TRUE)
  expect_equal(translate_code(birds, "age", "ringingdp", "euring_2020")$code, "5")
  birds$calendar_year <- 40
  expect_warning(
    result <- translate_code(birds, "age", "ringingdp", "euring_2020"),
    class = "ringingdp_warning_no_exact_code"
  )
  expect_equal(result$code, NA_character_)
})

test_that("every table translates to values and never back to a wrong code", {
  folder <- standard_path(latest_release, "translations")
  for (file in list.files(folder, "\\.csv$", recursive = TRUE)) {
    system <- dirname(file)
    concept <- sub("\\.csv$", "", basename(file))
    table <- translation_table(system, concept)
    values <- translate_code(table$code, concept, system)
    back <- suppressWarnings(translate_code(values, concept, "ringingdp", system))
    expect_equal(nrow(back), nrow(table), info = file)
    given <- !is.na(back$code)
    # A code comes back only as itself, or as the exact code with the same values
    same <- back$code == table$code | table$match != "exact"
    expect_true(all(same[given]), info = file)
  }
})

test_that("unknown systems and concepts, and scheme to scheme, are refused", {
  expect_error(translate_code("3", "age", "nope"), class = "ringingdp_error_unknown_choice")
  expect_error(translate_code("3", "nope", "afring"), class = "ringingdp_error_unknown_choice")
  expect_error(
    translate_code("3", "age", "afring", "euring_2020"),
    class = "ringingdp_error_scheme_to_scheme"
  )
})
