# The test cases of the standard's own validator: each edits cells of a full package and must
# trigger exactly the expected rules. `row` counts the header as 1, so an edit of row 1 renames a
# column. Table `package` removes a property of datapackage.json.

read_text <- function(path) {
  readr::read_csv(
    path,
    col_types = readr::cols(.default = "c"),
    col_names = FALSE,
    na = character(),
    progress = FALSE
  )
}

run_cases <- function(version) {
  folder <- test_path("fixtures", version)
  files <- list.files(file.path(folder, "full_package"), "\\.csv$", full.names = TRUE)
  base <- lapply(files, read_text)
  names(base) <- sub("\\.csv$", "", basename(files))
  # The manifest names a release, whatever version the cases belong to
  manifest <- readLines(file.path(folder, "full_package", "datapackage.json"))
  manifest <- gsub("Ringing-DP/[^/]+/", paste0("Ringing-DP/", version, "/"), manifest)
  manifest <- jsonlite::fromJSON(manifest, simplifyVector = FALSE)
  cases <- readr::read_csv(
    file.path(folder, "cases.csv"),
    col_types = readr::cols(.default = "c"),
    na = character(),
    progress = FALSE
  )

  cases$row <- as.integer(cases$row)

  run <- function(edits) {
    tables <- base
    descriptor <- manifest
    for (i in seq_len(nrow(edits))) {
      edit <- edits[i, ]
      if (edit$table == "package") {
        descriptor[[edit$field]] <- NULL
      } else {
        column <- match(edit$field, unlist(base[[edit$table]][1, ]))
        tables[[edit$table]][edit$row, column] <- edit$value
      }
    }
    directory <- withr::local_tempdir()
    jsonlite::write_json(descriptor, file.path(directory, "datapackage.json"), auto_unbox = TRUE)
    for (name in names(tables)) {
      path <- file.path(directory, paste0(name, ".csv"))
      readr::write_csv(tables[[name]], path, col_names = FALSE)
    }
    x <- suppressWarnings(read_ringingdp(file.path(directory, "datapackage.json")))

    # Writing and reading back must keep the tables, valid or not
    copy <- file.path(directory, "copy")
    write_ringingdp(x, copy)
    y <- suppressWarnings(read_ringingdp(file.path(copy, "datapackage.json")))
    data <- function(x) lapply(x$resources, \(resource) resource$data)
    expect_equal(data(y), data(x))

    paste(sort(unique(validate_ringingdp(x, quiet = TRUE)$rule)), collapse = ",")
  }

  expected <- vapply(
    split(cases$expected, cases$case),
    \(rules) {
      paste(sort(strsplit(rules[1], ",")[[1]]), collapse = ",")
    },
    character(1)
  )
  found <- vapply(split(cases, cases$case), run, character(1))
  list(expected = c(full = "", expected), found = c(full = run(cases[0, ]), found))
}
