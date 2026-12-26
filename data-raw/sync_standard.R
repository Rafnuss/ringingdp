# Copy the released versions and the main branch of Ringing DP into the package.
# Run from the root of the package: Rscript data-raw/sync_standard.R
#
# After a release of Ringing DP, add its tag to `versions` here and to
# `supported_versions` in R/standard.R. Never edit the copies by hand.
# To try changes of the standard that are not merged yet, give the folder of a local copy, used for
# `main` only: RINGING_DP=../Ringing-DP Rscript data-raw/sync_standard.R
versions <- c("v0.1.0-beta", "v0.2.0-beta", "main")

for (version in versions) {
  source <- Sys.getenv("RINGING_DP")
  if (version != "main" || source == "") {
    folder <- tempfile()
    dir.create(folder)
    archive <- file.path(folder, "standard.tar.gz")
    url <- "https://codeload.github.com/Rafnuss/Ringing-DP/tar.gz"
    download.file(file.path(url, version), archive, mode = "wb", quiet = TRUE)
    untar(archive, exdir = folder)
    source <- list.dirs(folder, recursive = FALSE)
  }

  standard <- file.path("inst", "standard", version)
  fixtures <- file.path("tests", "testthat", "fixtures", version)
  unlink(c(standard, fixtures), recursive = TRUE)
  dir.create(standard, recursive = TRUE)
  dir.create(fixtures, recursive = TRUE)

  # Schemas, profile, rules, vocabularies and translation tables
  file.copy(Sys.glob(file.path(source, "*.json")), standard)
  file.copy(file.path(source, "rules.csv"), standard)
  file.copy(
    file.path(source, c("vocabularies", "translations")),
    standard,
    recursive = TRUE
  )

  # The test cases of the standard's own validator
  file.copy(file.path(source, "tests", "cases.csv"), fixtures)
  file.copy(file.path(source, "tests", "full_package"), fixtures, recursive = TRUE)

  # The invented records of the tests are also the example. The example of the standard has real
  # ringing data, which stay in one place. The manifest of `main` names a release, so skip it.
  if (version != "main") {
    file.copy(file.path(source, "tests", "full_package"), standard, recursive = TRUE)
    file.rename(file.path(standard, "full_package"), file.path(standard, "example"))
  }
}
