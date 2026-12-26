# Copy the EURING code tables into the package, to check the codes of EURING files.
# Run from the root of the package: Rscript data-raw/sync_euring.R
#
# The tables come from https://github.com/Rafnuss/euring-codes. Never edit the copies by hand.
# EURING_CODES=../euring-codes uses a local copy instead. `inst/euring/fields.csv`, the fields of a
# EURING record, is kept in this package.
source <- Sys.getenv("EURING_CODES")
if (source == "") {
  folder <- tempfile()
  dir.create(folder)
  archive <- file.path(folder, "codes.tar.gz")
  url <- "https://codeload.github.com/Rafnuss/euring-codes/tar.gz/main"
  download.file(url, archive, mode = "wb", quiet = TRUE)
  untar(archive, exdir = folder)
  source <- list.dirs(folder, recursive = FALSE)
}

fields <- read.csv("inst/euring/fields.csv", colClasses = "character")
target <- file.path("inst", "euring", "codes")
unlink(target, recursive = TRUE)
dir.create(target)
# Other Marks Information has two characters, with a table each, and special values
lists <- c(setdiff(fields$codes, ""), paste0("other_marks_", c("type", "state", "special")))
file.copy(file.path(source, "codes", paste0(lists, ".csv")), target)
