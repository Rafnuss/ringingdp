#' Translate codes of ringing schemes
#'
#' Translates the codes of a ringing scheme, such as EURING or AFRING, into the values of the
#' Ringing DP standard, or the values back into codes. It uses the
#' [translation tables](https://raphaelnussbaumer.com/Ringing-DP/crosswalk/) of the standard.
#'
#' @section Code systems and concepts:
#' The same code can mean different things in different schemes: age `3` is an immature bird in
#' AFRING and a bird in its first calendar year in EURING. A code is therefore always translated
#' with its code system and its concept, such as `"age"` or `"sex"`. Each code system has its own
#' concepts. Asking for one that does not exist lists those available.
#'
#' @section From codes to values:
#' The result has the standard fields that the concept fills, the `match` level and a `note`. Read
#' the note when the match is not `"exact"`: part of the meaning may only be in the code, so keep it
#' in the `verbatim_*` fields of the standard. A code that is not in the table gives missing values,
#' with a warning.
#'
#' @section From values to codes:
#' A code is given only when exactly one code of the scheme has the same values in all fields of the
#' concept with an `"exact"` match. Otherwise `code` is missing, with a warning, and `candidates`
#' lists every code with these values, for you to choose from.
#'
#' @section Between schemes:
#' Translating directly from one scheme to another is not supported yet. It will go through the
#' values of the standard, since these are what the schemes have in common.
#'
#' @param x To translate codes, a vector of codes. To translate values, a data frame with the
#'   fields of the concept, such as `captures(x)`.
#' @param concept Name of the concept, such as `"age"`.
#' @param from,to Code system, such as `"euring_2020"` or `"afring"`, or `"ringingdp"` for the
#'   values of the standard. One of the two must be `"ringingdp"`.
#' @param version Version of the Ringing DP standard with the translation tables. By default, the
#'   latest release. `"main"` has the unreleased tables copied into this version of the R package,
#'   such as the EURING species codes.
#' @returns A [tibble::tibble()] with one row per element or row of `x`.
#' @family translation functions
#' @export
#' @examples
#' # The same code in two schemes
#' translate_code("3", "age", from = "euring_2020")
#' translate_code("3", "age", from = "afring")
#'
#' # Back to a scheme
#' birds <- data.frame(life_stage = "full_grown", calendar_year = 2, calendar_year_exact = TRUE)
#' translate_code(birds, "age", from = "ringingdp", to = "euring_2020")
translate_code <- function(x, concept, from, to = "ringingdp", version = NULL) {
  version <- version %||% latest_release
  systems <- basename(list.dirs(standard_path(version, "translations"), recursive = FALSE))
  check_choice(from, c("ringingdp", systems), "code system", "from")
  check_choice(to, c("ringingdp", systems), "code system", "to")
  if ((from == "ringingdp") == (to == "ringingdp")) {
    cli::cli_abort(
      c(
        "One of {.arg from} and {.arg to} must be {.val ringingdp}.",
        "i" = "Translating directly between two schemes is not supported yet."
      ),
      class = "ringingdp_error_scheme_to_scheme"
    )
  }
  table <- translation_table(if (to == "ringingdp") from else to, concept, version)
  if (to == "ringingdp") codes_to_values(x, table, version) else values_to_codes(x, table, concept)
}

check_choice <- function(value, choices, what, arg, call = caller_env()) {
  if (!is_string(value) || !value %in% choices) {
    cli::cli_abort(
      c(
        "{.arg {arg}} must be a known {what}, not {.val {value}}.",
        "i" = "Available: {.val {choices}}."
      ),
      class = "ringingdp_error_unknown_choice",
      call = call
    )
  }
}

# Table of a code system and concept, as text. A blank code is an empty string.
translation_table <- function(system, concept, version = latest_release, call = caller_env()) {
  folder <- standard_path(version, "translations", system)
  concepts <- sub("\\.csv$", "", list.files(folder, "\\.csv$"))
  check_choice(concept, concepts, paste("concept of", system), "concept", call = call)
  table <- readr::read_csv(
    file.path(folder, paste0(concept, ".csv")),
    col_types = readr::cols(.default = readr::col_character()),
    na = "",
    progress = FALSE
  )
  table$code[is.na(table$code)] <- ""
  table
}

codes_to_values <- function(x, table, version, call = caller_env()) {
  if (!is.atomic(x)) {
    cli::cli_abort(
      "{.arg x} must be a vector of codes, not {.obj_type_friendly {x}}.",
      class = "ringingdp_error_codes_invalid",
      call = call
    )
  }
  codes <- trimws(as.character(x))
  rows <- match(ifelse(is.na(codes), "", codes), table$code)
  unknown <- unique(codes[is.na(rows) & !codes %in% c("", NA)])
  if (length(unknown) > 0) {
    cli::cli_warn(
      "Code{?s} not in the translation table: {.val {unknown}}.",
      class = "ringingdp_warning_unknown_code",
      call = call
    )
  }
  values <- table[rows, ]
  values$code <- codes

  # Give the fields their type in the standard
  schemas <- standard_schemas(version)
  fields <- c(schemas$captures$fields, schemas$reports$fields)
  for (field in fields) {
    if (field$name %in% names(values)) {
      values[[field$name]] <- cast_column(values[[field$name]], field$type)
    }
  }
  values
}

values_to_codes <- function(x, table, concept, call = caller_env()) {
  fields <- setdiff(names(table), c("code", "match", "note"))
  if (!is.data.frame(x) || !any(fields %in% names(x))) {
    cli::cli_abort(
      "{.arg x} must be a data frame with the field{?s} of {.val {concept}}: {.field {fields}}.",
      class = "ringingdp_error_values_invalid",
      call = call
    )
  }
  # Compare all fields at once, as text. A field that is not in the data counts as empty.
  key <- function(data) {
    columns <- lapply(fields, \(field) {
      text <- if (field %in% names(data)) as_text(data[[field]]) else rep(NA, nrow(data))
      ifelse(is.na(text), "", text)
    })
    do.call(paste, c(columns, sep = "\r"))
  }
  table <- table[table$match != "none", ]
  keys <- key(x)
  codes <- split(table$code, key(table))
  exact <- table[table$match == "exact", ]
  exact <- Filter(\(codes) length(codes) == 1, split(exact$code, key(exact)))

  # A table can have no exact code at all, hence as.character()
  result <- tibble::tibble(
    code = as.character(unlist(exact))[match(keys, names(exact))],
    candidates = unname(vapply(codes, paste, character(1), collapse = ",")[keys])
  )

  recorded <- keys != strrep("\r", length(fields) - 1)
  missing <- sum(is.na(result$code) & recorded)
  if (missing > 0) {
    cli::cli_warn(
      c(
        "{missing} of {nrow(x)} row{?s} {cli::qty(missing)}{?has/have} no single exact code.",
        "i" = "See the {.field candidates} column of the result."
      ),
      class = "ringingdp_warning_no_exact_code",
      call = call
    )
  }
  result
}
