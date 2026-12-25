# Tables are kept in the types of the standard. A column with a value that does not fit its type
# stays text, so that nothing is lost and validate_ringingdp() can report the cell.

number_pattern <- "^[+-]?([0-9]+\\.?[0-9]*|\\.[0-9]+)([eE][+-]?[0-9]+)?$"
integer_pattern <- "^[+-]?[0-9]+$"
true_values <- c("true", "True", "TRUE", "1")
false_values <- c("false", "False", "FALSE", "0")

# Which text values fit a Table Schema type? Missing values do.
fits_type <- function(text, type) {
  fits <- switch(
    type,
    integer = grepl(integer_pattern, text),
    number = grepl(number_pattern, text),
    boolean = text %in% c(true_values, false_values),
    geojson = vapply(text, is_geojson, logical(1), USE.NAMES = FALSE),
    rep(TRUE, length(text))
  )
  is.na(text) | fits
}

is_geojson <- function(text) {
  if (is.na(text) || !jsonlite::validate(text)) {
    return(FALSE)
  }
  object <- jsonlite::fromJSON(text, simplifyVector = FALSE)
  is_named(object) && is_string(object$type)
}

# Text of a column, as written to CSV
as_text <- function(column) {
  if (inherits(column, "POSIXt")) {
    # ISO 8601 with the UTC offset required by the standard
    text <- format(column, "%Y-%m-%dT%H:%M:%S%z")
    text <- sub("([0-9]{2})$", ":\\1", text)
  } else if (is.logical(column)) {
    text <- tolower(as.character(column))
  } else if (is.numeric(column) && !inherits(column, "Date")) {
    text <- as.character(column)
    scientific <- grepl("e", text, fixed = TRUE) & !is.na(text)
    text[scientific] <- vapply(
      column[scientific],
      \(value) format(value, digits = 15, scientific = FALSE),
      character(1)
    )
  } else {
    text <- as.character(column)
  }
  text[is.na(column) | text %in% ""] <- NA_character_
  text
}

table_as_text <- function(data) {
  tibble::as_tibble(lapply(data, as_text), .name_repair = "minimal")
}

cast_column <- function(column, type) {
  text <- as_text(column)
  if (!all(fits_type(text, type))) {
    return(text)
  }
  switch(
    type,
    integer = {
      value <- as.numeric(text)
      # Integers beyond the range of R's integer type stay numeric
      if (any(abs(value) > .Machine$integer.max, na.rm = TRUE)) value else as.integer(value)
    },
    number = as.numeric(text),
    boolean = ifelse(is.na(text), NA, text %in% true_values),
    text
  )
}

# Cast the standard columns and put them in the order of the schema, before any extra columns
cast_table <- function(data, schema, name) {
  data <- tibble::as_tibble(data)
  uncast <- character()
  for (field in schema$fields) {
    if (field$name %in% names(data)) {
      column <- cast_column(data[[field$name]], field$type)
      if (field$type %in% c("integer", "number", "boolean") && is.character(column)) {
        uncast <- c(uncast, field$name)
      }
      data[[field$name]] <- column
    }
  }
  if (length(uncast) > 0) {
    cli::cli_warn(
      c(
        "Some values of {.field {name}} do not fit the type of their column.",
        "x" = "Column{?s} kept as text: {.field {uncast}}.",
        "i" = "Use {.fun validate_ringingdp} to find the rows."
      ),
      class = "ringingdp_warning_type"
    )
  }
  standard <- intersect(field_names(schema), names(data))
  data[c(standard, setdiff(names(data), standard))]
}
