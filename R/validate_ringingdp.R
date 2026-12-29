#' Validate a Ringing Data Package
#'
#' Checks a Ringing Data Package object against the version of the Ringing DP standard that it
#' declares, and lists every problem.
#'
#' The checks and their names are those of the validator of the standard, described in
#' [Build and check a package](https://raphaelnussbaumer.com/Ringing-DP/datapackage/):
#'
#' 1. the metadata, against the package profile (`profile`, `inline-schema`);
#' 2. each table, against its schema (`schema`, `extra-column`) and its links to other tables
#'    (`link`);
#' 3. the rules across columns and tables, which are the SQL queries in `rules.csv` of the standard.
#'
#' If the metadata have errors or a required column is missing, only these problems are listed.
#'
#' Tables that are not part of the standard are not checked.
#'
#' @section JSON extension of DuckDB:
#' A few rules read JSON, such as the polygon of a site. DuckDB needs an extension for this. It is
#' downloaded the first time and kept in `tools::R_user_dir("ringingdp", "cache")`. If it cannot be
#' downloaded, these rules are listed as warnings that they were not checked.
#'
#' @inheritParams print.ringingdp
#' @param quiet If `TRUE`, do not print the summary.
#' @returns A [tibble::tibble()] with one row per problem, invisibly. It has no rows when there is
#'   no problem. Its columns are:
#'   - `level`: `error` makes the package invalid, `warning` marks valid but suspicious records and
#'     `note` suggests useful additions.
#'   - `rule`: name of the check.
#'   - `table`: name of the table, or `package`.
#'   - `row`: row of the CSV file, where the header is row 1. The first row of the data frame is
#'     therefore row 2.
#'   - `message`: description of the problem.
#' @family validation functions
#' @export
#' @examples
#' x <- example_dataset()
#' problems <- validate_ringingdp(x)
#' problems
validate_ringingdp <- function(x, quiet = FALSE) {
  check_ringingdp(x)
  version <- version(x)
  check_version(version)
  schemas <- standard_schemas(version)
  descriptor <- written_descriptor(x)

  problems <- validate_profile(descriptor, version, schemas)
  if (!any(problems$level == "error")) {
    names <- vapply(x$resources, \(resource) resource$name, character(1))
    names <- intersect(names, base::names(schemas))
    tables <- lapply(set_names(names), \(name) table_as_text(get_table(x, name)))
    missing <- validate_header(tables, schemas)
    problems <- if (nrow(missing) > 0) {
      rbind(problems, missing)
    } else {
      rbind(
        problems,
        validate_columns(tables, schemas, descriptor),
        validate_rules(tables, schemas, descriptor, version)
      )
    }
  }
  problems$row <- as.integer(problems$row)
  if (!quiet) {
    print_problems(problems)
  }
  invisible(problems)
}

problem <- function(rule, table, message, row = NA_integer_, level = "error") {
  n <- if (length(message) == 0) 0 else length(row)
  tibble::tibble(
    level = rep(level, n),
    rule = rep(rule, n),
    table = rep(table, n),
    row = row[seq_len(n)],
    message = rep_len(message, n)
  )
}

# The content of datapackage.json once written, without the data
written_descriptor <- function(x) {
  x$resources <- lapply(x$resources, \(resource) {
    if (is.data.frame(resource$data)) {
      resource$data <- NULL
      resource$path <- paste0(resource$name, ".csv")
    }
    resource
  })
  json <- jsonlite::toJSON(unclass(x), null = "null", na = "null", auto_unbox = TRUE)
  jsonlite::fromJSON(json, simplifyVector = FALSE)
}

validate_profile <- function(descriptor, version, schemas) {
  profile <- read_json(standard_path(version, "ringing-dp-profile.json"))
  messages <- json_problems(descriptor, profile$allOf[[2]])
  problems <- lapply(messages, \(message) problem("profile", "package", message))
  names <- vapply(descriptor$resources, \(resource) resource$name %||% "", character(1))
  if (anyDuplicated(names)) {
    problems <- c(problems, list(problem("profile", "package", "duplicate resource names")))
  }
  for (resource in descriptor$resources) {
    schema <- resource$schema
    if (!resource$name %in% names(schemas) || is.null(schema)) {
      next
    }
    if (is.list(schema)) {
      messages <- inline_schema_messages(schema, schemas[[resource$name]])
      problems <- c(
        problems,
        lapply(messages, \(message) {
          problem("inline-schema", resource$name, message)
        })
      )
    } else if (sub("/refs/tags/", "/", dirname(schema)) != standard_url_folder(descriptor)) {
      message <- "use the same version as the package profile"
      problems <- c(problems, list(problem("profile", resource$name, message)))
    }
  }
  do.call(rbind, c(list(problem("", "", character())), problems))
}

standard_url_folder <- function(descriptor) {
  sub("/refs/tags/", "/", dirname(descriptor[["$schema"]]))
}

# An inline schema may add fields but not change the standard ones
inline_schema_messages <- function(inline, schema) {
  messages <- character()
  for (key in c("primaryKey", "foreignKeys", "fieldsMatch", "missingValues")) {
    if (!identical(inline[[key]], schema[[key]])) {
      messages <- c(messages, paste("retain the standard", key))
    }
  }
  names <- field_names(inline)
  if (anyDuplicated(names)) {
    messages <- c(messages, "duplicate inline fields")
  }
  for (field in schema$fields) {
    inline_field <- c(inline$fields, list(list()))[[match(field$name, names, length(names) + 1)]]
    keys <- c("name", "type", "format", "constraints", "links_to")
    if (!all(vapply(keys, \(key) identical(inline_field[[key]], field[[key]]), logical(1)))) {
      messages <- c(
        messages,
        paste0(
          field$name,
          ": retain the standard type, format, constraints and links"
        )
      )
    }
  }
  messages
}

validate_header <- function(tables, schemas) {
  problems <- list(problem("", "", character()))
  for (name in names(tables)) {
    for (field in schemas[[name]]$fields) {
      if (isTRUE(field$constraints$required) && !field$name %in% names(tables[[name]])) {
        message <- paste("missing required column", field$name)
        problems <- c(problems, list(problem("schema", name, message)))
      }
    }
  }
  do.call(rbind, problems)
}

# Checks of single columns and of keys, from the table schemas
validate_columns <- function(tables, schemas, descriptor) {
  problems <- list()
  for (name in names(tables)) {
    data <- tables[[name]]
    schema <- schemas[[name]]
    add <- function(message, failed, rule = "schema", level = "error") {
      rows <- which(failed) + 1L
      problems[[length(problems) + 1]] <<- problem(rule, name, message, rows, level)
    }

    # Extra columns must be described in an inline schema
    resource <- Find(\(resource) resource$name == name, descriptor$resources)
    described <- field_names(if (is.list(resource$schema)) resource$schema else schema)
    for (column in setdiff(names(data), described)) {
      message <- paste("describe the extra column", column, "in an inline schema")
      problems[[length(problems) + 1]] <- problem("extra-column", name, message, level = "note")
    }

    for (field in schema$fields) {
      value <- data[[field$name]]
      constraints <- field$constraints
      if (is.null(value)) {
        next
      }
      present <- !is.na(value)
      fits <- fits_type(value, field$type)
      add(paste0(field$name, ": not of type ", field$type), !fits)
      number <- if (field$type %in% c("integer", "number")) {
        ifelse(fits, suppressWarnings(as.numeric(value)), NA)
      }
      if (identical(field$format, "email")) {
        add(
          paste0(field$name, ": not an email address"),
          present & !grepl("^[^@ ]+@[^@ ]+$", value)
        )
      }
      for (constraint in names(constraints)) {
        limit <- constraints[[constraint]]
        switch(
          constraint,
          required = if (limit) add(paste0(field$name, ": is required"), !present),
          unique = if (limit) {
            add(paste0(field$name, ": is not unique"), present & duplicated(value))
          },
          enum = add(
            paste0(field$name, ": not a value of its vocabulary"),
            present & !value %in% as.character(unlist(limit))
          ),
          pattern = add(
            paste0(field$name, ": does not match the pattern ", limit),
            present & !grepl(paste0("^(?:", limit, ")$"), value, perl = TRUE)
          ),
          minimum = add(paste0(field$name, ": is below ", limit), number < limit),
          maximum = add(paste0(field$name, ": is above ", limit), number > limit),
          cli::cli_abort("Constraint {.val {constraint}} is not supported.", .internal = TRUE)
        )
      }
    }

    # Keys
    key <- unlist(schema$primaryKey)
    if (length(key) > 0 && all(key %in% names(data))) {
      add(paste("duplicate", paste(key, collapse = ", ")), duplicated(data[key]))
    }
    for (foreign in schema$foreignKeys) {
      column <- foreign$fields[[1]]
      reference <- foreign$reference
      values <- tables[[reference$resource]][[reference$fields[[1]]]]
      if (column %in% names(data)) {
        message <- paste(column, "missing from", reference$resource)
        add(message, !is.na(data[[column]]) & !data[[column]] %in% values)
      }
    }

    # Links to optional tables
    for (field in schema$fields) {
      link <- field$links_to
      value <- data[[field$name]]
      if (
        is.null(link) ||
          is.null(value) ||
          !(link$resource %in% names(tables) || isTRUE(link$required))
      ) {
        next
      }
      ids <- if (isTRUE(link$multiple)) strsplit(value, ",", fixed = TRUE) else as.list(value)
      rows <- rep(seq_along(ids), lengths(ids))
      ids <- unlist(ids)
      missing <- !is.na(ids) & !ids %in% tables[[link$resource]][[link$field]]
      message <- paste(field$name, ids[missing], "missing from", link$resource)
      problems[[length(problems) + 1]] <- problem(
        "link",
        name,
        message[seq_len(sum(missing))],
        rows[missing] + 1L
      )
    }
  }
  do.call(rbind, problems)
}

# Rules across columns and tables: the queries in rules.csv of the standard, run by DuckDB
validate_rules <- function(tables, schemas, descriptor, version) {
  rules <- readr::read_csv(
    standard_path(version, "rules.csv"),
    col_types = readr::cols(.default = readr::col_character()),
    progress = FALSE
  )
  cache <- tools::R_user_dir("ringingdp", "cache")
  # DuckDB announces a temporary folder for extensions, which `cache` replaces
  suppressMessages(
    db <- DBI::dbConnect(duckdb::duckdb(config = list(extension_directory = cache)))
  )
  on.exit(DBI::dbDisconnect(db, shutdown = TRUE))
  load_tables(db, tables, schemas, descriptor)

  # Some rules need the JSON extension
  json <- grepl("json_", rules$sql, fixed = TRUE)
  unchecked <- rep(FALSE, nrow(rules))
  if (any(json) && !load_json_extension(db)) {
    unchecked <- json
  }

  problems <- list()
  for (i in seq_len(nrow(rules))) {
    rule <- rules[i, ]
    for (table in intersect(strsplit(rule$tables, ",")[[1]], c("package", names(tables)))) {
      problems[[length(problems) + 1]] <- if (unchecked[i]) {
        message <- "not checked: the JSON extension of DuckDB could not be downloaded"
        problem(rule$id, table, message, level = "warning")
      } else {
        sql <- paste(gsub("{table}", table, rule$sql, fixed = TRUE), "ORDER BY row")
        rows <- DBI::dbGetQuery(db, sql)$row
        problem(rule$id, table, rule$message, rows, rule$level)
      }
    }
  }
  do.call(rbind, problems)
}

load_json_extension <- function(db) {
  for (sql in c("LOAD json", "INSTALL json; LOAD json")) {
    if (!inherits(try(DBI::dbExecute(db, sql), silent = TRUE), "try-error")) {
      return(TRUE)
    }
  }
  FALSE
}

# One DuckDB table per standard table with all standard columns, as rules.csv expects. Absent tables
# are empty. Absent columns, and values that break the type or pattern of their column, are null.
# `unreadable` lists the columns of the latter in each row.
load_tables <- function(db, tables, schemas, descriptor) {
  json <- jsonlite::toJSON(descriptor, null = "null", auto_unbox = TRUE)
  DBI::dbWriteTable(db, "package", data.frame(descriptor = as.character(json)))
  types <- c(integer = "BIGINT", number = "DOUBLE", boolean = "BOOLEAN")
  columns <- list()
  for (name in names(schemas)) {
    schema <- schemas[[name]]
    data <- tables[[name]]
    all_names <- union(field_names(schema), names(data))
    columns[[name]] <- data.frame(table = name, name = all_names)

    # `row` is the row in the CSV file, where the header is row 1
    source <- data.frame(row = seq_len(NROW(data)) + 1L)
    unreadable <- rep("", nrow(source))
    for (field in schema$fields) {
      given <- data[[field$name]] %||% rep(NA_character_, nrow(source))
      value <- given
      if (!is.null(pattern <- field$constraints$pattern)) {
        value[!grepl(paste0("^(?:", pattern, ")$"), value, perl = TRUE)] <- NA
      }
      value[!fits_type(value, field$type)] <- NA
      broken <- !is.na(given) & is.na(value)
      unreadable[broken] <- paste0(unreadable[broken], ",", field$name)
      source[[field$name]] <- value
    }
    source$unreadable <- unreadable
    duckdb::duckdb_register(db, "source", source)
    casts <- vapply(
      schema$fields,
      \(field) {
        type <- if (field$type %in% names(types)) types[[field$type]] else "VARCHAR"
        paste0("TRY_CAST(", field$name, " AS ", type, ") AS ", field$name)
      },
      character(1)
    )
    casts <- paste(c(casts, "string_split(unreadable, ',') AS unreadable"), collapse = ", ")
    DBI::dbExecute(db, paste0("CREATE TABLE ", name, " AS SELECT row, ", casts, " FROM source"))
    duckdb::duckdb_unregister(db, "source")
  }
  DBI::dbWriteTable(db, "columns", do.call(rbind, columns))
}

# Print one line per rule, table and message, with its first rows
print_problems <- function(problems) {
  symbols <- c(error = "x", warning = "!", note = "i")
  for (level in names(symbols)) {
    group <- problems[problems$level == level, ]
    keys <- interaction(group$rule, group$table, group$message, drop = TRUE)
    for (key in unique(keys)) {
      rows <- group[keys == key, ]
      where <- rows$row[!is.na(rows$row)]
      where <- if (length(where) > 0) {
        more <- if (length(where) > 5) paste(" and", length(where) - 5, "more")
        paste0(" (row", if (length(where) > 1) "s", " ", toString(utils::head(where, 5)), more, ")")
      }
      text <- paste0("[", rows$rule[1], "] ", rows$table[1], ": ", rows$message[1], where)
      cli::cli_bullets(set_names("{text}", symbols[[level]]))
    }
  }
  n <- sum(problems$level == "error")
  if (n > 0) {
    cli::cli_alert_danger("The package is not valid: {n} error{?s}.")
  } else {
    cli::cli_alert_success("The package is valid.")
  }
}
