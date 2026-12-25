# A small JSON Schema validator, for the keywords used in the Ringing DP profile. It stops on any
# other keyword, so that a new version of the profile cannot be half checked in silence.

annotations <- c("$schema", "title", "description", "examples", "format")

# Problems of `value` as a character vector of messages that start with the JSON path
json_problems <- function(value, schema, path = "$") {
  problems <- character()
  add <- function(...) problems <<- c(problems, ...)
  is_object <- is.list(value) && (is_named(value) || identical(attr(value, "names"), character()))
  is_array <- is.list(value) && !is_object
  valid <- function(value, schema) length(json_problems(value, schema)) == 0

  for (keyword in setdiff(names(schema), c(annotations, "then", "minContains", "maxContains"))) {
    rule <- schema[[keyword]]
    switch(
      keyword,
      type = {
        types <- c(
          object = is_object,
          array = is_array,
          string = is_string(value)
        )
        if (!any(types[unlist(rule)])) {
          add(paste0(path, ": is not of type ", paste(unlist(rule), collapse = " or ")))
        }
      },
      required = if (is_object) {
        for (name in setdiff(unlist(rule), names(value))) {
          add(paste0(path, ": '", name, "' is a required property"))
        }
      },
      properties = if (is_object) {
        for (name in intersect(names(rule), names(value))) {
          add(json_problems(value[[name]], rule[[name]], paste0(path, ".", name)))
        }
      },
      items = if (is_array) {
        for (i in seq_along(value)) {
          add(json_problems(value[[i]], rule, paste0(path, "[", i - 1, "]")))
        }
      },
      pattern = if (is_string(value) && !grepl(rule, value, perl = TRUE)) {
        add(paste0(path, ": '", value, "' does not match '", rule, "'"))
      },
      enum = if (!is_string(value) || !value %in% unlist(rule)) {
        add(paste0(path, ": is not one of ", paste(unlist(rule), collapse = ", ")))
      },
      const = if (!identical(value, rule)) {
        add(paste0(path, ": must be '", rule, "'"))
      },
      minLength = if (is_string(value) && nchar(value) < rule) {
        add(paste0(path, ": is too short"))
      },
      minItems = if (is_array && length(value) < rule) {
        add(paste0(path, ": must have at least ", rule, " item"))
      },
      contains = if (is_array) {
        n <- sum(vapply(value, valid, logical(1), schema = rule))
        what <- unlist(rule$properties$name)
        if (n < (schema$minContains %||% 1)) {
          add(paste0(path, ": must contain ", paste(what, collapse = " or ")))
        }
        if (n > (schema$maxContains %||% Inf)) {
          add(paste0(path, ": contains ", paste(what, collapse = " or "), " more than once"))
        }
      },
      allOf = for (part in rule) {
        add(json_problems(value, part, path))
      },
      oneOf = if (sum(vapply(rule, \(part) valid(value, part), logical(1))) != 1) {
        add(paste0(path, ": does not match exactly one of the allowed forms"))
      },
      not = if (valid(value, rule)) {
        add(paste0(path, ": is not allowed"))
      },
      `if` = if (valid(value, rule)) add(json_problems(value, schema$then, path)),
      cli::cli_abort("JSON Schema keyword {.val {keyword}} is not supported.", .internal = TRUE)
    )
  }
  problems
}
