# Reading and using the ehrQL tpp schema in inst/schema/tpp.json.
#
# The JSON is written by data-raw/update_schema.py and never edited by hand.
# It holds what ehrQL declares about each table. It does not include
# `patient_id`, which ehrQL never declares but every table has; this file adds
# it as the first column wherever we list a table's columns.


# Reading the schema -----------------------------------------------------

# The whole tpp schema, as a nested list
load_schema <- function() {
  path <- system.file("schema", "tpp.json", package = "DummyOpenSAFELY")
  jsonlite::read_json(path, simplifyVector = FALSE)
}

# One table's schema
#
# table: A table name, e.g. `"medications"`.
# Returns a list with `rows_per_patient`, `registration_date_column` (`NULL`
#   if the table isn't registration-bound) and `columns`.
table_spec <- function(table) {
  tables <- load_schema()$tables
  if (!table %in% names(tables)) {
    stop(
      "`table` must be a table in the tpp schema, not \"", table, "\". ",
      "See `schema_tables()` for the list.",
      call. = FALSE
    )
  }
  tables[[table]]
}


# Columns and types --------------------------------------------------------

# Patient ID column which is not declared in the imported schema but is in 
# every table. written in the same shape as the columns in the JSON.
patient_id_column <- list(
  name = "patient_id",
  type = "int",
  description = "Patient identifier, shared across all tables.",
  constraints = list(list(type = "NotNull")),
  dummy_data_constraints = list()
)

# A table's columns, with `patient_id` first
table_columns <- function(table) {
  c(list(patient_id_column), table_spec(table)$columns)
}

# The R class used for a schema type
#
# Codes are always character: that keeps leading zeros, and some codes (dm+d)
# are too long for R's integers.
r_class <- function(type) {
  classes <- c(
    int = "integer",
    float = "numeric",
    bool = "logical",
    date = "Date",
    str = "character"
  )
  # Code types: SNOMEDCTCode, ICD10Code, ICD10MultiCodeString, ...
  if (grepl("Code", type, fixed = TRUE)) {
    return("character")
  }
  classes[[type]]
}

# Convert `values` to an R class
coerce_column <- function(values, class) {
  switch(class,
    integer = as.integer(values),
    numeric = as.numeric(values),
    logical = as.logical(values),
    character = as.character(values),
    # A Date stays as it is; a string must be "YYYY-MM-DD".
    Date = as.Date(values, format = "%Y-%m-%d")
  )
}


# Conforming a table to the schema -----------------------------------------

# Make a data frame match a table's schema exactly
#
# Every generator ends with this. It builds a new data.table with exactly the
# schema's columns, in schema order, `patient_id` first:
# * columns the schema has but `dummy_data` doesn't are added, all `NA`;
# * columns `dummy_data` has but the schema doesn't are left out;
# * each column is converted to its R class.
#
# dummy_data: A data frame or data.table. It isn't modified.
# table: A table name.
# Returns a data.table.
conform <- function(dummy_data, table) {
  columns <- table_columns(table)

  # One converted vector per schema column.
  out <- lapply(columns, function(column) {
    if (column$name %in% names(dummy_data)) {
      values <- dummy_data[[column$name]]
    } else {
      # A missing column starts as plain (logical) NA; coerce_column() then
      # gives it the right class, e.g. as.integer(NA) is NA_integer_.
      values <- rep(NA, nrow(dummy_data))
    }
    coerce_column(values, r_class(column$type))
  })
  names(out) <- vapply(columns, function(column) column$name, "")

  as.data.table(out)
}


# Describing constraints in words -----------------------------------------

# One constraint, in words
#
# Wording follows ehrQL's own descriptions (ehrql/query_model/table_schema.py).
describe_constraint <- function(constraint, type) {
  is_date <- type == "date"
  switch(constraint$type,
    NotNull = "never missing",
    Unique = "unique",
    FirstOfMonth = "always the first day of a month",
    Categorical = paste0(
      "one of: ",
      paste(vapply(constraint$values, format_value, ""), collapse = ", ")
    ),
    Regex = paste0("matches the regular expression ", constraint$regex),
    ClosedRange = paste0(
      "from ", constraint$minimum, " to ", constraint$maximum,
      if (!is.null(constraint$step) && constraint$step != 1) {
        paste0(", a multiple of ", constraint$step)
      }
    ),
    GeneralRange = describe_range(constraint, is_date),
    DateAfter = paste0(
      "on or after ", paste(unlist(constraint$column_names), collapse = ", ")
    )
  )
}

# A GeneralRange in words, e.g. "on or after 2016-04-01"
describe_range <- function(constraint, is_date) {
  # GeneralRange includes its ends unless the schema says otherwise.
  includes_min <- !isFALSE(constraint$includes_minimum)
  includes_max <- !isFALSE(constraint$includes_maximum)
  parts <- character()
  if (!is.null(constraint$minimum)) {
    words <- if (is_date) {
      if (includes_min) "on or after" else "after"
    } else {
      if (includes_min) "at least" else "more than"
    }
    parts <- c(parts, paste(words, constraint$minimum))
  }
  if (!is.null(constraint$maximum)) {
    words <- if (is_date) {
      if (includes_max) "on or before" else "before"
    } else {
      if (includes_max) "at most" else "less than"
    }
    parts <- c(parts, paste(words, constraint$maximum))
  }
  paste(parts, collapse = " and ")
}

# A categorical value for printing; JSON null (R NULL) shows as NA
format_value <- function(value) {
  if (is.null(value)) "NA" else as.character(value)
}

# All of a column's constraints of one kind, joined with "; "
describe_constraints <- function(constraints, type) {
  words <- vapply(constraints, describe_constraint, "", type = type)
  paste(words, collapse = "; ")
}


# Exported ------------------------------------------------------------------

#' Which version of ehrQL's schema this package uses
#'
#' The tpp schema is generated from ehrQL's source code on GitHub. This says
#' which commit it came from, and when.
#'
#' @return A list with the GitHub `repository`, the `ref` asked for (e.g.
#'   `"main"`), the `commit` SHA the files were read at, the last commit and
#'   date for each source file (`files`), and the date it was `retrieved`.
#' @export
#' @examples
#' version <- schema_version()
#' version$commit
#' version$retrieved
schema_version <- function() {
  load_schema()$source
}

#' The tables in the tpp schema
#'
#' @return A data.table with one row per table:
#'   * `table`: the table name, as ehrQL uses it;
#'   * `rows_per_patient`: `"one"` or `"many"`;
#'   * `registration_bound`: `TRUE` for tables whose records come from the GP
#'     record and only exist while a patient is registered;
#'   * `registration_date_column`: the date column checked against
#'     registration, or `NA`;
#'   * `n_columns`: the number of columns, including `patient_id`.
#' @export
#' @examples
#' tables <- schema_tables()
#' tables
#' tables[tables$registration_bound, ]
schema_tables <- function() {
  tables <- load_schema()$tables
  date_column <- vapply(tables, function(table) {
    if (is.null(table$registration_date_column)) NA_character_ else table$registration_date_column
  }, "")

  data.table(
    table = names(tables),
    rows_per_patient = vapply(tables, function(table) table$rows_per_patient, ""),
    registration_bound = !is.na(date_column),
    registration_date_column = unname(date_column),
    n_columns = vapply(tables, function(table) length(table$columns) + 1L, 0L)
  )
}

#' The columns of one tpp table
#'
#' @param table A table name; see [schema_tables()].
#' @return A data.table with one row per column, in the order the column
#'   appears in dummy data files:
#'   * `column`: its name;
#'   * `type`: ehrQL's type, e.g. `"date"` or `"SNOMEDCTCode"`;
#'   * `r_class`: the R class used for it;
#'   * `constraints`: rules real data always meets, in words;
#'   * `dummy_data_constraints`: extra rules ehrQL uses when it makes its own
#'     dummy data, in words;
#'   * `description`: ehrQL's description.
#'
#'   `patient_id` comes first. ehrQL doesn't declare it, but every table has it.
#' @export
#' @examples
#' schema_columns("patients")
#' schema_columns("apcs")[, c("column", "type", "dummy_data_constraints")]
schema_columns <- function(table) {
  columns <- table_columns(table)
  types <- vapply(columns, function(column) column$type, "")

  data.table(
    column = vapply(columns, function(column) column$name, ""),
    type = types,
    r_class = vapply(types, r_class, "", USE.NAMES = FALSE),
    constraints = vapply(columns, function(column) {
      describe_constraints(column$constraints, column$type)
    }, ""),
    dummy_data_constraints = vapply(columns, function(column) {
      describe_constraints(column$dummy_data_constraints, column$type)
    }, ""),
    description = vapply(columns, function(column) column$description, "")
  )
}
