# Checking dummy tables against the schema, for tests.
#
# testthat loads files named helper*.R before running the tests, so every
# test file can use expect_valid().
#
# Checks on each table:
# * column names, order and R classes;
# * every rule in the schema's `constraints`, e.g. allowed values for `sex`;
# * from the schema's `dummy_data_constraints`, only date ordering
#   (`DateAfter`) and ranges (`GeneralRange`), e.g. hospital admissions on or
#   after 2016-04-01;
# * at most one row per patient, for tables with one row per patient.
# Checks against `patients`, when it's included:
# * every `patient_id` is in `patients`;
# * no date is before the patient's birth or after their death (except
#   `practice_systmone_go_live_date`, which is the practice's date).
# As in ehrQL, a missing value breaks only the "never missing" rule.


# Expectation -------------------------------------------------------------------

# Passes if the tables have no problems; otherwise fails, listing them.
# tables: a named list of tables, e.g. list(patients = patients).
expect_valid <- function(tables) {
  problems <- validation_problems(tables)
  expect(
    nrow(problems) == 0,
    paste0("The tables have ", nrow(problems), " problem(s):\n",
           paste(utils::capture.output(print(problems)), collapse = "\n"))
  )
  invisible(tables)
}

# Every problem in a named list of tables, as a data.table with columns
# `table`, `column`, `problem` and `n_rows` (how many rows have it; NA for
# problems with a whole column). No rows means no problems.
validation_problems <- function(tables) {
  problems <- list()
  for (table_name in names(tables)) {
    problems <- c(problems, check_table(tables[[table_name]], table_name))
  }
  if ("patients" %in% names(tables)) {
    for (table_name in names(tables)) {
      problems <- c(problems,
                    check_against_patients(tables[[table_name]], table_name, tables$patients))
    }
  }

  problems <- rbindlist(problems)
  if (nrow(problems) == 0) {
    problems <- data.table(table = character(), column = character(),
                           problem = character(), n_rows = integer())
  }
  problems
}


# Recording problems -------------------------------------------------------------

# One problem, as a one-row data.table. Every check returns a list of these.
new_problem <- function(table_name, column_name, description, n_rows) {
  data.table(table = table_name, column = column_name,
             problem = description, n_rows = as.integer(n_rows))
}


# Checks on one table --------------------------------------------------------------

# Columns, classes, constraints and rows per patient for one table.
# Returns a list of problems (possibly empty).
check_table <- function(dummy_data, table_name) {
  problems <- list()
  columns <- table_columns(table_name)
  expected_names <- vapply(columns, function(column) column$name, "")

  for (missing_name in setdiff(expected_names, names(dummy_data))) {
    problems <- c(problems, list(new_problem(table_name, missing_name, "column is missing", NA)))
  }
  for (extra_name in setdiff(names(dummy_data), expected_names)) {
    problems <- c(problems, list(new_problem(table_name, extra_name, "column isn't in the schema", NA)))
  }
  if (setequal(names(dummy_data), expected_names) &&
      !identical(names(dummy_data), expected_names)) {
    problems <- c(problems, list(new_problem(table_name, NA_character_, "columns aren't in schema order", NA)))
  }

  for (column in columns) {
    values <- dummy_data[[column$name]]
    if (is.null(values)) {
      next  # already reported as missing
    }

    expected_class <- r_class(column$type)
    if (!has_class(values, expected_class)) {
      problems <- c(problems, list(new_problem(
        table_name, column$name,
        paste0("should be ", expected_class, ", not ", class(values)[1]), NA
      )))
      next  # the values can't be checked against the rules
    }

    # All of `constraints`, but only these two kinds of `dummy_data_constraints`.
    dummy_rules <- Filter(
      function(constraint) constraint$type %in% c("DateAfter", "GeneralRange"),
      column$dummy_data_constraints
    )
    for (constraint in c(column$constraints, dummy_rules)) {
      n_failing <- count_failing(constraint, values, column$type, dummy_data)
      if (n_failing > 0) {
        problems <- c(problems, list(new_problem(
          table_name, column$name,
          paste0("breaks rule: ", describe_constraint(constraint, column$type)),
          n_failing
        )))
      }
    }
  }

  if (table_spec(table_name)$rows_per_patient == "one" && !is.null(dummy_data$patient_id)) {
    n_repeated <- sum(duplicated(dummy_data$patient_id))
    if (n_repeated > 0) {
      problems <- c(problems, list(new_problem(
        table_name, "patient_id", "more than one row for a patient", n_repeated
      )))
    }
  }

  problems
}

# Whether a column has the R class the schema expects.
has_class <- function(values, expected_class) {
  switch(expected_class,
    integer = is.integer(values),
    numeric = is.double(values),
    logical = is.logical(values),
    character = is.character(values),
    Date = inherits(values, "Date")
  )
}

# How many rows break one rule. As in ehrQL, missing values break only NotNull.
# constraint: one rule from the schema.
# values: the column being checked.
# type: the column's schema type.
# dummy_data: the whole table, for rules that compare with other columns.
count_failing <- function(constraint, values, type, dummy_data) {
  present <- !is.na(values)

  if (constraint$type == "NotNull") {
    return(sum(!present))
  }

  # Every other rule looks only at the values that are present.
  # (DateAfter is the exception: it needs the row positions too.)
  if (constraint$type == "DateAfter") {
    is_early <- rep(FALSE, length(values))
    for (other_name in unlist(constraint$column_names)) {
      other_values <- dummy_data[[other_name]]
      if (inherits(other_values, "Date")) {
        is_early <- is_early | (present & !is.na(other_values) & values < other_values)
      }
    }
    return(sum(is_early))
  }

  values <- values[present]
  switch(constraint$type,
    Unique = sum(duplicated(values)),
    FirstOfMonth = sum(format(values, "%d") != "01"),
    # Compare as text, so dates and numbers match the schema's values.
    # unlist() drops JSON nulls, so Categorical([None]) allows only NA.
    Categorical = sum(!as.character(values) %in% as.character(unlist(constraint$values))),
    # The whole value must match, not just its start.
    Regex = sum(!grepl(paste0("^(?:", constraint$regex, ")$"), values, perl = TRUE)),
    ClosedRange = sum(values < constraint$minimum | values > constraint$maximum |
                        values %% (if (is.null(constraint$step)) 1 else constraint$step) != 0),
    GeneralRange = count_outside_range(constraint, values, type)
  )
}

# How many values fall outside a GeneralRange. The schema holds date limits
# as "YYYY-MM-DD" strings.
count_outside_range <- function(constraint, values, type) {
  as_limit <- function(limit) if (type == "date") as.Date(limit) else limit
  outside <- rep(FALSE, length(values))
  if (!is.null(constraint$minimum)) {
    minimum <- as_limit(constraint$minimum)
    if (isFALSE(constraint$includes_minimum)) {
      outside <- outside | values <= minimum
    } else {
      outside <- outside | values < minimum
    }
  }
  if (!is.null(constraint$maximum)) {
    maximum <- as_limit(constraint$maximum)
    if (isFALSE(constraint$includes_maximum)) {
      outside <- outside | values >= maximum
    } else {
      outside <- outside | values > maximum
    }
  }
  sum(outside)
}


# Checks against patients ----------------------------------------------------------

# Dates that are the practice's, not the patient's, so can be before birth.
not_patient_dates <- c("practice_systmone_go_live_date")

# Patient IDs and dates in one table, compared with `patients`.
# Returns a list of problems (possibly empty).
check_against_patients <- function(dummy_data, table_name, patients) {
  problems <- list()
  # The checks below need these columns with the right classes; if they're
  # wrong, check_table() has already reported it.
  if (!is.integer(dummy_data$patient_id) || !is.integer(patients$patient_id) ||
      !inherits(patients$date_of_birth, "Date") ||
      !inherits(patients$date_of_death, "Date")) {
    return(problems)
  }

  # Each row's position in `patients` (NA if the patient isn't there). The
  # patients table is compared row by row with itself, so a repeated
  # patient_id (reported by check_table()) doesn't cause false problems here.
  if (table_name == "patients") {
    patient_row <- seq_len(nrow(dummy_data))
  } else {
    patient_row <- match(dummy_data$patient_id, patients$patient_id)
  }
  n_unknown <- sum(is.na(patient_row) & !is.na(dummy_data$patient_id))
  if (n_unknown > 0) {
    problems <- c(problems, list(new_problem(
      table_name, "patient_id", "patient isn't in `patients`", n_unknown
    )))
  }

  birth <- patients$date_of_birth[patient_row]
  death <- patients$date_of_death[patient_row]
  for (column in table_columns(table_name)) {
    values <- dummy_data[[column$name]]
    if (column$type != "date" || column$name %in% not_patient_dates ||
        !inherits(values, "Date")) {
      next
    }
    n_before_birth <- sum(values < birth, na.rm = TRUE)
    if (n_before_birth > 0) {
      problems <- c(problems, list(new_problem(
        table_name, column$name, "date is before the patient's date of birth", n_before_birth
      )))
    }
    n_after_death <- sum(values > death, na.rm = TRUE)
    if (n_after_death > 0) {
      problems <- c(problems, list(new_problem(
        table_name, column$name, "date is after the patient's date of death", n_after_death
      )))
    }
  }
  problems
}
