#' Simulate any table from its schema
#'
#' Fills any table in the tpp schema using only what the schema says about
#' its columns. The data are valid but not realistic: use it for tables that
#' have no generator of their own, and set the columns you need with
#' `columns`.
#'
#' Each patient gets `n_rows` rows (at most one for tables with one row per
#' patient, such as `ethnicity_from_sus`). Each column is filled according to
#' its type:
#' * columns with a list of allowed values: one of those values;
#' * columns with a range (e.g. `imd_rounded`): a value in that range;
#' * dates: a random date in the patient's time window (after birth and
#'   `start_date`, before death and `end_date`), no earlier than the date the
#'   data source starts (e.g. 2017-10-01 for `emergency_care_attendances`).
#'   A date that must come after other dates in the row is moved to the
#'   latest of them;
#' * codes: picked from a few example codes for the coding system. OPCS-4
#'   codes are left missing;
#' * other columns: `TRUE`/`FALSE`, whole numbers from 1 to 1000, numbers from
#'   0 to 100, or text such as `"algorithm_version_3"`. Columns that must
#'   match a pattern (e.g. `msoa_code`) are left missing.
#'
#' @param table A table name; see [schema_tables()].
#' @param patients A patients table, from [sim_patients()].
#' @param n_rows How many rows each patient gets: a function that takes a
#'   number of patients and returns that many whole numbers, named
#'   probabilities such as `c("0" = 0.5, "1" = 0.5)`, or a single number.
#' @param columns A named list of values for chosen columns, replacing the
#'   generic ones. Each can be a single value, a vector of values to pick from
#'   at random (e.g. a codelist), named probabilities, or a function that
#'   takes a number of rows and returns that many values.
#' @param start_date,end_date The period for dates: Dates or `"YYYY-MM-DD"`
#'   strings.
#' @return A data.table with the table's columns.
#' @export
#' @examples
#' set.seed(1)
#' patients <- sim_patients(1000)
#' head(sim_generic("emergency_care_attendances", patients))
#'
#' # One eFI score per patient, as ehrQL's electronic_frailty_index() expects
#' efi <- sim_generic("decision_support_values", patients, n_rows = 1,
#'   columns = list(algorithm_description = "UK Electronic Frailty Index (eFI)",
#'                  numeric_value = function(n_values) round(runif(n_values), 3)))
#' head(efi)
sim_generic <- function(table,
                        patients,
                        n_rows = function(n_patients) stats::rpois(n_patients, 1),
                        columns = list(),
                        start_date = "2015-01-01",
                        end_date = "2024-12-31") {
  spec <- table_spec(table)
  if (table == "patients") {
    stop("Use `sim_patients()` for the patients table.", call. = FALSE)
  }
  column_names <- vapply(spec$columns, function(column) column$name, "")
  if (!is.list(columns) || (length(columns) > 0 && is.null(names(columns)))) {
    stop("`columns` must be a named list, e.g. `list(code = \"A\")`.", call. = FALSE)
  }
  unknown <- setdiff(names(columns), column_names)
  if (length(unknown) > 0) {
    stop("`columns` names ", paste0("`", unknown, "`", collapse = ", "),
         ", which isn't a column of ", table, ". See `schema_columns(\"", table,
         "\")`.", call. = FALSE)
  }
  start_date <- as_date(start_date, "start_date")
  end_date <- as_date(end_date, "end_date")
  check_period(start_date, end_date)

  # Dates start no earlier than the data source does, e.g. 2017-10-01.
  timeline <- make_timeline(patients, start_date, end_date)
  source_start <- unlist(lapply(spec$columns, function(column) {
    lapply(find_constraints(column, "GeneralRange"), function(constraint) constraint$minimum)
  }))
  if (length(source_start) > 0) {
    set(timeline, j = "from", value = pmax(timeline$from, max(as.Date(source_start))))
    timeline <- timeline[timeline$from <= timeline$to]
  }

  rows_each <- suppressWarnings(as.integer(draw(n_rows, nrow(timeline), "n_rows")))
  if (anyNA(rows_each) || any(rows_each < 0)) {
    stop("`n_rows` must give whole numbers of at least 0.", call. = FALSE)
  }
  if (spec$rows_per_patient == "one") {
    rows_each <- pmin(rows_each, 1L)
  }

  # One row per record. `owner` is each record's position in `timeline`.
  owner <- rep(seq_len(nrow(timeline)), rows_each)
  generic <- data.table(patient_id = timeline$patient_id[owner])
  for (column in spec$columns) {
    set(generic, j = column$name,
        value = generic_values(column, timeline$from[owner], timeline$to[owner]))
  }

  # A date that must come after other dates is moved to the latest of them.
  for (column in spec$columns) {
    for (constraint in find_constraints(column, "DateAfter")) {
      earlier <- unlist(constraint$column_names)
      dates <- unname(as.list(generic)[c(column$name, earlier)])
      set(generic, j = column$name, value = do.call(pmax, dates))
    }
  }

  # The user's own values replace the generic ones.
  for (column_name in names(columns)) {
    values <- columns[[column_name]]
    name <- paste0("columns$", column_name)
    if (is.atomic(values) && length(values) > 1 && is.null(names(values))) {
      values <- pick(values, nrow(generic))
    } else {
      values <- draw(values, nrow(generic), name)
    }
    set(generic, j = column_name, value = values)
  }

  conform(generic, table)
}

# A column's constraints of one type, from both of the schema's lists.
find_constraints <- function(column, type) {
  constraints <- c(column$constraints, column$dummy_data_constraints)
  Filter(function(constraint) constraint$type == type, constraints)
}

# `n_values` values picked at random from `values`. (sample() would treat a
# single number such as 5 as 1:5.)
pick <- function(values, n_values) {
  values[sample.int(length(values), n_values, replace = TRUE)]
}

# Generic values for one column, one per row. `from` and `to` are each row's
# time window.
generic_values <- function(column, from, to) {
  n_values <- length(from)
  allowed <- find_constraints(column, "Categorical")
  in_range <- find_constraints(column, "ClosedRange")

  if (column$type == "date") {
    return(random_dates(from, to))
  }
  if (length(allowed) > 0) {
    return(pick(unlist(allowed[[1]]$values), n_values))
  }
  if (length(in_range) > 0) {
    range <- in_range[[1]]
    step <- if (is.null(range$step)) 1 else range$step
    return(pick(seq(range$minimum, range$maximum, by = step), n_values))
  }
  if (length(find_constraints(column, "Regex")) > 0) {
    return(rep(NA, n_values))
  }
  example_codes <- switch(column$type,
    SNOMEDCTCode = hypertension_codes,
    DMDCode = ace_inhibitor_codes,
    ICD10Code = ami_icd10_codes,
    ICD10MultiCodeString = paste0("||", ami_icd10_codes),
    CTV3Code = smoking_ctv3_codes,
    NULL
  )
  if (!is.null(example_codes)) {
    return(pick(example_codes, n_values))
  }
  switch(column$type,
    bool = sample(c(TRUE, FALSE), n_values, replace = TRUE),
    int = sample.int(1000, n_values, replace = TRUE),
    float = stats::runif(n_values, 0, 100),
    str = paste0(column$name, "_", sample.int(5, n_values, replace = TRUE)),
    rep(NA, n_values)
  )
}
