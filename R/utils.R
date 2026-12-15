# Helper function for the table builders
#

# Dates ----------------------------------------------------------------------

# One date, given as a Date or a "YYYY-MM-DD" string.
# value: what the user passed.
# name: the argument's name, for the error message.
# Returns a Date.
as_date <- function(value, name) {
  if (length(value) == 1 && !is.na(value)) {
    if (inherits(value, "Date")) {
      return(value)
    }
    # as.Date() with an explicit format returns NA for anything that doesn't
    # match it, including impossible dates such as "2020-02-30".
    if (is.character(value) && grepl("^\\d{4}-\\d{2}-\\d{2}$", value)) {
      date <- as.Date(value, format = "%Y-%m-%d")
      if (!is.na(date)) {
        return(date)
      }
    }
  }
  stop("`", name, "` must be a single date: a Date or a \"YYYY-MM-DD\" string.",
       call. = FALSE)
}

# The simulation period: start_date must come before end_date. Both are Dates
# already (from as_date()).
check_period <- function(start_date, end_date) {
  if (start_date >= end_date) {
    stop("`start_date` must be before `end_date`.", call. = FALSE)
  }
}

# Moves each date back to the first day of its month, e.g. 1980-06-17 becomes
# 1980-06-01. ehrQL's patients.date_of_birth is always the first of a month.
first_of_month <- function(date) {
  as.Date(format(date, "%Y-%m-01"))
}


# Numbers --------------------------------------------------------------------

# Number validation 
check_number <- function(value, name, min = -Inf, max = Inf, whole = FALSE) {
  ok <- is.numeric(value) && length(value) == 1 && !is.na(value) &&
    value >= min && value <= max && (!whole || value == round(value))
  if (!ok) {
    stop("`", name, "` must be ", if (whole) "a whole number" else "a number",
         bounds_text(min, max), ".", call. = FALSE)
  }
  value
}

# The bounds part of an error message, e.g. " between 0 and 1".
bounds_text <- function(min, max) {
  if (is.finite(min) && is.finite(max)) {
    paste0(" between ", min, " and ", max)
  } else if (is.finite(min)) {
    paste0(" of at least ", min)
  } else if (is.finite(max)) {
    paste0(" of at most ", max)
  } else {
    ""
  }
}


# Parameters that can depend on the patient -----------------------------------

# The age (whole years on `date`) and sex of the given patients, one row each,
# for formulas passed to eval_param().
patient_data <- function(patients, patient_ids, date) {
  patient_row <- match(patient_ids, patients$patient_id)
  data.frame(
    age = floor(as.numeric(date - patients$date_of_birth[patient_row]) / 365.25),
    sex = patients$sex[patient_row]
  )
}

# A parameter given as a number, or as a one-sided formula using columns of
# `data`, e.g. death_rate = ~ 0.00003 * exp(0.095 * age).
# param: what the user passed.
# data: one row per patient, with the columns a formula may use.
# name: the argument's name, for error messages.
# min, max: the allowed range of the values.
# Returns a numeric vector with one value per row of `data`.
eval_param <- function(param, data, name, min = -Inf, max = Inf) {
  n_patients <- nrow(data)

  if (is.numeric(param) && length(param) == 1 && !is.na(param)) {
    values <- rep(param, n_patients)

  } else if (inherits(param, "formula") && length(param) == 2) {
    # A one-sided formula has two parts: `~` and the expression after it.
    expression <- param[[2]]

    # Every variable in the formula must be a column of `data` or something
    # the user defined in the place they wrote the formula.
    unknown <- setdiff(all.vars(expression), names(data))
    unknown <- unknown[!vapply(unknown, exists, TRUE, envir = environment(param))]
    if (length(unknown) > 0) {
      stop("`", name, "` uses ", paste0("`", unknown, "`", collapse = ", "),
           ", which isn't available. Available: ",
           paste0("`", names(data), "`", collapse = ", "), ".", call. = FALSE)
    }

    # Look up names in `data` first, then where the formula was written.
    values <- eval(expression, data, environment(param))
    if (is.numeric(values) && length(values) == 1) {
      values <- rep(values, n_patients)
    }
    if (!is.numeric(values) || length(values) != n_patients) {
      stop("`", name, "` must give one number per patient.", call. = FALSE)
    }

  } else {
    stop("`", name, "` must be a number or a one-sided formula, ",
         "e.g. `~ 0.01 * age`.", call. = FALSE)
  }

  bad <- is.na(values) | values < min | values > max
  if (any(bad)) {
    stop("`", name, "` must give values", bounds_text(min, max), ", but gave ",
         values[bad][1], " for ", sum(bad), " patient(s).", call. = FALSE)
  }
  values
}


# Random values ----------------------------------------------------------------

# Draws values for an argument that can vary from patient to patient.
# param: what the user passed, one of
#   * a function that takes a number of draws and returns that many values,
#     e.g. function(n_patients) runif(n_patients, 0, 100);
#   * a single value, which every draw gets, e.g. 50;
#   * named probabilities, e.g. c(female = 0.51, male = 0.49): each draw is
#     one of the names, chosen with those probabilities.
# n_draws: how many values to draw.
# name: the argument's name, for error messages.
# Returns a vector of n_draws values.
draw <- function(param, n_draws, name) {
  if (is.function(param)) {
    values <- param(n_draws)
    if (length(values) != n_draws) {
      stop("`", name, "` must return as many values as it is asked for.",
           call. = FALSE)
    }
    return(values)
  }

  if (is.numeric(param) && !is.null(names(param)) && all(names(param) != "")) {
    # A small tolerance lets rounding through, e.g. c(a = 1/3, b = 1/3, c = 1/3).
    if (anyNA(param) || any(param < 0) || abs(sum(param) - 1) > 1e-8) {
      stop("`", name, "` must be probabilities of at least 0 that add up to 1.",
           call. = FALSE)
    }
    # sample.int() picks positions 1, 2, ...; we then look up their names.
    positions <- sample.int(length(param), n_draws, replace = TRUE, prob = param)
    return(names(param)[positions])
  }

  if (length(param) == 1 && is.null(names(param)) && !is.na(param)) {
    return(rep(param, n_draws))
  }

  stop("`", name, "` must be a function of the number of values to draw, ",
       "a single value, or named probabilities such as ",
       "`c(female = 0.51, male = 0.49)`.", call. = FALSE)
}
