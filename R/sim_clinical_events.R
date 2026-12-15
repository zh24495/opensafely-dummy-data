#' Simulate the clinical_events table
#'
#' Makes rows of ehrQL's `clinical_events` table for one condition or
#' measurement. Call it once per condition and
#' combine the results with [rbind()].
#'
#' Each patient has the condition with chance `prevalence`. They then get
#' `n_events` records, each on a random date in the time period (after birth
#' and `start_date`, before death and `end_date`) with a code picked at random
#' from `codes`. Give each condition its own `start_date` and `end_date` to
#' place it in time.
#'
#' `numeric_value` is missing unless `values` is given, e.g. for BMI or blood
#' pressure measurements. `ctv3_code` is missing unless `ctv3_codes` is given,
#' for studies that use CTV3 codelists (e.g. smoking status).
#' `consultation_id` is left missing.
#'
#' @param patients A patients table, from [sim_patients()].
#' @param codes The condition's SNOMED CT codes, as a character vector. The
#'   default is a small example list of hypertension codes.
#' @param ctv3_codes The condition's CTV3 codes, as a character vector, or
#'   `NULL` to leave `ctv3_code` missing. Each record gets one at random.
#' @param prevalence The chance that a patient has the condition: a number,
#'   or a one-sided formula using `age` (on `end_date`) and `sex`.
#' @param n_events How many records each patient with the condition has:
#'   named probabilities such as `c("1" = 0.5, "2" = 0.5)`, or a single number
#'   for everyone.
#' @param values Values for `numeric_value`: `NULL` for none, a function that
#'   takes a number of records and returns that many numbers, or a single
#'   number.
#' @param start_date,end_date The period for records: Dates or `"YYYY-MM-DD"`
#'   strings. Give a condition its own period to place it in time.
#' @return A data.table with ehrQL's `clinical_events` columns.
#' @export
#' @examples
#' set.seed(1)
#' patients <- sim_patients(1000)
#' events <- sim_clinical_events(patients)
#' head(events)
#'
#' # Two conditions in different periods, one with measurements
#' rbind(
#'   sim_clinical_events(patients, prevalence = 0.1, start_date = "1990-01-01"),
#'   sim_clinical_events(patients, codes = "60621009", prevalence = 0.5, n_events = 3,
#'                       values = function(n_values) round(rnorm(n_values, 27, 5), 1))
#' )
#'
#' # Smoking status recorded with CTV3 codes
#' smoking <- sim_clinical_events(patients, ctv3_codes = c("1373.", "137F.", "XE0oh"),
#'                                prevalence = 0.9)
#' head(smoking)
sim_clinical_events <- function(patients,
                                codes = hypertension_codes,
                                ctv3_codes = NULL,
                                prevalence = 0.2,
                                n_events = c("1" = 0.5, "2" = 0.3, "3" = 0.2),
                                values = NULL,
                                start_date = "2015-01-01",
                                end_date = "2024-12-31") {
  if (!is.character(codes) || length(codes) == 0 || anyNA(codes)) {
    stop("`codes` must be a character vector of SNOMED CT codes.", call. = FALSE)
  }
  if (!is.null(ctv3_codes) &&
      (!is.character(ctv3_codes) || length(ctv3_codes) == 0 || anyNA(ctv3_codes))) {
    stop("`ctv3_codes` must be NULL or a character vector of CTV3 codes.", call. = FALSE)
  }
  start_date <- as_date(start_date, "start_date")
  end_date <- as_date(end_date, "end_date")
  check_period(start_date, end_date)

  # Who has the condition, among patients with at least one day in the period.
  timeline <- make_timeline(patients, start_date, end_date)
  patient_row <- match(timeline$patient_id, patients$patient_id)
  age_on_end_date <- floor(as.numeric(end_date - patients$date_of_birth[patient_row]) / 365.25)
  patient_data <- data.frame(age = age_on_end_date, sex = patients$sex[patient_row])
  chance <- eval_param(prevalence, patient_data, "prevalence", min = 0, max = 1)
  timeline <- timeline[stats::runif(nrow(timeline)) < chance]

  events_each <- suppressWarnings(as.integer(draw(n_events, nrow(timeline), "n_events")))
  if (anyNA(events_each) || any(events_each < 1)) {
    stop("`n_events` must give whole numbers of at least 1.", call. = FALSE)
  }

  # One row per record. `owner` is each record's position in `timeline`.
  owner <- rep(seq_len(nrow(timeline)), events_each)
  n_records <- length(owner)
  events <- data.table(
    patient_id = timeline$patient_id[owner],
    date = random_dates(timeline$from[owner], timeline$to[owner]),
    snomedct_code = sample(codes, n_records, replace = TRUE)
  )

  if (!is.null(ctv3_codes)) {
    set(events, j = "ctv3_code", value = sample(ctv3_codes, n_records, replace = TRUE))
  }

  if (!is.null(values)) {
    numeric_values <- draw(values, n_records, "values")
    if (!is.numeric(numeric_values)) {
      stop("`values` must give numbers.", call. = FALSE)
    }
    set(events, j = "numeric_value", value = as.numeric(numeric_values))
  }

  setorderv(events, c("patient_id", "date"))
  conform(events, "clinical_events")
}
