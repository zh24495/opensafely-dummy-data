#' Simulate the emergency_care_attendances table
#'
#' Makes rows of ehrQL's `emergency_care_attendances` table (A&E visits) for
#' one reason for attending. Call it once per reason and combine the results
#' with [rbind()].
#'
#' Each patient attends with chance `prevalence`. They then have
#' `n_attendances` visits, each on a random date in the time period (after
#' birth and `start_date`, before death and `end_date`), and never before
#' 2017-10-01, when the data starts. `diagnosis_01` is picked at random from
#' `codes`, or left missing when `codes` is `NULL`. The other diagnoses and
#' `discharge_destination` are left missing.
#'
#' @param patients A patients table, from [sim_patients()].
#' @param codes SNOMED CT codes for the diagnosis, as a character vector, or
#'   `NULL` to leave it missing.
#' @param prevalence The chance that a patient attends: a number, or a
#'   one-sided formula using `age` (on `end_date`) and `sex`.
#' @param n_attendances How many visits each patient who attends has: named
#'   probabilities such as `c("1" = 0.5, "2" = 0.5)`, or a single number.
#' @param start_date,end_date The period for visits: Dates or `"YYYY-MM-DD"`
#'   strings.
#' @return A data.table with ehrQL's `emergency_care_attendances` columns.
#' @export
#' @examples
#' set.seed(1)
#' patients <- sim_patients(1000)
#' attendances <- sim_emergency_care_attendances(patients)
#' head(attendances[, 1:5])
#'
#' # Older patients attend more often
#' sim_emergency_care_attendances(patients, prevalence = ~ ifelse(age >= 75, 0.5, 0.2))
sim_emergency_care_attendances <- function(patients,
                                           codes = NULL,
                                           prevalence = 0.3,
                                           n_attendances = c("1" = 0.6, "2" = 0.25, "3" = 0.15),
                                           start_date = "2015-01-01",
                                           end_date = "2024-12-31") {
  if (!is.null(codes) && (!is.character(codes) || length(codes) == 0 || anyNA(codes))) {
    stop("`codes` must be NULL or a character vector of SNOMED CT codes.", call. = FALSE)
  }
  start_date <- as_date(start_date, "start_date")
  end_date <- as_date(end_date, "end_date")
  check_period(start_date, end_date)

  # Who attends, among patients with at least one day in the period after the
  # data starts.
  timeline <- make_timeline(patients, max(start_date, as.Date("2017-10-01")), end_date)
  chance <- eval_param(prevalence, patient_data(patients, timeline$patient_id, end_date),
                       "prevalence", min = 0, max = 1)
  timeline <- timeline[stats::runif(nrow(timeline)) < chance]

  visits_each <- suppressWarnings(as.integer(draw(n_attendances, nrow(timeline), "n_attendances")))
  if (anyNA(visits_each) || any(visits_each < 1)) {
    stop("`n_attendances` must give whole numbers of at least 1.", call. = FALSE)
  }

  # One row per visit. `owner` is each visit's position in `timeline`.
  owner <- rep(seq_len(nrow(timeline)), visits_each)
  n_visits <- length(owner)
  attendances <- data.table(
    patient_id = timeline$patient_id[owner],
    # Random IDs, so combined calls are unlikely to share one.
    id = sample.int(.Machine$integer.max, n_visits),
    arrival_date = random_dates(timeline$from[owner], timeline$to[owner])
  )
  if (!is.null(codes)) {
    set(attendances, j = "diagnosis_01", value = sample(codes, n_visits, replace = TRUE))
  }

  setorderv(attendances, c("patient_id", "arrival_date"))
  conform(attendances, "emergency_care_attendances")
}
