#' Simulate the apcs table
#'
#' Makes rows of ehrQL's `apcs` table (hospital admissions) for one condition.
#' Call it once per condition and combine the results with [rbind()].
#'
#' Each patient is admitted for the condition with chance `prevalence`. They
#' then have `n_admissions` stays, each starting on a random date in the time
#' period (after birth and `start_date`, before death and `end_date`), and
#' never before 2016-04-01, when the data starts. Each stay lasts
#' `length_of_stay` days, cut short at death or `end_date`. Stays can overlap.
#'
#' `primary_diagnosis` is picked at random from `codes` and is also the only
#' code in `all_diagnoses`, so ehrQL's `contains_any_of()` finds it.
#' `admission_method` is emergency for about 65% of stays, elective for 30%
#' and other for 5%. Discharge method and patient classification are `"1"`
#' (discharged on clinical advice; ordinary admission). Other columns are left
#' missing.
#'
#' @param patients A patients table, from [sim_patients()].
#' @param codes The condition's ICD-10 codes (without the dot, e.g.
#'   `"I219"`), as a character vector. The default is a small example list of
#'   heart attack codes.
#' @param prevalence The chance that a patient is admitted: a number, or a
#'   one-sided formula using `age` (on `end_date`) and `sex`.
#' @param n_admissions How many stays each admitted patient has: named
#'   probabilities such as `c("1" = 0.5, "2" = 0.5)`, or a single number.
#' @param length_of_stay Days from admission to discharge: a function that
#'   takes a number of stays and returns that many whole numbers of at least
#'   0, named probabilities, or a single number. The default has a mean of 4
#'   days and a long tail.
#' @param start_date,end_date The period for admissions: Dates or
#'   `"YYYY-MM-DD"` strings.
#' @return A data.table with ehrQL's `apcs` columns.
#' @export
#' @examples
#' set.seed(1)
#' patients <- sim_patients(1000)
#' admissions <- sim_apcs(patients)
#' head(admissions[, 1:9])
#'
#' # Two conditions, one with short stays
#' rbind(
#'   sim_apcs(patients),
#'   sim_apcs(patients, codes = c("I63", "I639"), prevalence = 0.05, length_of_stay = 1)
#' )
sim_apcs <- function(patients,
                     codes = ami_icd10_codes,
                     prevalence = 0.1,
                     n_admissions = c("1" = 0.6, "2" = 0.25, "3" = 0.15),
                     length_of_stay = function(n_stays) stats::rnbinom(n_stays, mu = 4, size = 0.4),
                     start_date = "2015-01-01",
                     end_date = "2024-12-31") {
  if (!is.character(codes) || length(codes) == 0 || anyNA(codes)) {
    stop("`codes` must be a character vector of ICD-10 codes.", call. = FALSE)
  }
  start_date <- as_date(start_date, "start_date")
  end_date <- as_date(end_date, "end_date")
  check_period(start_date, end_date)

  # Who is admitted, among patients with at least one day in the period after
  # the data starts.
  timeline <- make_timeline(patients, max(start_date, as.Date("2016-04-01")), end_date)
  chance <- eval_param(prevalence, patient_data(patients, timeline$patient_id, end_date),
                       "prevalence", min = 0, max = 1)
  timeline <- timeline[stats::runif(nrow(timeline)) < chance]

  stays_each <- suppressWarnings(as.integer(draw(n_admissions, nrow(timeline), "n_admissions")))
  if (anyNA(stays_each) || any(stays_each < 1)) {
    stop("`n_admissions` must give whole numbers of at least 1.", call. = FALSE)
  }

  # One row per stay. `owner` is each stay's position in `timeline`.
  owner <- rep(seq_len(nrow(timeline)), stays_each)
  n_stays <- length(owner)
  stay_days <- suppressWarnings(as.integer(draw(length_of_stay, n_stays, "length_of_stay")))
  if (anyNA(stay_days) || any(stay_days < 0)) {
    stop("`length_of_stay` must give whole numbers of at least 0.", call. = FALSE)
  }

  admission_date <- random_dates(timeline$from[owner], timeline$to[owner])
  primary_diagnosis <- sample(codes, n_stays, replace = TRUE)
  # Admission method codes: 11-13 elective, 21-28 emergency, 31 maternity,
  # 81 transfer. Rough splits, not from a source.
  admission_method <- c("11" = 0.15, "12" = 0.10, "13" = 0.05, "21" = 0.45,
                        "22" = 0.10, "28" = 0.10, "31" = 0.02, "81" = 0.03)

  admissions <- data.table(
    patient_id = timeline$patient_id[owner],
    # Random IDs, so combined calls are unlikely to share one.
    apcs_ident = sample.int(.Machine$integer.max, n_stays),
    admission_date = admission_date,
    discharge_date = pmin(admission_date + stay_days, timeline$to[owner]),
    discharge_method = rep("1", n_stays),
    admission_method = draw(admission_method, n_stays, "admission_method"),
    primary_diagnosis = primary_diagnosis,
    all_diagnoses = paste0("||", primary_diagnosis),
    patient_classification = rep("1", n_stays)
  )
  setorderv(admissions, c("patient_id", "admission_date"))
  conform(admissions, "apcs")
}
