#' Simulate the medications table
#'
#' Makes rows of ehrQL's `medications` table for one drug: Call it once per drug and combine the
#' results with [rbind()].
#'
#' Each patient is on the drug with chance `prevalence`. Their first
#' prescription is on a random date in the time period (after birth and
#' `start_date`, before death and `end_date`), for one product picked at
#' random from `codes`, which they keep. Prescriptions then repeat every
#' `interval_days`. After each prescription:
#' * with chance `p_stop` the course stops. A stopped course restarts with
#'   chance `p_restart`, `restart_days` later; otherwise there are no more
#'   prescriptions;
#' * otherwise, with chance `p_gap`, the next prescription is `gap_days` late.
#'
#' `consultation_id` is left missing.
#'
#' @param patients A patients table, from [sim_patients()].
#' @param codes The drug's dm+d codes, as a character vector. The default is a
#'   small example list of ACE inhibitors.
#' @param prevalence The chance that a patient is on the drug: a number, or a
#'   one-sided formula using `age` (on `end_date`) and `sex`.
#' @param interval_days Days between prescriptions, fixed for each patient:
#'   named probabilities such as `c("28" = 0.7, "56" = 0.3)`, or a single
#'   number for everyone.
#' @param p_stop The chance that the course stops after each prescription: a
#'   number, or a one-sided formula using `age` and `sex`.
#' @param p_restart The chance that a stopped course restarts.
#' @param restart_days How many days after the last prescription a restarted
#'   course starts again: a function that takes a number of restarts and
#'   returns that many, or a single number.
#' @param p_gap The chance that a prescription is late, if the course hasn't
#'   stopped.
#' @param gap_days How many days late: a function that takes a number of gaps
#'   and returns that many, or a single number.
#' @param start_date,end_date The period for prescriptions: Dates or
#'   `"YYYY-MM-DD"` strings. Give a drug its own period to place it in time.
#' @return A data.table with ehrQL's `medications` columns.
#' @export
#' @examples
#' set.seed(1)
#' patients <- sim_patients(1000)
#' medications <- sim_medications(patients)
#' head(medications)
#'
#' # Older patients stop more often; nobody restarts
#' sim_medications(patients, p_stop = ~ ifelse(age >= 80, 0.05, 0.01), p_restart = 0)
sim_medications <- function(patients,
                            codes = ace_inhibitor_codes,
                            prevalence = ~ pmin(0.4, 0.01 * pmax(age - 30, 0)),
                            interval_days = c("28" = 0.7, "56" = 0.25, "84" = 0.05),
                            p_stop = 0.02,
                            p_restart = 0.3,
                            restart_days = function(n_restarts) sample(60:365, n_restarts, replace = TRUE),
                            p_gap = 0.05,
                            gap_days = function(n_gaps) sample(30:180, n_gaps, replace = TRUE),
                            start_date = "2015-01-01",
                            end_date = "2024-12-31") {
  if (!is.character(codes) || length(codes) == 0 || anyNA(codes)) {
    stop("`codes` must be a character vector of dm+d codes.", call. = FALSE)
  }
  check_number(p_restart, "p_restart", min = 0, max = 1)
  check_number(p_gap, "p_gap", min = 0, max = 1)
  start_date <- as_date(start_date, "start_date")
  end_date <- as_date(end_date, "end_date")
  check_period(start_date, end_date)

  # Who is on the drug, among patients with at least one day in the period.
  timeline <- make_timeline(patients, start_date, end_date)
  patient_row <- match(timeline$patient_id, patients$patient_id)
  age_on_end_date <- floor(as.numeric(end_date - patients$date_of_birth[patient_row]) / 365.25)
  patient_data <- data.frame(age = age_on_end_date, sex = patients$sex[patient_row])
  chance_on_drug <- eval_param(prevalence, patient_data, "prevalence", min = 0, max = 1)
  chance_of_stop <- eval_param(p_stop, patient_data, "p_stop", min = 0, max = 1)

  on_drug <- stats::runif(nrow(timeline)) < chance_on_drug
  timeline <- timeline[on_drug]
  chance_of_stop <- chance_of_stop[on_drug]
  n_on_drug <- nrow(timeline)

  # Each patient's product and interval, kept for the whole course.
  product <- sample(codes, n_on_drug, replace = TRUE)
  interval <- suppressWarnings(as.integer(draw(interval_days, n_on_drug, "interval_days")))
  if (anyNA(interval) || any(interval < 1)) {
    stop("`interval_days` must give whole numbers of at least 1.", call. = FALSE)
  }

  # Issue prescriptions round by round, for everyone still on the drug.
  # `owner` is each prescription's position in `timeline`.
  prescription_date <- random_dates(timeline$from, timeline$to)
  still_on <- rep(TRUE, n_on_drug)
  # Starts with an empty table, so a drug nobody is on gives no rows.
  rounds <- list(data.table(owner = integer(), date = as.Date(character())))
  while (any(still_on)) {
    owner <- which(still_on)
    rounds[[length(rounds) + 1]] <- data.table(owner = owner, date = prescription_date[owner])

    n_owners <- length(owner)
    next_date <- prescription_date[owner] + interval[owner]

    stops <- stats::runif(n_owners) < chance_of_stop[owner]
    restarts <- stops & stats::runif(n_owners) < p_restart
    late <- !stops & stats::runif(n_owners) < p_gap

    next_date[restarts] <- prescription_date[owner[restarts]] +
      draw(restart_days, sum(restarts), "restart_days")
    next_date[late] <- next_date[late] + draw(gap_days, sum(late), "gap_days")

    prescription_date[owner] <- next_date
    still_on[owner] <- (!stops | restarts) & next_date <= timeline$to[owner]
  }

  prescriptions <- rbindlist(rounds)
  setorderv(prescriptions, c("owner", "date"))
  medications <- data.table(
    patient_id = timeline$patient_id[prescriptions$owner],
    date = prescriptions$date,
    dmd_code = product[prescriptions$owner]
  )
  conform(medications, "medications")
}
