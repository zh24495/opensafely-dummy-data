# Timelines: each patient's time window, the days on which a record is
# possible for them.
#
# Every dated record is drawn from inside its patient's time window, so no table
# can have a date before birth, after death or outside the period it was
# simulated for.
# Practice registrations are ignored on purpose.


# Each patient's time window, as one row per patient: `patient_id`, `from` and
# `to` (both days included). `from` is the later of birth and `start_date`;
# `to` is the earlier of death and `end_date`. Patients with no days in the window
# (e.g. born after `end_date`) get no row. The dates are Dates, already
# checked by the table generator that calls this.
make_timeline <- function(patients, start_date, end_date) {
  from <- pmax(patients$date_of_birth, start_date)
  # na.rm = TRUE: for a patient still alive (no date of death), the window runs to end_date.
  to <- pmin(patients$date_of_death, end_date, na.rm = TRUE)

  timeline <- data.table(patient_id = patients$patient_id, from = from, to = to)
  timeline[timeline$from <= timeline$to]
}

# One random date between each `from` and `to`, both days included, with
# every day equally likely.
random_dates <- function(from, to) {
  n_days <- as.integer(to - from) + 1
  from + floor(stats::runif(length(from)) * n_days)
}
