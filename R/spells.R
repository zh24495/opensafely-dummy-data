# Spells: consecutive, non-overlapping periods per patient, such as practice
# registrations or addresses. Used by the table generators for those tables,
# which add their own columns.
#
# Each patient's period, from `first_start` to death (or still open), is cut
# into a number of spells at random dates. Each spell ends the day before the
# next starts, unless it ends early, leaving a gap.
#
# patients: a patients table (uses patient_id and date_of_death).
# first_start: one Date per patient, when their first spell starts.
# end_date: the end date; no spell starts after it.
# n_spells: how many spells each patient has, for draw(), e.g.
#   c("1" = 0.7, "2" = 0.2, "3" = 0.1).
# p_gap: the probability that a spell (other than the last) ends early.
# gap_days: how many days early, for draw().
#
# Returns patient_id, start_date and end_date, one row per spell. The last
# spell ends at death, or is open (NA) for patients still alive. Patients whose
# first start is after their death or end_date get no spells.
sim_spells <- function(patients, first_start, end_date, n_spells, p_gap, gap_days) {
  check_number(p_gap, "p_gap", min = 0, max = 1)

  # Keep patients who can have a spell: first start on or before the earlier
  # of death and end_date.
  last_possible_start <- pmin(patients$date_of_death, end_date, na.rm = TRUE)
  keep <- first_start <= last_possible_start
  patient_id <- patients$patient_id[keep]
  first_start <- first_start[keep]
  last_possible_start <- last_possible_start[keep]
  death <- patients$date_of_death[keep]

  spells_each <- suppressWarnings(as.integer(draw(n_spells, length(patient_id), "n_spells")))
  if (anyNA(spells_each) || any(spells_each < 1)) {
    stop("`n_spells` must give whole numbers of at least 1.", call. = FALSE)
  }

  # One row per spell. `owner` is each row's position in the kept patients.
  owner <- rep(seq_along(patient_id), spells_each)
  is_first <- !duplicated(owner)

  # The first spell starts on first_start; the others at random dates up to
  # the last possible start.
  start <- first_start[owner]
  start[!is_first] <- random_dates(first_start[owner[!is_first]],
                                   last_possible_start[owner[!is_first]])

  # Sort each patient's spells by start date. Two spells starting on the
  # same day would leave one with no days, so one of them is dropped.
  spells <- data.table(owner = owner, start = start)
  setorderv(spells, c("owner", "start"))
  spells <- spells[!duplicated(spells)]
  owner <- spells$owner
  start <- spells$start

  # Each spell ends the day before the next one starts; the last ends at death.
  is_last <- c(owner[-1] != owner[-length(owner)], TRUE)
  end <- c(start[-1], as.Date(NA)) - 1
  end[is_last] <- death[owner[is_last]]

  # Some spells end early, leaving a gap, but never before they start.
  has_gap <- !is_last & stats::runif(length(owner)) < p_gap
  gap <- as.integer(draw(gap_days, sum(has_gap), "gap_days"))
  end[has_gap] <- pmax(end[has_gap] - gap, start[has_gap])

  data.table(patient_id = patient_id[owner], start_date = start, end_date = end)
}
