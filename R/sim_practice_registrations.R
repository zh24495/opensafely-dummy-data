#' Simulate the practice_registrations table
#'
#' Makes ehrQL's `practice_registrations` table: each patient's spells of
#' registration at GP practices. Most studies use it to pick patients
#' registered on a given date.
#'
#' Each patient is first registered on a random date between birth and
#' `start_date` (or within 60 days of birth for patients born later). Their
#' time from then on is split into `n_registrations` registrations at random
#' dates; each ends the day before the next starts, or a little earlier,
#' leaving a gap. The last registration ends on the date of death, or is still
#' open (`end_date` is `NA`).
#'
#' Each registration is at a randomly chosen practice. Each practice has a
#' region, an STP code and the date it started using SystmOne, chosen at
#' random, so the region and STP of a practice don't match real geography.
#'
#' Other tables are not tied to registrations: a patient can have medications
#' or clinical events while not registered.
#'
#' @param patients A patients table, from [sim_patients()].
#' @param n_practices How many practices there are.
#' @param n_registrations Named probabilities for how many registrations each
#'   patient has, e.g. `c("1" = 0.6, "2" = 0.4)`, or a single number for
#'   everyone.
#' @param p_gap The probability that a registration (other than the last)
#'   ends early, leaving a gap before the next one.
#' @param gap_days How many days a gap lasts: a function that takes a number
#'   of gaps and returns that many lengths, or a single number.
#' @param start_date,end_date The simulation period: Dates or
#'   `"YYYY-MM-DD"` strings. First registrations start before `start_date`
#'   (or near birth), and no registration starts after `end_date`.
#' @return A data.table with ehrQL's `practice_registrations` columns.
#' @export
#' @examples
#' set.seed(1)
#' patients <- sim_patients(1000)
#' registrations <- sim_practice_registrations(patients)
#' head(registrations)
#' table(table(registrations$patient_id))  # registrations per patient
sim_practice_registrations <- function(patients,
                                       n_practices = 100,
                                       n_registrations = c("1" = 0.6, "2" = 0.25, "3" = 0.1, "4" = 0.05),
                                       p_gap = 0.2,
                                       gap_days = function(n_gaps) sample(1:180, n_gaps, replace = TRUE),
                                       start_date = "2015-01-01",
                                       end_date = "2024-12-31") {
  check_number(n_practices, "n_practices", min = 1, whole = TRUE)
  start_date <- as_date(start_date, "start_date")
  end_date <- as_date(end_date, "end_date")
  check_period(start_date, end_date)

  # First registration: between birth and start_date, or within 60 days of
  # birth for patients born less than 60 days before start_date or later.
  birth <- patients$date_of_birth
  first_start <- random_dates(birth, pmax(birth + 60, start_date))

  registrations <- sim_spells(patients, first_start, end_date,
                              n_spells = n_registrations, p_gap = p_gap, gap_days = gap_days)

  # Practices, each with a region, STP and SystmOne go-live date.
  practices <- data.table(
    practice_pseudo_id = seq_len(n_practices),
    practice_stp = sprintf("E540000%02d", sample(0:99, n_practices, replace = TRUE)),
    practice_nuts1_region_name = sample(english_regions, n_practices, replace = TRUE),
    practice_systmone_go_live_date = random_dates(rep(as.Date("2000-01-01"), n_practices),
                                                  as.Date("2012-12-31"))
  )

  # A random practice for each registration, with that practice's details.
  practice_row <- sample.int(n_practices, nrow(registrations), replace = TRUE)
  for (column_name in names(practices)) {
    set(registrations, j = column_name, value = practices[[column_name]][practice_row])
  }

  conform(registrations, "practice_registrations")
}

# The regions ehrQL allows for practice_nuts1_region_name.
english_regions <- c(
  "North East", "North West", "Yorkshire and The Humber", "East Midlands",
  "West Midlands", "East", "London", "South East", "South West"
)
