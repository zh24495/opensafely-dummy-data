#' Simulate the patients table
#'
#' Makes ehrQL's `patients` table: one row per patient, with a date of birth,
#' sex and (for some) a date of death. Every other table is built from these
#' patients.
#'
#' Each patient's age is drawn as their age on `end_date`, and their date of
#' birth worked back from it, moved to the first of the month as in real
#' OpenSAFELY data. Deaths are then simulated one year of the study window at
#' a time: each living patient's chance of dying that year comes from
#' `death_rate`, worked out at their age that year. So nobody dies before
#' `start_date` or after `end_date`.
#'
#' The default age distribution is normal with mean 45 and standard deviation
#' 24, which gives about 3% of patients a negative age: a date of birth after
#' `end_date`. These patients never die in the study window.
#'
#' @param n_patients How many patients to make.
#' @param age Each patient's age in years on `end_date`. A function that takes
#'   a number of patients and returns that many ages, or a single age for
#'   everyone.
#' @param sex Named probabilities for each sex, or a single value for everyone.
#'   ehrQL allows `"female"`, `"male"`, `"intersex"` and `"unknown"`.
#' @param death_rate The yearly death rate: a number, or a one-sided formula
#'   using `age` (in that year) and `sex`. The default,
#'   `~ 0.00003 * exp(0.095 * age)`, doubles about every 7 years of age,
#'   roughly like UK mortality for adults.
#' @param start_date,end_date The study window: Dates or `"YYYY-MM-DD"`
#'   strings.
#' @return A data.table with ehrQL's `patients` columns: `patient_id`,
#'   `date_of_birth`, `sex` and `date_of_death` (`NA` for patients alive on
#'   `end_date`).
#' @export
#' @examples
#' set.seed(1)
#' patients <- sim_patients(1000)
#' head(patients)
#' table(patients$sex)
#' sum(!is.na(patients$date_of_death))
#'
#' # Everyone aged 80, with a death rate that is higher for men
#' sim_patients(
#'   100,
#'   age = 80,
#'   death_rate = ~ ifelse(sex == "male", 0.08, 0.06)
#' )
sim_patients <- function(n_patients,
                         age = function(n_patients) stats::rnorm(n_patients, mean = 45, sd = 24),
                         sex = c(female = 0.51, male = 0.49),
                         death_rate = ~ 0.00003 * exp(0.095 * age),
                         start_date = "2015-01-01",
                         end_date = "2024-12-31") {
  check_number(n_patients, "n_patients", min = 1, whole = TRUE)
  start_date <- as_date(start_date, "start_date")
  end_date <- as_date(end_date, "end_date")
  check_window(start_date, end_date)

  # Age on end_date, then date of birth. 365.25 days per year allows for leap
  # years. Rounding the days up (not to the nearest) keeps whole ages right:
  # age 50 is 18262.5 days, and 18262 would leave the patient one day short
  # of their 50th birthday.
  ages <- draw(age, n_patients, "age")
  if (!is.numeric(ages)) {
    stop("`age` must give numbers.", call. = FALSE)
  }
  date_of_birth <- first_of_month(end_date - ceiling(ages * 365.25))

  sexes <- draw(sex, n_patients, "sex")

  date_of_death <- simulate_deaths(date_of_birth, sexes, death_rate,
                                   start_date, end_date)

  patients <- data.table(
    patient_id = seq_len(n_patients),
    date_of_birth = date_of_birth,
    sex = sexes,
    date_of_death = date_of_death
  )
  conform(patients, "patients")
}

# Dates of death, simulated one year of the study window at a time.
# Returns a Date for each patient: NA for those alive at end_date.
simulate_deaths <- function(date_of_birth, sexes, death_rate, start_date, end_date) {
  n_patients <- length(date_of_birth)
  date_of_death <- as.Date(rep(NA_character_, n_patients))

  # The start of each year of the window, e.g. 2015-01-01, 2016-01-01, ...
  year_starts <- seq(start_date, end_date, by = "year")

  for (year_number in seq_along(year_starts)) {
    year_start <- year_starts[year_number]
    # The day before the next year starts, or end_date for the last year.
    year_end <- min(seq(year_start, by = "year", length.out = 2)[2] - 1, end_date)

    # Patients who are alive and already born at some point in this year.
    at_risk <- is.na(date_of_death) & date_of_birth <= year_end
    if (!any(at_risk)) {
      next
    }

    # A patient born during the year is only at risk from their birth.
    first_day <- pmax(year_start, date_of_birth[at_risk])
    days_at_risk <- as.numeric(year_end - first_day) + 1

    # The yearly death rate at each patient's age this year.
    ages_this_year <- pmax(as.numeric(year_start - date_of_birth[at_risk]) / 365.25, 0)
    rates <- eval_param(
      death_rate,
      data.frame(age = ages_this_year, sex = sexes[at_risk]),
      "death_rate",
      min = 0
    )

    # Turn a yearly rate into the chance of dying in the days at risk. For
    # small rates over a whole year this is very close to the rate itself.
    chance_of_death <- 1 - exp(-rates * days_at_risk / 365.25)
    dies <- stats::runif(sum(at_risk)) < chance_of_death

    # Each death falls on a random day the patient was at risk.
    day_of_death <- floor(stats::runif(sum(dies)) * days_at_risk[dies])
    date_of_death[which(at_risk)[dies]] <- first_day[dies] + day_of_death
  }

  date_of_death
}
