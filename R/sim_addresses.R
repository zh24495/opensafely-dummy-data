#' Simulate the addresses table
#'
#' Makes ehrQL's `addresses` table: where each patient has lived, one row per
#' address.
#'
#' Each patient's first address starts on their date of birth. Their time from
#' then on is split into `n_addresses` addresses at random dates; each ends
#' the day before the next starts, or a little earlier, leaving a gap. The
#' last address ends on the date of death, or is still current (`end_date` is
#' `NA`).
#'
#' Each address gets:
#' * an address type: 94% permanent (0), 4% temporary (1), 2% correspondence
#'   only (3);
#' * a postcode for 98% of addresses. Addresses without one have no IMD,
#'   rural/urban classification or MSOA, as these come from the postcode;
#' * an IMD rank drawn uniformly from 0 to 32,800 in steps of 100. IMD ranks
#'   small areas, so every rank is equally common;
#' * a random rural/urban classification (1 to 8) and MSOA code.
#'
#'
#' @param patients A patients table, from [sim_patients()].
#' @param n_addresses Named probabilities for how many addresses each patient
#'   has, e.g. `c("1" = 0.6, "2" = 0.4)`, or a single number for everyone.
#' @param p_gap The probability that an address (other than the last) ends
#'   early, leaving a gap before the next one.
#' @param gap_days How many days a gap lasts: a function that takes a number
#'   of gaps and returns that many lengths, or a single number.
#' @param p_care_home The chance that a patient's last address is a care home:
#'   a number, or a one-sided formula using `age` (on `end_date`) and `sex`.
#' @param start_date,end_date The study window: Dates or `"YYYY-MM-DD"`
#'   strings. No address starts after `end_date`.
#' @return A data.table with ehrQL's `addresses` columns.
#' @export
#' @examples
#' set.seed(1)
#' patients <- sim_patients(1000)
#' addresses <- sim_addresses(patients)
#' head(addresses)
#' table(table(addresses$patient_id))  # addresses per patient
#'
#' # Nobody lives in a care home
#' sim_addresses(patients, p_care_home = 0)
sim_addresses <- function(patients,
                          n_addresses = c("1" = 0.4, "2" = 0.3, "3" = 0.2, "4" = 0.1),
                          p_gap = 0.02,
                          gap_days = function(n_gaps) sample(1:90, n_gaps, replace = TRUE),
                          p_care_home = ~ ifelse(age >= 75, 0.06, 0.001),
                          start_date = "2015-01-01",
                          end_date = "2024-12-31") {
  start_date <- as_date(start_date, "start_date")
  end_date <- as_date(end_date, "end_date")
  check_window(start_date, end_date)

  addresses <- sim_spells(patients, patients$date_of_birth, end_date,
                          n_spells = n_addresses, p_gap = p_gap, gap_days = gap_days)
  n_rows <- nrow(addresses)
  set(addresses, j = "address_id", value = seq_len(n_rows))
  set(addresses, j = "address_type",
      value = as.integer(draw(c("0" = 0.94, "1" = 0.04, "3" = 0.02), n_rows, "address_type")))

  # Area details come from the postcode, so are missing without one.
  has_postcode <- stats::runif(n_rows) < 0.98
  imd <- 100L * sample(0:328, n_rows, replace = TRUE)
  rural_urban <- sample(1:8, n_rows, replace = TRUE)
  msoa <- sprintf("E020%05d", sample(0:99999, n_rows, replace = TRUE))
  imd[!has_postcode] <- NA
  rural_urban[!has_postcode] <- NA
  msoa[!has_postcode] <- NA
  set(addresses, j = "has_postcode", value = has_postcode)
  set(addresses, j = "imd_rounded", value = imd)
  set(addresses, j = "rural_urban_classification", value = rural_urban)
  set(addresses, j = "msoa_code", value = msoa)

  # Care homes: only on each patient's last address.
  is_last <- !duplicated(addresses$patient_id, fromLast = TRUE)
  patient_row <- match(addresses$patient_id[is_last], patients$patient_id)
  age_on_end_date <- floor(as.numeric(end_date - patients$date_of_birth[patient_row]) / 365.25)
  chance <- eval_param(p_care_home,
                       data.frame(age = age_on_end_date, sex = patients$sex[patient_row]),
                       "p_care_home", min = 0, max = 1)

  is_care_home <- rep(FALSE, n_rows)
  is_care_home[is_last] <- stats::runif(sum(is_last)) < chance
  has_nursing <- is_care_home & stats::runif(n_rows) < 0.4
  set(addresses, j = "care_home_is_potential_match", value = is_care_home)
  set(addresses, j = "care_home_requires_nursing", value = has_nursing)
  set(addresses, j = "care_home_does_not_require_nursing", value = is_care_home & !has_nursing)

  conform(addresses, "addresses")
}
