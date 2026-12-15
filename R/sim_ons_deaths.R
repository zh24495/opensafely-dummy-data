#' Simulate the ons_deaths table
#'
#' Makes ehrQL's `ons_deaths` table: one row for each patient who died on or
#' after 2019-02-01, when ONS death records in OpenSAFELY start. The date is
#' copied from the patients table, so the two always agree; earlier deaths
#' appear only in the patients table.
#'
#' The underlying cause is picked at random from `causes` and is also given
#' as `cause_of_death_01`. The other causes of death are left missing.
#'
#' @param patients A patients table, from [sim_patients()].
#' @param causes ICD-10 codes (without the dot, e.g. `"I219"`) for the
#'   underlying cause of death, as a character vector. The default is a
#'   small example list of heart attack codes.
#' @param place Named probabilities for the place of death. The default
#'   splits are rough figures from the old package.
#' @return A data.table with ehrQL's `ons_deaths` columns.
#' @export
#' @examples
#' set.seed(1)
#' patients <- sim_patients(1000, age = 80)
#' deaths <- sim_ons_deaths(patients)
#' head(deaths)
#' table(deaths$place)
sim_ons_deaths <- function(patients,
                           causes = ami_icd10_codes,
                           place = c(Hospital = 0.44, Home = 0.28, "Care Home" = 0.21,
                                     Hospice = 0.045, Elsewhere = 0.02,
                                     "Other communal establishment" = 0.005)) {
  if (!is.character(causes) || length(causes) == 0 || anyNA(causes)) {
    stop("`causes` must be a character vector of ICD-10 codes.", call. = FALSE)
  }

  died <- !is.na(patients$date_of_death) & patients$date_of_death >= as.Date("2019-02-01")
  n_deaths <- sum(died)
  underlying_cause <- sample(causes, n_deaths, replace = TRUE)

  deaths <- data.table(
    patient_id = patients$patient_id[died],
    date = patients$date_of_death[died],
    underlying_cause_of_death = underlying_cause,
    cause_of_death_01 = underlying_cause,
    place = draw(place, n_deaths, "place")
  )
  conform(deaths, "ons_deaths")
}
