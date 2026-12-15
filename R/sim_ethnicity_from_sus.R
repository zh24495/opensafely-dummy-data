# Ethnicity in England and Wales, Census 2021 (ONS table TS021), in thousands
# of people, grouped into the 16 codes ehrQL uses for SUS ethnicity:
# A White British, B White Irish, C Other White (incl. Gypsy, Irish Traveller
# and Roma), D White and Black Caribbean, E White and Black African, F White
# and Asian, G Other Mixed, H Indian, J Pakistani, K Bangladeshi, L Other
# Asian, M Caribbean, N African, P Other Black, R Chinese, S Any other (incl.
# Arab). Divided by the total, so they add up to 1.
census_ethnicity <- local({
  thousands <- c(A = 44355, B = 507, C = 3836, D = 513, E = 250, F = 488, G = 467,
                 H = 1864, J = 1587, K = 644, L = 972, M = 623, N = 1488, P = 297,
                 R = 445, S = 1255)
  thousands / sum(thousands)
})

#' Simulate the ethnicity_from_sus table
#'
#' Makes ehrQL's `ethnicity_from_sus` table: at most one row per patient, with
#' the ethnicity code recorded in hospital (SUS) data.
#'
#' @param patients A patients table, from [sim_patients()].
#' @param ethnicity Named probabilities over ehrQL's codes `A` to `S` (e.g.
#'   `A` White British, `H` Indian, `N` African). The default follows the 2021
#'   Census for England and Wales.
#' @param coverage The chance that a patient has a row, between 0 and 1.
#' @return A data.table with ehrQL's `ethnicity_from_sus` columns.
#' @export
#' @examples
#' set.seed(1)
#' patients <- sim_patients(1000)
#' ethnicity <- sim_ethnicity_from_sus(patients)
#' table(ethnicity$code)
#'
#' # Everyone recorded, half White British and half Indian
#' sim_ethnicity_from_sus(patients, ethnicity = c(A = 0.5, H = 0.5), coverage = 1)
sim_ethnicity_from_sus <- function(patients,
                                   ethnicity = census_ethnicity,
                                   coverage = 0.75) {
  check_number(coverage, "coverage", min = 0, max = 1)

  recorded <- stats::runif(nrow(patients)) < coverage
  ethnicity_table <- data.table(
    patient_id = patients$patient_id[recorded],
    code = draw(ethnicity, sum(recorded), "ethnicity")
  )
  conform(ethnicity_table, "ethnicity_from_sus")
}
