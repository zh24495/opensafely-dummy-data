#' Simulate a set of dummy tables
#'
#' Makes every table from the same patients and the same simulation period, ready
#' for [write_dummy_tables()]. The seed is set once, then the tables are made
#' in turn: `patients`, `practice_registrations`, `addresses`, `medications`,
#' `clinical_events`, `apcs`, `emergency_care_attendances`, `ons_deaths` and
#' `ethnicity_from_sus`.
#'
#' Each table's argument holds the settings for its generator, e.g.
#' `addresses = list(p_care_home = 0)` passes `p_care_home = 0` to
#' [sim_addresses()]. `list()` uses the defaults, and `NULL` skips the table.
#'
#' `medications`, `clinical_events`, `apcs` and `emergency_care_attendances`
#' hold a named list of settings, one per drug, condition or reason. Each is
#' passed to the table's function, and the results are combined.
#'
#' `other_tables` holds a named list of settings for [sim_generic()], one per
#' table, named after the table, e.g. `other_tables = list(vaccinations
#' = list())`. Use it for tables with no generator of their own.
#'
#' Every table with dates in the period gets `start_date` and `end_date`
#' unless its settings give their own, e.g. `clinical_events = list(hypertension = list(start_date =
#' "1990-01-01"))`.
#'
#' @param n_patients How many patients to make.
#' @param seed A number to set the random seed, so the same call makes the
#'   same tables; `NULL` doesn't set it.
#' @param start_date,end_date The simulation period: Dates or `"YYYY-MM-DD"`
#'   strings, passed to every table. See each table's function for how it
#'   uses them.
#' @param patients Settings for [sim_patients()].
#' @param practice_registrations Settings for [sim_practice_registrations()],
#'   or `NULL`.
#' @param addresses Settings for [sim_addresses()], or `NULL`.
#' @param medications A named list of settings for [sim_medications()], one
#'   per drug, or `NULL`.
#' @param clinical_events A named list of settings for
#'   [sim_clinical_events()], one per condition, or `NULL`.
#' @param apcs A named list of settings for [sim_apcs()], one per condition,
#'   or `NULL`.
#' @param emergency_care_attendances A named list of settings for
#'   [sim_emergency_care_attendances()], one per reason, or `NULL`.
#' @param ons_deaths Settings for [sim_ons_deaths()], or `NULL`.
#' @param ethnicity_from_sus Settings for [sim_ethnicity_from_sus()], or
#'   `NULL`.
#' @param other_tables A named list of settings for [sim_generic()], one per
#'   table and named after it.
#' @return A named list of data.tables, one per table.
#' @export
#' @examples
#' tables <- sim_dummy_tables(1000, seed = 1)
#' names(tables)
#' sapply(tables, nrow)
#'
#' # Older patients, no addresses, two drugs and a condition from 1990
#' tables <- sim_dummy_tables(
#'   1000, seed = 1,
#'   patients = list(age = function(n_patients) rnorm(n_patients, 75, 8)),
#'   addresses = NULL,
#'   medications = list(
#'     ace_inhibitors = list(),
#'     rarely_stopped = list(prevalence = 0.1, p_stop = 0.001)
#'   ),
#'   clinical_events = list(hypertension = list(start_date = "1990-01-01"))
#' )
#' names(tables)
#'
#' # Tables with no generator of their own
#' tables <- sim_dummy_tables(
#'   1000, seed = 1,
#'   other_tables = list(
#'     decision_support_values = list(n_rows = 1),
#'     vaccinations = list(n_rows = 2)
#'   )
#' )
#' names(tables)
sim_dummy_tables <- function(n_patients,
                             seed = NULL,
                             start_date = "2015-01-01",
                             end_date = "2024-12-31",
                             patients = list(),
                             practice_registrations = list(),
                             addresses = list(),
                             medications = list(ace_inhibitors = list()),
                             clinical_events = list(hypertension = list()),
                             apcs = list(ami = list()),
                             emergency_care_attendances = list(any = list()),
                             ons_deaths = list(),
                             ethnicity_from_sus = list(),
                             other_tables = list()) {
  if (!is.null(seed)) {
    set.seed(check_number(seed, "seed", whole = TRUE))
  }

  # Each table starts from the shared arguments; the user's settings for that
  # table are laid on top (modifyList()), so they can replace any of them.
  period <- list(start_date = start_date, end_date = end_date)
  patients_table <- do.call(sim_patients, utils::modifyList(
    c(list(n_patients = n_patients), period), patients))
  tables <- list(patients = patients_table)
  shared <- c(list(patients = patients_table), period)

  if (!is.null(practice_registrations)) {
    tables$practice_registrations <- do.call(sim_practice_registrations,
                                             utils::modifyList(shared, practice_registrations))
  }
  if (!is.null(addresses)) {
    tables$addresses <- do.call(sim_addresses, utils::modifyList(
      list(patients = patients_table, end_date = end_date), addresses))
  }

  # One call per drug or condition, combined into one table.
  if (!is.null(medications)) {
    tables$medications <- rbindlist(lapply(medications, function(settings) {
      do.call(sim_medications, utils::modifyList(shared, settings))
    }))
  }
  if (!is.null(clinical_events)) {
    tables$clinical_events <- rbindlist(lapply(clinical_events, function(settings) {
      do.call(sim_clinical_events, utils::modifyList(shared, settings))
    }))
  }

  if (!is.null(apcs)) {
    tables$apcs <- rbindlist(lapply(apcs, function(settings) {
      do.call(sim_apcs, utils::modifyList(shared, settings))
    }))
  }
  if (!is.null(emergency_care_attendances)) {
    tables$emergency_care_attendances <- rbindlist(lapply(emergency_care_attendances, function(settings) {
      do.call(sim_emergency_care_attendances, utils::modifyList(shared, settings))
    }))
  }

  # Tables with no simulation period: their dates come from patients, or
  # they have none.
  if (!is.null(ons_deaths)) {
    tables$ons_deaths <- do.call(sim_ons_deaths, utils::modifyList(
      list(patients = patients_table), ons_deaths))
  }
  if (!is.null(ethnicity_from_sus)) {
    tables$ethnicity_from_sus <- do.call(sim_ethnicity_from_sus, utils::modifyList(
      list(patients = patients_table), ethnicity_from_sus))
  }

  # Tables made from the schema alone, one call per table.
  for (table in names(other_tables)) {
    tables[[table]] <- do.call(sim_generic, utils::modifyList(
      c(list(table = table), shared), other_tables[[table]]))
  }

  tables
}
