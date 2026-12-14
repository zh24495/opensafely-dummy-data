study_start <- as.Date("2015-01-01")
study_end <- as.Date("2024-12-31")

simulate <- function(n_patients = 2000, ...) {
  patients <- sim_patients(n_patients)
  registrations <- sim_practice_registrations(patients, ...)
  list(patients = patients, registrations = registrations)
}


# Matches the schema ---------------------------------------------------------------

test_that("sim_practice_registrations() makes a valid table", {
  set.seed(1)
  simulated <- simulate()
  expect_named(simulated$registrations, schema_columns("practice_registrations")$column)
  expect_valid(list(patients = simulated$patients,
                    practice_registrations = simulated$registrations))
})


# Consistent with patients ---------------------------------------------------------

test_that("registrations start after birth and by the study end, and end by death", {
  set.seed(2)
  simulated <- simulate()
  registrations <- simulated$registrations
  patient_row <- match(registrations$patient_id, simulated$patients$patient_id)
  birth <- simulated$patients$date_of_birth[patient_row]
  death <- simulated$patients$date_of_death[patient_row]

  expect_true(all(registrations$start_date >= birth))
  expect_true(all(registrations$start_date <= study_end))
  expect_true(all(registrations$end_date <= death, na.rm = TRUE))
})

test_that("first registrations are before the study, or within 60 days of birth", {
  set.seed(3)
  simulated <- simulate()
  first <- simulated$registrations[!duplicated(patient_id)]
  birth <- simulated$patients$date_of_birth[match(first$patient_id, simulated$patients$patient_id)]

  born_before <- birth + 60 <= study_start
  expect_true(all(first$start_date[born_before] <= study_start))
  expect_true(all(first$start_date[!born_before] - birth[!born_before] <= 60))
})

test_that("everyone alive and born by the study end is registered at some point", {
  set.seed(4)
  simulated <- simulate()
  patients <- simulated$patients
  # Babies who die within days of birth may not have been registered yet.
  could_register <- patients$date_of_birth <= study_end - 60 & is.na(patients$date_of_death)
  expect_true(all(patients$patient_id[could_register] %in% simulated$registrations$patient_id))
})


# Practices ------------------------------------------------------------------------

test_that("each practice always has the same region, STP and go-live date", {
  set.seed(5)
  registrations <- simulate()$registrations
  practices <- unique(registrations[, .(practice_pseudo_id, practice_stp,
                                        practice_nuts1_region_name,
                                        practice_systmone_go_live_date)])
  expect_equal(anyDuplicated(practices$practice_pseudo_id), 0)
  expect_true(all(practices$practice_systmone_go_live_date >= as.Date("2000-01-01") &
                    practices$practice_systmone_go_live_date <= as.Date("2012-12-31")))
})


# Parameters -----------------------------------------------------------------------

test_that("n_practices sets how many practices there are", {
  set.seed(6)
  registrations <- simulate(n_practices = 5)$registrations
  expect_true(all(registrations$practice_pseudo_id %in% 1:5))
  expect_length(unique(registrations$practice_pseudo_id), 5)
})

test_that("n_registrations sets how many registrations patients have", {
  set.seed(7)
  one_each <- simulate(n_registrations = 1)$registrations
  expect_equal(anyDuplicated(one_each$patient_id), 0)

  set.seed(7)
  three_each <- simulate(n_registrations = 3)$registrations
  expect_gt(mean(table(three_each$patient_id)), 2.8)
})

test_that("p_gap = 0 leaves no gaps, and higher p_gap leaves more", {
  count_gaps <- function(registrations) {
    same_patient_next <- c(registrations$patient_id[-1] == registrations$patient_id[-nrow(registrations)], FALSE)
    next_start <- c(registrations$start_date[-1], as.Date(NA))
    sum(next_start[same_patient_next] - registrations$end_date[same_patient_next] > 1)
  }
  set.seed(8)
  expect_equal(count_gaps(simulate(p_gap = 0)$registrations), 0)
  set.seed(8)
  few <- count_gaps(simulate(p_gap = 0.1)$registrations)
  set.seed(8)
  many <- count_gaps(simulate(p_gap = 0.9)$registrations)
  expect_gt(many, few)
})


# Seeds and errors -----------------------------------------------------------------

test_that("sim_practice_registrations() is reproducible under a seed", {
  set.seed(9)
  first <- simulate(200)
  set.seed(9)
  expect_equal(simulate(200), first)
})

test_that("sim_practice_registrations() rejects bad settings, naming the argument", {
  set.seed(10)
  patients <- sim_patients(10)
  expect_error(sim_practice_registrations(patients, n_practices = 0),
               "`n_practices` must be a whole number of at least 1")
  expect_error(sim_practice_registrations(patients, n_registrations = c("0" = 1)),
               "must give whole numbers of at least 1")
  expect_error(sim_practice_registrations(patients, p_gap = -1),
               "`p_gap` must be a number between 0 and 1")
  expect_error(sim_practice_registrations(patients, start_date = "2030-01-01"),
               "`start_date` must be before `end_date`")
})
