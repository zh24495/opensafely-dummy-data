study_start <- as.Date("2015-01-01")
study_end <- as.Date("2024-12-31")

simulate <- function(n_patients = 2000, ...) {
  patients <- sim_patients(n_patients)
  medications <- sim_medications(patients, ...)
  list(patients = patients, medications = medications)
}

# Days from each prescription to the patient's next one (NA for their last).
days_to_next <- function(medications) {
  same_patient_next <- c(medications$patient_id[-1] == medications$patient_id[-nrow(medications)], FALSE)
  days <- c(as.integer(diff(medications$date)), NA)
  days[!same_patient_next] <- NA
  days
}


# Matches the schema ---------------------------------------------------------------

test_that("sim_medications() makes a valid table", {
  set.seed(1)
  simulated <- simulate()
  expect_named(simulated$medications, schema_columns("medications")$column)
  expect_valid(list(patients = simulated$patients, medications = simulated$medications))
})


# Consistent with patients ---------------------------------------------------------

test_that("prescriptions fall inside each patient's time window", {
  set.seed(2)
  simulated <- simulate()
  timeline <- make_timeline(simulated$patients, study_start, study_end)
  row <- match(simulated$medications$patient_id, timeline$patient_id)
  expect_false(anyNA(row))
  expect_true(all(simulated$medications$date >= timeline$from[row]))
  expect_true(all(simulated$medications$date <= timeline$to[row]))
})

test_that("each patient keeps one product from the codelist", {
  set.seed(3)
  medications <- simulate()$medications
  expect_true(all(medications$dmd_code %in% ace_inhibitor_codes))
  products_per_patient <- tapply(medications$dmd_code, medications$patient_id,
                                 function(product) length(unique(product)))
  expect_true(all(products_per_patient == 1))
  expect_true(all(is.na(medications$consultation_id)))
})

test_that("rows are sorted by patient and date", {
  set.seed(4)
  medications <- simulate()$medications
  expect_equal(order(medications$patient_id, medications$date), seq_len(nrow(medications)))
})


# Parameters -----------------------------------------------------------------------

test_that("prevalence sets who is on the drug, and can depend on age", {
  set.seed(5)
  expect_equal(nrow(simulate(prevalence = 0)$medications), 0)

  set.seed(5)
  simulated <- simulate(prevalence = ~ ifelse(age >= 60, 1, 0))
  patients <- simulated$patients
  age <- floor(as.numeric(study_end - patients$date_of_birth) / 365.25)
  expect_setequal(unique(simulated$medications$patient_id), patients$patient_id[age >= 60])
})

test_that("with no stops or gaps, prescriptions repeat every interval_days to the end", {
  set.seed(6)
  simulated <- simulate(prevalence = 1, interval_days = 28, p_stop = 0, p_gap = 0)
  medications <- simulated$medications
  expect_true(all(days_to_next(medications) == 28, na.rm = TRUE))

  # The last prescription is within 28 days of the end of the patient's window.
  last <- medications[!duplicated(patient_id, fromLast = TRUE)]
  timeline <- make_timeline(simulated$patients, study_start, study_end)
  window_end <- timeline$to[match(last$patient_id, timeline$patient_id)]
  expect_true(all(window_end - last$date < 28))
})

test_that("interval_days can differ between patients", {
  set.seed(7)
  medications <- simulate(prevalence = 1, interval_days = c("28" = 0.5, "84" = 0.5),
                          p_stop = 0, p_gap = 0)$medications
  intervals <- tapply(days_to_next(medications), medications$patient_id,
                      function(days) unique(days[!is.na(days)]))
  intervals <- unlist(intervals)
  expect_setequal(intervals, c(28, 84))
})

test_that("p_stop = 1 with no restarts gives one prescription each", {
  set.seed(8)
  medications <- simulate(prevalence = 1, p_stop = 1, p_restart = 0)$medications
  expect_equal(anyDuplicated(medications$patient_id), 0)
})

test_that("higher p_stop gives shorter courses, and it can depend on age", {
  set.seed(9)
  rare <- nrow(simulate(prevalence = 1, p_stop = 0.01, p_restart = 0)$medications)
  set.seed(9)
  common <- nrow(simulate(prevalence = 1, p_stop = 0.2, p_restart = 0)$medications)
  expect_gt(rare, common)

  set.seed(10)
  simulated <- simulate(prevalence = 1, p_stop = ~ ifelse(age >= 60, 1, 0), p_restart = 0)
  counts <- table(simulated$medications$patient_id)
  patients <- simulated$patients
  age <- floor(as.numeric(study_end - patients$date_of_birth) / 365.25)
  older <- as.character(patients$patient_id[age >= 60])
  expect_true(all(counts[older] == 1))
})

test_that("stopped courses restart after restart_days", {
  set.seed(11)
  medications <- simulate(prevalence = 1, p_stop = 1, p_restart = 1, restart_days = 200,
                          p_gap = 0)$medications
  expect_true(all(days_to_next(medications) == 200, na.rm = TRUE))
})

test_that("p_gap and gap_days make some prescriptions late", {
  set.seed(12)
  medications <- simulate(prevalence = 1, interval_days = 28, p_stop = 0, p_gap = 0.1,
                          gap_days = 50)$medications
  days <- days_to_next(medications)
  days <- days[!is.na(days)]
  expect_setequal(unique(days), c(28, 78))
  expect_lt(abs(mean(days == 78) - 0.1), 0.01)
})


# Seeds and errors -----------------------------------------------------------------

test_that("sim_medications() is reproducible under a seed", {
  set.seed(13)
  first <- simulate(300)
  set.seed(13)
  expect_equal(simulate(300), first)
})

test_that("sim_medications() rejects bad settings, naming the argument", {
  set.seed(14)
  patients <- sim_patients(10)
  expect_error(sim_medications(patients, codes = 123), "`codes` must be a character vector")
  expect_error(sim_medications(patients, prevalence = 2), "`prevalence` must give values between 0 and 1")
  expect_error(sim_medications(patients, prevalence = 1, interval_days = 0),
               "`interval_days` must give whole numbers of at least 1")
  expect_error(sim_medications(patients, p_stop = ~ height), "`p_stop` uses `height`")
  expect_error(sim_medications(patients, p_restart = 2), "`p_restart` must be a number between 0 and 1")
  expect_error(sim_medications(patients, p_gap = -1), "`p_gap` must be a number between 0 and 1")
  expect_error(sim_medications(patients, start_date = "2030-01-01"),
               "`start_date` must be before `end_date`")
})
