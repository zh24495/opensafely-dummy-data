study_start <- as.Date("2015-01-01")
study_end <- as.Date("2024-12-31")

simulate <- function(n_patients = 2000, ...) {
  patients <- sim_patients(n_patients)
  events <- sim_clinical_events(patients, ...)
  list(patients = patients, events = events)
}


# Matches the schema ---------------------------------------------------------------

test_that("sim_clinical_events() makes a valid table", {
  set.seed(1)
  simulated <- simulate()
  expect_named(simulated$events, schema_columns("clinical_events")$column)
  expect_valid(list(patients = simulated$patients, clinical_events = simulated$events))
  expect_true(all(is.na(simulated$events$ctv3_code)))
  expect_true(all(is.na(simulated$events$consultation_id)))
})


# Consistent with patients ---------------------------------------------------------

test_that("records fall inside each patient's time window and use the codelist", {
  set.seed(2)
  simulated <- simulate()
  events <- simulated$events
  timeline <- make_timeline(simulated$patients, study_start, study_end)
  row <- match(events$patient_id, timeline$patient_id)
  expect_false(anyNA(row))
  expect_true(all(events$date >= timeline$from[row] & events$date <= timeline$to[row]))
  expect_true(all(events$snomedct_code %in% hypertension_codes))
})

test_that("`ctv3_codes` fills ctv3_code from the codelist", {
  set.seed(10)
  events <- simulate(500, ctv3_codes = c("1373.", "XE0oh"))$events
  expect_setequal(unique(events$ctv3_code), c("1373.", "XE0oh"))
})

test_that("rows are sorted by patient and date", {
  set.seed(3)
  events <- simulate()$events
  expect_equal(order(events$patient_id, events$date), seq_len(nrow(events)))
})


# Parameters -----------------------------------------------------------------------

test_that("prevalence sets who has the condition, and can depend on age", {
  set.seed(4)
  expect_equal(nrow(simulate(prevalence = 0)$events), 0)

  set.seed(4)
  simulated <- simulate(prevalence = ~ ifelse(age >= 60, 1, 0))
  patients <- simulated$patients
  age <- floor(as.numeric(study_end - patients$date_of_birth) / 365.25)
  expect_setequal(unique(simulated$events$patient_id), patients$patient_id[age >= 60])
})

test_that("n_events sets how many records each patient has", {
  set.seed(5)
  events <- simulate(prevalence = 1, n_events = 3)$events
  expect_true(all(table(events$patient_id) == 3))

  set.seed(5)
  events <- simulate(prevalence = 1, n_events = c("1" = 0.5, "2" = 0.5))$events
  expect_lt(abs(mean(table(events$patient_id)) - 1.5), 0.05)
})

test_that("values fill numeric_value", {
  set.seed(6)
  expect_true(all(is.na(simulate()$events$numeric_value)))

  set.seed(6)
  events <- simulate(values = function(n_values) rnorm(n_values, 27, 5))$events
  expect_type(events$numeric_value, "double")
  expect_false(anyNA(events$numeric_value))
  expect_lt(abs(mean(events$numeric_value) - 27), 0.5)

  set.seed(6)
  expect_true(all(simulate(values = 5)$events$numeric_value == 5))
})

test_that("start_date and end_date set the period for the records", {
  set.seed(7)
  simulated <- simulate(prevalence = 1, start_date = "1990-01-01", end_date = "1999-12-31")
  events <- simulated$events
  expect_true(all(events$date >= as.Date("1990-01-01") & events$date <= as.Date("1999-12-31")))
  # Nobody born after the period has records.
  born_after <- simulated$patients$patient_id[simulated$patients$date_of_birth > as.Date("1999-12-31")]
  expect_false(any(events$patient_id %in% born_after))
})


# Seeds and errors -----------------------------------------------------------------

test_that("sim_clinical_events() is reproducible under a seed", {
  set.seed(8)
  first <- simulate(300)
  set.seed(8)
  expect_equal(simulate(300), first)
})

test_that("sim_clinical_events() rejects bad settings, naming the argument", {
  set.seed(9)
  patients <- sim_patients(10)
  expect_error(sim_clinical_events(patients, codes = 123), "`codes` must be a character vector")
  expect_error(sim_clinical_events(patients, ctv3_codes = 123), "`ctv3_codes` must be NULL or a character vector")
  expect_error(sim_clinical_events(patients, prevalence = 2), "`prevalence` must give values between 0 and 1")
  expect_error(sim_clinical_events(patients, prevalence = 1, n_events = 0),
               "`n_events` must give whole numbers of at least 1")
  expect_error(sim_clinical_events(patients, prevalence = 1, values = "high"),
               "`values` must give numbers")
  expect_error(sim_clinical_events(patients, start_date = "2030-01-01"),
               "`start_date` must be before `end_date`")
})
