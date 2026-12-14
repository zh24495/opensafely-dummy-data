study_end <- as.Date("2024-12-31")

simulate <- function(n_patients = 3000, ...) {
  patients <- sim_patients(n_patients)
  addresses <- sim_addresses(patients, ...)
  list(patients = patients, addresses = addresses)
}


# Matches the schema ---------------------------------------------------------------

test_that("sim_addresses() makes a valid table", {
  set.seed(1)
  simulated <- simulate()
  expect_named(simulated$addresses, schema_columns("addresses")$column)
  expect_valid(list(patients = simulated$patients, addresses = simulated$addresses))
})


# Consistent with patients ---------------------------------------------------------

test_that("the first address starts at birth and the last ends at death", {
  set.seed(2)
  simulated <- simulate()
  addresses <- simulated$addresses
  patients <- simulated$patients

  first <- addresses[!duplicated(patient_id)]
  expect_equal(first$start_date,
               patients$date_of_birth[match(first$patient_id, patients$patient_id)])

  last <- addresses[!duplicated(patient_id, fromLast = TRUE)]
  expect_equal(last$end_date,
               patients$date_of_death[match(last$patient_id, patients$patient_id)])
  expect_true(all(addresses$start_date <= study_end))
})

test_that("address_id is unique", {
  set.seed(3)
  addresses <- simulate()$addresses
  expect_equal(addresses$address_id, seq_len(nrow(addresses)))
})


# Area details ---------------------------------------------------------------------

test_that("addresses without a postcode have no area details", {
  set.seed(4)
  addresses <- simulate()$addresses
  no_postcode <- addresses[has_postcode == FALSE]
  expect_gt(nrow(no_postcode), 0)
  expect_true(all(is.na(no_postcode$imd_rounded)))
  expect_true(all(is.na(no_postcode$rural_urban_classification)))
  expect_true(all(is.na(no_postcode$msoa_code)))

  with_postcode <- addresses[has_postcode == TRUE]
  expect_false(anyNA(with_postcode$imd_rounded))
  expect_false(anyNA(with_postcode$msoa_code))
  expect_equal(mean(addresses$has_postcode), 0.98, tolerance = 0.01)
})

test_that("IMD ranks are spread evenly", {
  set.seed(5)
  imd <- simulate(10000)$addresses$imd_rounded
  quintile <- cut(imd, breaks = c(-1, 6500, 13100, 19700, 26300, 32800))
  expect_true(all(abs(prop.table(table(quintile)) - 0.2) < 0.02))
})


# Care homes -----------------------------------------------------------------------

test_that("only last addresses are care homes, and nursing splits them", {
  set.seed(6)
  addresses <- simulate(10000)$addresses
  is_last <- !duplicated(addresses$patient_id, fromLast = TRUE)

  expect_false(any(addresses$care_home_is_potential_match[!is_last]))
  care_homes <- addresses[care_home_is_potential_match == TRUE]
  expect_gt(nrow(care_homes), 0)
  # Exactly one of the two nursing columns is TRUE for each care home.
  expect_true(all(care_homes$care_home_requires_nursing != care_homes$care_home_does_not_require_nursing))
  expect_false(any(addresses$care_home_requires_nursing & !addresses$care_home_is_potential_match))
})

test_that("p_care_home sets the chance, and can depend on age", {
  set.seed(7)
  expect_false(any(simulate(p_care_home = 0)$addresses$care_home_is_potential_match))

  set.seed(7)
  simulated <- simulate(p_care_home = ~ ifelse(age >= 80, 1, 0))
  last <- simulated$addresses[!duplicated(patient_id, fromLast = TRUE)]
  birth <- simulated$patients$date_of_birth[match(last$patient_id, simulated$patients$patient_id)]
  age <- floor(as.numeric(study_end - birth) / 365.25)
  expect_equal(last$care_home_is_potential_match, age >= 80)
})


# Number of addresses and gaps -----------------------------------------------------

test_that("n_addresses sets how many addresses patients have", {
  set.seed(8)
  one_each <- simulate(n_addresses = 1)$addresses
  expect_equal(anyDuplicated(one_each$patient_id), 0)
})

test_that("p_gap = 0 leaves no gaps", {
  set.seed(9)
  addresses <- simulate(p_gap = 0)$addresses
  same_patient_next <- c(addresses$patient_id[-1] == addresses$patient_id[-nrow(addresses)], FALSE)
  next_start <- c(addresses$start_date[-1], as.Date(NA))
  expect_true(all(next_start[same_patient_next] - addresses$end_date[same_patient_next] == 1))
})


# Seeds and errors -----------------------------------------------------------------

test_that("sim_addresses() is reproducible under a seed", {
  set.seed(10)
  first <- simulate(200)
  set.seed(10)
  expect_equal(simulate(200), first)
})

test_that("sim_addresses() rejects bad settings, naming the argument", {
  set.seed(11)
  patients <- sim_patients(10)
  expect_error(sim_addresses(patients, p_care_home = 2),
               "`p_care_home` must give values between 0 and 1")
  expect_error(sim_addresses(patients, p_care_home = ~ weight),
               "`p_care_home` uses `weight`")
  expect_error(sim_addresses(patients, p_gap = 2),
               "`p_gap` must be a number between 0 and 1")
  expect_error(sim_addresses(patients, end_date = "2010-01-01"),
               "`start_date` must be before `end_date`")
})
