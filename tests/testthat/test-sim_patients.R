start_date <- as.Date("2015-01-01")
end_date <- as.Date("2024-12-31")


# Matches the schema -------------------------------------------------------------

test_that("sim_patients() returns the ehrQL patients columns, in order, with the right classes", {
  set.seed(1)
  patients <- sim_patients(100)
  columns <- schema_columns("patients")

  expect_s3_class(patients, "data.table")
  expect_named(patients, columns$column)
  expect_type(patients$patient_id, "integer")
  expect_s3_class(patients$date_of_birth, "Date")
  expect_type(patients$sex, "character")
  expect_s3_class(patients$date_of_death, "Date")
})

test_that("sim_patients() meets the schema's constraints", {
  set.seed(2)
  patients <- sim_patients(1000)

  expect_equal(patients$patient_id, 1:1000)
  expect_false(anyNA(patients$date_of_birth))
  expect_true(all(format(patients$date_of_birth, "%d") == "01"))
  expect_false(anyNA(patients$sex))
  expect_true(all(patients$sex %in% c("female", "male", "intersex", "unknown")))
})


test_that("sim_patients() makes a valid patients table", {
  set.seed(12)
  expect_valid(list(patients = sim_patients(2000)))
})


# Consistent dates -----------------------------------------------------------------

test_that("deaths fall between start_date and end_date, and after birth", {
  set.seed(3)
  patients <- sim_patients(5000)
  died <- patients[!is.na(date_of_death)]

  expect_gt(nrow(died), 0)
  expect_true(all(died$date_of_death >= start_date))
  expect_true(all(died$date_of_death <= end_date))
  expect_true(all(died$date_of_death >= died$date_of_birth))
})

test_that("patients born after end_date (negative ages) never die", {
  patients <- sim_patients(100, age = -2, death_rate = 1)
  expect_true(all(patients$date_of_birth > end_date))
  expect_true(all(is.na(patients$date_of_death)))
})

test_that("patients born during the period only die after birth", {
  set.seed(4)
  patients <- sim_patients(2000, age = 3, death_rate = 0.5)
  died <- patients[!is.na(date_of_death)]
  expect_gt(nrow(died), 0)
  expect_true(all(died$date_of_death >= died$date_of_birth))
})


# Each parameter moves the data the expected way -----------------------------------

test_that("age sets the date of birth, counted back from end_date", {
  patients <- sim_patients(10, age = 50, death_rate = 0)
  expect_equal(unique(patients$date_of_birth), as.Date("1974-12-01"))
})

test_that("an age function is called with the number of patients", {
  set.seed(5)
  patients <- sim_patients(1000, age = function(n_patients) runif(n_patients, 20, 30))
  ages <- as.numeric(end_date - patients$date_of_birth) / 365.25
  expect_true(all(ages >= 20 & ages <= 30 + 1 / 12))
})

test_that("sex follows its probabilities", {
  set.seed(6)
  expect_equal(unique(sim_patients(50, sex = c(female = 1))$sex), "female")
  expect_equal(unique(sim_patients(50, sex = "unknown")$sex), "unknown")
  patients <- sim_patients(10000)
  expect_equal(mean(patients$sex == "female"), 0.51, tolerance = 0.03)
})

test_that("a higher death_rate gives more deaths", {
  set.seed(7)
  deaths_low <- sum(!is.na(sim_patients(2000, age = 60, death_rate = 0.01)$date_of_death))
  deaths_high <- sum(!is.na(sim_patients(2000, age = 60, death_rate = 0.1)$date_of_death))
  expect_gt(deaths_high, deaths_low)
  expect_equal(sum(!is.na(sim_patients(500, death_rate = 0)$date_of_death)), 0)
})

test_that("a death_rate of r per year kills about 1 - exp(-r) a year", {
  set.seed(8)
  # A one-year period and a constant rate.
  patients <- sim_patients(20000, age = 50, death_rate = 0.2,
                           start_date = "2020-01-01", end_date = "2020-12-31")
  expect_equal(mean(!is.na(patients$date_of_death)), 1 - exp(-0.2), tolerance = 0.03)
})

test_that("death_rate can use sex", {
  set.seed(9)
  patients <- sim_patients(4000, age = 70,
                           death_rate = ~ ifelse(sex == "male", 0.2, 0))
  died <- patients[!is.na(date_of_death)]
  expect_gt(nrow(died), 0)
  expect_equal(unique(died$sex), "male")
})

test_that("start_date and end_date set the period", {
  set.seed(10)
  patients <- sim_patients(2000, age = 80, start_date = "2020-01-01", end_date = "2021-06-30")
  died <- patients[!is.na(date_of_death)]
  expect_true(all(died$date_of_death >= as.Date("2020-01-01")))
  expect_true(all(died$date_of_death <= as.Date("2021-06-30")))
})


# Reproducibility ------------------------------------------------------------------

test_that("the same seed gives the same patients", {
  set.seed(11)
  first <- sim_patients(200)
  set.seed(11)
  second <- sim_patients(200)
  expect_identical(first, second)
})


# Input errors ---------------------------------------------------------------------

test_that("sim_patients() rejects bad input, naming the argument", {
  expect_error(sim_patients(0), "`n_patients` must be a whole number of at least 1")
  expect_error(sim_patients(10, start_date = "01/01/2015"), "`start_date` must be a single date")
  expect_error(sim_patients(10, start_date = "2025-01-01"), "`start_date` must be before `end_date`")
  expect_error(sim_patients(10, age = "old"), "`age` must give numbers")
  expect_error(sim_patients(10, sex = c(female = 0.6, male = 0.6)), "`sex` must be probabilities")
  expect_error(sim_patients(10, death_rate = ~ 0.01 * agee), "`death_rate` uses `agee`")
  expect_error(sim_patients(10, death_rate = -0.1), "`death_rate` must give values of at least 0")
})
