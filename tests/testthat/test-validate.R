# A small valid patients table to break in different ways.
make_patients <- function() {
  data.table::data.table(
    patient_id = 1:4,
    date_of_birth = as.Date(c("1950-01-01", "1980-06-01", "2000-03-01", "2010-12-01")),
    sex = c("female", "male", "female", "male"),
    date_of_death = as.Date(c("2020-05-17", NA, NA, NA))
  )
}

# Tests of the expect_valid() helper in helper-validate.R.

# The problems found, as "column: problem" strings, for easy comparison.
problems_found <- function(tables) {
  problems <- validation_problems(tables)
  paste0(problems$column, ": ", problems$problem)
}


# Valid tables ---------------------------------------------------------------------

test_that("a valid table has no problems", {
  problems <- validation_problems(list(patients = make_patients()))
  expect_equal(nrow(problems), 0)
  expect_named(problems, c("table", "column", "problem", "n_rows"))
  expect_success(expect_valid(list(patients = make_patients())))
})


# Columns and classes --------------------------------------------------------------

test_that("missing, extra and reordered columns are reported", {
  patients <- make_patients()
  patients$sex <- NULL
  patients$colour <- "red"
  expect_setequal(problems_found(list(patients = patients)), c(
    "sex: column is missing",
    "colour: column isn't in the schema"
  ))

  reordered <- make_patients()[, c("sex", "patient_id", "date_of_birth", "date_of_death")]
  expect_equal(problems_found(list(patients = reordered)), "NA: columns aren't in schema order")
})

test_that("a column with the wrong class is reported", {
  patients <- make_patients()
  patients$date_of_birth <- as.character(patients$date_of_birth)
  expect_equal(problems_found(list(patients = patients)),
               "date_of_birth: should be Date, not character")
})


# Rules from the schema ------------------------------------------------------------

test_that("each broken rule is reported with the number of rows", {
  patients <- make_patients()
  patients$sex[1:2] <- c("M", NA)
  patients$date_of_birth[3] <- as.Date("2000-03-15")
  problems <- validation_problems(list(patients = patients))

  expect_equal(problems[problem == "breaks rule: never missing", n_rows], 1L)
  expect_equal(problems[grepl("one of: female", problem), n_rows], 1L)  # NA passes this one
  expect_equal(problems[grepl("first day of a month", problem), n_rows], 1L)
})

test_that("rules from other tables work: ranges, regexes, date order", {
  # practice_registrations: practice_stp must match E540000[0-9]{2}.
  registrations <- data.table::data.table(
    patient_id = 1:3,
    start_date = as.Date(c("2010-01-01", "2012-01-01", "2014-01-01")),
    end_date = as.Date(c(NA, NA, NA)),
    practice_pseudo_id = c(1L, 2L, 3L),
    practice_stp = c("E54000012", "E5400001", "E54000012x"),
    practice_nuts1_region_name = c("London", "London", "Wales"),
    practice_systmone_go_live_date = as.Date(c("1900-01-01", NA, NA))
  )
  found <- problems_found(list(practice_registrations = registrations))
  expect_true("practice_stp: breaks rule: matches the regular expression E540000[0-9]{2}" %in% found)
  expect_true(any(grepl("practice_nuts1_region_name: breaks rule: one of", found)))

  # apcs: discharge on or after admission, and both on or after 2016-04-01.
  apcs <- conform(data.table::data.table(
    patient_id = 1:2,
    admission_date = as.Date(c("2015-01-01", "2020-01-10")),
    discharge_date = as.Date(c("2015-01-05", "2020-01-01"))
  ), "apcs")
  problems <- validation_problems(list(apcs = apcs))
  expect_equal(problems[column == "admission_date" & grepl("2016-04-01", problem), n_rows], 1L)
  expect_equal(problems[column == "discharge_date" & grepl("admission_date", problem), n_rows], 1L)

  # addresses: imd_rounded from 0 to 32800, a multiple of 100.
  addresses <- conform(data.table::data.table(
    patient_id = 1:3, imd_rounded = c(100L, 150L, 40000L)
  ), "addresses")
  problems <- validation_problems(list(addresses = addresses))
  expect_equal(problems[column == "imd_rounded", n_rows], 2L)
})

test_that("tables with one row per patient can't repeat a patient", {
  patients <- make_patients()
  patients$patient_id[2] <- 1L
  expect_true("patient_id: more than one row for a patient" %in%
                problems_found(list(patients = patients)))
})


# Against patients -----------------------------------------------------------------

test_that("unknown patients and dates outside life are reported", {
  patients <- make_patients()
  # Patient 1 was born 1950 and died 2020-05-17.
  events <- conform(data.table::data.table(
    patient_id = c(1L, 1L, 1L, 99L),
    date = as.Date(c("1949-01-01", "2010-01-01", "2021-01-01", "2010-01-01"))
  ), "clinical_events")
  found <- problems_found(list(patients = patients, clinical_events = events))
  expect_setequal(found, c(
    "patient_id: patient isn't in `patients`",
    "date: date is before the patient's date of birth",
    "date: date is after the patient's date of death"
  ))
})

test_that("a death before birth in patients is reported", {
  patients <- make_patients()
  patients$date_of_death[2] <- as.Date("1970-01-01")
  expect_true("date_of_death: date is before the patient's date of birth" %in%
                problems_found(list(patients = patients)))
})

test_that("the practice's go-live date may be before the patient's birth", {
  registrations <- conform(data.table::data.table(
    patient_id = 3L,
    start_date = as.Date("1995-01-01"),  # before patient 3 was born (2000)
    practice_pseudo_id = 1L,
    practice_systmone_go_live_date = as.Date("1999-01-01")
  ), "practice_registrations")
  found <- problems_found(list(patients = make_patients(), practice_registrations = registrations))
  expect_false(any(grepl("practice_systmone_go_live_date", found)))
  expect_true("start_date: date is before the patient's date of birth" %in% found)
})


# expect_valid() -------------------------------------------------------------------

test_that("expect_valid() fails and lists the problems", {
  patients <- make_patients()
  patients$sex[1] <- "M"
  expect_failure(expect_valid(list(patients = patients)), "The tables have 1 problem")
  expect_failure(expect_valid(list(patients = patients)), "one of: female")
})


test_that("a repeated patient_id in patients is reported once, without knock-on problems", {
  patients <- make_patients()
  patients$patient_id[4] <- 1L
  expect_equal(problems_found(list(patients = patients)),
               "patient_id: more than one row for a patient")
})
