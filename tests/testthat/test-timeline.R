study_start <- as.Date("2015-01-01")
study_end <- as.Date("2024-12-31")

# One patient of each kind, by hand.
example_patients <- data.table::data.table(
  patient_id = 1:5,
  date_of_birth = as.Date(c(
    "1950-01-01",  # 1: born before the period, alive at the end
    "2018-03-01",  # 2: born inside the period
    "1940-01-01",  # 3: died inside the period
    "2026-01-01",  # 4: born after the period (a negative age)
    "1930-01-01"   # 5: died before the period
  )),
  sex = "female",
  date_of_death = as.Date(c(NA, NA, "2020-05-17", NA, "2010-01-01"))
)


# make_timeline() ------------------------------------------------------------------

test_that("the time window runs from the later of birth and start to the earlier of death and end", {
  timeline <- make_timeline(example_patients, study_start, study_end)

  expect_named(timeline, c("patient_id", "from", "to"))
  expect_equal(timeline$patient_id, 1:3)
  expect_equal(timeline$from, as.Date(c("2015-01-01", "2018-03-01", "2015-01-01")))
  expect_equal(timeline$to, as.Date(c("2024-12-31", "2024-12-31", "2020-05-17")))
})

test_that("patients with no days in the window get no row", {
  timeline <- make_timeline(example_patients, study_start, study_end)
  expect_false(4L %in% timeline$patient_id)  # born after the period
  expect_false(5L %in% timeline$patient_id)  # died before the period
})

test_that("a window of a single day is kept", {
  born_on_last_day <- data.table::data.table(
    patient_id = 1L, date_of_birth = study_end, sex = "male", date_of_death = as.Date(NA)
  )
  timeline <- make_timeline(born_on_last_day, study_start, study_end)
  expect_equal(timeline$from, study_end)
  expect_equal(timeline$to, study_end)
})

test_that("make_timeline() works on sim_patients() output", {
  set.seed(4)
  patients <- sim_patients(2000)
  timeline <- make_timeline(patients, study_start, study_end)

  # Everyone born by the end of the period and not dead before it has a row.
  # (sim_patients() never has deaths before start_date.)
  expect_equal(nrow(timeline), sum(patients$date_of_birth <= study_end))
  expect_true(all(timeline$from <= timeline$to))
})


# random_dates() -------------------------------------------------------------------

test_that("random dates fall between from and to, including both ends", {
  set.seed(5)
  from <- rep(as.Date("2020-01-01"), 2000)
  to <- rep(as.Date("2020-01-03"), 2000)
  dates <- random_dates(from, to)

  expect_s3_class(dates, "Date")
  expect_setequal(as.character(dates), c("2020-01-01", "2020-01-02", "2020-01-03"))
  # Each of the three days is about equally likely.
  expect_true(all(abs(table(dates) / 2000 - 1 / 3) < 0.05))
})

test_that("random dates work per row and for one-day intervals", {
  set.seed(6)
  timeline <- make_timeline(example_patients, study_start, study_end)
  dates <- random_dates(timeline$from, timeline$to)
  expect_true(all(dates >= timeline$from & dates <= timeline$to))

  single_day <- as.Date("2021-07-04")
  expect_equal(random_dates(single_day, single_day), single_day)
})

test_that("random_dates() is reproducible under a seed", {
  from <- as.Date(c("2015-01-01", "2018-03-01"))
  to <- as.Date(c("2024-12-31", "2020-05-17"))
  set.seed(7)
  first <- random_dates(from, to)
  set.seed(7)
  expect_equal(random_dates(from, to), first)
})
