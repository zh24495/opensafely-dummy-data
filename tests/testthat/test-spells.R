study_end <- as.Date("2024-12-31")

example_patients <- data.table::data.table(
  patient_id = 1:3,
  date_of_birth = as.Date(c("1950-01-01", "1970-01-01", "2026-01-01")),
  sex = "female",
  date_of_death = as.Date(c(NA, "2020-05-17", NA))
)
example_first_start <- as.Date(c("1990-01-01", "1995-01-01", "2026-01-01"))

# Spells for many simulated patients, starting on their date of birth.
many_spells <- function(n_spells = c("1" = 0.5, "2" = 0.3, "3" = 0.2),
                        p_gap = 0.3, gap_days = function(n_gaps) sample(1:100, n_gaps, replace = TRUE)) {
  patients <- sim_patients(2000)
  spells <- sim_spells(patients, patients$date_of_birth, study_end,
                       n_spells = n_spells, p_gap = p_gap, gap_days = gap_days)
  list(patients = patients, spells = spells)
}


# Shape ----------------------------------------------------------------------------

test_that("one spell each: from first start to death, or open", {
  spells <- sim_spells(example_patients, example_first_start, study_end,
                       n_spells = 1, p_gap = 0, gap_days = 0)
  expect_named(spells, c("patient_id", "start_date", "end_date"))
  expect_equal(spells$patient_id, 1:2)  # patient 3 starts after the study ends
  expect_equal(spells$start_date, as.Date(c("1990-01-01", "1995-01-01")))
  expect_equal(spells$end_date, as.Date(c(NA, "2020-05-17")))
})

test_that("spells follow on without overlapping, and only the last can be open", {
  set.seed(1)
  spells <- many_spells(p_gap = 0)$spells
  next_start <- c(spells$start_date[-1], as.Date(NA))
  same_patient_next <- c(spells$patient_id[-1] == spells$patient_id[-nrow(spells)], FALSE)

  # With no gaps, each spell ends the day before the next one starts.
  expect_equal(spells$end_date[same_patient_next], next_start[same_patient_next] - 1)
  expect_false(anyNA(spells$end_date[same_patient_next]))
  expect_true(all(spells$start_date <= spells$end_date, na.rm = TRUE))
})

test_that("the number of spells follows n_spells", {
  set.seed(2)
  spells <- many_spells(n_spells = c("1" = 0.5, "3" = 0.5))$spells
  spells_per_patient <- table(spells$patient_id)
  expect_true(all(spells_per_patient <= 3))
  # A few patients lose a spell when two start on the same day, so allow a little.
  expect_equal(mean(spells_per_patient), 2, tolerance = 0.05)
})


# Consistent with patients ---------------------------------------------------------

test_that("spells start after birth, end by death, and start by the study end", {
  set.seed(3)
  simulated <- many_spells()
  spells <- simulated$spells
  patient_row <- match(spells$patient_id, simulated$patients$patient_id)

  expect_true(all(spells$start_date >= simulated$patients$date_of_birth[patient_row]))
  expect_true(all(spells$start_date <= study_end))
  death <- simulated$patients$date_of_death[patient_row]
  expect_true(all(spells$end_date <= death, na.rm = TRUE))
  # The dead have no open spells.
  expect_false(any(is.na(spells$end_date) & !is.na(death)))
})


# Gaps -----------------------------------------------------------------------------

test_that("p_gap and gap_days set how often and how long gaps are", {
  set.seed(4)
  spells <- many_spells(n_spells = 2, p_gap = 0.5, gap_days = 10)$spells
  first <- spells[!duplicated(patient_id)]
  second <- spells[duplicated(patient_id)]
  first <- first[patient_id %in% second$patient_id]
  gap <- as.integer(second$start_date - first$end_date) - 1

  expect_true(all(gap >= 0))
  # Gaps are 10 days, or shorter when the first spell is under 10 days long.
  expect_equal(mean(gap > 0), 0.5, tolerance = 0.1)
  expect_true(all(gap[gap > 0] <= 10))
  expect_gt(mean(gap[gap > 0] == 10), 0.95)
})

test_that("no gaps when p_gap = 0", {
  set.seed(5)
  spells <- many_spells(p_gap = 0)$spells
  same_patient_next <- c(spells$patient_id[-1] == spells$patient_id[-nrow(spells)], FALSE)
  next_start <- c(spells$start_date[-1], as.Date(NA))
  expect_true(all(next_start[same_patient_next] - spells$end_date[same_patient_next] == 1))
})


# Seeds and errors -----------------------------------------------------------------

test_that("sim_spells() is reproducible under a seed", {
  set.seed(6)
  first <- many_spells()
  set.seed(6)
  expect_equal(many_spells(), first)
})

test_that("sim_spells() rejects bad settings, naming the argument", {
  expect_error(sim_spells(example_patients, example_first_start, study_end,
                          n_spells = 0, p_gap = 0, gap_days = 0),
               "`n_spells` must give whole numbers of at least 1")
  expect_error(sim_spells(example_patients, example_first_start, study_end,
                          n_spells = c(one = 1), p_gap = 0, gap_days = 0),
               "`n_spells` must give whole numbers of at least 1")
  expect_error(sim_spells(example_patients, example_first_start, study_end,
                          n_spells = 1, p_gap = 2, gap_days = 0),
               "`p_gap` must be a number between 0 and 1")
})
