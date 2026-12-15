test_that("sim_apcs() makes valid stays from 2016-04-01 with the condition's codes", {
  set.seed(1)
  patients <- sim_patients(2000)
  admissions <- sim_apcs(patients, codes = c("I21", "I22"))
  expect_valid(list(patients = patients, apcs = admissions))
  expect_true(all(admissions$admission_date >= as.Date("2016-04-01")))
  expect_setequal(unique(admissions$primary_diagnosis), c("I21", "I22"))
  expect_equal(admissions$all_diagnoses, paste0("||", admissions$primary_diagnosis))
})

test_that("`length_of_stay` sets the days from admission to discharge, cut short at death", {
  set.seed(2)
  patients <- sim_patients(2000)
  admissions <- sim_apcs(patients, prevalence = 1, length_of_stay = 3)
  stay <- as.integer(admissions$discharge_date - admissions$admission_date)
  expect_true(all(stay <= 3))
  expect_gt(mean(stay == 3), 0.99)
  expect_error(sim_apcs(patients, length_of_stay = -1),
               "`length_of_stay` must give whole numbers of at least 0")
})
