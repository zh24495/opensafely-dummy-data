test_that("sim_emergency_care_attendances() makes valid visits from 2017-10-01", {
  set.seed(1)
  patients <- sim_patients(2000)
  attendances <- sim_emergency_care_attendances(patients, codes = c("1111", "2222"))
  expect_valid(list(patients = patients, emergency_care_attendances = attendances))
  expect_true(all(attendances$arrival_date >= as.Date("2017-10-01")))
  expect_setequal(unique(attendances$diagnosis_01), c("1111", "2222"))
  expect_true(all(is.na(sim_emergency_care_attendances(patients)$diagnosis_01)))
  expect_error(sim_emergency_care_attendances(patients, n_attendances = 0),
               "`n_attendances` must give whole numbers of at least 1")
})
