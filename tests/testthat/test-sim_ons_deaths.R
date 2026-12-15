test_that("sim_ons_deaths() copies deaths from 2019-02-01 on", {
  set.seed(1)
  patients <- sim_patients(2000, age = 80)
  deaths <- sim_ons_deaths(patients, causes = c("I21", "C34"))
  expect_valid(list(patients = patients, ons_deaths = deaths))

  died <- patients[!is.na(date_of_death) & date_of_death >= as.Date("2019-02-01")]
  expect_setequal(deaths$patient_id, died$patient_id)
  expect_equal(deaths$cause_of_death_01, deaths$underlying_cause_of_death)
  expect_setequal(unique(deaths$underlying_cause_of_death), c("I21", "C34"))
  expect_error(sim_ons_deaths(patients, causes = 1), "`causes` must be a character vector")
})
