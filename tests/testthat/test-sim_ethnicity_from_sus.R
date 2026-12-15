test_that("sim_ethnicity_from_sus() gives one row to about `coverage` of patients", {
  set.seed(1)
  patients <- sim_patients(5000)
  ethnicity <- sim_ethnicity_from_sus(patients)
  expect_valid(list(patients = patients, ethnicity_from_sus = ethnicity))
  expect_lt(abs(nrow(ethnicity) / 5000 - 0.75), 0.02)

  everyone <- sim_ethnicity_from_sus(patients, ethnicity = c(A = 0.5, H = 0.5), coverage = 1)
  expect_equal(nrow(everyone), 5000)
  expect_setequal(unique(everyone$code), c("A", "H"))
  expect_error(sim_ethnicity_from_sus(patients, coverage = 2), "`coverage` must be a number between 0 and 1")
})
