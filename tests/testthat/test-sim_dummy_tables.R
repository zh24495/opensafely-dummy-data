test_that("sim_dummy_tables() makes valid tables from the same patients", {
  tables <- sim_dummy_tables(1000, seed = 1)
  expect_named(tables, c("patients", "practice_registrations", "addresses",
                         "medications", "clinical_events", "apcs",
                         "emergency_care_attendances", "ons_deaths",
                         "ethnicity_from_sus"))
  expect_valid(tables)
})

test_that("the same seed makes the same tables", {
  expect_equal(sim_dummy_tables(200, seed = 2), sim_dummy_tables(200, seed = 2))
})

test_that("settings reach each table, NULL skips one, and calls are combined", {
  tables <- sim_dummy_tables(
    500, seed = 3,
    addresses = NULL,
    medications = list(
      first = list(codes = "111111", prevalence = 1),
      second = list(codes = "222222", prevalence = 1)
    ),
    clinical_events = list(early = list(prevalence = 1, start_date = "1990-01-01",
                                        end_date = "1999-12-31")),
    other_tables = list(decision_support_values = list(n_rows = 1))
  )
  expect_false("addresses" %in% names(tables))
  expect_setequal(unique(tables$medications$dmd_code), c("111111", "222222"))
  expect_true(all(tables$clinical_events$date <= as.Date("1999-12-31")))
  expect_gt(nrow(tables$decision_support_values), 0)
})
