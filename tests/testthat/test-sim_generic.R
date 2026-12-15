test_that("sim_generic() makes a valid version of every table", {
  set.seed(1)
  patients <- sim_patients(300)
  for (table in setdiff(schema_tables()$table, "patients")) {
    tables <- list(patients = patients)
    tables[[table]] <- sim_generic(table, patients)
    expect_valid(tables)
  }
})

test_that("`columns` replaces the generic values", {
  set.seed(2)
  patients <- sim_patients(300)
  efi <- sim_generic("decision_support_values", patients, n_rows = 1,
                     columns = list(algorithm_description = "eFI",
                                    numeric_value = function(n_values) runif(n_values)))
  expect_true(all(efi$algorithm_description == "eFI"))
  expect_true(all(efi$numeric_value <= 1))

  admissions <- sim_generic("apcs", patients, columns = list(primary_diagnosis = c("I21", "I22")))
  expect_setequal(unique(admissions$primary_diagnosis), c("I21", "I22"))

  expect_error(sim_generic("apcs", patients, columns = list(diagnosis = "I21")),
               "`columns` names `diagnosis`, which isn't a column of apcs")
})
