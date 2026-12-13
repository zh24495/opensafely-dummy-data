# Reading the schema ---------------------------------------------------------

test_that("the schema loads with every tpp table", {
  schema <- load_schema()
  expect_named(schema, c("source", "tables"))
  expect_length(schema$tables, 29)
  expect_true(all(c("patients", "medications", "apcs") %in% names(schema$tables)))
})

test_that("table_spec() returns one table", {
  spec <- table_spec("medications")
  expect_equal(spec$rows_per_patient, "many")
  expect_equal(spec$registration_date_column, "date")
})

test_that("an unknown table name gives a clear error", {
  expect_error(schema_columns("medication"), "`table` must be a table in the tpp schema")
})

test_that("every schema type maps to an R class", {
  types <- unique(unlist(lapply(load_schema()$tables, function(table) {
    vapply(table$columns, function(column) column$type, "")
  })))
  expect_no_error(vapply(types, r_class, ""))
  expect_equal(r_class("SNOMEDCTCode"), "character")
  expect_equal(r_class("ICD10MultiCodeString"), "character")
})


# conform() ------------------------------------------------------------------

test_that("conform() adds missing columns and orders them like the schema", {
  dummy_data <- data.frame(dmd_code = "123", patient_id = 1L)
  out <- conform(dummy_data, "medications")

  expect_s3_class(out, "data.table")
  expect_named(out, c("patient_id", "date", "dmd_code", "consultation_id"))
  expect_true(is.na(out$date))
  expect_true(is.na(out$consultation_id))
})

test_that("conform() gives every column its R class", {
  dummy_data <- data.frame(
    patient_id = 1,                      # double
    date_of_birth = "1980-01-01",        # character
    sex = factor("female"),              # factor
    date_of_death = NA                   # logical NA
  )
  out <- conform(dummy_data, "patients")

  expect_type(out$patient_id, "integer")
  expect_s3_class(out$date_of_birth, "Date")
  expect_equal(out$date_of_birth, as.Date("1980-01-01"))
  expect_type(out$sex, "character")
  expect_s3_class(out$date_of_death, "Date")
})

test_that("conform() keeps codes as character, with leading zeros", {
  dummy_data <- data.frame(patient_id = 1L, snomedct_code = "0123")
  out <- conform(dummy_data, "clinical_events")
  expect_equal(out$snomedct_code, "0123")
})

test_that("conform() works on a table with no rows", {
  out <- conform(data.frame(), "patients")
  expect_equal(nrow(out), 0)
  expect_named(out, c("patient_id", "date_of_birth", "sex", "date_of_death"))
  expect_s3_class(out$date_of_birth, "Date")
})

test_that("conform() doesn't change a data.table passed to it", {
  dummy_data <- data.table::data.table(patient_id = 1, sex = "male")
  before <- data.table::copy(dummy_data)
  conform(dummy_data, "patients")
  expect_identical(dummy_data, before)
})

test_that("conform() leaves out columns the schema doesn't have", {
  dummy_data <- data.frame(patient_id = 1L, dmd_cod = "123")
  out <- conform(dummy_data, "medications")
  expect_named(out, c("patient_id", "date", "dmd_code", "consultation_id"))
})

# Exported functions ---------------------------------------------------------

test_that("schema_version() says which ehrQL commit the schema is from", {
  version <- schema_version()
  expect_equal(version$repository, "opensafely-core/ehrql")
  expect_match(version$commit, "^[0-9a-f]{40}$")
  expect_match(version$retrieved, "^\\d{4}-\\d{2}-\\d{2}$")
})

test_that("schema_tables() lists every table", {
  tables <- schema_tables()
  expect_s3_class(tables, "data.table")
  expect_equal(nrow(tables), 29)
  expect_named(tables, c(
    "table", "rows_per_patient", "registration_bound",
    "registration_date_column", "n_columns"
  ))
  expect_setequal(
    tables[registration_bound == TRUE, table],
    c("appointments", "clinical_events", "clinical_events_ranges", "medications", "vaccinations")
  )
  expect_equal(tables[table == "patients", n_columns], 4L)
  expect_equal(tables[table == "patients", rows_per_patient], "one")
})

test_that("schema_columns() describes each column, patient_id first", {
  columns <- schema_columns("patients")
  expect_s3_class(columns, "data.table")
  expect_equal(columns$column, c("patient_id", "date_of_birth", "sex", "date_of_death"))
  expect_equal(columns$r_class, c("integer", "Date", "character", "Date"))
  expect_equal(columns[column == "patient_id", constraints], "never missing")
  expect_equal(
    columns[column == "sex", constraints],
    "one of: female, male, intersex, unknown; never missing"
  )
  expect_equal(
    columns[column == "date_of_birth", constraints],
    "always the first day of a month; never missing"
  )
})

test_that("schema_columns() describes ranges and date ordering", {
  columns <- schema_columns("apcs")
  expect_equal(
    columns[column == "discharge_date", dummy_data_constraints],
    "on or after 2016-04-01; on or after admission_date"
  )
})

test_that("every constraint in the schema can be described", {
  for (table in names(load_schema()$tables)) {
    expect_no_error(schema_columns(table))
  }
})
