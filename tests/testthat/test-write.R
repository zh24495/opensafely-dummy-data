# A path for a new folder inside R's temporary folder, which R deletes when
# the session ends. tempfile() gives a different name every call.
new_folder <- function() {
  tempfile("dummy_tables_")
}


# Files and names ------------------------------------------------------------------

test_that("one file per table, named after the table", {
  set.seed(1)
  folder <- new_folder()
  patients <- sim_patients(20)
  addresses <- conform(data.table::data.table(patient_id = 1:2), "addresses")

  paths <- write_dummy_tables(list(patients = patients, addresses = addresses), folder)

  expect_setequal(list.files(folder), c("patients.csv", "addresses.csv"))
  expect_equal(paths, file.path(folder, c("patients.csv", "addresses.csv")))
})

test_that("format = \"csv.gz\" writes gzipped files", {
  set.seed(1)
  folder <- new_folder()
  write_dummy_tables(list(patients = sim_patients(20)), folder, format = "csv.gz")

  expect_equal(list.files(folder), "patients.csv.gz")
  lines <- readLines(gzfile(file.path(folder, "patients.csv.gz")))
  expect_equal(lines[1], "patient_id,date_of_birth,sex,date_of_death")
  expect_length(lines, 21)
})


# What the files contain -----------------------------------------------------------

test_that("dates are YYYY-MM-DD and missing values are empty", {
  folder <- new_folder()
  patients <- data.table::data.table(
    patient_id = 1:2,
    date_of_birth = as.Date(c("1950-01-01", "1980-06-01")),
    sex = c("female", NA),
    date_of_death = as.Date(c("2020-05-17", NA))
  )
  write_dummy_tables(list(patients = patients), folder)

  expect_equal(readLines(file.path(folder, "patients.csv")), c(
    "patient_id,date_of_birth,sex,date_of_death",
    "1,1950-01-01,female,2020-05-17",
    "2,1980-06-01,,"
  ))
})

test_that("booleans are written as T and F", {
  folder <- new_folder()
  addresses <- conform(data.table::data.table(
    patient_id = 1:3, has_postcode = c(TRUE, FALSE, NA)
  ), "addresses")
  write_dummy_tables(list(addresses = addresses), folder)

  written <- data.table::fread(file.path(folder, "addresses.csv"),
                               colClasses = "character", na.strings = NULL)
  expect_equal(written$has_postcode, c("T", "F", ""))
  # The table passed in is unchanged.
  expect_equal(addresses$has_postcode, c(TRUE, FALSE, NA))
})

test_that("a written table reads back the same", {
  set.seed(3)
  folder <- new_folder()
  patients <- sim_patients(500)
  write_dummy_tables(list(patients = patients), folder)

  read_back <- data.table::fread(file.path(folder, "patients.csv"),
                                 colClasses = list(Date = c("date_of_birth", "date_of_death")))
  expect_equal(read_back, patients, ignore_attr = TRUE)
})


# The folder -----------------------------------------------------------------------

test_that("the folder is created, and existing files are replaced", {
  set.seed(1)
  folder <- file.path(new_folder(), "nested", "deeper")
  write_dummy_tables(list(patients = sim_patients(5)), folder)
  expect_length(readLines(file.path(folder, "patients.csv")), 6)

  write_dummy_tables(list(patients = sim_patients(7)), folder)
  expect_length(readLines(file.path(folder, "patients.csv")), 8)
})
