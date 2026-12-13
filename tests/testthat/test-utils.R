# as_date() ------------------------------------------------------------------

test_that("as_date() accepts a Date or a YYYY-MM-DD string", {
  expect_equal(as_date(as.Date("2020-01-31"), "d"), as.Date("2020-01-31"))
  expect_equal(as_date("2020-01-31", "d"), as.Date("2020-01-31"))
})

test_that("as_date() rejects anything else, naming the argument", {
  message <- "`start_date` must be a single date"
  expect_error(as_date("31/01/2020", "start_date"), message)
  expect_error(as_date("2020-02-30", "start_date"), message)  # no such day
  expect_error(as_date(20200131, "start_date"), message)
  expect_error(as_date(NA, "start_date"), message)
  expect_error(as_date(c("2020-01-01", "2021-01-01"), "start_date"), message)
})


# check_window() ---------------------------------------------------------------

test_that("check_window() needs start_date before end_date", {
  expect_no_error(check_window(as.Date("2015-01-01"), as.Date("2024-12-31")))
  expect_error(
    check_window(as.Date("2024-12-31"), as.Date("2015-01-01")),
    "`start_date` must be before `end_date`"
  )
  expect_error(
    check_window(as.Date("2020-01-01"), as.Date("2020-01-01")),
    "`start_date` must be before `end_date`"
  )
})


# first_of_month() -------------------------------------------------------------

test_that("first_of_month() moves dates to the 1st, keeping NA", {
  dates <- as.Date(c("1980-06-17", "2000-02-29", "2010-01-01", NA))
  expect_equal(
    first_of_month(dates),
    as.Date(c("1980-06-01", "2000-02-01", "2010-01-01", NA))
  )
})


# check_number() ---------------------------------------------------------------

test_that("check_number() returns a valid number unchanged", {
  expect_equal(check_number(10, "n", min = 1, whole = TRUE), 10)
  expect_equal(check_number(0.5, "p", min = 0, max = 1), 0.5)
})

test_that("check_number() describes what was expected", {
  expect_error(check_number(0, "n", min = 1, whole = TRUE),
               "`n` must be a whole number of at least 1")
  expect_error(check_number(2.5, "n", min = 1, whole = TRUE),
               "`n` must be a whole number of at least 1")
  expect_error(check_number(1.5, "p", min = 0, max = 1),
               "`p` must be a number between 0 and 1")
  expect_error(check_number("10", "n"), "`n` must be a number")
  expect_error(check_number(c(1, 2), "n"), "`n` must be a number")
  expect_error(check_number(NA_real_, "n"), "`n` must be a number")
})


# eval_param() -----------------------------------------------------------------

patients <- data.frame(age = c(30, 80), sex = c("female", "male"))

test_that("eval_param() repeats a single number for every patient", {
  expect_equal(eval_param(0.01, patients, "rate"), c(0.01, 0.01))
})

test_that("eval_param() evaluates a formula in the patient data", {
  expect_equal(eval_param(~ 0.001 * age, patients, "rate"), c(0.03, 0.08))
  expect_equal(
    eval_param(~ ifelse(sex == "female", 0.1, 0.2), patients, "rate"),
    c(0.1, 0.2)
  )
})

test_that("eval_param() repeats a formula that gives one number", {
  expect_equal(eval_param(~ 0.05, patients, "rate"), c(0.05, 0.05))
})

test_that("eval_param() finds variables defined where the formula was written", {
  base_rate <- 0.002
  expect_equal(eval_param(~ base_rate * age, patients, "rate"), c(0.06, 0.16))
})

test_that("eval_param() lists the available variables when one is unknown", {
  expect_error(
    eval_param(~ 0.01 * agee, patients, "rate"),
    "`rate` uses `agee`, which isn't available. Available: `age`, `sex`."
  )
})

test_that("eval_param() checks the range of the values", {
  expect_error(
    eval_param(~ 0.02 * age, patients, "rate", min = 0, max = 1),
    "`rate` must give values between 0 and 1, but gave 1.6 for 1 patient\\(s\\)"
  )
  expect_error(eval_param(-1, patients, "rate", min = 0), "of at least 0")
})

test_that("eval_param() rejects other kinds of input", {
  message <- "`rate` must be a number or a one-sided formula"
  expect_error(eval_param("0.01", patients, "rate"), message)
  expect_error(eval_param(c(0.01, 0.02), patients, "rate"), message)
  expect_error(eval_param(y ~ age, patients, "rate"), message)
  expect_error(eval_param(~ sex, patients, "rate"), "must give one number per patient")
})


# draw() -------------------------------------------------------------------------

test_that("draw() calls a function with the number of values wanted", {
  set.seed(1)
  ages <- draw(function(n_patients) runif(n_patients, 0, 100), 1000, "age")
  expect_length(ages, 1000)
  expect_true(all(ages >= 0 & ages <= 100))
})

test_that("draw() errors when a function returns the wrong number of values", {
  expect_error(
    draw(function(n_patients) runif(1), 10, "age"),
    "`age` must return as many values as it is asked for"
  )
})

test_that("draw() repeats a single value", {
  expect_equal(draw(50, 3, "age"), c(50, 50, 50))
  expect_equal(draw("female", 2, "sex"), c("female", "female"))
})

test_that("draw() picks names with the given probabilities", {
  set.seed(2)
  sexes <- draw(c(female = 0.51, male = 0.49), 10000, "sex")
  expect_setequal(unique(sexes), c("female", "male"))
  expect_equal(mean(sexes == "female"), 0.51, tolerance = 0.03)
})

test_that("draw() works with a single named probability", {
  expect_equal(draw(c(female = 1), 3, "sex"), rep("female", 3))
})

test_that("draw() lets probabilities be off by rounding", {
  expect_no_error(draw(c(a = 1 / 3, b = 1 / 3, c = 1 / 3), 5, "group"))
})

test_that("draw() rejects probabilities that don't add up to 1", {
  message <- "`sex` must be probabilities of at least 0 that add up to 1"
  expect_error(draw(c(female = 0.51, male = 0.59), 5, "sex"), message)
  expect_error(draw(c(female = 1.5, male = -0.5), 5, "sex"), message)
})

test_that("draw() rejects anything else", {
  message <- "`age` must be a function of the number of values to draw"
  expect_error(draw(c(1, 2), 5, "age"), message)
  expect_error(draw(NA, 5, "age"), message)
  expect_error(draw(~ age, 5, "age"), message)
})
