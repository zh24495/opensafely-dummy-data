test_that("example codelists are unique character codes of the right shape", {
  for (codes in list(ace_inhibitor_codes, hypertension_codes)) {
    expect_type(codes, "character")
    expect_equal(anyDuplicated(codes), 0)
    # SNOMED CT and dm+d codes are 6 to 18 digits, not starting with 0.
    expect_true(all(grepl("^[1-9][0-9]{5,17}$", codes)))
  }
  expect_length(ace_inhibitor_codes, 15)
  expect_length(hypertension_codes, 25)
})
