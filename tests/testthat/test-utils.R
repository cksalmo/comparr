test_that("normalize_nerve_name collapses bilateral left/right pairs", {
  expect_equal(normalize_nerve_name("left_AbN1+right_AbN1"), "AbN1_bilateral")
  expect_equal(normalize_nerve_name("left_AbN1"), "AbN1")
  expect_equal(normalize_nerve_name(NA), NA)
  expect_equal(normalize_nerve_name(""), "")
})
