# APA 7 tables, descriptive family: each method's table against the spec in
# helper-apa7-spec.R (columns in order, then the format rules of the
# APA 7 benchmark), in sframe_format_result() and the built-in report.

test_that("frequency tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("frequency"))
})

test_that("descriptives tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("descriptives"))
})


test_that("the report's descriptives_centre table meets the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_report_level_problems("descriptives_centre"))
})

test_that("the report's descriptives_shape table meets the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_report_level_problems("descriptives_shape"))
})
