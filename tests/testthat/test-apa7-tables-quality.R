# APA 7 tables, quality family: each method's table against the spec in
# helper-apa7-spec.R (columns in order, then the format rules of the
# APA 7 benchmark), in sframe_format_result() and the built-in report.

test_that("quality tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("quality"))
})

test_that("missing_data tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("missing_data"))
})


test_that("the report's item_missing table meets the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_report_level_problems("item_missing"))
})
