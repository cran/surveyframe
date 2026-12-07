# APA 7 tables, scales family: each method's table against the spec in
# helper-apa7-spec.R (columns in order, then the format rules of the
# APA 7 benchmark), in sframe_format_result() and the built-in report.

test_that("reliability_alpha tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("reliability_alpha"))
})

test_that("reliability_omega tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("reliability_omega"))
})

test_that("item_diagnostics tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("item_diagnostics"))
})


test_that("the report's scale_reliability table meets the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_report_level_problems("scale_reliability"))
})

test_that("the report's cr_ave table meets the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_report_level_problems("cr_ave"))
})

test_that("the report's htmt table meets the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_report_level_problems("htmt"))
})
