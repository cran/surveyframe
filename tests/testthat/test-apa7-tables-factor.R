# APA 7 tables, factor family: each method's table against the spec in
# helper-apa7-spec.R (columns in order, then the format rules of the
# APA 7 benchmark), in sframe_format_result() and the built-in report.

test_that("efa_readiness tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("efa_readiness"))
})

test_that("efa_solution tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("efa_solution"))
})

