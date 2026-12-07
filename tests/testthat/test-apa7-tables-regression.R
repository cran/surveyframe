# APA 7 tables, regression family: each method's table against the spec in
# helper-apa7-spec.R (columns in order, then the format rules of the
# APA 7 benchmark), in sframe_format_result() and the built-in report.

test_that("correlation_pearson tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("correlation_pearson"))
})

test_that("correlation_spearman tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("correlation_spearman"))
})

test_that("correlation_kendall tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("correlation_kendall"))
})

test_that("partial_correlation tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("partial_correlation"))
})

test_that("regression_linear tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("regression_linear"))
})

test_that("regression_logistic_binary tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("regression_logistic_binary"))
})

test_that("regression_logistic_ordinal tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("regression_logistic_ordinal"))
})

test_that("regression_logistic_multinomial tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("regression_logistic_multinomial"))
})

test_that("firth_logistic tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("firth_logistic"))
})

test_that("moderation tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("moderation"))
})

test_that("mediation tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("mediation"))
})


test_that("the report's conditional_effects table meets the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_report_level_problems("conditional_effects"))
})
