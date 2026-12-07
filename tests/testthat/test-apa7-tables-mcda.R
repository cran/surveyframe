# APA 7 tables, mcda family: each method's table against the spec in
# helper-apa7-spec.R (columns in order, then the format rules of the
# APA 7 benchmark), in sframe_format_result() and the built-in report.

test_that("ahp tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("ahp"))
})

test_that("anp tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("anp"))
})

test_that("dematel tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("dematel"))
})

test_that("topsis tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("topsis"))
})

test_that("vikor tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("vikor"))
})

test_that("moora tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("moora"))
})

test_that("smart tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("smart"))
})

test_that("waspas tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("waspas"))
})

test_that("promethee tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("promethee"))
})

test_that("electre tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("electre"))
})

