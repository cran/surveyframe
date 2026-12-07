# APA 7 tables, group family: each method's table against the spec in
# helper-apa7-spec.R (columns in order, then the format rules of the
# APA 7 benchmark), in sframe_format_result() and the built-in report.

test_that("t_test_ind tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("t_test_ind"))
})

test_that("mann_whitney tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("mann_whitney"))
})

test_that("t_test_pair tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("t_test_pair"))
})

test_that("wilcoxon_pair tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("wilcoxon_pair"))
})

test_that("anova_one tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("anova_one"))
})

test_that("kruskal_wallis tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("kruskal_wallis"))
})

test_that("anova_two tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("anova_two"))
})

test_that("ancova tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("ancova"))
})

test_that("repeated_anova tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("repeated_anova"))
})

test_that("friedman tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("friedman"))
})

test_that("crosstab tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("crosstab"))
})

test_that("mcnemar tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("mcnemar"))
})

test_that("fisher_exact tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("fisher_exact"))
})

