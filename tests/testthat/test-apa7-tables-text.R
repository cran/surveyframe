# APA 7 tables, text family: each method's table against the spec in
# helper-apa7-spec.R (columns in order, then the format rules of the
# APA 7 benchmark), in sframe_format_result() and the built-in report.

test_that("term_freq tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("term_freq"))
})

test_that("ngram_freq tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("ngram_freq"))
})

test_that("term_context tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("term_context"))
})

test_that("co_occurrence tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("co_occurrence"))
})

test_that("tidy_sentiment tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("tidy_sentiment"))
})

test_that("topic_model_lda tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("topic_model_lda"))
})

test_that("stm_topics tables meet the APA 7 spec", {
  apa7_skip()
  expect_apa7_clean(apa7_method_problems("stm_topics"))
})

