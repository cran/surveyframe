# tests/testthat/test-summary-sentences.R
# Data quality, item diagnostics, factor analysis readiness and the factor
# solution returned a table and no sentence, so a report had no APA text to
# quote for them. Each now gets 1, from the numbers it computed.

test_that("the 4 table-only methods get an APA sentence", {
  d <- sframe_demo("input_types")
  r <- suppressWarnings(run_analysis_plan(d$responses, d$instrument))
  by_test <- function(t) Find(function(x) identical(x$test, t), r)
  expect_match(by_test("quality")$apa, "^Data quality checks flagged 10 of 120 respondents \\(8\\.3%\\)\\.")
  expect_match(by_test("item_diagnostics")$apa,
               "^Corrected item-total correlations were \\.[0-9]{2} to \\.[0-9]{2} for Digital experience and \\.[0-9]{2} for Behavioural intention\\.")
  expect_match(by_test("efa_readiness")$apa,
               "Sampling adequacy was measured by the Kaiser-Meyer-Olkin statistic \\(KMO = \\.80\\), and Bartlett's test of sphericity was significant, χ²\\(10\\) = 195\\.18, p < \\.001\\.")
  expect_match(by_test("efa_solution")$apa,
               "retained 2 factors, which together explained [0-9]+\\.[0-9]% of the variance\\.")
})

test_that("a factor count from parallel analysis says so", {
  d <- sframe_demo("factor_structure")
  r <- suppressWarnings(run_analysis_plan(d$responses, d$instrument))
  sol <- Find(function(x) identical(x$test, "efa_solution"), r)
  expect_match(sol$apa, "the number suggested by parallel analysis", fixed = TRUE)
})

test_that("a method with its own sentence keeps it", {
  d <- sframe_demo("two_group")
  r <- run_analysis_plan(d$responses, d$instrument)
  expect_match(r$RQ1$apa, "^\\*?t\\*?\\(", perl = TRUE)
})
