# APA 7 at the document level: tables and figures numbered in order, with
# real titles, notes beginning with an italic Note., and alt text, in the
# built-in report and render_results(). The Quarto engine, the engines
# agreeing and the computed styles are in test-apa7-documents-browser.R.

test_that("built-in report tables are numbered, titled and formatted", {
  apa7_skip()
  problems <- character(0)
  for (nm in APA7_DEMOS) problems <- c(problems, apa7_doc_table_problems(apa7_builtin(nm), paste("builtin", nm)))
  expect_apa7_clean(problems)
})

test_that("built-in report figures are numbered, titled and have alt text", {
  apa7_skip()
  problems <- character(0)
  for (nm in APA7_DEMOS) problems <- c(problems, apa7_doc_figure_problems(apa7_builtin(nm), paste("builtin", nm)))
  expect_apa7_clean(problems)
})

test_that("render_results() tables are numbered, titled and formatted", {
  apa7_skip()
  problems <- character(0)
  for (nm in c("two_group", "correlation_regression", "paired")) problems <- c(problems, apa7_doc_table_problems(apa7_results_doc(nm), paste("render_results", nm)))
  expect_apa7_clean(problems)
})
