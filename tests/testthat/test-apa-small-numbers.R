# tests/testthat/test-apa-small-numbers.R
# A small value that is not 0 printed as 0.00 in a table (a slope of 0.004,
# a proportion of 0.003). A column now gains decimals until no non-zero
# value reads as 0, and keeps 1 number of decimals for all its cells.

test_that("a column with a small value gains decimals for every cell", {
  out <- surveyframe:::sframe_apa_number(c(0.004, 1.25, 12.5))
  expect_identical(out, c("0.004", "1.250", "12.500"))
})

test_that("a column without small values keeps 2 decimals", {
  expect_identical(surveyframe:::sframe_apa_number(c(0.05, 1.25)), c("0.05", "1.25"))
})

test_that("a true 0 and floating-point noise stay 0.00", {
  expect_identical(surveyframe:::sframe_apa_number(c(0, 1.5)), c("0.00", "1.50"))
  expect_identical(surveyframe:::sframe_apa_number(c(-1e-17, 2)), c("0.00", "2.00"))
  expect_identical(surveyframe:::sframe_apa_number(c(0.0002, 2)), c("0.0002", "2.0000"))
})

test_that("bounded and table cells follow the rule", {
  cells <- sframe_apa_cells(data.frame(estimate = c(0.004, 0.2), r = c(0.003, 0.5)))
  expect_identical(cells$estimate, c("0.004", "0.200"))
  expect_identical(cells$r, c(".003", ".500"))
})
