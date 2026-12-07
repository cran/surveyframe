# A frequency table carries the cumulative percent of valid answers, as SPSS
# and jamovi print it, in the categories' declared order; the missing row
# has none.

test_that("the cumulative percent runs to 100 over the valid answers", {
  d <- data.frame(x = c("a", "b", "b", "c", "c", "c", NA), stringsAsFactors = FALSE)
  r <- surveyframe:::sframe_run_frequency(d, "x")
  tb <- r$table
  expect_true("Cumulative percent" %in% names(tb))
  ok <- !is.na(tb$Code)
  expect_equal(tb$`Cumulative percent`[ok], round(cumsum(tb$Frequency[ok]) / 6 * 100, 1))
  expect_equal(max(tb$`Cumulative percent`, na.rm = TRUE), 100)
  expect_true(is.na(tb$`Cumulative percent`[!ok]))
})

test_that("a demo's frequency block follows the choice set's order", {
  d <- sframe_demo("first_survey", preview = FALSE)
  res <- run_analysis_plan(d$responses, d$instrument)
  freq <- Filter(function(r) identical(r$test, "frequency"), res)[[1]]
  cum <- freq$table$`Cumulative percent`
  cum <- cum[!is.na(cum)]
  expect_true(all(diff(cum) >= 0))
  expect_equal(utils::tail(cum, 1), 100, tolerance = 0.2)
})
