# tests/testthat/test-descriptives-display.R
#
# A descriptives plan result carried column
# names such as valid_n, missing_n and sd, where the other plan tables read
# Mean and SD, and its sentence read "computed for 1 variable(s)".

test_that("A descriptives plan table has reader headings", {
  d <- sframe_demo("likert_scale")
  res <- run_analysis_plan(d$responses, d$instrument)
  tb <- Filter(function(r) identical(r$test, "descriptives"), res)[[1]]$table
  expect_true(all(c("Variable", "N", "Valid N", "Missing", "Mean", "SD",
                    "95% CI lower", "95% CI upper") %in% names(tb)))
  expect_false(any(c("valid_n", "missing_n", "sd", "group", "weighted_mean") %in% names(tb)))
})

test_that("sframe_descriptives_results() keeps its own column names", {
  d <- sframe_demo("likert_scale")
  item <- d$instrument$items[[1]]$id
  dr <- sframe_descriptives_results(d$responses, variables = item)
  expect_true(all(c("variable", "valid_n", "sd") %in% names(dr$table)))
})

test_that("Report sentences give the numbers and agree in number", {
  # 1 to 3 variables are reported with their
  # mean, SD and n; more say how many the table covers.
  d <- sframe_demo("likert_scale")
  item <- d$instrument$items[[1]]$id
  one <- sframe_descriptives_results(d$responses, variables = item)
  x <- sframe_num(d$responses[[item]])
  expect_match(one$apa, sprintf("M = %.2f, SD = %.2f, n = %d", mean(x, na.rm = TRUE),
                                stats::sd(x, na.rm = TRUE), sum(!is.na(d$responses[[item]]))),
               fixed = TRUE)
  two <- vapply(d$instrument$items[1:2], function(i) i$id, character(1))
  expect_match(sframe_descriptives_results(d$responses, variables = two)$apa, "; for ", fixed = TRUE)
  four <- vapply(d$instrument$items[1:4], function(i) i$id, character(1))
  expect_match(sframe_descriptives_results(d$responses, variables = four)$apa,
               "computed for 4 variables.", fixed = TRUE)
  expect_no_match(sframe_descriptives_results(d$responses, variables = four)$apa, "(s)", fixed = TRUE)
})

test_that("A single variable is plotted in its own units", {
  skip_if_not_installed("ggplot2")
  d <- suppressWarnings(sframe_demo("first_survey"))
  p <- sframe_plot_descriptives(sframe_descriptives_results(d$responses, variables = "age"),
                                d$responses)
  expect_identical(p$labels$y, "Value")
  expect_gt(max(p$data$value), 17)
})
