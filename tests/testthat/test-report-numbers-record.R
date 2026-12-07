# tests/testthat/test-report-numbers-record.R
# The results record covers every number a report prints. It held the plan's
# results alone, so a changed response that moved only the missing-data or
# descriptives tables still read as "numbers match".

test_that("the record changes when only a non-plan number changes", {
  d <- sframe_demo("first_survey")
  # The plan's data quality question reads every answer, so it is left out
  # here to keep a question that no plan block reads.
  d$instrument$analysis_plan <- Filter(function(b) !identical(b$method, "quality"),
                                       d$instrument$analysis_plan)
  rec <- function(data) surveyframe:::sframe_results_record_json(
    run_analysis_plan(data, d$instrument), d$instrument, 1L, data = data)
  a <- rec(d$responses)
  changed <- d$responses
  # The open question is in no plan block, so the plan results stay the same.
  changed$suggestion[which(!is.na(changed$suggestion))[1]] <- NA
  b <- rec(changed)
  expect_false(identical(a, b))
  expect_match(a, "\"report_numbers\"", fixed = TRUE)
  plan_only <- function(data) surveyframe:::sframe_results_record_json(
    run_analysis_plan(data, d$instrument), d$instrument, 1L)
  expect_identical(plan_only(d$responses), plan_only(changed))
})

test_that("the numbers cover quality, missing data, descriptives and reliability", {
  d <- sframe_demo("likert_scale")
  n <- surveyframe:::sframe_report_numbers(d$responses, d$instrument)
  expect_named(n, c("quality", "missing", "descriptives", "reliability"))
  expect_true(length(n$reliability) >= 1)
  expect_true(is.numeric(n$reliability[[1]]$alpha))
})
