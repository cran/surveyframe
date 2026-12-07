# tests/testthat/test-report-comparisons-only.R
# Found by the demo audit on mcdm_choice, whose instrument holds pairwise
# comparisons and a criteria weight alone, each stored in expansion columns
# (crit_pairs__cost__vs__capacity). The report said "Missing-data
# diagnostics could not be computed", gave a generic line for descriptives,
# and printed "Response distributions" over an empty section.

test_that("missing data reads the expansion columns of an item with no column of its own", {
  d <- sframe_demo("mcdm_choice", preview = FALSE)
  mr <- sframe_missing_data_results(d$responses, d$instrument)
  pairs <- grep("^crit_pairs__", names(d$responses), value = TRUE)
  expect_gt(length(pairs), 0)
  expect_true(all(pairs %in% mr$item_missing$variable))
  expect_false("crit_pairs" %in% mr$item_missing$variable)
  expect_identical(nrow(mr$respondent_missing), nrow(d$responses))
  expect_identical(sum(mr$patterns$n), nrow(d$responses))
})

test_that("missing data with no item columns at all returns an empty report", {
  d <- sframe_demo("first_survey", preview = FALSE)
  mr <- sframe_missing_data_results(d$responses["respondent_id"], d$instrument)
  expect_identical(nrow(mr$item_missing), 0L)
  expect_identical(sum(mr$patterns$n), nrow(d$responses))
})

test_that("an instrument of comparisons alone gets no empty sections", {
  d <- sframe_demo("mcdm_choice", preview = FALSE)
  report <- sframe_report_data(instrument = d$instrument, data = d$responses)
  out <- function(section)
    paste(utils::capture.output(sframe_report_section(report, section)), collapse = "\n")
  dist <- out("distributions")
  expect_false(grepl("Response distributions", dist, fixed = TRUE))
  desc <- out("descriptives")
  expect_match(desc, "analysed under Results", fixed = TRUE)
  miss <- out("missing")
  expect_false(grepl("could not be computed", miss, fixed = TRUE))
  expect_match(miss, "Item-wise missingness", fixed = TRUE)
})

test_that("an instrument with charts keeps its Response distributions heading", {
  d <- sframe_demo("first_survey", preview = FALSE)
  report <- sframe_report_data(instrument = d$instrument, data = d$responses)
  dist <- paste(utils::capture.output(sframe_report_section(report, "distributions")),
                collapse = "\n")
  expect_match(dist, "## Response distributions", fixed = TRUE)
})

test_that("a matrix's rows get descriptive statistics like any rated item", {
  d <- sframe_demo("matrix_likert", preview = FALSE)
  dr <- surveyframe:::sframe_report_descriptives(d$instrument, d$responses)
  rows <- grep("^session__", names(d$responses), value = TRUE)
  expect_gt(length(rows), 0)
  centre <- as.data.frame(dr$centre)
  expect_identical(nrow(centre), length(rows))
  # Each mean as base R gives it, to 2 decimals as the table prints it
  expect_identical(as.character(centre[[grep("^M$|mean", names(centre), ignore.case = TRUE)[1]]]),
                   sprintf("%.2f", unname(colMeans(d$responses[rows], na.rm = TRUE))))
})

test_that("an instrument with no item in a single column says where its answers are", {
  d <- sframe_demo("multi_response", preview = FALSE)
  expect_error(surveyframe:::sframe_report_descriptives(d$instrument, d$responses),
               "charted under Response distributions", fixed = TRUE)
  d <- sframe_demo("mcdm_choice", preview = FALSE)
  expect_error(surveyframe:::sframe_report_descriptives(d$instrument, d$responses),
               "analysed under Results", fixed = TRUE)
})
