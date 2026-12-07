# tests/testthat/test-plot-quality-empty.R
# Found while retaking the site's sem_pls screenshots. plot() of a quality
# report stopped with "argument is of length zero" for an instrument with no
# scales (first_survey), and SurveyStudio left an empty 260 pixel chart above
# the Quality tables whenever there was nothing to draw.

test_that("a quality report with no scale to chart gives no chart, not an error", {
  skip_if_not_installed("ggplot2")
  d <- sframe_demo("first_survey", preview = FALSE)
  qr <- sframe_quality_results(d$responses, d$instrument)
  expect_length(qr$straightline, 0)
  expect_null(graphics::plot(qr))
  # scales too short to check have no rate to draw either
  d <- sframe_demo("sem_pls", preview = FALSE)
  expect_null(graphics::plot(sframe_quality_results(d$responses, d$instrument)))
})
