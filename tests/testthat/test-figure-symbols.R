# Statistical symbols in the analysis plan's charts.

# A chart's subtitle. ggplot2 3.5.2 added get_labs(), and older copies keep
# the labels on the plot.
fs_subtitle <- function(p) {
  labs <- tryCatch(ggplot2::get_labs(p), error = function(e) p$labels)
  labs$subtitle
}

test_that("chart subtitles write r_s and d_z as plain text", {
  # The result keeps r_s and d_z as markup for the engines to set with a
  # subscript. A chart draws its subtitle as plain text, which printed the
  # underscore, as in r_s(58).
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  d <- sframe_demo("correlation_regression")
  res <- run_analysis_plan(d$responses, d$instrument, plots = TRUE)
  subs <- unlist(lapply(res, function(r) if (inherits(r$plot, "ggplot")) fs_subtitle(r$plot)))
  expect_gt(length(subs), 0)
  expect_false(any(grepl("r_s|d_z", subs)))
  sp <- Filter(function(r) identical(r$test, "correlation_spearman"), res)
  expect_length(sp, 1)
  expect_match(fs_subtitle(sp[[1]]$plot), "^rs\\(58\\) = ")
})

test_that("sframe_apa_plain() returns NULL for a result with no APA line", {
  expect_null(surveyframe:::sframe_apa_plain(NULL))
})
