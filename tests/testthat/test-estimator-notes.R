# Each table names the estimator behind its figures, and descriptives and
# frequency results carry their counts.

plan_results <- function(id, exclusions = TRUE) {
  dm <- sframe_demo(id, preview = FALSE)
  list(demo = dm, res = run_analysis_plan(dm$responses, dm$instrument, exclusions = exclusions))
}
first_of <- function(res, test) Filter(function(r) identical(r$test, test), res)[[1]]

test_that("skewness and kurtosis are b1 and b2 - 3", {
  x <- c(1, 2, 2, 3, 3, 3, 4, 5, 9, 12)
  m <- mean(x); s <- stats::sd(x)
  expect_equal(sframe_skewness(x), mean((x - m)^3) / s^3, tolerance = 1e-12)
  expect_equal(sframe_kurtosis(x), mean((x - m)^4) / s^4 - 3, tolerance = 1e-12)
  skip_if_not_installed("e1071")
  expect_equal(sframe_skewness(x), e1071::skewness(x, type = 3), tolerance = 1e-12)
  expect_equal(sframe_kurtosis(x), e1071::kurtosis(x, type = 3), tolerance = 1e-12)
})

test_that("the descriptives table note names the shape estimators", {
  x <- plan_results("first_survey")
  d <- first_of(x$res, "descriptives")
  expect_match(d$table_note, "Skewness is b1", fixed = TRUE)
  expect_match(d$table_note, "type 3 in e1071", fixed = TRUE)
  expect_match(d$table_note, "G1 and G2", fixed = TRUE)
  rd <- sframe_report_descriptives(x$demo$instrument, x$demo$responses)
  expect_identical(rd$note_shape, sframe_shape_note)
})

test_that("descriptives and frequency carry n_total, n_used and n_excluded", {
  # Every respondent kept, so n_total is the number of rows read.
  x <- plan_results("first_survey", exclusions = FALSE)
  data <- x$demo$responses
  for (test in c("descriptives", "frequency")) {
    r <- first_of(x$res, test)
    expect_true(all(c("n_total", "n_used", "n_excluded") %in% names(r)), info = test)
    expect_identical(r$n_total, nrow(data), info = test)
    expect_identical(unname(r$n_used + r$n_excluded), rep(r$n_total, length(r$n_used)), info = test)
    expect_true(length(names(r$n_used)) > 0 && all(names(r$n_used) %in% names(data)), info = test)
  }
  d <- first_of(x$res, "descriptives")
  v <- names(d$n_used)[1]
  valid <- d$table[["Valid N"]][1]
  expect_identical(unname(d$n_used[[v]]), as.integer(valid))
  f <- first_of(x$res, "frequency")
  answered <- sum(f$table$Frequency[!is.na(f$table$Code)])
  expect_identical(unname(f$n_used[[1]]), as.integer(answered))
})

test_that("t-test, ANOVA and ANCOVA notes name d, d_z and the sums of squares", {
  expect_match(sframe_estimator_note(list(test = "t_test_ind")), "Welch's t", fixed = TRUE)
  expect_match(sframe_estimator_note(list(test = "t_test_ind", var_equal = TRUE)), "pooled variances", fixed = TRUE)
  expect_match(sframe_estimator_note(list(test = "t_test_ind")), "pooled standard deviation", fixed = TRUE)
  expect_match(sframe_estimator_note(list(test = "t_test_pair")), "d_z is the mean of the paired differences", fixed = TRUE)
  expect_match(sframe_estimator_note(list(test = "anova_two")), "Type III", fixed = TRUE)
  expect_match(sframe_estimator_note(list(test = "ancova")), "after all others", fixed = TRUE)
  expect_identical(sframe_estimator_note(list(test = "frequency")), "")
  x <- plan_results("two_group")
  t1 <- first_of(x$res, "t_test_ind")
  expect_match(t1$table_note, "pooled standard deviation", fixed = TRUE)
  m <- plan_results("multi_group")
  expect_match(first_of(m$res, "anova_two")$table_note, "Type III, with sum-to-zero contrasts", fixed = TRUE)
})

test_that("the Wilcoxon p note follows the R version", {
  x <- c(1, 2, 2, 3, 4, 5, 5, 6); y <- c(3, 4, 4, 5, 6, 7, 7, 8)
  wt <- sframe_wilcox(x, y)
  if (getRversion() >= "4.6.0") {
    expect_identical(wt$p_method, "exact")
    expect_match(wt$p_note, "conditional on the tied ranks", fixed = TRUE)
  } else {
    expect_identical(wt$p_method, "normal approximation with continuity correction")
    expect_match(wt$p_note, "in R before 4.6.0", fixed = TRUE)
  }
  expect_match(sframe_estimator_note(list(test = "mann_whitney", p_method = wt$p_method)),
               if (identical(wt$p_method, "exact")) "exact" else "continuity correction", fixed = TRUE)
  # No ties and fewer than 50: exact on every R, and no note.
  clean <- sframe_wilcox(c(1, 3, 5, 7), c(2, 4, 6, 8, 10))
  expect_identical(clean$p_method, "exact")
  expect_null(clean$p_note)
  # 50 or more: the approximation, and the note says why.
  big <- sframe_wilcox(seq(1, 120, by = 2), seq(2, 121, by = 2))
  expect_identical(big$p_method, "normal approximation with continuity correction")
  expect_match(big$p_note, "50 or more", fixed = TRUE)
})

test_that("a table note never stands in for the table", {
  # $ matches names partly: result$table found table_note when a result had
  # no table yet, and the report printed the note in place of the table.
  r <- list(test = "t_test_ind", groups = c("a", "b"), n1 = 3L, n2 = 4L,
            mean1 = 1, mean2 = 2, sd1 = 1, sd2 = 1, table_note = "A note.")
  tab <- sframe_result_table(r)
  expect_s3_class(tab, "data.frame")
  x <- plan_results("two_group")
  t1 <- first_of(x$res, "t_test_ind")
  expect_s3_class(t1[["table"]], "data.frame")
  expect_true(nzchar(t1$table_note))
})
