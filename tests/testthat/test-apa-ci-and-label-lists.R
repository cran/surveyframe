# tests/testthat/test-apa-ci-and-label-lists.R
#
# 2 fixes found in the GUI guide's Analyse screenshot. A
# correlation's 95% CI is bounded by 1 like r, so APA 7 drops its leading
# zero (.48 and .71, where the table printed 0.48 and 0.71). A list of labels
# never doubles the punctuation ("visit?; Overall", "plan.; The").

test_that("correlation and partial correlation tables drop the CI's leading zero", {
  cor_res <- list(test = "correlation_pearson", method = "pearson", n = 120, df = 118,
                  r = 0.6, p = 1e-6, ci = c(0.48, 0.71), effect_label = "large")
  cells <- sframe_apa_cells(surveyframe:::sframe_result_table(cor_res))
  flat <- unlist(cells)
  expect_true(any(flat == ".48"))
  expect_true(any(flat == ".71"))
  expect_false(any(flat %in% c("0.48", "0.71")))
  part <- list(test = "partial_correlation", n = 120, r = -0.3, p = 0.01,
               ci = c(-0.45, -0.13), controls = "age")
  flat <- unlist(sframe_apa_cells(surveyframe:::sframe_result_table(part)))
  expect_true(any(flat == "-.45"))
  expect_false(any(flat == "-0.45"))
})

test_that("a regression table keeps the leading zero in B's interval", {
  co <- data.frame(term = "x", estimate = 0.5, std.error = 0.1, ci_low = 0.3, ci_high = 0.7,
                   statistic = 5, p.value = 0.001)
  res <- list(test = "regression_linear", coefficients = co)
  tab <- surveyframe:::sframe_result_table(res)
  skip_if(is.null(tab))
  expect_null(attr(tab, "sframe_format")$bounded)
})

test_that("label lists never double the punctuation", {
  j <- surveyframe:::sframe_join_labels
  expect_identical(j(c("Was this your first visit?", "Overall, how would you rate your visit?")),
                   "Was this your first visit? Overall, how would you rate your visit?")
  expect_identical(j(c("The visit was easy to plan.", "Digital experience", "Intention")),
                   "The visit was easy to plan. Digital experience; Intention")
  expect_identical(j("Only one"), "Only one")
  expect_identical(j(character()), "")
  ins <- sframe_demo("input_types")$instrument
  tab <- surveyframe:::sframe_studio_declared_plan(ins)
  skip_if(is.null(tab))
  expect_false(any(grepl("[.?!];", tab$Variables)))
})
