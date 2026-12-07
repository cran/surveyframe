# The two-way ANOVA uses Type III sums of squares
# with sum-to-zero contrasts, matching surveyframe's ANCOVA,
# car::Anova(type = 3), SPSS and jamovi. Checked at 1e-6 on 2 shipped
# datasets: multi_group (unbalanced cells, where Type I and Type III differ)
# and the input-types reference dataset.

type3_check <- function(responses, f1, f2, outcome) {
  sf <- sframe_run_anova_two(responses, list(factor1 = f1, factor2 = f2, outcome = outcome))
  df <- responses[, c(f1, f2, outcome)]
  df[[outcome]] <- sframe_num(df[[outcome]])
  df[[f1]] <- sframe_category_factor(df[[f1]], f1)
  df[[f2]] <- sframe_category_factor(df[[f2]], f2)
  df <- droplevels(df[stats::complete.cases(df), , drop = FALSE])
  fit <- stats::lm(stats::as.formula(paste(outcome, "~", f1, "*", f2)), data = df,
                   contrasts = stats::setNames(list("contr.sum", "contr.sum"), c(f1, f2)))
  ref <- car::Anova(fit, type = 3)
  terms <- c(f1, f2, paste0(f1, ":", f2))
  expect_identical(sf$table$effect, c(terms, "Residuals"))
  expect_equal(sf$table$sum_sq, unname(ref[c(terms, "Residuals"), "Sum Sq"]), tolerance = 1e-6)
  expect_equal(sf$table$df, unname(ref[c(terms, "Residuals"), "Df"]), tolerance = 1e-6)
  expect_equal(sf$table$F[1:3], unname(ref[terms, "F value"]), tolerance = 1e-6)
  expect_equal(sf$table$p[1:3], unname(ref[terms, "Pr(>F)"]), tolerance = 1e-6)
  res_ss <- ref["Residuals", "Sum Sq"]
  expect_equal(sf$table$partial_eta_sq[1:3],
               unname(ref[terms, "Sum Sq"] / (ref[terms, "Sum Sq"] + res_ss)), tolerance = 1e-6)
  sf
}

test_that("multi_group RQ3 matches car::Anova(type = 3) at 1e-6", {
  skip_if_not_installed("car")
  d <- sframe_demo("multi_group")
  sf <- type3_check(d$responses, "attendee_role", "format", "sessions_attended")
  expect_identical(sf$ss_type, "Type III")
  # Unbalanced cells: role is tested after format and the interaction, so
  # its F is not the sequential 7.47.
  expect_equal(sf$table$F[1], 8.874, tolerance = 1e-3)
  expect_match(sf$apa, "Sums of squares are Type III, with sum-to-zero contrasts", fixed = TRUE)
})

test_that("the input-types reference dataset matches car::Anova(type = 3) at 1e-6", {
  skip_if_not_installed("car")
  d <- sframe_demo("input_types")
  type3_check(d$responses, "visit_type", "visit_purpose", "overall_rating")
})

test_that("the R syntax export prints the Type III fit", {
  d <- sframe_demo("multi_group")
  res <- run_analysis_plan(d$responses, d$instrument)
  r <- Filter(function(b) identical(b$test, "anova_two"), res)[[1]]
  code <- paste(sframe_syntax_call(r), collapse = "\n")
  expect_match(code, "contr.sum", fixed = TRUE)
  expect_match(code, "drop1(fit, . ~ ., test = \"F\")", fixed = TRUE)
})
