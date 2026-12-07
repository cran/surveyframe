# A linear regression's table gives each predictor's B with its SE and 95% CI,
# beta (the slope in standard deviations), t and p, in that order, as APA 7
# sets it. A categorical predictor has no beta, and the table note says why.

beta_instrument <- function(with_group = TRUE) {
  comps <- list(
    sframe_choice_set("grp", c("a", "b", "c"), c("North", "South", "West")),
    sframe_item("x1", "Hours of training", type = "numeric"),
    sframe_item("x2", "Years in post", type = "numeric"),
    sframe_item("y", "Job satisfaction", type = "numeric")
  )
  roles <- list(outcome = "y", predictors = c("x1", "x2"))
  if (with_group) {
    comps <- c(comps, list(sframe_item("region", "Region", type = "single_choice",
                                       choice_set = "grp")))
    roles$predictors <- c("x1", "x2", "region")
  }
  sframe_instrument(
    title = "Regression", version = "1.0.0", components = comps,
    analysis_plan = list(list(id = "RQ1", research_question = "What predicts satisfaction?",
                              family = "regression", method = "regression_linear",
                              roles = roles)))
}

beta_data <- function() {
  set.seed(42)
  n <- 80
  d <- data.frame(x1 = round(stats::rnorm(n, 20, 5), 1),
                  x2 = round(stats::runif(n, 1, 15)),
                  region = sample(c("a", "b", "c"), n, TRUE),
                  stringsAsFactors = FALSE)
  d$y <- round(10 + 0.6 * d$x1 + 0.3 * d$x2 + ifelse(d$region == "b", 2, 0) +
                 stats::rnorm(n, 0, 4), 1)
  d$x1[c(3, 17)] <- NA
  d
}

test_that("B, its 95% CI and beta match lm(), confint() and lm() on scale()", {
  d <- beta_data()
  r <- suppressMessages(run_analysis_plan(d, beta_instrument()))$RQ1
  co <- r$coefficients
  md <- d[stats::complete.cases(d), ]
  md$region <- factor(md$region, levels = c("a", "b", "c"))
  fit <- stats::lm(y ~ x1 + x2 + region, data = md)
  ci <- stats::confint(fit)
  expect_equal(unname(co[[1]]), unname(stats::coef(fit)), tolerance = 1e-6)
  expect_equal(co$ci_low, unname(ci[, 1]), tolerance = 1e-6)
  expect_equal(co$ci_high, unname(ci[, 2]), tolerance = 1e-6)
  z <- md
  for (v in c("y", "x1", "x2")) z[[v]] <- as.numeric(scale(z[[v]]))
  bz <- stats::coef(stats::lm(y ~ x1 + x2 + region, data = z))
  expect_equal(co$beta[rownames(co) %in% c("x1", "x2")], unname(bz[c("x1", "x2")]),
               tolerance = 1e-6)
  # No beta for the intercept or the indicator terms of a categorical predictor.
  expect_true(all(is.na(co$beta[!rownames(co) %in% c("x1", "x2")])))
  expect_match(r$beta_note, "^β is not given for \"Region\": standardising")
})

test_that("the table's columns run as APA 7 sets them", {
  d <- beta_data()
  r <- suppressMessages(run_analysis_plan(d, beta_instrument()))$RQ1
  expect_identical(names(r$table),
                   c("Predictor", "B", "SE", "95% CI LL", "95% CI UL", "β", "t", "p"))
  # Blank beta for the intercept and the region terms.
  expect_true(is.na(r$table[["β"]][1]))
  expect_true(all(!is.na(r$table[["β"]][2:3])))
  spec <- attr(surveyframe:::sframe_apa_cells(r$table), "sframe_table_spec")
  expect_identical(spec$columns$heading_md,
                   c("Predictor", "*B*", "*SE*", "95% CI *LL*", "95% CI *UL*", "β", "*t*", "*p*"))
  expect_identical(spec$columns$group[4:5], c("95% CI", "95% CI"))
  expect_identical(spec$columns$align, c("left", rep("right", 7)))
  expect_match(spec$note, "LL = lower limit; UL = upper limit", fixed = TRUE)
  # Numeric predictors only: no note.
  r2 <- suppressMessages(run_analysis_plan(d, beta_instrument(FALSE)))$RQ1
  expect_null(r2$beta_note)
})

test_that("the report prints the interval under 1 heading and the beta note", {
  # The built-in engine's markup. The slow tier leaves Quarto on.
  old <- options(surveyframe.use_quarto = FALSE)
  on.exit(options(old), add = TRUE)
  d <- beta_data()
  ins <- beta_instrument()
  out <- tempfile(fileext = ".html")
  on.exit(unlink(out), add = TRUE)
  suppressMessages(render_report(ins, d, output_file = out, open = FALSE))
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_match(html, "colspan=\"2\" class=\"num\">95% CI</th>", fixed = TRUE)
  expect_match(html, "<th scope=\"col\" class=\"num\"><em>LL</em></th>", fixed = TRUE)
  expect_match(html, "standardising the indicator codes of a categorical predictor",
               fixed = TRUE)
})

test_that("the reproducing code gives the same beta", {
  d <- beta_data()
  r <- suppressMessages(run_analysis_plan(d, beta_instrument(FALSE)))$RQ1
  code <- surveyframe:::sframe_report_result_code(r)
  expect_true(any(grepl("confint(fit)", code, fixed = TRUE)))
  # The base R part, after the surveyframe call, run on the responses.
  base <- code[seq(which(code == "# Check it without surveyframe"), length(code))]
  env <- new.env()
  env$scored <- d
  env$analysed <- d
  eval(parse(text = base), envir = env)
  b <- stats::coef(stats::lm(stats::as.formula("y ~ x1 + x2"), data = env$z))
  expect_equal(unname(b[c("x1", "x2")]), r$coefficients$beta[2:3], tolerance = 1e-6)
})
