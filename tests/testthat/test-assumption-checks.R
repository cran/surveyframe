# Every parametric, chi-squared and logistic result carries an assumption
# check from the method chooser's conditions (roughly normal and n >= 30,
# expected counts of 5 or more, 10 events per predictor), stated in its
# advisory. A plan that declares options$if_assumptions_fail before the data
# has that alternative reported when a check fails, with the reason and the
# planned result beside it; without it, the planned test is reported as
# before, with the failure named.

ac_data <- function(skewed = TRUE, n = c(20, 24), seed = 4) {
  set.seed(seed)
  y <- if (skewed) c(stats::rexp(n[1], 1), stats::rexp(n[2], 0.6)) else c(stats::rnorm(n[1], 5), stats::rnorm(n[2], 5.5))
  data.frame(g = rep(c("a", "b"), n), y = y)
}
ac_instr <- sframe_instrument("Checks", components = list(
  sframe_choice_set("gr", c("a", "b"), c("Group A", "Group B")),
  sframe_item("g", "Group", type = "single_choice", choice_set = "gr"),
  sframe_item("y", "Score", type = "numeric")))
ac_run <- function(d, alt = NULL, method = "t_test_ind") {
  b <- list(id = "RQ1", research_question = "Do the groups differ?", method = method,
            roles = list(group = "g", outcome = "y"))
  if (!is.null(alt)) b$options <- list(if_assumptions_fail = alt)
  instr <- ac_instr
  sframe_plan(instr) <- list(b)
  run_analysis_plan(d, instr)[[1]]
}

test_that("a failed check is named, and the planned test is still reported without an alternative", {
  r <- ac_run(ac_data())
  expect_identical(r$test, "t_test_ind")
  expect_true(r$assumptions$violated)
  expect_match(r$advisory, "Group A is not normal", fixed = TRUE)
  expect_match(r$advisory, "fewer than 30", fixed = TRUE)
  expect_match(r$advisory, "W = .", fixed = TRUE)
})

test_that("a declared alternative is reported when a check fails, with the planned result beside it", {
  d <- ac_data()
  r <- ac_run(d, "mann_whitney")
  expect_identical(r$test, "mann_whitney")
  expect_identical(r$planned$test, "t_test_ind")
  expect_identical(r$assumption_switch$reported, "mann_whitney")
  ref <- stats::wilcox.test(d$y[d$g == "a"], d$y[d$g == "b"], conf.int = TRUE)
  expect_equal(r$p, ref$p.value, tolerance = 1e-12)
  expect_match(r$advisory, "is reported because", fixed = TRUE)
  expect_match(r$advisory, "The planned", fixed = TRUE)
})

test_that("met checks keep the planned test and say the alternative was not needed", {
  r <- ac_run(ac_data(skewed = FALSE, n = c(40, 45)), "mann_whitney")
  expect_identical(r$test, "t_test_ind")
  expect_false(r$assumptions$violated)
  expect_match(r$advisory, "normality and n \u2265 30 are met", fixed = TRUE)
  expect_match(r$advisory, "was not needed", fixed = TRUE)
})

test_that("only the method's own alternative can be declared", {
  instr <- ac_instr
  sframe_plan(instr) <- list(list(id = "RQ1", research_question = "Q?", method = "t_test_ind",
                                  roles = list(group = "g", outcome = "y"),
                                  options = list(if_assumptions_fail = "kruskal_wallis")))
  v <- validate_sframe(instr, strict = FALSE)
  expect_true(any(grepl("it can only be \"mann_whitney\"", unlist(v$problems), fixed = TRUE)))
})

test_that("a chi-squared test with small expected counts is flagged", {
  demo <- sframe_demo("categorical")
  r <- Filter(function(x) identical(x$test, "crosstab"), run_analysis_plan(demo$responses, demo$instrument))[[1]]
  expect_true(r$assumptions$violated)
  expect_match(r$advisory, "small expected counts", fixed = TRUE)
})
