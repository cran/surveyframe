# McNemar's test follows the chi-squared convention: no continuity
# correction, and an exact test where the sample is small. It used Edwards'
# correction while the chi-squared test of association used none. A 2 x 2
# table with fewer than 25 discordant pairs takes the exact binomial test on
# them, as SPSS does. options[["correct"]] = TRUE declares the correction.

mcn_data <- function(a, b, c, d) {
  data.frame(pre = rep(c("yes", "yes", "no", "no"), c(a, b, c, d)),
             post = rep(c("yes", "no", "yes", "no"), c(a, b, c, d)))
}
mcn_roles <- list(before = "pre", after = "post")

test_that("25 or more discordant pairs give the uncorrected chi-square, as jamovi's McNemar", {
  d <- mcn_data(40, 14, 30, 50)
  r <- sframe_run_mcnemar(d, mcn_roles)
  tab <- table(factor(d$pre, c("yes", "no")), factor(d$post, c("yes", "no")))
  expect_equal(r$p, stats::mcnemar.test(tab, correct = FALSE)$p.value, tolerance = 1e-12)
  expect_identical(r$p_method, "chi-square")
  skip_if_not_installed("jmv")
  jm <- jmv::contTablesPaired(d, rows = "pre", cols = "post", chiSq = TRUE)$test$asDF
  expect_equal(r$p, jm[["p[mcn]"]], tolerance = 1e-10)
})

test_that("fewer than 25 discordant pairs give the exact binomial p", {
  r <- sframe_run_mcnemar(mcn_data(20, 3, 12, 25), mcn_roles)
  expect_equal(r$p, stats::binom.test(3, 15)$p.value, tolerance = 1e-12)
  expect_identical(r$p_method, "exact binomial")
  expect_match(r$apa, "(exact)", fixed = TRUE)
  expect_match(r$p_note, "15 discordant pairs", fixed = TRUE)
})

test_that("a plan can declare Edwards' continuity correction", {
  d <- mcn_data(40, 14, 30, 50)
  r <- sframe_run_mcnemar(d, mcn_roles, list(correct = TRUE))
  tab <- table(factor(d$pre, c("yes", "no")), factor(d$post, c("yes", "no")))
  expect_equal(r$p, stats::mcnemar.test(tab, correct = TRUE)$p.value, tolerance = 1e-12)
  expect_match(r$p_note, "as the plan declares", fixed = TRUE)
})

test_that("the exported R code computes the p it reports", {
  small <- sframe_run_mcnemar(mcn_data(20, 3, 12, 25), mcn_roles)
  expect_match(paste(sframe_syntax_result(small), collapse = "\n"), "binom.test(", fixed = TRUE)
  large <- sframe_run_mcnemar(mcn_data(40, 14, 30, 50), mcn_roles)
  expect_match(paste(sframe_syntax_result(large), collapse = "\n"), "mcnemar.test(tab, correct = FALSE)", fixed = TRUE)
})
