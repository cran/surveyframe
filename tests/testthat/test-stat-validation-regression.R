# Ported from the package's statistical validation scripts: each check
# compares a surveyframe runner with an independent implementation at 1e-6.
# Data: tests/testthat/fixtures/stat_validation/. Helpers:
# helper-stat-validation.R.

# regression_linear: sframe_run_regression() vs base R lm() and jmv::linReg()
# (jamovi's actual engine).
test_that("34_regression_linear matches its reference at 1e-6", {
  fixture <- sv_fixture("classical")

  sf <- sframe_run_regression(fixture, c("pred1", "pred2", "outcome"))
  ref <- lm(outcome ~ pred1 + pred2, data = fixture)
  s <- summary(ref)

  rows <- data.frame(
    field = c("R2", "F", "R2 (jmv)", "F (jmv)"),
    surveyframe = c(sf$r2, sf$F, sf$r2, sf$F),
    reference = c(s$r.squared, unname(s$fstatistic[1]), NA, NA),
    reference_source = c("base R lm", "base R lm", "jmv::linReg", "jmv::linReg")
  )
  if (requireNamespace("jmv", quietly = TRUE)) {
    jr <- jmv::linReg(data = fixture, dep = "outcome", covs = c("pred1", "pred2"),
                      blocks = list(list("pred1", "pred2")), modelTest = TRUE)
    jt <- jr$modelFit$asDF
    rows$reference[3] <- jt$r2
    rows$reference[4] <- jt$f
  }
  sv_expect(rows)
})

# regression_logistic_binary: sframe_run_logistic_binary() vs base R
# glm(family=binomial) and jmv::logRegBin() (jamovi's actual engine).
test_that("35_regression_logistic_binary matches its reference at 1e-6", {
  fixture <- sv_fixture("classical")

  sf <- sframe_run_logistic_binary(fixture, c("pred1", "pred2", "binary_y"))
  ref <- glm(binary_y ~ pred1 + pred2, data = fixture, family = binomial())

  rows <- data.frame(
    field = c("coef_pred1", "coef_pred1 (jmv)"),
    surveyframe = c(sf$coefficients["pred1", "Estimate"], sf$coefficients["pred1", "Estimate"]),
    reference = c(unname(coef(ref)["pred1"]), NA),
    reference_source = c("base R glm(binomial)", "jmv::logRegBin")
  )
  if (requireNamespace("jmv", quietly = TRUE)) {
    fixture$binary_y_f <- factor(fixture$binary_y)
    jr <- jmv::logRegBin(data = fixture, dep = "binary_y_f", covs = c("pred1", "pred2"),
                         blocks = list(list("pred1", "pred2")))
    jt <- jr$models[[1]]$coef$asDF
    rows$reference[2] <- jt$est[jt$term == "pred1"]
  }
  sv_expect(rows)
})

# regression_logistic_ordinal: sframe_run_ordinal_logistic() vs base R
# MASS::polr() called directly (surveyframe wraps this exact function, so
# this checks the wrapper's coefficient extraction) and jmv::logRegOrd()
# (jamovi's actual engine).
test_that("36_regression_logistic_ordinal matches its reference at 1e-6", {
  skip_if_not_installed("MASS")
  fixture <- sv_fixture("classical")

  sf <- sframe_run_ordinal_logistic(fixture, list(dependent = "ordinal_y",
                                                   predictors = c("pred1", "pred2")))
  ref <- MASS::polr(ordinal_y ~ pred1 + pred2, data = fixture, Hess = TRUE)

  rows <- data.frame(
    field = c("coef_pred1", "coef_pred1 (jmv)"),
    surveyframe = c(sf$coefficients["pred1", "Value"], sf$coefficients["pred1", "Value"]),
    reference = c(unname(coef(ref)["pred1"]), NA),
    reference_source = c("base R MASS::polr()", "jmv::logRegOrd")
  )
  if (requireNamespace("jmv", quietly = TRUE)) {
    jr <- jmv::logRegOrd(data = fixture, dep = "ordinal_y", covs = c("pred1", "pred2"),
                         blocks = list(list("pred1", "pred2")))
    jt <- jr$models[[1]]$coef$asDF
    rows$reference[2] <- jt$est[jt$term == "pred1"]
  }
  sv_expect(rows)
})

# regression_logistic_multinomial: sframe_run_multinomial_logistic() vs base R
# nnet::multinom() called directly (surveyframe wraps this exact function).
test_that("37_regression_logistic_multinomial matches its reference at 1e-6", {
  skip_if_not_installed("nnet")
  fixture <- sv_fixture("classical")

  sf <- sframe_run_multinomial_logistic(fixture, list(dependent = "multinom_y",
                                                       predictors = c("pred1", "pred2")))
  ref <- nnet::multinom(multinom_y ~ pred1 + pred2, data = fixture, trace = FALSE)
  ref_co <- coef(ref)

  rows <- data.frame(
    field = c("coef_Green_pred1", "coef_Red_pred1"),
    surveyframe = c(sf$coefficients["Green", "pred1"], sf$coefficients["Red", "pred1"]),
    reference = c(ref_co["Green", "pred1"], ref_co["Red", "pred1"]),
    reference_source = "base R nnet::multinom()"
  )
  sv_expect(rows)
})

# firth_logistic: sframe_run_firth_logistic() vs logistf::logistf()
# called directly, on a deliberately separated dataset -- exactly the failure
# mode Firth's bias-reduced estimator exists to fix (ordinary glm() would not
# converge / would give infinite estimates here).
test_that("38_firth_logistic matches its reference at 1e-6", {
  skip_if_not_installed("logistf")
  set.seed(1)
  n <- 20
  x <- c(rnorm(10, -2, 1), rnorm(10, 2, 1))
  y <- c(rep(0, 10), rep(1, 10))
  sep_df <- data.frame(x = x, y = y)

  sf <- sframe_run_firth_logistic(sep_df, list(dependent = "y", predictors = "x"))
  ref <- logistf::logistf(y ~ x, data = sep_df)

  rows <- data.frame(
    field = c("coef_x", "ci_low_x", "ci_high_x", "p_x"),
    surveyframe = c(sf$coefficients["x", "Estimate"], sf$coefficients["x", "ci_low"],
                    sf$coefficients["x", "ci_high"], sf$coefficients["x", "p"]),
    reference = c(unname(ref$coefficients["x"]), unname(ref$ci.lower["x"]),
                  unname(ref$ci.upper["x"]), unname(ref$prob["x"])),
    reference_source = "logistf::logistf()"
  )
  sv_expect(rows)
})

# moderation: sframe_run_moderation() vs base R lm(outcome ~ pred1 * pred2)
# called directly (surveyframe wraps this exact model).
test_that("39_moderation matches its reference at 1e-6", {
  fixture <- sv_fixture("classical")

  sf <- sframe_run_moderation(fixture, list(predictor = "pred1", moderator = "pred2",
                                             outcome = "outcome"))
  ref <- lm(outcome ~ pred1 * pred2, data = fixture)
  ref_int <- unname(coef(ref)["pred1:pred2"])
  sf_int <- sf$coefficients["pred1:pred2", "Estimate"]

  rows <- data.frame(
    field = "interaction_coef",
    surveyframe = sf_int, reference = ref_int,
    reference_source = "base R lm(outcome ~ pred1 * pred2)"
  )
  sv_expect(rows)
})

# mediation: sframe_run_mediation() vs the a-path/b-path/direct/total effects
# recomputed independently with three separate base R lm() calls (the
# product-of-coefficients method, the standard approach the literature and
# surveyframe both use -- this checks the wrapper's extraction, not a
# different method).
test_that("40_mediation matches its reference at 1e-6", {
  fixture <- sv_fixture("classical")

  sf <- sframe_run_mediation(fixture, list(predictor = "pred1", mediator = "pred2",
                                            outcome = "outcome"))
  a_fit <- lm(pred2 ~ pred1, data = fixture)
  b_fit <- lm(outcome ~ pred1 + pred2, data = fixture)
  total_fit <- lm(outcome ~ pred1, data = fixture)
  a <- unname(coef(a_fit)["pred1"])
  b <- unname(coef(b_fit)["pred2"])
  c_prime <- unname(coef(b_fit)["pred1"])
  total <- unname(coef(total_fit)["pred1"])

  rows <- data.frame(
    field = c("a_path", "b_path", "direct", "indirect", "total"),
    surveyframe = c(sf$a_path, sf$b_path, sf$direct, sf$indirect, sf$total),
    reference = c(a, b, c_prime, a * b, total),
    reference_source = "base R lm() product-of-coefficients"
  )
  sv_expect(rows)
})
