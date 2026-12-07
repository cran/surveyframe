# Ported from the package's statistical validation scripts: each check
# compares a surveyframe runner with an independent implementation at 1e-6.
# Data: tests/testthat/fixtures/stat_validation/. Helpers:
# helper-stat-validation.R.

# correlation_pearson: sframe_run_correlation() vs base R cor.test() and
# jmv::corrMatrix() (jamovi's actual engine).
test_that("30_correlation_pearson matches its reference at 1e-6", {
  fixture <- sv_fixture("classical")

  sf <- sframe_run_correlation(fixture, c("x", "y"), "pearson")
  ref <- cor.test(fixture$x, fixture$y, method = "pearson")

  rows <- data.frame(
    field = c("r", "p", "r (jmv)", "p (jmv)"),
    surveyframe = c(sf$r, sf$p, sf$r, sf$p),
    reference = c(unname(ref$estimate), ref$p.value, NA, NA),
    reference_source = c("base R cor.test", "base R cor.test", "jmv::corrMatrix", "jmv::corrMatrix")
  )
  if (requireNamespace("jmv", quietly = TRUE)) {
    jr <- jmv::corrMatrix(data = fixture[, c("x", "y")], vars = c("x", "y"), pearson = TRUE)
    jt <- jr$matrix$asDF
    rows$reference[3] <- as.numeric(jt$`x[r]`[2])
    rows$reference[4] <- as.numeric(jt$`x[rp]`[2])
  }
  sv_expect(rows)
})

# correlation_spearman: sframe_run_correlation() vs base R cor.test(method="spearman").
test_that("31_correlation_spearman matches its reference at 1e-6", {
  fixture <- sv_fixture("classical")

  sf <- sframe_run_correlation(fixture, c("x", "y"), "spearman")
  ref <- suppressWarnings(cor.test(fixture$x, fixture$y, method = "spearman"))

  rows <- data.frame(
    field = c("r_s", "p"),
    surveyframe = c(sf$r, sf$p),
    reference = c(unname(ref$estimate), ref$p.value),
    reference_source = "base R cor.test(spearman)"
  )
  sv_expect(rows)
})

# correlation_kendall: sframe_run_kendall() vs base R cor.test(method="kendall").
test_that("32_correlation_kendall matches its reference at 1e-6", {
  fixture <- sv_fixture("classical")

  sf <- sframe_run_kendall(fixture, list(x = "x", y = "y"))
  ref <- suppressWarnings(cor.test(fixture$x, fixture$y, method = "kendall"))

  rows <- data.frame(
    field = c("tau", "p"),
    surveyframe = c(sf$r, sf$p),
    reference = c(unname(ref$estimate), ref$p.value),
    reference_source = "base R cor.test(kendall)"
  )
  sv_expect(rows)
})

# partial_correlation: sframe_run_partial_correlation() vs base R (residualise
# x and y on the control, correlate residuals) and jmv::corrPart() (jamovi's
# actual engine).
test_that("33_partial_correlation matches its reference at 1e-6", {
  fixture <- sv_fixture("classical")

  sf <- sframe_run_partial_correlation(fixture, list(x = "x", y = "y", controls = "covariate"))
  rx <- residuals(lm(x ~ covariate, data = fixture))
  ry <- residuals(lm(y ~ covariate, data = fixture))
  ref <- cor.test(rx, ry)

  rows <- data.frame(
    field = c("r", "p", "r (jmv)", "p (jmv)"),
    surveyframe = c(sf$r, sf$p, sf$r, sf$p),
    reference = c(unname(ref$estimate), ref$p.value, NA, NA),
    reference_source = c("base R lm() residuals + cor.test", "base R lm() residuals + cor.test",
                          "jmv::corrPart", "jmv::corrPart")
  )
  if (requireNamespace("jmv", quietly = TRUE)) {
    jr <- jmv::corrPart(data = fixture, vars = c("x", "y"), controls = "covariate", type = "part")
    jt <- jr$matrix$asDF
    rows$reference[3] <- as.numeric(jt$`x[r]`[2])
    rows$reference[4] <- as.numeric(jt$`x[rp]`[2])
  }
  sv_expect(rows)
})
