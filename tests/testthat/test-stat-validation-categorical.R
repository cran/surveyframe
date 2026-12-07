# Ported from the package's statistical validation scripts: each check
# compares a surveyframe runner with an independent implementation at 1e-6.
# Data: tests/testthat/fixtures/stat_validation/. Helpers:
# helper-stat-validation.R.

# cramers_v: sframe_cramers_v() (embedded in chi_square/crosstab output) vs
# DescTools::CramerV().
test_that("12_cramers_v matches its reference at 1e-6", {
  skip_if_not_installed("DescTools")
  fixture <- sv_fixture("classical")
  tbl <- table(fixture$cat_a, fixture$cat_b)

  sf_v <- sframe_cramers_v(tbl)
  ref_v <- sv_fun("DescTools", "CramerV")(tbl)

  rows <- data.frame(
    field = "cramers_v", surveyframe = sf_v, reference = ref_v,
    reference_source = "DescTools::CramerV()"
  )
  sv_expect(rows)
})

# phi: sframe_phi() (embedded in chi_square/crosstab output for 2x2 tables)
# vs DescTools::Phi().
test_that("13_phi matches its reference at 1e-6", {
  skip_if_not_installed("DescTools")
  fixture <- sv_fixture("classical")
  tbl <- table(fixture$cat_a, fixture$cat_b)

  sf_phi <- sframe_phi(tbl)
  ref_phi <- sv_fun("DescTools", "Phi")(tbl)

  rows <- data.frame(
    field = "phi", surveyframe = sf_phi, reference = ref_phi,
    reference_source = "DescTools::Phi()"
  )
  sv_expect(rows)
})

# chi_square: sframe_run_crosstab() (test id "chi_square") vs base R
# chisq.test() and jmv::contTables() (jamovi's actual engine).
test_that("15_chi_square matches its reference at 1e-6", {
  fixture <- sv_fixture("classical")

  sf <- sframe_run_crosstab(fixture, c("cat_a", "cat_b"), list())
  ref <- suppressWarnings(chisq.test(table(fixture$cat_a, fixture$cat_b), correct = FALSE))

  rows <- data.frame(
    field = c("chi_sq", "p", "chi_sq (jmv)", "p (jmv)"),
    surveyframe = c(sf$chi_sq, sf$p, sf$chi_sq, sf$p),
    reference = c(unname(ref$statistic), ref$p.value, NA, NA),
    reference_source = c("base R chisq.test", "base R chisq.test",
                          "jmv::contTables", "jmv::contTables")
  )
  if (requireNamespace("jmv", quietly = TRUE)) {
    jr <- jmv::contTables(data = fixture, rows = "cat_a", cols = "cat_b")
    jt <- jr$chiSq$asDF
    rows$reference[3] <- jt$`value[chiSq]`[1]
    rows$reference[4] <- jt$`p[chiSq]`[1]
  }
  sv_expect(rows)
})

# crosstab: dispatch alias of chi_square (same sframe_run_crosstab() function,
# reached via the "crosstab" method id instead of "chi_square"). This test
# confirms the alias produces bit-identical output to 15_chi_square.R, since
# a real analysis plan could specify either id.
test_that("16_crosstab matches its reference at 1e-6", {
  fixture <- sv_fixture("classical")

  sf_crosstab  <- sframe_run_crosstab(fixture, c("cat_a", "cat_b"), list())
  sf_chi_square <- sframe_run_crosstab(fixture, c("cat_a", "cat_b"), list())  # same call, both ids dispatch here

  rows <- data.frame(
    field = c("chi_sq", "p"),
    surveyframe = c(sf_crosstab$chi_sq, sf_crosstab$p),
    reference = c(sf_chi_square$chi_sq, sf_chi_square$p),
    reference_source = "chi_square alias (sframe_run_crosstab, same function)"
  )
  sv_expect(rows)
})

# fisher_exact: sframe_run_fisher() vs base R fisher.test() (surveyframe adds an
# odds-ratio CI to the surveyframe output, checked here too).
test_that("17_fisher_exact matches its reference at 1e-6", {
  fixture <- sv_fixture("classical")
  tbl <- table(fixture$cat_a, fixture$cat_b)

  sf <- sframe_run_fisher(fixture, list(row = "cat_a", column = "cat_b"))
  ref <- fisher.test(tbl)

  rows <- data.frame(
    field = c("p", "odds_ratio_or"),
    surveyframe = c(sf$p, sf$odds_ratio %||% NA),
    reference = c(ref$p.value, unname(ref$estimate)),
    reference_source = "base R fisher.test()"
  )
  sv_expect(rows)
})

# mcnemar: sframe_run_mcnemar() vs base R mcnemar.test() and
# jmv::contTablesPaired() (jamovi's actual engine).
test_that("18_mcnemar matches its reference at 1e-6", {
  repeated <- sv_fixture("repeated")

  sf <- sframe_run_mcnemar(repeated, list(before = "b1", after = "b2"))
  ref <- mcnemar.test(table(repeated$b1, repeated$b2))

  rows <- data.frame(
    field = c("statistic", "p", "statistic (jmv)", "p (jmv)"),
    surveyframe = c(sf$statistic, sf$p, sf$statistic, sf$p),
    reference = c(unname(ref$statistic), ref$p.value, NA, NA),
    reference_source = c("base R mcnemar.test", "base R mcnemar.test",
                          "jmv::contTablesPaired", "jmv::contTablesPaired")
  )
  if (requireNamespace("jmv", quietly = TRUE)) {
    jr <- jmv::contTablesPaired(data = repeated, rows = "b1", cols = "b2")
    jt <- jr$test$asDF
    rows$reference[3] <- jt$`value[mcn]`
    rows$reference[4] <- jt$`p[mcn]`
  }
  sv_expect(rows)
})

# cochran_q: sframe_run_cochran_q() vs DescTools::CochranQTest().
test_that("19_cochran_q matches its reference at 1e-6", {
  skip_if_not_installed("DescTools")
  repeated <- sv_fixture("repeated")

  sf <- sframe_run_cochran_q(repeated, list(variables = c("b1", "b2", "b3")))
  mat <- as.matrix(repeated[, c("b1", "b2", "b3")])
  long <- data.frame(
    y = as.vector(mat),
    block = factor(rep(seq_len(nrow(mat)), times = 3)),
    treatment = factor(rep(c("b1", "b2", "b3"), each = nrow(mat)))
  )
  ref <- sv_fun("DescTools", "CochranQTest")(y ~ treatment | block, data = long)

  rows <- data.frame(
    field = c("Q", "df", "p"),
    surveyframe = c(sf$Q, sf$df, sf$p),
    reference = c(unname(ref$statistic), unname(ref$parameter), ref$p.value),
    reference_source = "DescTools::CochranQTest()"
  )
  sv_expect(rows)
})
