# Mann-Whitney U and the paired Wilcoxon signed-rank test take their p value
# by R's own rule, as jamovi's Mann-Whitney does: exact when each group (or
# the pairs) has fewer than 50 cases, otherwise the normal approximation with
# continuity correction. Both always gave the uncorrected normal
# approximation, even for the small samples the small-sample advisory sends
# to them. Each result says which p it is, and the APA sentence marks an
# exact p. The comparison is with wilcox.test() on the same R, since R 4.6.0
# also gives the exact p with ties.

rank_groups <- function(n1, n2, shift = 0.8, seed = 7) {
  set.seed(seed)
  data.frame(grp = rep(c("a", "b"), c(n1, n2)),
             y = c(stats::rnorm(n1), stats::rnorm(n2) + shift))
}

test_that("a small Mann-Whitney test gives the exact p, and says so", {
  d <- rank_groups(9, 11)
  res <- sframe_run_mann_whitney(d, c("grp", "y"))
  ref <- stats::wilcox.test(d$y[d$grp == "a"], d$y[d$grp == "b"], conf.int = TRUE)
  expect_equal(res$p, ref$p.value, tolerance = 1e-12)
  expect_identical(res$p_method, "exact")
  expect_match(res$apa, "(exact)", fixed = TRUE)
  expect_equal(unname(res$hl_conf_int), as.numeric(ref$conf.int), tolerance = 1e-10)
})

test_that("50 or more in a group gives the corrected normal approximation", {
  d <- rank_groups(60, 55, shift = 0.4)
  res <- sframe_run_mann_whitney(d, c("grp", "y"))
  ref <- stats::wilcox.test(d$y[d$grp == "a"], d$y[d$grp == "b"], conf.int = TRUE)
  expect_equal(res$p, ref$p.value, tolerance = 1e-12)
  expect_identical(res$p_method, "normal approximation with continuity correction")
  expect_false(grepl("(exact)", res$apa, fixed = TRUE))
})

test_that("Mann-Whitney's p agrees with jamovi's", {
  skip_if_not_installed("jmv")
  for (n in list(c(9, 11), c(60, 55))) {
    d <- rank_groups(n[1], n[2])
    res <- sframe_run_mann_whitney(d, c("grp", "y"))
    jm <- jmv::ttestIS(d, vars = "y", group = "grp", students = FALSE, mann = TRUE)$ttest$asDF
    expect_equal(res$p, jm[["p[mann]"]], tolerance = 1e-10)
  }
})

test_that("the paired Wilcoxon test follows the same rule", {
  set.seed(11)
  x <- stats::rnorm(14); y <- x + stats::rnorm(14, 0.8)
  res <- sframe_run_wilcoxon_pair(data.frame(x = x, y = y), c("x", "y"))
  ref <- stats::wilcox.test(x, y, paired = TRUE, conf.int = TRUE)
  expect_equal(res$p, ref$p.value, tolerance = 1e-12)
  expect_identical(res$p_method, "exact")
  expect_match(res$apa, "(exact)", fixed = TRUE)
  x <- stats::rnorm(70); y <- x + stats::rnorm(70, 0.3)
  res <- sframe_run_wilcoxon_pair(data.frame(x = x, y = y), c("x", "y"))
  ref <- stats::wilcox.test(x, y, paired = TRUE, conf.int = TRUE)
  expect_equal(res$p, ref$p.value, tolerance = 1e-12)
  expect_identical(res$p_method, "normal approximation with continuity correction")
})

test_that("when R cannot give an exact p, the result says why", {
  wt <- sframe_wilcox(c(1, 2, 2, 3, 4), c(2, 3, 3, 5, 6))
  ref <- suppressWarnings(stats::wilcox.test(c(1, 2, 2, 3, 4), c(2, 3, 3, 5, 6), conf.int = TRUE))
  expect_equal(wt$p.value, ref$p.value, tolerance = 1e-12)
  if (grepl("exact", ref$method, fixed = TRUE)) {
    # R 4.6.0 and later: the exact conditional p, with ties
    expect_identical(wt$p_method, "exact")
    # The note says the p is exact given the tied ranks.
    expect_match(wt$p_note, "exact, conditional on the tied ranks")
  } else {
    expect_match(wt$p_note, "cannot be computed with ties")
  }
})

test_that("the exported R code runs the test as surveyframe reports it", {
  d <- rank_groups(9, 11)
  res <- sframe_run_mann_whitney(d, c("grp", "y"))
  code <- paste(sframe_syntax_result(res), collapse = "\n")
  expect_match(code, "wilcox.test(g1, g2, conf.int = TRUE)", fixed = TRUE)
  expect_false(grepl("exact = FALSE", code, fixed = TRUE))
})
