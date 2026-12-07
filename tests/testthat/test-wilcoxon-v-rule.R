# tests/testthat/test-wilcoxon-v-rule.R
#
# The paired Wilcoxon test's V and p both come from wilcox.test(), so they
# follow one rule for zero differences in every R version. GitHub CI on
# R-devel (4.7.0), which ranks zero differences by Pratt's rule, showed
# surveyframe's own V (zeros dropped) beside R's p (zeros kept).

v_and_p <- function(before, after) {
  res <- surveyframe:::sframe_run_wilcoxon_pair(data.frame(before = before, after = after),
                                                c("before", "after"))
  ref <- suppressWarnings(wilcox.test(before, after, paired = TRUE, conf.int = TRUE))
  expect_equal(res$V, unname(ref$statistic))
  expect_equal(res$p, ref$p.value)
  expect_match(res$apa, sprintf("V = %.0f,", unname(ref$statistic)), fixed = TRUE)
  res
}

test_that("V and p share wilcox.test()'s rule with tied pairs, small sample", {
  res <- v_and_p(c(3, 4, 2, 5, 4, 3, 5, 2, 4, 3, 3, 4),
                 c(4, 5, 4, 4, 5, 5, 4, 4, 5, 5, 3, 4))
  expect_equal(res$n_nonzero, 10L)
})

test_that("V and p share wilcox.test()'s rule with tied pairs, 60 pairs", {
  set.seed(11)
  before <- sample(1:5, 60, replace = TRUE)
  after <- pmin(5, before + sample(c(0, 0, 1, 1, 2, -1), 60, replace = TRUE))
  v_and_p(before, after)
})
