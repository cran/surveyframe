# Results that must not move when the data are
# reordered, the groups swapped, the codes relabelled or a variable
# rescaled, and results that must move in a known way.

iv_data <- function() sv_fixture("classical")

iv_same <- function(a, b, fields, info = NULL) {
  for (f in fields) expect_equal(a[[f]], b[[f]], tolerance = 1e-8, info = paste(info, f))
}

test_that("shuffling the rows changes no statistic", {
  f <- iv_data()
  set.seed(20261204)
  g <- f[sample(nrow(f)), ]
  iv_same(sframe_run_t_test(f, c("group2", "x")), sframe_run_t_test(g, c("group2", "x")),
          c("t", "df", "p", "d"), "t test")
  iv_same(sframe_run_mann_whitney(f, c("group2", "x")), sframe_run_mann_whitney(g, c("group2", "x")),
          c("U", "p", "r"), "Mann-Whitney")
  iv_same(sframe_run_anova_one(f, c("group3", "x")), sframe_run_anova_one(g, c("group3", "x")),
          c("F_stat", "df1", "df2", "p", "eta2"), "ANOVA")
  iv_same(sframe_run_kruskal(f, c("group3", "x")), sframe_run_kruskal(g, c("group3", "x")),
          c("H", "df", "p", "eta2"), "Kruskal-Wallis")
  iv_same(sframe_run_crosstab(f, c("cat_a", "cat_b")), sframe_run_crosstab(g, c("cat_a", "cat_b")),
          c("chi_sq", "df", "p", "cramer_v"), "crosstab")
  iv_same(sframe_run_correlation(f, c("x", "y")), sframe_run_correlation(g, c("x", "y")),
          c("r", "p", "ci", "rho", "rho_p"), "correlation")
  iv_same(sframe_run_regression(f, c("outcome", "pred1", "pred2")),
          sframe_run_regression(g, c("outcome", "pred1", "pred2")),
          c("r2", "adj_r2", "F", "p", "coefficients"), "regression")
  iv_same(sframe_run_t_test_pair(f, c("before", "after")), sframe_run_t_test_pair(g, c("before", "after")),
          c("t", "df", "p", "d_z"), "paired t")
})

test_that("swapping the 2 groups flips the sign of t and d and keeps p", {
  f <- iv_data()
  g <- f
  g$group2 <- ifelse(f$group2 == "A", "B", "A")
  a <- sframe_run_t_test(f, c("group2", "x"))
  b <- sframe_run_t_test(g, c("group2", "x"))
  expect_equal(b$t, -a$t, tolerance = 1e-8)
  expect_equal(b$d, -a$d, tolerance = 1e-8)
  expect_equal(b$p, a$p, tolerance = 1e-8)
  expect_equal(c(b$mean1, b$mean2), c(a$mean2, a$mean1), tolerance = 1e-8)
  ma <- sframe_run_mann_whitney(f, c("group2", "x"))
  mb <- sframe_run_mann_whitney(g, c("group2", "x"))
  expect_equal(mb$p, ma$p, tolerance = 1e-8)
  expect_equal(abs(mb$r), abs(ma$r), tolerance = 1e-8)
  # U for one group plus U for the other is n1 * n2.
  expect_equal(ma$U + mb$U, ma$n1 * ma$n2, tolerance = 1e-8)
  # Swapping the order of a paired test flips t and d_z.
  p1 <- sframe_run_t_test_pair(f, c("before", "after"))
  p2 <- sframe_run_t_test_pair(f, c("after", "before"))
  expect_equal(p2$t, -p1$t, tolerance = 1e-8)
  expect_equal(p2$d_z, -p1$d_z, tolerance = 1e-8)
  expect_equal(p2$p, p1$p, tolerance = 1e-8)
})

test_that("relabelling the group codes changes no statistic", {
  f <- iv_data()
  g <- f
  g$group3 <- unname(c(Low = "g1", Mid = "g2", High = "g3")[f$group3])
  g$cat_a <- unname(c(Yes = "1", No = "0")[f$cat_a])
  iv_same(sframe_run_anova_one(f, c("group3", "x")), sframe_run_anova_one(g, c("group3", "x")),
          c("F_stat", "df1", "df2", "p", "eta2"), "ANOVA")
  iv_same(sframe_run_kruskal(f, c("group3", "x")), sframe_run_kruskal(g, c("group3", "x")),
          c("H", "df", "p"), "Kruskal-Wallis")
  iv_same(sframe_run_crosstab(f, c("cat_a", "cat_b")), sframe_run_crosstab(g, c("cat_a", "cat_b")),
          c("chi_sq", "df", "p", "cramer_v"), "crosstab")
  # Transposing the table changes nothing either.
  iv_same(sframe_run_crosstab(f, c("cat_a", "cat_b")), sframe_run_crosstab(f, c("cat_b", "cat_a")),
          c("chi_sq", "df", "p", "cramer_v"), "transposed crosstab")
})

test_that("rescaling a variable keeps every scale-free statistic", {
  f <- iv_data()
  g <- f
  g$x <- 10 * f$x - 3
  g$y <- f$y / 7 + 100
  g$outcome <- 2 * f$outcome + 5
  iv_same(sframe_run_t_test(f, c("group2", "x")), sframe_run_t_test(g, c("group2", "x")),
          c("t", "df", "p", "d"), "t test")
  iv_same(sframe_run_anova_one(f, c("group3", "x")), sframe_run_anova_one(g, c("group3", "x")),
          c("F_stat", "p", "eta2"), "ANOVA")
  iv_same(sframe_run_mann_whitney(f, c("group2", "x")), sframe_run_mann_whitney(g, c("group2", "x")),
          c("U", "p"), "Mann-Whitney")
  iv_same(sframe_run_correlation(f, c("x", "y")), sframe_run_correlation(g, c("x", "y")),
          c("r", "p", "ci", "rho"), "correlation")
  a <- sframe_run_regression(f, c("outcome", "pred1", "pred2"))
  b <- sframe_run_regression(g, c("outcome", "pred1", "pred2"))
  iv_same(a, b, c("r2", "adj_r2", "F", "p"), "regression")
  # A negative scale flips r and keeps p.
  h <- f
  h$y <- -f$y
  ch <- sframe_run_correlation(h, c("x", "y"))
  cf <- sframe_run_correlation(f, c("x", "y"))
  expect_equal(ch$r, -cf$r, tolerance = 1e-8)
  expect_equal(ch$p, cf$p, tolerance = 1e-8)
  expect_equal(unname(sort(-ch$ci)), unname(sort(cf$ci)), tolerance = 1e-8)
})

test_that("a constant added to every answer moves the means and nothing else", {
  f <- iv_data()
  g <- f
  g$x <- f$x + 50
  a <- sframe_run_t_test(f, c("group2", "x"))
  b <- sframe_run_t_test(g, c("group2", "x"))
  expect_equal(c(b$mean1, b$mean2), c(a$mean1, a$mean2) + 50, tolerance = 1e-8)
  expect_equal(c(b$sd1, b$sd2), c(a$sd1, a$sd2), tolerance = 1e-8)
  iv_same(a, b, c("t", "p", "d"), "t test")
})
