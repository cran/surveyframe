# tests/testthat/test-paired-direction.R
# The paired t test names the higher measure from the sign of the mean
# difference (first minus second), as the Wilcoxon signed-rank runner does,
# and only when the difference is significant. Every two-group and paired
# line gives the two groups' means (medians for the rank tests).

test_that("paired t names the higher measure in the APA line and prompt", {
  d <- data.frame(pre = c(1, 2, 3, 4, 5, 6), post = c(2, 4, 4, 6, 8, 7))
  r <- sframe_run_t_test_pair(d, c("pre", "post"))
  expect_match(r$apa, ", higher in post \\(M = 5\\.17, SD = 2\\.23\\) than pre \\(M = 3\\.50, SD = 1\\.87\\)$")
  expect_match(r$prompt, "higher in post")
  r2 <- sframe_run_t_test_pair(d, c("post", "pre"))
  expect_match(r2$apa, ", higher in post \\(M = 5\\.17")
  w <- suppressWarnings(sframe_run_wilcoxon_pair(d, c("pre", "post")))
  expect_lt(w$p, 0.05)
  expect_match(w$apa, ", higher in post \\(Mdn = 5\\.00\\) than pre \\(Mdn = 3\\.50\\)$")
})

test_that("a non-significant two-group result names no direction", {
  g <- data.frame(group = rep(c("a", "b"), each = 10),
                  y = c(3, 5, 4, 6, 5, 4, 3, 6, 5, 4,
                        4, 5, 3, 6, 5, 4, 4, 6, 5, 3))
  tt <- sframe_run_t_test(g, c("group", "y"))
  expect_gte(tt$p, 0.05)
  expect_false(grepl("higher in", tt$apa, fixed = TRUE))
  expect_false(grepl("higher in", tt$prompt, fixed = TRUE))
  expect_match(tt$apa, "; a \\(M = 4\\.50, SD = 1\\.08\\), b \\(M = 4\\.50, SD = 1\\.08\\)$")
  mw <- suppressWarnings(sframe_run_mann_whitney(g, c("group", "y")))
  expect_gte(mw$p, 0.05)
  expect_false(grepl("higher in", mw$apa, fixed = TRUE))
  expect_match(mw$apa, "; a \\(Mdn = 4\\.50\\), b \\(Mdn = 4\\.50\\)$")

  d <- data.frame(pre = c(3, 5, 4, 6, 5, 4, 3, 6), post = c(4, 4, 5, 5, 6, 3, 4, 5))
  pt <- sframe_run_t_test_pair(d, c("pre", "post"))
  expect_gte(pt$p, 0.05)
  expect_false(grepl("higher in", pt$apa, fixed = TRUE))
  expect_match(pt$apa, "; pre \\(M = [0-9.]+, SD = [0-9.]+\\), post \\(M = [0-9.]+, SD = [0-9.]+\\)$")
  w <- suppressWarnings(sframe_run_wilcoxon_pair(d, c("pre", "post")))
  expect_gte(w$p, 0.05)
  expect_false(grepl("higher in", w$apa, fixed = TRUE))
  expect_match(w$apa, "; pre \\(Mdn = [0-9.]+\\), post \\(Mdn = [0-9.]+\\)$")
})

test_that("a significant two-group result names the higher group with both values", {
  g <- data.frame(group = rep(c("a", "b"), each = 10),
                  y = c(1, 2, 2, 3, 1, 2, 3, 2, 1, 2,
                        6, 7, 5, 6, 7, 8, 6, 5, 7, 6))
  tt <- sframe_run_t_test(g, c("group", "y"))
  expect_lt(tt$p, 0.05)
  expect_match(tt$apa, ", higher in b \\(M = 6\\.30, SD = 0\\.95\\) than a \\(M = 1\\.90, SD = 0\\.74\\)$")
  expect_match(tt$prompt, "higher in b", fixed = TRUE)
  mw <- suppressWarnings(sframe_run_mann_whitney(g, c("group", "y")))
  expect_match(mw$apa, ", higher in b \\(Mdn = 6\\.00\\) than a \\(Mdn = 2\\.00\\)$")
  expect_match(sframe_apa_html(mw$apa), "<em>Mdn</em> = 6.00", fixed = TRUE)
})

test_that("the direction follows the alpha in force", {
  g <- data.frame(group = rep(c("a", "b"), each = 10),
                  y = c(3, 4, 4, 5, 3, 4, 5, 4, 3, 4,
                        4, 5, 5, 6, 4, 5, 6, 5, 4, 5))
  tt <- sframe_run_t_test(g, c("group", "y"))
  expect_true(tt$p < 0.05 && tt$p >= 0.001)
  expect_match(tt$apa, "higher in b", fixed = TRUE)
  strict <- sframe_run_t_test(g, c("group", "y"), options = list(alpha = 0.001))
  expect_false(grepl("higher in", strict$apa, fixed = TRUE))
})
