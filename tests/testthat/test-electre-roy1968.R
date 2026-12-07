# ELECTRE I against Roy (1968), the method's own worked example: the grades
# of Figure 2 (p. 65), the weights of the Figure 4 caption (p. 67), the
# concordance of Figure 4, the discordance of Figure 5 (p. 69) under Roy's
# rule, the extent of the scale (20), and the kernels in the text (p. 72).
# Roy prints the index of e_j over
# e_i in row i, so the printed tables are compared transposed.

roy_x <- function() {
  g <- rbind(G1 = c("n", "m", "m", "t", "t", "t"), G2 = c("t", "p", "n", "p", "n", "b"),
             G3 = c("p", "p", "m", "n", "b", "t"), G4 = c("n", "t", "t", "n", "n", "b"),
             G5 = c("t", "n", "p", "n", "b", "b"))
  s13 <- c(m = 0, p = 5, n = 10, b = 15, t = 20)
  s45 <- c(m = 4, p = 7, n = 10, b = 13, t = 16)
  x <- cbind(s13[g[1, ]], s13[g[2, ]], s13[g[3, ]], s45[g[4, ]], s45[g[5, ]])
  dimnames(x) <- list(paste0("e", 1:6), paste0("G", 1:5))
  x
}
roy_w <- c(3, 2, 3, 1, 1) / 10
roy_types <- rep("benefit", 5)
roy_printed <- function(v) {
  m <- t(matrix(v, 6, byrow = TRUE))
  dimnames(m) <- list(paste0("e", 1:6), paste0("e", 1:6))
  m
}

test_that("Roy's Figure 4 concordance is reproduced", {
  f <- sframe_electre_compute(roy_x(), roy_w, roy_types, 0.7, 0.5, "scale", 20)
  pub <- roy_printed(c(NA, .40, .10, .70, .70, .70,  .90, NA, .60, .90, .90, .90,
                       .90, .80, NA, .70, .90, .90,  .40, .40, .30, NA, 1, 1,
                       .40, .10, .30, .40, NA, 1,    .30, .10, .30, .30, .60, NA))
  # 2 printed cells, c(e3, e6) and c(e5, e6), are 0.30 and 0.60 where the
  # grades of Figure 2 give 0.10 and 0.40. Both follow if e6 were graded n,
  # not b, on G2, so they disagree with Roy's own Figure 2.
  inconsistent <- rbind(c("e3", "e6"), c("e5", "e6"))
  keep <- matrix(!diag(6) == 1, 6, dimnames = list(paste0("e", 1:6), paste0("e", 1:6)))
  keep[inconsistent] <- FALSE
  expect_equal(f$concordance[keep], pub[keep], tolerance = 1e-9)
  expect_equal(f$concordance[inconsistent], c(0.10, 0.40), tolerance = 1e-9)
})

test_that("Roy's Figure 5 discordance is reproduced with scale_extent = 20", {
  f <- sframe_electre_compute(roy_x(), roy_w, roy_types, 0.7, 0.5, "scale", 20)
  pub <- roy_printed(c(NA, .75, .50, .75, .50, .50,  .30, NA, .25, .30, .30, .15,
                       .30, .25, NA, .30, .30, .15,  .50, .10, .10, NA, 0, 0,
                       .50, .10, .10, .25, NA, 0,    .75, .10, .10, .50, .25, NA))
  # 7 printed cells disagree with Figure 2. d(e6, e1) is printed 0.50 where
  # the grades give 0.25, the same e6-on-G2 grade as above. 6 cells, e2 and
  # e3 over e4, e5 and e6, are printed 0.10 where the gap is the whole scale
  # (G1, 0 against 20), 1.00: no pair of the printed scale positions gives
  # 0.10 under Roy's rule.
  full <- rbind(c("e2", "e4"), c("e3", "e4"), c("e2", "e5"), c("e3", "e5"),
                c("e2", "e6"), c("e3", "e6"))
  keep <- matrix(!diag(6) == 1, 6, dimnames = list(paste0("e", 1:6), paste0("e", 1:6)))
  keep[rbind(c("e6", "e1"), full)] <- FALSE
  expect_equal(f$discordance[keep], pub[keep], tolerance = 1e-9)
  expect_equal(f$discordance[rbind(c("e6", "e1"))], 0.25, tolerance = 1e-9)
  expect_equal(f$discordance[full], rep(1, 6), tolerance = 1e-9)
})

test_that("Roy's kernels are reproduced: {e6} at (0.70, 0.50), {e1, e6} at (0.90, 0.30)", {
  k1 <- sframe_electre_compute(roy_x(), roy_w, roy_types, 0.70, 0.50, "scale", 20)$kernel
  k2 <- sframe_electre_compute(roy_x(), roy_w, roy_types, 0.90, 0.30, "scale", 20)$kernel
  expect_identical(names(k1)[k1], "e6")
  expect_identical(names(k2)[k2], c("e1", "e6"))
  # 1 extent per criterion gives the same result as the common one.
  k3 <- sframe_electre_compute(roy_x(), roy_w, roy_types, 0.90, 0.30, "scale", rep(20, 5))$kernel
  expect_identical(k3, k2)
})

test_that("the range rule is the default and divides by each observed range", {
  x <- roy_x()
  f <- sframe_electre_compute(x, roy_w, roy_types, 0.90, 0.30)
  expect_identical(f$discordance_scale, "range")
  rng <- apply(x, 2, function(v) diff(range(v)))
  d <- outer(1:6, 1:6, Vectorize(function(a, b) max(0, (x[b, ] - x[a, ]) / rng)))
  diag(d) <- 0
  expect_equal(unname(f$discordance), d, tolerance = 1e-12)
  # The range rule gives a different kernel here, which is why it is named.
  expect_identical(names(f$kernel)[f$kernel], c("e1", "e2", "e3", "e6"))
})

test_that("a bad scale_extent and a scale rule without one are refused", {
  x <- roy_x()
  for (bad in list(0, -1, Inf, NA_real_, c(20, 20), "20"))
    expect_error(sframe_electre_compute(x, roy_w, roy_types, 0.7, 0.3, "scale", bad), "scale_extent")
  expect_error(sframe_electre_compute(x, roy_w, roy_types, 0.7, 0.3, "scale"), "needs `scale_extent`")
  expect_match(sframe_check_decision_tuning("electre", list(discordance_scale = "roy"), 5), "range\" or \"scale")
  expect_match(sframe_check_decision_tuning("electre", list(scale_extent = c(1, 2)), 5), "1 per criterion \\(5\\)")
  expect_null(sframe_check_decision_tuning("electre", list(discordance_scale = "scale", scale_extent = 20), 5))
})

test_that("the plan's ELECTRE names its rule, and \"scale\" needs declared ranges", {
  d <- sframe_demo("mcdm_choice")
  blocks <- d$instrument$analysis_plan %||% list()
  res <- suppressWarnings(run_analysis_plan(d$responses, d$instrument))
  el <- Find(function(r) identical(r$test, "electre"), res)
  skip_if(is.null(el), "the demo has no ELECTRE block")
  expect_identical(el$discordance_scale, "range")
  expect_match(el$apa, "observed range across the alternatives", fixed = TRUE)
  expect_true(any(grepl("Roy (1968)", el$notes, fixed = TRUE)))
  # A supplied matrix declares no scale, so "scale" without scale_extent stops.
  r <- sframe_run_electre(data.frame(), list(), list(
    matrix = unname(roy_x()), alternatives = rownames(roy_x()), criteria = colnames(roy_x()),
    weights = roy_w, criteria_types = roy_types, discordance_scale = "scale"), NULL)
  expect_match(r$error, "needs the extent of each criterion's scale")
  r2 <- sframe_run_electre(data.frame(), list(), list(
    matrix = unname(roy_x()), alternatives = rownames(roy_x()), criteria = colnames(roy_x()),
    weights = roy_w, criteria_types = roy_types, discordance_scale = "scale", scale_extent = 20,
    concordance_threshold = 0.9, discordance_threshold = 0.3), NULL)
  expect_null(r2$error)
  expect_identical(r2$alternatives[r2$kernel], c("e1", "e6"))
  expect_match(r2$apa, "extent of its scale (20), as Roy (1968) does", fixed = TRUE)
})
