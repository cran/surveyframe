# Repeated-measures ANOVA tests sphericity and corrects a violated design.
# aov() with Error() assumes sphericity and never tested it, so a design that
# broke it reported a p that was too small. Mauchly's test and the
# Greenhouse-Geisser and Huynh-Feldt epsilons are checked against base R's
# multivariate fit (mauchly.test(), anova.mlm(test = "Spherical")) and against
# jamovi. With Mauchly's p under .05, Greenhouse-Geisser is used when its
# epsilon is under .75, otherwise Huynh-Feldt (Girden, 1992); a plan can
# declare the correction before the data.

rm_sph_data <- function(violate = TRUE, n = 40, seed = 3) {
  set.seed(seed)
  base <- stats::rnorm(n)
  sd3 <- if (violate) c(0.3, 0.8, 1.6) else c(1, 1, 1)
  data.frame(t1 = base + stats::rnorm(n, 0, sd3[1]),
             t2 = base + 0.4 + stats::rnorm(n, 0, sd3[2]),
             t3 = base + 0.6 + stats::rnorm(n, 0, sd3[3]))
}
rm_sph_roles <- list(measures = c("t1", "t2", "t3"))
rm_sph_ref <- function(m) {
  fit <- stats::lm(as.matrix(m) ~ 1)
  idata <- data.frame(condition = factor(seq_len(ncol(m))))
  list(mauchly = stats::mauchly.test(fit, X = ~1, idata = idata),
       sph = stats::anova(fit, X = ~1, idata = idata, test = "Spherical"))
}

test_that("Mauchly's test and both corrected p values match base R", {
  m <- rm_sph_data()
  ref <- rm_sph_ref(m)
  res <- sframe_run_repeated_anova(m, rm_sph_roles)
  expect_equal(res$sphericity$mauchly_W, unname(ref$mauchly$statistic), tolerance = 1e-10)
  expect_equal(res$sphericity$mauchly_p, ref$mauchly$p.value, tolerance = 1e-10)
  expect_equal(res$p, ref$sph[["G-G Pr"]][1], tolerance = 1e-10)
  hf <- sframe_run_repeated_anova(m, rm_sph_roles, list(sphericity_correction = "huynh_feldt"))
  expect_equal(hf$p, ref$sph[["H-F Pr"]][1], tolerance = 1e-10)
})

test_that("the epsilons and corrected p values match jamovi", {
  skip_if_not_slow()
  skip_if_not_installed("jmv")
  skip_if_not_installed("callr")
  m <- rm_sph_data()
  # jamovi runs in a fresh R process. In the full suite, jmv loaded beside
  # the packages earlier test files attach gave a different table than
  # it gives alone, so the reference must not depend on test order.
  jm <- callr::r(function(m) {
    j <- jmv::anovaRM(data = m, rm = list(list(label = "condition", levels = c("t1", "t2", "t3"))),
      rmCells = list(list(measure = "t1", cell = "t1"), list(measure = "t2", cell = "t2"),
                     list(measure = "t3", cell = "t3")),
      rmTerms = ~condition, spherTests = TRUE, spherCorr = c("GG", "HF"))
    list(sph = j$assump$spherTable$asDF, rm = j$rmTable$asDF)
  }, args = list(m = m))
  sph <- jm$sph
  rm <- jm$rm
  res <- sframe_run_repeated_anova(m, rm_sph_roles)
  expect_equal(res$sphericity$epsilon_gg, sph$gg[1], tolerance = 1e-8)
  expect_equal(res$sphericity$epsilon_hf, sph$hf[1], tolerance = 1e-8)
  expect_equal(res$sphericity$mauchly_W, sph$mauch[1], tolerance = 1e-8)
  expect_equal(res$p, rm[["p[GG]"]][1], tolerance = 1e-8)
  expect_equal(res$df1, rm[["df[GG]"]][1], tolerance = 1e-8)
})

test_that("a violated design is corrected, and the sentence and advisory say so", {
  m <- rm_sph_data()
  res <- sframe_run_repeated_anova(m, rm_sph_roles)
  expect_true(res$sphericity$mauchly_p < 0.05)
  expect_lt(res$sphericity$epsilon_gg, 0.75)
  expect_identical(res$sphericity$correction, "greenhouse_geisser")
  expect_gt(res$p, res$p_uncorrected)
  expect_match(res$apa, "Greenhouse-Geisser corrected", fixed = TRUE)
  expect_identical(res$table$Correction, c("None (sphericity assumed)", "Greenhouse-Geisser"))
  expect_match(res$p_note, "sphericity is violated", fixed = TRUE)
})

test_that("a design that keeps sphericity reports the uncorrected test, with the reason", {
  res <- sframe_run_repeated_anova(rm_sph_data(violate = FALSE), rm_sph_roles)
  expect_identical(res$sphericity$correction, "none")
  expect_equal(res$p, res$p_uncorrected)
  expect_match(res$p_note, "Sphericity is not rejected", fixed = TRUE)
  expect_false(grepl("corrected", res$apa, fixed = TRUE))
})

test_that("Huynh-Feldt is used when Greenhouse-Geisser's epsilon is .75 or more", {
  # mild violation: Mauchly rejects, epsilon stays high
  found <- FALSE
  for (seed in 1:200) {
    set.seed(seed)
    n <- 200; base <- stats::rnorm(n)
    m <- data.frame(t1 = base + stats::rnorm(n, 0, 0.8), t2 = base + stats::rnorm(n, 0, 1), t3 = base + stats::rnorm(n, 0, 1.25))
    res <- sframe_run_repeated_anova(m, rm_sph_roles)
    if (isTRUE(res$sphericity$mauchly_p < 0.05) && res$sphericity$epsilon_gg >= 0.75) { found <- TRUE; break }
  }
  expect_true(found)
  expect_identical(res$sphericity$correction, "huynh_feldt")
})

test_that("a correction declared in the plan is used, or none", {
  m <- rm_sph_data()
  none <- sframe_run_repeated_anova(m, rm_sph_roles, list(sphericity_correction = "none"))
  expect_equal(none$p, none$p_uncorrected)
  expect_match(none$p_note, "the plan declares no correction", fixed = TRUE)
  gg <- sframe_run_repeated_anova(rm_sph_data(violate = FALSE), rm_sph_roles,
                                  list(sphericity_correction = "greenhouse_geisser"))
  expect_identical(gg$sphericity$correction, "greenhouse_geisser")
  expect_match(gg$p_note, "as the plan declares", fixed = TRUE)
})

test_that("with 2 conditions there is nothing to correct", {
  m <- rm_sph_data()[, c("t1", "t2")]
  res <- sframe_run_repeated_anova(m, list(measures = c("t1", "t2")))
  expect_identical(res$sphericity$correction, "none")
  expect_match(res$p_note, "holds by definition", fixed = TRUE)
})

test_that("through the plan, the advisory carries Mauchly's test in APA form", {
  m <- rm_sph_data()
  instr <- sframe_instrument("Sphericity", components = list(
    sframe_item("t1", "T1", type = "numeric"), sframe_item("t2", "T2", type = "numeric"),
    sframe_item("t3", "T3", type = "numeric")))
  sframe_plan(instr) <- list(list(id = "RQ1", research_question = "Do scores change?",
                                  method = "repeated_anova", roles = rm_sph_roles))
  res <- run_analysis_plan(m, instr)[[1]]
  expect_match(res$advisory, "Mauchly's W = .", fixed = TRUE)
  expect_match(res$apa, "partial \u03b7\u00b2 = .0", fixed = TRUE)
  expect_match(res$apa, "(\u03b5 = .", fixed = TRUE)
})

test_that("the exported R code reproduces Mauchly's test and the corrected p", {
  m <- rm_sph_data()
  res <- sframe_run_repeated_anova(m, rm_sph_roles)
  code <- sframe_syntax_result(res, data_expr = "m")
  expect_false(is.null(code))
  env <- new.env()
  env$m <- m
  out <- utils::capture.output(eval(parse(text = code), envir = env))
  sph <- eval(parse(text = code[length(code)]), envir = env)
  expect_equal(sph[["G-G Pr"]][1], res$p, tolerance = 1e-10)
})
