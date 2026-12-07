# Ported from the package's statistical validation scripts: each check
# compares a surveyframe runner with an independent implementation at 1e-6.
# Data: tests/testthat/fixtures/stat_validation/. Helpers:
# helper-stat-validation.R.

# t_test_ind: sframe_run_t_test() vs base R t.test() and jmv::ttestIS()
# (jamovi's actual engine, forced to Welch's to match surveyframe/R's default).
test_that("20_t_test_ind matches its reference at 1e-6", {
  fixture <- sv_fixture("classical")

  sf <- sframe_run_t_test(fixture, c("group2", "x"))
  ref <- t.test(x ~ group2, data = fixture)

  rows <- data.frame(
    field = c("t", "df", "p", "t (jmv)", "p (jmv)"),
    surveyframe = c(sf$t, sf$df, sf$p, sf$t, sf$p),
    reference = c(unname(ref$statistic), unname(ref$parameter), ref$p.value, NA, NA),
    reference_source = c("base R t.test", "base R t.test", "base R t.test",
                          "jmv::ttestIS(welch)", "jmv::ttestIS(welch)")
  )
  if (requireNamespace("jmv", quietly = TRUE)) {
    jr <- jmv::ttestIS(data = fixture, vars = "x", group = "group2", welchs = TRUE, students = FALSE)
    jt <- jr$ttest$asDF
    rows$reference[4] <- jt$`stat[welc]`
    rows$reference[5] <- jt$`p[welc]`
  }
  sv_expect(rows)
})

# t_test_pair: sframe_run_t_test_pair() vs base R t.test(paired=TRUE) and
# jmv::ttestPS() (jamovi's actual engine).
test_that("21_t_test_pair matches its reference at 1e-6", {
  fixture <- sv_fixture("classical")

  sf <- sframe_run_t_test_pair(fixture, c("before", "after"))
  ref <- t.test(fixture$before, fixture$after, paired = TRUE)

  rows <- data.frame(
    field = c("t", "p", "t (jmv)", "p (jmv)"),
    surveyframe = c(sf$t, sf$p, sf$t, sf$p),
    reference = c(unname(ref$statistic), ref$p.value, NA, NA),
    reference_source = c("base R t.test(paired)", "base R t.test(paired)",
                          "jmv::ttestPS", "jmv::ttestPS")
  )
  if (requireNamespace("jmv", quietly = TRUE)) {
    jr <- jmv::ttestPS(data = fixture, pairs = list(list(i1 = "before", i2 = "after")))
    jt <- jr$ttest$asDF
    rows$reference[3] <- jt$`stat[stud]`
    rows$reference[4] <- jt$`p[stud]`
  }
  sv_expect(rows)
})

# mann_whitney: sframe_run_mann_whitney() vs base R wilcox.test(). surveyframe
# additionally reports a Hodges-Lehmann shift + CI, checked here too.
# Since 0.4.3 the runner takes wilcox.test()'s default, the exact test where
# it can be computed, so the reference does too (it used exact = FALSE,
# whose p and iterative shift differ by 6e-4 and 0.05 on this fixture).
test_that("22_mann_whitney matches its reference at 1e-6", {
  fixture <- sv_fixture("classical")

  sf <- sframe_run_mann_whitney(fixture, c("group2", "x"))
  ref <- wilcox.test(x ~ group2, data = fixture, conf.int = TRUE)

  rows <- data.frame(
    field = c("U", "p", "hl_shift", "hl_lower", "hl_upper"),
    surveyframe = c(sf$U, sf$p, sf$hl_shift %||% NA, sf$hl_conf_int),
    reference = c(unname(ref$statistic), ref$p.value, unname(ref$estimate), ref$conf.int),
    reference_source = "base R wilcox.test()"
  )
  sv_expect(rows)
})

# wilcoxon_pair: sframe_run_wilcoxon_pair() vs base R wilcox.test(paired=TRUE).
# surveyframe additionally reports a pseudomedian + CI, checked here too.
test_that("23_wilcoxon_pair matches its reference at 1e-6", {
  fixture <- sv_fixture("classical")

  sf <- sframe_run_wilcoxon_pair(fixture, c("before", "after"))
  ref <- wilcox.test(fixture$before, fixture$after, paired = TRUE, exact = FALSE, conf.int = TRUE)

  rows <- data.frame(
    field = c("V", "p", "pseudomedian"),
    surveyframe = c(sf$V, sf$p, sf$pseudomedian %||% NA),
    reference = c(unname(ref$statistic), ref$p.value, unname(ref$estimate)),
    reference_source = "base R wilcox.test(paired)"
  )
  sv_expect(rows)
})

# kruskal_wallis: sframe_run_kruskal() vs base R kruskal.test().
test_that("24_kruskal_wallis matches its reference at 1e-6", {
  fixture <- sv_fixture("classical")

  sf <- sframe_run_kruskal(fixture, c("group3", "x"))
  ref <- kruskal.test(x ~ group3, data = fixture)

  rows <- data.frame(
    field = c("H", "p"),
    surveyframe = c(sf$H, sf$p),
    reference = c(unname(ref$statistic), ref$p.value),
    reference_source = "base R kruskal.test()"
  )
  sv_expect(rows)
})

# anova_one: sframe_run_anova_one() vs base R aov() and jmv::anovaOneW()
# (jamovi's actual engine).
test_that("25_anova_one matches its reference at 1e-6", {
  fixture <- sv_fixture("classical")

  sf <- sframe_run_anova_one(fixture, c("group3", "x"))
  fit <- aov(x ~ group3, data = fixture)
  s <- summary(fit)[[1]]

  rows <- data.frame(
    field = c("F", "p", "F (jmv)", "p (jmv)"),
    surveyframe = c(sf$F_stat, sf$p, sf$F_stat, sf$p),
    reference = c(s$`F value`[1], s$`Pr(>F)`[1], NA, NA),
    reference_source = c("base R aov", "base R aov", "jmv::anovaOneW", "jmv::anovaOneW")
  )
  if (requireNamespace("jmv", quietly = TRUE)) {
    jt <- sv_fresh(function(d) {
      jmv::anovaOneW(data = d, deps = "x", group = "group3", welchs = FALSE, fishers = TRUE)$anova$asDF
    }, list(d = fixture))
    rows$reference[3] <- jt$`F[fisher]`
    rows$reference[4] <- jt$`p[fisher]`
  }
  sv_expect(rows)
})

# anova_two: sframe_run_anova_two() vs car::Anova(type = 3) on lm() with
# sum-to-zero contrasts, which is what jamovi and SPSS give (Type III sums of
# squares).
test_that("26_anova_two matches its reference at 1e-6", {
  skip_if_not_installed("car")
  fixture <- sv_fixture("classical")

  sf <- sframe_run_anova_two(fixture, list(factor1 = "factorA", factor2 = "factorB",
                                            outcome = "x_factorial"))
  fit <- lm(x_factorial ~ factorA * factorB, data = fixture,
            contrasts = list(factorA = "contr.sum", factorB = "contr.sum"))
  s <- car::Anova(fit, type = 3)

  effect <- trimws(sf$table$effect)
  rows <- data.frame(
    field = c("F_factorA", "F_factorB", "F_interaction"),
    surveyframe = c(sf$table$F[effect == "factorA"], sf$table$F[effect == "factorB"],
                    sf$table$F[effect == "factorA:factorB"]),
    reference = c(s["factorA", "F value"], s["factorB", "F value"],
                  s["factorA:factorB", "F value"]),
    reference_source = "car::Anova(type = 3)"
  )
  sv_expect(rows)
})

# ancova: sframe_run_ancova() vs car::Anova() Type III on lm(outcome ~ group + covariate).
test_that("27_ancova matches its reference at 1e-6", {
  skip_if_not_installed("car")
  fixture <- sv_fixture("classical")

  sf <- sframe_run_ancova(fixture, list(group = "group2", outcome = "x",
                                         covariates = "covariate"))
  # surveyframe tests each term adjusted for all others (Type III, sum-to-zero
  # contrasts), so the reference is car::Anova(type = 3), not sequential aov().
  old_contr <- options(contrasts = c("contr.sum", "contr.poly"))
  s <- sv_fun("car", "Anova")(lm(x ~ group2 + covariate, data = fixture), type = 3)
  options(old_contr)
  effect <- trimws(sf$table$effect)

  rows <- data.frame(
    field = c("F_group", "F_covariate"),
    surveyframe = c(sf$table$F[effect == "group2"], sf$table$F[effect == "covariate"]),
    reference = c(s["group2", "F value"], s["covariate", "F value"]),
    reference_source = "car::Anova(lm(outcome ~ group + covariate), type = 3)"
  )
  sv_expect(rows)
})

# repeated_anova: sframe_run_repeated_anova() vs a correctly-specified base R
# aov(value ~ condition + Error(id/condition)) and jmv::anovaRM() (jamovi's
# actual engine).
#
# *** CRITICAL BUG FOUND, not a tolerance/config mismatch ***
# sframe_run_repeated_anova() in R/statistics_reports.R builds its subject id
# with `mat$.subject <- seq_len(nrow(mat))` -- a plain integer, never
# coerced to a factor -- then fits
# `aov(value ~ condition + Error(.subject / condition))`.
# Because `.subject` is numeric, aov()'s Error() stratification silently
# builds the WRONG error term: it gives a residual of 114 df instead of the
# textbook (n-1)(k-1) = 78 df for this fixture (40 subjects x 3 conditions).
# Converting id to a factor before the same aov() call reproduces the
# standard repeated-measures ANOVA result exactly (F = 22.64, df = (2,78),
# p = 1.8e-08) and matches jmv::anovaRM() (jamovi's engine) exactly. The
# unconverted-integer version that surveyframe actually ships gives F = 0.94,
# df = (2,114), p = 0.39 -- the difference between "no effect" and a highly
# significant one. No warning or error is raised either way; aov() accepts
# a numeric Error() grouping variable silently and just computes the wrong
# strata.
# Fix: `mat$.subject <- factor(seq_len(nrow(mat)))`.
test_that("28_repeated_anova matches its reference at 1e-6", {
  skip_if_not_installed("jmv")
  repeated <- sv_fixture("repeated")

  # The bug above is fixed (0.4.x). Since 0.4.3 the runner also corrects for
  # sphericity: by default ("auto") Greenhouse-Geisser when Mauchly's p < .05
  # and epsilon < .75, Huynh-Feldt when epsilon >= .75. On this fixture
  # epsilon(GG) = .694, so the default p is the Greenhouse-Geisser p, which the
  # old script compared with the uncorrected p (a change in the reference, not
  # a bug). Each correction is now checked against jmv::anovaRM().
  run <- function(corr) sframe_run_repeated_anova(repeated, list(measures = c("t1", "t2", "t3")),
                                                  options = list(sphericity_correction = corr))
  sf <- run("auto"); sf_none <- run("none"); sf_gg <- run("greenhouse_geisser"); sf_hf <- run("huynh_feldt")

  long <- reshape(repeated[, c("id", "t1", "t2", "t3")], varying = c("t1", "t2", "t3"),
                   v.names = "value", timevar = "condition",
                   times = c("t1", "t2", "t3"), direction = "long")
  long$id <- factor(long$id)
  long$condition <- factor(long$condition)
  fit <- aov(value ~ condition + Error(id / condition), data = long)
  within <- summary(fit)[["Error: id:condition"]][[1]]

  jr <- jmv::anovaRM(
    data = repeated,
    rm = list(list(label = "time", levels = c("t1", "t2", "t3"))),
    rmCells = list(list(measure = "t1", cell = "t1"),
                    list(measure = "t2", cell = "t2"),
                    list(measure = "t3", cell = "t3")),
    rmTerms = list("time"), spherTests = TRUE, spherCorr = c("none", "GG", "HF")
  )
  jt <- jr$rmTable$asDF
  js <- jr$assump$spherTable$asDF

  rows <- data.frame(
    field = c("F", "p (none)", "p (none, jmv)", "p (auto = GG)", "p (GG)", "p (HF)",
              "df1 (GG)", "df2 (GG)", "epsilon GG", "epsilon HF", "Mauchly W", "Mauchly p"),
    surveyframe = c(sf$F_stat, sf_none$p, sf_none$p, sf$p, sf_gg$p, sf_hf$p,
                    sf_gg$df1, sf_gg$df2,
                    sf$sphericity$epsilon_gg, sf$sphericity$epsilon_hf,
                    sf$sphericity$mauchly_W, sf$sphericity$mauchly_p),
    reference = c(within$`F value`[1], within$`Pr(>F)`[1], jt$`p[none]`[1], jt$`p[GG]`[1],
                  jt$`p[GG]`[1], jt$`p[HF]`[1], jt$`df[GG]`[1], jt$`df[GG]`[2],
                  js$gg[1], js$hf[1], js$mauch[1], js$p[1]),
    reference_source = c(rep("base R aov(Error(), id as factor)", 2), rep("jmv::anovaRM", 10))
  )
  sv_expect(rows)
})

# friedman: sframe_run_friedman() vs base R friedman.test() and
# jmv::anovaRMNP() (jamovi's actual engine).
test_that("29_friedman matches its reference at 1e-6", {
  repeated <- sv_fixture("repeated")

  sf <- sframe_run_friedman(repeated, list(measures = c("t1", "t2", "t3")))
  ref <- friedman.test(as.matrix(repeated[, c("t1", "t2", "t3")]))

  rows <- data.frame(
    field = c("statistic", "p", "statistic (jmv)", "p (jmv)"),
    surveyframe = c(sf$statistic, sf$p, sf$statistic, sf$p),
    reference = c(unname(ref$statistic), ref$p.value, NA, NA),
    reference_source = c("base R friedman.test", "base R friedman.test",
                          "jmv::anovaRMNP", "jmv::anovaRMNP")
  )
  if (requireNamespace("jmv", quietly = TRUE)) {
    jr <- jmv::anovaRMNP(data = repeated, measures = c("t1", "t2", "t3"))
    jt <- jr$table$asDF
    rows$reference[3] <- jt$stat
    rows$reference[4] <- jt$p
  }
  sv_expect(rows)
})
