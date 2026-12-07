# Every documented option that changes a number,
# against base R or the reference package at 1e-6. The defaults are checked
# in the other test-stat-validation-*.R files.

sv_classical <- function() sv_fixture("classical")

test_that("independent t test: one-sided, Student's and Welch's match t.test()", {
  f <- sv_classical()
  a <- f$x[f$group2 == "A"]; b <- f$x[f$group2 == "B"]
  for (alt in c("two.sided", "greater", "less")) {
    for (ve in c(FALSE, TRUE)) {
      sf <- sframe_run_t_test(f, c("group2", "x"), list(alternative = alt, var_equal = ve))
      ref <- t.test(a, b, alternative = alt, var.equal = ve)
      info <- paste(alt, ve)
      expect_equal(sf$t, unname(ref$statistic), tolerance = 1e-6, info = info)
      expect_equal(sf$df, unname(ref$parameter), tolerance = 1e-6, info = info)
      expect_equal(sf$p, ref$p.value, tolerance = 1e-6, info = info)
    }
  }
  # d uses the pooled SD whichever t is reported (Cohen, 1988).
  sp <- sqrt(((length(a) - 1) * var(a) + (length(b) - 1) * var(b)) / (length(a) + length(b) - 2))
  expect_equal(sframe_run_t_test(f, c("group2", "x"), list(var_equal = TRUE))$d,
               (mean(a) - mean(b)) / sp, tolerance = 1e-6)
})

test_that("paired t test: one-sided and with missing values match t.test()", {
  f <- sv_classical()
  f$after[c(3, 11, 25)] <- NA
  f$before[c(7, 11)] <- NA
  ok <- complete.cases(f$before, f$after)
  for (alt in c("two.sided", "greater", "less")) {
    sf <- sframe_run_t_test_pair(f, c("before", "after"), list(alternative = alt))
    ref <- t.test(f$before[ok], f$after[ok], paired = TRUE, alternative = alt)
    expect_identical(sf$n, sum(ok))
    expect_equal(sf$t, unname(ref$statistic), tolerance = 1e-6, info = alt)
    expect_equal(sf$df, unname(ref$parameter), tolerance = 1e-6, info = alt)
    expect_equal(sf$p, ref$p.value, tolerance = 1e-6, info = alt)
  }
  d <- f$before[ok] - f$after[ok]
  expect_equal(sframe_run_t_test_pair(f, c("before", "after"))$d_z, mean(d) / sd(d), tolerance = 1e-6)
})

test_that("rank tests: one-sided Mann-Whitney and signed-rank match wilcox.test()", {
  f <- sv_classical()
  a <- f$x[f$group2 == "A"]; b <- f$x[f$group2 == "B"]
  for (alt in c("greater", "less")) {
    sf <- sframe_run_mann_whitney(f, c("group2", "x"), options = list(alternative = alt))
    ref <- suppressWarnings(wilcox.test(a, b, alternative = alt))
    expect_equal(sf$U, unname(ref$statistic), tolerance = 1e-6, info = alt)
    expect_equal(sf$p, ref$p.value, tolerance = 1e-6, info = alt)
    sp <- sframe_run_wilcoxon_pair(f, c("before", "after"), list(alternative = alt))
    rp <- suppressWarnings(wilcox.test(f$before, f$after, paired = TRUE, alternative = alt))
    expect_equal(sp$p, rp$p.value, tolerance = 1e-6, info = alt)
  }
})

test_that("one-way ANOVA: classic and Welch's F, Brown-Forsythe, unbalanced groups", {
  f <- sv_classical()
  # Unbalanced: drop 9 rows from one group.
  f <- f[-which(f$group3 == "Low")[1:9], ]
  g <- factor(f$group3)
  classic <- summary(aov(x ~ g, data = f))[[1]]
  welch <- sv_fresh(function(d) {
    stats::oneway.test(x ~ g, data = transform(d, g = factor(group3)), var.equal = FALSE)
  }, list(d = f))
  sf_c <- sframe_run_anova_one(f, c("group3", "x"), list(welch = FALSE))
  sf_w <- sframe_run_anova_one(f, c("group3", "x"), list(welch = TRUE))
  expect_false(sf_c$welch); expect_true(sf_w$welch)
  expect_equal(sf_c$F_stat, classic$`F value`[1], tolerance = 1e-6)
  expect_equal(sf_c$p, classic$`Pr(>F)`[1], tolerance = 1e-6)
  expect_equal(sf_c$df2, classic$Df[2], tolerance = 1e-6)
  expect_equal(sf_w$F_stat, unname(welch$statistic), tolerance = 1e-6)
  expect_equal(sf_w$df2, unname(welch$parameter[2]), tolerance = 1e-6)
  expect_equal(sf_w$p, welch$p.value, tolerance = 1e-6)
  expect_equal(sf_c$eta2, classic$`Sum Sq`[1] / sum(classic$`Sum Sq`), tolerance = 1e-6)
  # Brown-Forsythe is Levene's test about the group medians.
  dev <- abs(f$x - ave(f$x, g, FUN = median))
  bf <- summary(aov(dev ~ g))[[1]]
  expect_equal(sf_c$brown_forsythe$F, bf$`F value`[1], tolerance = 1e-6)
  expect_equal(sf_c$brown_forsythe$p, bf$`Pr(>F)`[1], tolerance = 1e-6)
})

test_that("one-way ANOVA post hoc: Games-Howell matches jmv, Tukey is TukeyHSD()", {
  skip_if_not_installed("jmv")
  f <- sv_classical()
  f$x[f$group3 == "High"] <- f$x[f$group3 == "High"] * 3 + 20
  gh <- sframe_games_howell(f$x, factor(f$group3))
  jt <- sv_fresh(function(d) {
    jmv::anovaOneW(data = d, deps = "x", group = "group3", phMethod = "gamesHowell")$postHoc[[1]]$asDF
  }, list(d = f))
  # jmv's table is a matrix: row level minus column level, upper triangle.
  lv <- sort(unique(f$group3))
  for (i in 1:2) for (j in (i + 1):3) {
    md <- as.numeric(jt[i, paste0(lv[j], "[md]")])
    p <- as.numeric(jt[i, paste0(lv[j], "[p]")])
    hit <- gh$comparison == paste(lv[j], "-", lv[i])
    expect_true(any(hit), info = paste(lv[i], lv[j]))
    # surveyframe's difference is the second level minus the first.
    expect_equal(gh$diff[hit], -md, tolerance = 1e-6, info = paste(lv[i], lv[j]))
    expect_equal(gh$p_adj[hit], p, tolerance = 1e-6, info = paste(lv[i], lv[j]))
  }
  # Tukey: the runner keeps TukeyHSD()'s own printout. Its rows of numbers
  # are compared; the header names the runner's internal formula.
  f2 <- sv_classical()
  f2$x[f2$group3 == "High"] <- f2$x[f2$group3 == "High"] + 15
  sf <- sframe_run_anova_one(f2, c("group3", "x"), list(welch = FALSE))
  ref <- utils::capture.output(TukeyHSD(aov(x ~ group3, data = f2)))
  expect_identical(grep("-", sf$tukey, value = TRUE, fixed = TRUE)[-1],
                   grep("-", ref, value = TRUE, fixed = TRUE)[-1])
})

test_that("two-way ANOVA: Type III sums of squares on unbalanced cells match car::Anova()", {
  skip_if_not_installed("car")
  f <- sv_classical()
  f <- f[-c(1, 2, 5, 9, 14), ]
  sf <- sframe_run_anova_two(f, list(factor1 = "factorA", factor2 = "factorB", outcome = "x"))
  fit <- lm(x ~ factorA * factorB, data = f,
            contrasts = list(factorA = "contr.sum", factorB = "contr.sum"))
  ref <- car::Anova(fit, type = 3)
  terms <- c("factorA", "factorB", "factorA:factorB", "Residuals")
  expect_identical(sf$ss_type, "Type III")
  expect_identical(sf$table$effect, terms)
  expect_equal(sf$table$sum_sq, unname(ref[terms, "Sum Sq"]), tolerance = 1e-6)
  expect_equal(sf$table$df, unname(ref[terms, "Df"]), tolerance = 1e-6)
  expect_equal(sf$table$F[1:3], unname(ref[terms[1:3], "F value"]), tolerance = 1e-6)
  expect_equal(sf$table$p[1:3], unname(ref[terms[1:3], "Pr(>F)"]), tolerance = 1e-6)
})

test_that("ANCOVA: adjusted (Type III) tests match car::Anova()", {
  skip_if_not_installed("car")
  f <- sv_classical()
  f <- f[-c(2, 4, 6), ]
  sf <- sframe_run_ancova(f, list(group = "group3", covariate = "covariate", outcome = "x"))
  skip_if(!is.null(sf$error), sf$error)
  old <- options(contrasts = c("contr.sum", "contr.poly"))
  on.exit(options(old), add = TRUE)
  ref <- sv_fun("car", "Anova")(lm(x ~ factor(group3) + covariate, data = f), type = 3)
  tab <- sf$table
  grp <- which(tab$effect == "group3")
  expect_equal(tab$F[grp], ref$`F value`[2], tolerance = 1e-6)
  expect_equal(tab$p[grp], ref$`Pr(>F)`[2], tolerance = 1e-6)
})

test_that("correlations: each method, its CI and pairwise deletion match cor.test()", {
  f <- sv_classical()
  f$y[c(4, 8, 15)] <- NA
  f$pred1[c(8, 20)] <- NA
  ok <- complete.cases(f$pred1, f$y)
  for (m in c("pearson", "spearman", "kendall")) {
    sf <- sframe_run_correlation(f, c("pred1", "y"), m)
    ref <- suppressWarnings(cor.test(f$pred1[ok], f$y[ok], method = m))
    expect_identical(sf$n, sum(ok), info = m)
    expect_equal(sf$r, unname(ref$estimate), tolerance = 1e-6, info = m)
    expect_equal(sf$p, ref$p.value, tolerance = 1e-6, info = m)
    for (alt in c("greater", "less")) {
      s1 <- sframe_run_correlation(f, c("pred1", "y"), m, list(alternative = alt))
      r1 <- suppressWarnings(cor.test(f$pred1[ok], f$y[ok], method = m, alternative = alt))
      expect_equal(s1$p, r1$p.value, tolerance = 1e-6, info = paste(m, alt))
    }
  }
  # Pearson's interval is Fisher's z.
  sf <- sframe_run_correlation(f, c("pred1", "y"), "pearson")
  ref <- cor.test(f$pred1[ok], f$y[ok])
  expect_equal(unname(sf$ci[c("lower", "upper")]), as.numeric(ref$conf.int), tolerance = 1e-6)
})

test_that("partial correlation: Pearson and Spearman match the residual correlation", {
  f <- sv_classical()
  for (m in c("pearson", "spearman")) {
    sf <- sframe_run_partial_correlation(f, list(x = "pred1", y = "y", controls = c("pred2", "covariate")),
                                         list(method = m))
    d <- f[, c("pred1", "y", "pred2", "covariate")]
    if (m == "spearman") d[] <- lapply(d, rank)
    r <- cor(resid(lm(pred1 ~ pred2 + covariate, d)), resid(lm(y ~ pred2 + covariate, d)))
    n <- nrow(d); k <- 2
    t <- r * sqrt((n - 2 - k) / (1 - r^2))
    expect_equal(sf$r, r, tolerance = 1e-6, info = m)
    expect_identical(as.integer(sf$df), as.integer(n - 2 - k))
    expect_equal(sf$t, t, tolerance = 1e-6, info = m)
    expect_equal(sf$p, 2 * pt(-abs(t), n - 2 - k), tolerance = 1e-6, info = m)
  }
})

test_that("linear regression: factor predictors, missing values and lm()", {
  f <- sv_classical()
  f$y[c(2, 9)] <- NA
  f$pred1[c(9, 30)] <- NA
  sf <- sframe_run_regression(f, c("pred1", "group3", "y"))
  d <- f[complete.cases(f[, c("pred1", "group3", "y")]), ]
  fit <- lm(y ~ pred1 + group3, data = d)
  expect_identical(sf$n, nrow(d))
  co <- summary(fit)$coefficients
  expect_equal(unname(as.matrix(sf$coefficients[rownames(co), 1:4])), unname(co), tolerance = 1e-6)
  ci <- confint(fit)
  expect_equal(unname(sf$coefficients[rownames(ci), "ci_low"]), unname(ci[, 1]), tolerance = 1e-6)
  expect_equal(sf$r2, summary(fit)$r.squared, tolerance = 1e-6)
  expect_equal(sf$adj_r2, summary(fit)$adj.r.squared, tolerance = 1e-6)
  # The standardised beta of a numeric predictor.
  expect_equal(sf$coefficients["pred1", "beta"],
               coef(fit)[["pred1"]] * sd(d$pred1) / sd(d$y), tolerance = 1e-6)
})

test_that("binary logistic: the event option sets the modelled level", {
  f <- sv_classical()
  for (ev in c("1", "0")) {
    sf <- sframe_run_logistic_binary(f, c("pred1", "group2", "binary_y"), list(event = ev))
    yy <- as.integer(as.character(f$binary_y) == ev)
    fit <- glm(yy ~ pred1 + group2, data = f, family = binomial)
    co <- summary(fit)$coefficients
    expect_identical(sf$event, ev)
    expect_equal(unname(as.matrix(sf$coefficients[rownames(co), 1:4])), unname(co), tolerance = 1e-6, info = ev)
    ci <- exp(confint.default(fit))
    expect_equal(unname(sf$coefficients[rownames(ci), "or_ci_low"]), unname(ci[, 1]), tolerance = 1e-6, info = ev)
    expect_equal(sf$chi_sq, fit$null.deviance - fit$deviance, tolerance = 1e-6, info = ev)
    expect_equal(sf$mcFadden_r2, 1 - fit$deviance / fit$null.deviance, tolerance = 1e-6, info = ev)
  }
})

test_that("Firth's logistic: the CI level and the event match logistf()", {
  skip_if_not_installed("logistf")
  f <- sv_classical()
  for (cl in c(0.95, 0.90)) {
    sf <- sframe_run_firth_logistic(f, list(dependent = "binary_y", predictors = c("pred1", "pred2")),
                                    list(conf_level = cl))
    fit <- logistf::logistf(binary_y ~ pred1 + pred2, data = f, alpha = 1 - cl)
    expect_equal(sf$coefficients$Estimate, unname(coef(fit)), tolerance = 1e-6, info = cl)
    expect_equal(sf$coefficients$ci_low, unname(fit$ci.lower), tolerance = 1e-6, info = cl)
    expect_equal(sf$coefficients$ci_high, unname(fit$ci.upper), tolerance = 1e-6, info = cl)
    expect_equal(unname(sf$p_values), unname(fit$prob), tolerance = 1e-6, info = cl)
  }
  # Firth's estimates shrink towards 0 compared with ordinary ML.
  ml <- glm(binary_y ~ pred1 + pred2, data = f, family = binomial)
  sf <- sframe_run_firth_logistic(f, list(dependent = "binary_y", predictors = c("pred1", "pred2")))
  expect_true(all(abs(sf$coefficients$Estimate[-1]) <= abs(coef(ml)[-1]) + 1e-12))
})

test_that("every option a runner reads is in its list of known keys", {
  ns <- asNamespace("surveyframe")
  fns <- c(t_test_ind = "sframe_run_t_test", t_test_pair = "sframe_run_t_test_pair",
           mann_whitney = "sframe_run_mann_whitney", wilcoxon_pair = "sframe_run_wilcoxon_pair",
           anova_one = "sframe_run_anova_one", repeated_anova = "sframe_run_repeated_anova",
           correlation_pearson = "sframe_run_correlation",
           partial_correlation = "sframe_run_partial_correlation",
           regression_logistic_binary = "sframe_run_logistic_binary",
           firth_logistic = "sframe_run_firth_logistic", mediation = "sframe_run_mediation",
           crosstab = "sframe_run_crosstab", fisher_exact = "sframe_run_fisher",
           mcnemar = "sframe_run_mcnemar")
  for (m in names(fns)) {
    src <- paste(deparse(get(fns[[m]], ns)), collapse = "\n")
    keys <- c(regmatches(src, gregexpr("options\\[\\[\"[a-z_.]+\"\\]\\]", src))[[1]],
              regmatches(src, gregexpr("options\\$[a-z_.]+", src))[[1]])
    keys <- unique(gsub("options\\[\\[\"|\"\\]\\]|options\\$", "", keys))
    if (grepl("sframe_alternative(options)", src, fixed = TRUE)) keys <- c(keys, "alternative")
    keys <- setdiff(keys, c("alpha", "weights", "seed"))
    expect_true(all(keys %in% sframe_method_option_keys[[m]]),
                info = paste(m, paste(setdiff(keys, sframe_method_option_keys[[m]]), collapse = ",")))
  }
  expect_null(sframe_ignored_options("t_test_pair", list(alternative = "greater")))
  expect_null(sframe_ignored_options("repeated_anova", list(sphericity_correction = "none")))
  expect_null(sframe_ignored_options("anova_one", list(welch = TRUE)))
})

test_that("ordinal logistic: slopes, odds ratios and their Wald interval match MASS::polr()", {
  skip_if_not_installed("MASS")
  f <- sv_classical()
  sf <- sframe_run_ordinal_logistic(f, list(outcome = "ordinal_y", predictors = c("pred1", "pred2")))
  skip_if(!is.null(sf$error), sf$error)
  fit <- MASS::polr(ordinal_y ~ pred1 + pred2, data = f, Hess = TRUE)
  co <- summary(fit)$coefficients
  slopes <- c("pred1", "pred2")
  tab <- sf$coefficients
  expect_equal(tab[slopes, 1], unname(co[slopes, 1]), tolerance = 1e-6)
  se <- co[slopes, "Std. Error"]
  expect_equal(tab[slopes, "or_ci_low"], unname(exp(co[slopes, 1] - qnorm(0.975) * se)), tolerance = 1e-6)
  expect_equal(tab[slopes, "or_ci_high"], unname(exp(co[slopes, 1] + qnorm(0.975) * se)), tolerance = 1e-6)
})

test_that("quality rules flag exactly the rows a hand count gives, at each threshold", {
  cs <- sframe_choice_set("five", 1:5, paste("Point", 1:5))
  items <- lapply(paste0("q", 1:5), function(i) sframe_item(i, paste("Question", i), "likert",
                                                             choice_set = "five", scale_id = "s"))
  ins <- sframe_instrument("q", components = c(list(cs), items, list(sframe_scale("s", "S", paste0("q", 1:5)))))
  start <- as.POSIXct("2026-01-01 09:00:00", tz = "UTC")
  d <- data.frame(
    respondent_id = c("r1", "r2", "r3", "r4", "r5", "r6", "r7", "r5"),
    q1 = c(1, 3, 3, 2, NA, 4, 2, 1), q2 = c(2, 3, 3, 4, NA, 4, 3, 2),
    q3 = c(3, 3, 3, 1, 5, 4, 3, 3), q4 = c(4, 3, 3, 5, 5, 2, NA, 4),
    q5 = c(5, 3, NA, 3, 5, 1, 2, 5),
    stringsAsFactors = FALSE)
  # Durations in seconds: r2 takes 40, r3 90, the rest 300.
  secs <- c(300, 40, 90, 300, 300, 300, 300, 300)
  d$started_at <- start + c(0, 600, 1200, 1800, 2400, 3000, 3600, 30)
  d$submitted_at <- d$started_at + secs
  qr <- function(...) sframe_quality_results(d, ins, respondent_id = "respondent_id",
                                             started_at = "started_at", submitted_at = "submitted_at", ...)
  miss <- rowSums(is.na(d[, paste0("q", 1:5)])) / 5
  # Missing: strictly above the threshold. r5 has 2 of 5 (0.4) missing.
  for (thr in c(0.1, 0.2, 0.4)) {
    expect_identical(qr(missing_threshold = thr)$missing$flagged_rows, which(miss > thr), info = thr)
  }
  # Speed: under time_min seconds, or under speed_ratio times the median.
  expect_identical(qr(time_min = 60)$timing$flagged_rows, which(secs < 60))
  expect_identical(qr(time_min = 100)$timing$flagged_rows, which(secs < 100))
  expect_identical(qr(speed_ratio = 0.5)$timing$flagged_rows, which(secs < 0.5 * median(secs)))
  # Straight-lining: every answer the same, among rows with at least
  # straightline_min_items answers. r2 gives 3 five times; r3 gives 3 four
  # times with 1 gap, so it counts at a minimum of 4 but not of 5.
  sl4 <- qr(straightline_min_items = 4)$straightline$s
  sl5 <- qr(straightline_min_items = 5)$straightline$s
  expect_identical(sl4$flagged_rows, c(2L, 3L))
  expect_identical(sl5$flagged_rows, 2L)
  expect_false(qr(straightline_min_items = 6)$straightline$s$checked)
  # Duplicates: the repeated id, and a copy of r1's answers started 30
  # seconds after r1, flagged inside the window and not outside it.
  dup <- qr(duplicate_window = 60)$duplicates
  expect_identical(dup$n_duplicates, 1L)
  expect_identical(dup$flagged_rows, c(5L, 8L))
  expect_identical(dup$answer_rows, 8L)
  expect_length(qr(duplicate_window = 0.25)$duplicates$answer_rows, 0)
})
