# R/bootstrap_ci.R

# Run `expr` with a fixed RNG seed, restoring whatever state the caller had
# on exit, so seeding here does not silently reset randomness for unrelated
# code that runs afterwards. Factored out of the identical blocks that were
# already inside sframe_bootstrap_ci(), sframe_cohens_d_ci(), sframe_cramers_v_ci() and
# sframe_eta_sq_ci(), and now also used by run_analysis_plan() to make a whole plan
# run reproducible in one place rather than by threading a seed through every
# helper signature.
# The percentile interval of bootstrap replicates, recording how many were
# usable. The interval is withheld, with a reason, when fewer than 90% of
# replicates gave a finite value or every usable replicate gave the same
# value. Dropping failed replicates silently, and returning a zero-width
# interval from a collapsed distribution, both looked like a precise result.
sframe_percentile_ci <- function(boots, obs, conf.level) {
  finite <- boots[is.finite(boots)]
  out <- c(estimate = unname(obs), lower = NA_real_, upper = NA_real_)
  reason <- NULL
  if (length(finite) < 0.9 * length(boots)) {
    reason <- sprintf("%d of %d resamples gave no value",
                      length(boots) - length(finite), length(boots))
  } else if (length(unique(finite)) < 2) {
    reason <- "every resample gave the same value"
  } else {
    a <- (1 - conf.level) / 2
    ci <- stats::quantile(finite, c(a, 1 - a), names = FALSE)
    out[["lower"]] <- ci[[1]]
    out[["upper"]] <- ci[[2]]
  }
  # The level travels on the interval, so sframe_ci_string() prints 90% for
  # a 90% interval. It printed 95% for every bootstrap interval (B-04).
  attr(out, "level") <- conf.level
  attr(out, "resamples") <- length(boots)
  attr(out, "valid_resamples") <- length(finite)
  attr(out, "reason") <- reason
  out
}

sframe_with_seed <- function(seed, expr) {
  if (is.null(seed)) {
    return(force(expr))
  }
  has_state <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  old_state <- if (has_state) get(".Random.seed", envir = .GlobalEnv) else NULL
  on.exit({
    if (has_state) {
      assign(".Random.seed", old_state, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)
  # psych::fa.parallel() splits across forked mclapply() workers, whose own RNG
  # streams set.seed() cannot reach, and splits by core count. Running serially
  # keeps every draw on the parent's seeded stream and the answer machine
  # independent.
  old_cores <- getOption("mc.cores")
  on.exit({
    if (is.null(old_cores)) {
      options(mc.cores = NULL)
    } else {
      options(mc.cores = old_cores)
    }
  }, add = TRUE)
  options(mc.cores = 1L)

  set.seed(seed)
  force(expr)
}

# Percentile bootstrap confidence intervals for effect sizes. Base R only:
# these helpers back the CI keys the analysis-plan runners attach to their
# results, and v0.4's small-sample methods reuse sframe_bootstrap_ci() directly.

#' Percentile bootstrap confidence interval for a statistic
#'
#' Resamples `x` with replacement `R` times, applies `FUN` to each resample
#' and returns the percentile interval of the resampled statistics together
#' with the observed value.
#'
#' @param x A numeric vector.
#' @param FUN A function of one vector returning a single number. Defaults
#'   to [stats::median()].
#' @param R Integer. Number of bootstrap resamples. Defaults to 5000, the count surveyframe uses for every bootstrap.
#' @param conf.level Confidence level. Defaults to 0.95.
#' @param seed Integer or NULL. When supplied, sets the random seed so the
#'   interval is reproducible.
#'
#' @return A named numeric vector: `estimate`, `lower`, `upper`, with
#'   attributes `resamples`, `valid_resamples` and, when the interval is
#'   withheld, `reason`. The bounds are `NA` when fewer than 90% of resamples
#'   give a value, or when every resample gives the same value, since neither
#'   leaves a sampling distribution to read. They
#'   are also `NA` when `x` has fewer than 3 finite values.
#' @export
#' @seealso [sframe_cohens_d_ci()], [sframe_cramers_v_ci()], [sframe_eta_sq_ci()]
#'
#' @examples
#' sframe_bootstrap_ci(mtcars$mpg, seed = 42)
#' sframe_bootstrap_ci(mtcars$mpg, FUN = mean, conf.level = 0.90, seed = 42)
#' @family Confidence interval functions
sframe_bootstrap_ci <- function(x, FUN = stats::median, R = 5000,
                         conf.level = 0.95, seed = NULL) {
  if (!is.null(seed)) {
    # set.seed() mutates the global RNG stream; restore whatever state the
    # caller had on exit so an opt-in, reproducible seed here does not
    # silently reset randomness for unrelated code that runs afterwards.
    has_state <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
    old_state <- if (has_state) get(".Random.seed", envir = .GlobalEnv) else NULL
    on.exit({
      if (has_state) {
        assign(".Random.seed", old_state, envir = .GlobalEnv)
      } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
        rm(".Random.seed", envir = .GlobalEnv)
      }
    }, add = TRUE)
    set.seed(seed)
  }
  x <- x[is.finite(x)]
  obs <- if (length(x) > 0) FUN(x) else NA_real_
  if (length(x) < 3) {
    return(c(estimate = unname(obs), lower = NA_real_, upper = NA_real_))
  }
  boots <- replicate(R, FUN(sample(x, replace = TRUE)))
  sframe_percentile_ci(boots, obs, conf.level)
}

#' Bootstrap confidence interval for Cohen's d
#'
#' Percentile bootstrap for the standardised mean difference between 2
#' independent groups. The difference is signed, the mean of `x` minus the
#' mean of `y`, so the interval can include zero. Each resample draws within
#' each group, preserving the group sizes.
#'
#' @param x,y Numeric vectors, 1 per group.
#' @param R Integer. Number of bootstrap resamples. Defaults to 5000, the count surveyframe uses for every bootstrap.
#' @param conf.level Confidence level. Defaults to 0.95.
#' @param seed Integer or NULL. When supplied, sets the random seed.
#'
#' @return A named numeric vector: `estimate`, `lower`, `upper`, with
#'   attributes `resamples`, `valid_resamples` and, when the interval is
#'   withheld, `reason`. The bounds are `NA` when fewer than 90% of resamples
#'   give a value, or when every resample gives the same value, since neither
#'   leaves a sampling distribution to read. They
#'   are also `NA` when either group has fewer than 3 finite values.
#' @export
#' @seealso [sframe_bootstrap_ci()]
#'
#' @examples
#' sframe_cohens_d_ci(mtcars$mpg[mtcars$am == 1], mtcars$mpg[mtcars$am == 0],
#'             seed = 42)
#' @family Confidence interval functions
sframe_cohens_d_ci <- function(x, y, R = 5000, conf.level = 0.95, seed = NULL) {
  if (!is.null(seed)) {
    # set.seed() mutates the global RNG stream; restore whatever state the
    # caller had on exit so an opt-in, reproducible seed here does not
    # silently reset randomness for unrelated code that runs afterwards.
    has_state <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
    old_state <- if (has_state) get(".Random.seed", envir = .GlobalEnv) else NULL
    on.exit({
      if (has_state) {
        assign(".Random.seed", old_state, envir = .GlobalEnv)
      } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
        rm(".Random.seed", envir = .GlobalEnv)
      }
    }, add = TRUE)
    set.seed(seed)
  }
  x <- x[is.finite(x)]
  y <- y[is.finite(y)]
  obs <- sframe_cohens_d(x, y)
  if (length(x) < 3 || length(y) < 3 || is.na(obs)) {
    return(c(estimate = unname(obs), lower = NA_real_, upper = NA_real_))
  }
  boots <- replicate(R, sframe_cohens_d(sample(x, replace = TRUE),
                                        sample(y, replace = TRUE)))
  sframe_percentile_ci(boots, obs, conf.level)
}

#' Confidence interval for Cramer's V
#'
#' The noncentrality interval for the association strength in a contingency
#' table, as `effectsize::cramers_v(adjust = FALSE, alternative =
#' "two.sided")` computes it: the 2-sided interval for the noncentrality of
#' the chi-square statistic, each bound turned into V as
#' \ifelse{html}{\out{&radic;(&lambda; / (n(k &minus; 1)))}}{\eqn{\sqrt{\lambda / (n (k - 1))}}{sqrt(lambda / (n(k - 1)))}},
#' where k is the smaller of the number
#' of rows and columns. For a 2 by 2 table V equals phi. The interval reaches
#' 0 when the test is far from significant. Until 0.4.3 this was a percentile
#' bootstrap, whose resampled V is 0 or above, so an exactly independent
#' table had the interval \[0.05, 0.50\] beside V = 0.
#'
#' @param tab A contingency table (from [table()]) or a matrix of counts.
#' @param R Kept so existing calls still run. Unused since 0.4.3.
#' @param conf.level Confidence level. Defaults to 0.95.
#' @param seed Kept so existing calls still run. Unused since 0.4.3, as
#'   the interval uses no resampling.
#'
#' @return A named numeric vector: `estimate`, `lower`, `upper`, with the
#'   attributes `level` and `method` (`"noncentral chi-square"`). The bounds
#'   are `NA` when the table holds fewer than 3 observations or has fewer than
#'   2 rows or columns.
#' @export
#' @seealso [sframe_eta_sq_ci()], [sframe_bootstrap_ci()]
#'
#' @examples
#' sframe_cramers_v_ci(table(mtcars$am, mtcars$cyl))
#' @family Confidence interval functions
sframe_cramers_v_ci <- function(tab, R = 5000, conf.level = 0.95, seed = NULL) {
  tab <- as.table(as.matrix(tab))
  n <- sum(tab)
  k <- min(dim(tab)) - 1
  obs <- sframe_cramers_v(tab)
  out <- c(estimate = unname(obs), lower = NA_real_, upper = NA_real_)
  if (n < 3 || k < 1 || is.na(obs)) return(out)
  chi <- unname(suppressWarnings(stats::chisq.test(tab, correct = FALSE))$statistic)
  df <- (nrow(tab) - 1) * (ncol(tab) - 1)
  ncp <- sframe_ncp_ci(chi, function(ncp) stats::pchisq(chi, df, ncp), conf.level)
  out[c("lower", "upper")] <- pmin(1, sqrt(ncp / (n * k)))
  attr(out, "level") <- conf.level
  attr(out, "method") <- "noncentral chi-square"
  out
}

# The 2-sided interval for a noncentrality parameter: the values of lambda
# at which the observed statistic sits at the upper and lower tail. `cdf`
# gives P(statistic <= observed) at a noncentrality, decreasing in it. A
# bound is 0 when even lambda = 0 leaves the statistic inside that tail,
# which is how the interval reaches 0.
sframe_ncp_ci <- function(stat, cdf, conf.level = 0.95) {
  a <- (1 - conf.level) / 2
  bound <- function(p) {
    if (!is.finite(stat) || cdf(0) <= p) return(0)
    stats::uniroot(function(l) cdf(l) - p, c(0, max(10, stat * 2)),
                   extendInt = "downX", tol = 1e-10)$root
  }
  c(bound(1 - a), bound(a))
}

# Cramer's V (phi for 2 by 2) from a contingency table, NA when degenerate.
sframe_cramers_v <- function(tbl) {
  n <- sum(tbl)
  k <- min(nrow(tbl) - 1, ncol(tbl) - 1)
  if (n < 1 || k < 1) return(NA_real_)
  chi <- tryCatch(
    suppressWarnings(stats::chisq.test(tbl, correct = FALSE)$statistic),
    error = function(e) NA_real_
  )
  if (is.na(chi)) return(NA_real_)
  sqrt(unname(chi) / (n * k))
}

#' Confidence interval for eta squared
#'
#' The noncentrality interval for the proportion of variance in `outcome`
#' explained by `group`, as `effectsize::eta_squared(partial = FALSE,
#' alternative = "two.sided")` computes it for a one-way ANOVA: the 2-sided
#' interval for the noncentrality
#' \ifelse{html}{\out{&lambda;}}{\eqn{\lambda}{lambda}} of the F statistic, each
#' bound turned into
#' \ifelse{html}{\out{&lambda; / (&lambda; + df<sub>error</sub>)}}{\eqn{\lambda / (\lambda + df_{error})}{lambda / (lambda + df_error)}}. The interval
#' reaches 0 when the test is far from significant. Until 0.4.3 this was a
#' percentile bootstrap, whose resampled eta squared is 0 or above, so 40
#' samples with equal group means all had an interval above 0.
#'
#' @param outcome A numeric vector.
#' @param group A grouping vector of the same length.
#' @param R Kept so existing calls still run. Unused since 0.4.3.
#' @param conf.level Confidence level. Defaults to 0.95.
#' @param seed Kept so existing calls still run. Unused since 0.4.3, as
#'   the interval uses no resampling.
#'
#' @return A named numeric vector: `estimate`, `lower`, `upper`, with the
#'   attributes `level` and `method` (`"noncentral F"`). The bounds are `NA`
#'   with fewer than 3 complete observations, fewer than 2 groups or no
#'   variation within the groups.
#' @export
#' @seealso [sframe_cramers_v_ci()], [sframe_bootstrap_ci()]
#'
#' @examples
#' sframe_eta_sq_ci(mtcars$mpg, mtcars$cyl)
#' @family Confidence interval functions
sframe_eta_sq_ci <- function(outcome, group, R = 5000, conf.level = 0.95,
                      seed = NULL) {
  keep <- is.finite(suppressWarnings(as.numeric(outcome))) & !is.na(group)
  outcome <- as.numeric(outcome)[keep]
  group <- droplevels(as.factor(as.vector(group)[keep]))
  n <- length(outcome)
  obs <- sframe_eta_sq(outcome, group)
  out <- c(estimate = unname(obs), lower = NA_real_, upper = NA_real_)
  k <- nlevels(group)
  if (n < 3 || k < 2 || n <= k || is.na(obs)) return(out)
  df1 <- k - 1
  df2 <- n - k
  ss_within <- sum((outcome - stats::ave(outcome, group))^2)
  if (!is.finite(ss_within) || ss_within <= 0) return(out)
  ss_between <- sum((stats::ave(outcome, group) - mean(outcome))^2)
  f <- (ss_between / df1) / (ss_within / df2)
  ncp <- sframe_ncp_ci(f, function(ncp) stats::pf(f, df1, df2, ncp), conf.level)
  out[c("lower", "upper")] <- ncp / (ncp + df2)
  attr(out, "level") <- conf.level
  attr(out, "method") <- "noncentral F"
  out
}

# Eta squared as between-group over total sum of squares, NA when degenerate
# (a resample can collapse to one group).
sframe_eta_sq <- function(outcome, group) {
  group <- droplevels(as.factor(group))
  if (nlevels(group) < 2) return(NA_real_)
  grand <- mean(outcome)
  ss_total <- sum((outcome - grand)^2)
  if (ss_total == 0) return(NA_real_)
  means <- tapply(outcome, group, mean)
  counts <- tapply(outcome, group, length)
  ss_between <- sum(counts * (means - grand)^2)
  ss_between / ss_total
}

# Fisher-z confidence interval for a Pearson correlation. Analytic, so the
# Pearson runner does not pay for a bootstrap.
sframe_fisher_z_ci <- function(r, n, conf.level = 0.95) {
  if (is.na(r) || n < 4 || abs(r) >= 1) {
    return(c(estimate = r, lower = NA_real_, upper = NA_real_))
  }
  z <- atanh(r)
  se <- 1 / sqrt(n - 3)
  crit <- stats::qnorm(1 - (1 - conf.level) / 2)
  structure(c(estimate = r, lower = tanh(z - crit * se), upper = tanh(z + crit * se)),
            level = conf.level)
}

# " [lower, upper]" for an apa string, or "" when the interval is missing,
# so runners on degenerate data keep their 0.3.3 output.
sframe_ci_string <- function(ci) {
  if (!is.null(ci) && !is.null(attr(ci, "reason"))) {
    return(sprintf(", no bootstrap interval: %s", attr(ci, "reason")))
  }
  if (is.null(ci) || anyNA(ci[c("lower", "upper")])) return("")
  # A bare bracketed pair says nothing about what it covers, and APA asks for
  # the level. The level travels on the interval where a caller set one.
  level <- attr(ci, "level") %||% attr(ci, "conf.level") %||% 0.95
  # ", 95% CI [a, b]" reads as APA writes it: the estimate, a comma, then the
  # labelled interval. A bare bracketed pair said nothing about the level.
  sprintf(", %g%% CI [%.2f, %.2f]", 100 * level, ci[["lower"]], ci[["upper"]])
}

# --- Internal helpers backing the runners' CI keys ------------------------
# Fast recomputations of the rank-based effect sizes the runners report, so
# a 5000-resample bootstrap does not pay wilcox.test/kruskal.test overhead
# on every draw. Each mirrors the normal approximation the corresponding
# test uses (tie-corrected).

# Signed z for 2 independent groups (Mann-Whitney), tie-corrected and without
# continuity correction, positive when g1 ranks higher. The runner, its point
# estimate and every bootstrap resample use this one definition.
sframe_rank_z <- function(g1, g2) {
  n1 <- length(g1); n2 <- length(g2); n <- n1 + n2
  if (n1 < 1 || n2 < 1) return(NA_real_)
  r_all <- rank(c(g1, g2))
  U <- sum(r_all[seq_len(n1)]) - n1 * (n1 + 1) / 2
  mu <- n1 * n2 / 2
  ties <- table(r_all)
  sig2 <- n1 * n2 / 12 * ((n + 1) - sum(ties^3 - ties) / (n * (n - 1)))
  if (!is.finite(sig2) || sig2 <= 0) return(NA_real_)
  (U - mu) / sqrt(sig2)
}

# Rank effect r = z / sqrt(n) for two independent groups (Mann-Whitney),
# signed as z is, positive when g1 ranks higher.
sframe_rank_r <- function(g1, g2) {
  sframe_rank_z(g1, g2) / sqrt(length(g1) + length(g2))
}

sframe_rank_r_ci <- function(g1, g2, R = 5000, conf.level = 0.95) {
  obs <- sframe_rank_r(g1, g2)
  if (length(g1) < 3 || length(g2) < 3 || is.na(obs)) {
    return(c(estimate = unname(obs), lower = NA_real_, upper = NA_real_))
  }
  boots <- replicate(R, sframe_rank_r(sample(g1, replace = TRUE),
                                      sample(g2, replace = TRUE)))
  sframe_percentile_ci(boots, obs, conf.level)
}

# Signed z for paired differences (Wilcoxon signed rank), tie-corrected and
# without continuity correction, positive when differences are mostly
# positive. Zero differences are dropped, as the test drops them, and r
# divides by the pairs that remain.
sframe_signed_rank_z <- function(d) {
  d <- d[is.finite(d) & d != 0]
  n <- length(d)
  if (n < 2) return(NA_real_)
  r <- rank(abs(d))
  V <- sum(r[d > 0])
  mu <- n * (n + 1) / 4
  ties <- table(r)
  sig2 <- n * (n + 1) * (2 * n + 1) / 24 - sum(ties^3 - ties) / 48
  if (!is.finite(sig2) || sig2 <= 0) return(NA_real_)
  (V - mu) / sqrt(sig2)
}

# Signed-rank effect r = z / sqrt(n), n being the non-zero differences,
# positive when the differences are mostly positive.
sframe_signed_rank_r <- function(d) {
  sframe_signed_rank_z(d) / sqrt(sum(is.finite(d) & d != 0))
}

sframe_signed_rank_r_ci <- function(d, R = 5000, conf.level = 0.95) {
  obs <- sframe_signed_rank_r(d)
  if (length(d) < 3 || is.na(obs)) {
    return(c(estimate = unname(obs), lower = NA_real_, upper = NA_real_))
  }
  boots <- replicate(R, sframe_signed_rank_r(sample(d, replace = TRUE)))
  sframe_percentile_ci(boots, obs, conf.level)
}

# The H-based eta squared the Kruskal-Wallis runner reports, recomputed
# from ranks: eta2 = (H - k + 1) / (n - k), tie-corrected, floored at 0.
sframe_kw_eta_sq <- function(outcome, group) {
  group <- droplevels(as.factor(group))
  k <- nlevels(group)
  n <- length(outcome)
  if (k < 2 || n <= k) return(NA_real_)
  r <- rank(outcome)
  Rj <- tapply(r, group, sum)
  nj <- tapply(r, group, length)
  H <- 12 / (n * (n + 1)) * sum(Rj^2 / nj) - 3 * (n + 1)
  ties <- table(r)
  corr <- 1 - sum(ties^3 - ties) / (n^3 - n)
  # With every value tied there is no rank variation, so H is undefined.
  if (!is.finite(corr) || corr <= 0) return(NA_real_)
  H <- H / corr
  max(0, (H - k + 1) / (n - k))
}

sframe_kw_eta_sq_ci <- function(outcome, group, R = 5000, conf.level = 0.95,
                                seed = NULL) {
  if (!is.null(seed)) {
    return(sframe_with_seed(seed, sframe_kw_eta_sq_ci(outcome, group, R,
                                                      conf.level)))
  }
  group <- as.factor(group)
  n <- length(outcome)
  obs <- sframe_kw_eta_sq(outcome, group)
  if (n < 3 || is.na(obs)) {
    return(c(estimate = unname(obs), lower = NA_real_, upper = NA_real_))
  }
  boots <- replicate(R, {
    idx <- sample.int(n, replace = TRUE)
    sframe_kw_eta_sq(outcome[idx], group[idx])
  })
  sframe_percentile_ci(boots, obs, conf.level)
}

# Bootstrap CI for Spearman and Kendall correlations by resampling pairs.
sframe_cor_boot_ci <- function(x, y, method, R = 5000, conf.level = 0.95) {
  n <- length(x)
  obs <- suppressWarnings(stats::cor(x, y, method = method))
  if (n < 4 || is.na(obs)) {
    return(c(estimate = unname(obs), lower = NA_real_, upper = NA_real_))
  }
  boots <- replicate(R, {
    idx <- sample.int(n, replace = TRUE)
    suppressWarnings(stats::cor(x[idx], y[idx], method = method))
  })
  sframe_percentile_ci(boots, obs, conf.level)
}
