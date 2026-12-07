# Ported from the package's statistical validation scripts: each check
# compares a surveyframe runner with an independent implementation at 1e-6.
# Data: tests/testthat/fixtures/stat_validation/. Helpers:
# helper-stat-validation.R.

# frequency: sframe_run_frequency() vs base R table()/prop.table().
test_that("01_frequency matches its reference at 1e-6", {
  fixture <- sv_fixture("classical")

  sf <- sframe_run_frequency(fixture, "group2")
  tbl <- sort(table(fixture$group2), decreasing = TRUE)
  pct <- round(prop.table(tbl) * 100, 1)

  rows <- data.frame(
    field = paste0("freq_", names(tbl)),
    surveyframe = sf$table$Frequency[match(names(tbl), sf$table$Value)],
    reference = as.integer(tbl),
    reference_source = "base R table()"
  )
  sv_expect(rows)
})

# descriptives: sframe_descriptives_results() vs base R mean/sd/median and an
# independently re-coded skewness/kurtosis (psych's default types do not
# match sframe's population-moment formula, so a fresh derivation is the
# fairer ground truth here rather than forcing a package-type match).
test_that("02_descriptives matches its reference at 1e-6", {
  fixture <- sv_fixture("classical")

  sf <- sframe_descriptives_results(fixture, variables = "x")$table
  x <- fixture$x

  skew_ref <- function(v) { m <- mean(v); s <- sd(v); mean((v - m)^3) / s^3 }
  kurt_ref <- function(v) { m <- mean(v); s <- sd(v); mean((v - m)^4) / s^4 - 3 }

  rows <- data.frame(
    field = c("mean", "sd", "median", "min", "max", "skewness", "kurtosis"),
    surveyframe = c(sf$mean, sf$sd, sf$median, sf$min, sf$max, sf$skewness, sf$kurtosis),
    reference = c(mean(x), sd(x), median(x), min(x), max(x), skew_ref(x), kurt_ref(x)),
    reference_source = "base R mean/sd/median + independent moment formula"
  )
  sv_expect(rows)
})

# scale_descriptives: sframe_run_descriptives_result() on a mean-scored scale
# vs a base R rowMeans() scale score computed independently. Since 0.4.3
# the table carries display headings (Mean, SD, Valid N).
test_that("03_scale_descriptives matches its reference at 1e-6", {
  scale_items <- sv_fixture("scale_items")

  f1_items <- scale_items[, c("i1", "i2", "i3", "i4")]
  ref_scores <- rowMeans(f1_items, na.rm = TRUE)
  ref_scores[rowSums(!is.na(f1_items)) < 4] <- NA  # min_valid = all 4, as in instrument.rds

  df <- scale_items
  df$F1 <- ref_scores
  sf <- sframe_run_descriptives_result(df, list(variables = "F1"))$table

  rows <- data.frame(
    field = c("mean", "sd", "valid_n"),
    surveyframe = c(sf$Mean, sf$SD, sf$`Valid N`),
    reference = c(mean(ref_scores, na.rm = TRUE), sd(ref_scores, na.rm = TRUE),
                  sum(!is.na(ref_scores))),
    reference_source = "base R rowMeans()"
  )
  sv_expect(rows)
})

# missing_data: sframe_missing_data_results() item-missingness vs base R colSums(is.na()).
test_that("04_missing_data matches its reference at 1e-6", {
  instrument <- sv_fixture("instrument")
  scale_items <- sv_fixture("scale_items")

  sf <- sframe_missing_data_results(scale_items, instrument)
  ref_n <- colSums(is.na(scale_items))

  rows <- data.frame(
    field = paste0("missing_n_", names(ref_n)),
    surveyframe = sf$item_missing$missing_n[match(names(ref_n), sf$item_missing$variable)],
    reference = as.integer(ref_n),
    reference_source = "base R colSums(is.na())"
  )
  sv_expect(rows)
})

# mcar: Little's MCAR test embedded in sframe_missing_data_results()$mcar vs
# naniar::mcar_test() called directly on the same items.
test_that("05_mcar matches its reference at 1e-6", {
  skip_if_not_installed("naniar")
  instrument <- sv_fixture("instrument")
  scale_items <- sv_fixture("scale_items")

  sf <- sframe_missing_data_results(scale_items, instrument)$mcar
  ref <- naniar::mcar_test(scale_items)

  rows <- data.frame(
    field = c("statistic", "df", "p_value"),
    surveyframe = c(sf$statistic, sf$df, sf$p_value),
    reference = c(ref$statistic, ref$df, ref$p.value),
    reference_source = "naniar::mcar_test()"
  )
  sv_expect(rows)
})

# quality: sframe_quality_results()'s straightlining flag for scale F1 vs a
# hand-coded straightlining check (all F1 items identical for a respondent
# who answered all of them) -- there is no external package for this survey-specific
# heuristic, so the ground truth is an independent manual recomputation.
test_that("06_quality matches its reference at 1e-6", {
  instrument <- sv_fixture("instrument")
  scale_items <- sv_fixture("scale_items")

  sf <- sframe_quality_results(scale_items, instrument)

  f1 <- scale_items[, c("i1", "i2", "i3", "i4")]
  # surveyframe's rule (0.4.x): a respondent is checked only when they answered
  # every item of the scale (min_answers = n_items), and the rate is over those
  # checked respondents, not over everyone.
  eligible <- stats::complete.cases(f1)
  ref_flagged <- which(eligible & apply(f1, 1, function(r) length(unique(r)) == 1))

  rows <- data.frame(
    field = c("n_eligible_F1", "n_flagged_F1", "flag_rate_F1"),
    surveyframe = c(sf$straightline$F1$n_eligible, length(sf$straightline$F1$flagged_rows), sf$straightline$F1$flag_rate),
    reference = c(sum(eligible), length(ref_flagged), length(ref_flagged) / sum(eligible)),
    reference_source = "hand-coded straightlining rule"
  )
  sv_expect(rows)
})
