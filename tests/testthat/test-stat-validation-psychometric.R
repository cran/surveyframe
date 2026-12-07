# Ported from the package's statistical validation scripts: each check
# compares a surveyframe runner with an independent implementation at 1e-6.
# Data: tests/testthat/fixtures/stat_validation/. Helpers:
# helper-stat-validation.R.

# reliability_alpha: sframe_reliability_results(omega=FALSE) vs psych::alpha() and
# jmv::reliability() (jamovi's actual engine) on the same 4-item scale.
#
# Note: psych::alpha()'s *default* (use = "pairwise") disagrees with both
# surveyframe and jmv because surveyframe uses listwise deletion (n = 109
# complete cases here, not all 150 rows). That is a missing-data-handling
# difference, not a bug -- psych::alpha(f1, use = "complete.obs") agrees
# with surveyframe exactly, which is the fair comparison used below.
test_that("07_reliability_alpha matches its reference at 1e-6", {
  skip_if_not_installed("psych")
  instrument <- sv_fixture("instrument")
  scale_items <- sv_fixture("scale_items")
  f1 <- scale_items[, c("i1", "i2", "i3", "i4")]

  sf <- sframe_reliability_results(scale_items, instrument, scales = "F1", omega = FALSE)$F1
  ref <- suppressWarnings(psych::alpha(f1, use = "complete.obs"))

  rows <- data.frame(
    field = c("alpha", "alpha (jmv)"),
    surveyframe = c(sf$alpha, sf$alpha),
    reference = c(unname(ref$total$raw_alpha), NA),
    reference_source = c("psych::alpha()", "jmv::reliability()")
  )

  if (requireNamespace("jmv", quietly = TRUE)) {
    jr <- jmv::reliability(f1, vars = colnames(f1))
    jt <- jr$scale$asDF
    rows$reference[2] <- jt$alpha
  }
  sv_expect(rows)
})

# reliability_omega: sframe_reliability_results(omega=TRUE) vs psych::omega()
# (listwise-complete cases, matching surveyframe's deletion rule).
test_that("08_reliability_omega matches its reference at 1e-6", {
  skip_if_not_installed("psych")
  instrument <- sv_fixture("instrument")
  scale_items <- sv_fixture("scale_items")
  f1 <- scale_items[complete.cases(scale_items[, c("i1", "i2", "i3", "i4")]),
                    c("i1", "i2", "i3", "i4")]

  sf <- sframe_reliability_results(scale_items, instrument, scales = "F1", alpha = FALSE)$F1
  ref <- suppressWarnings(psych::omega(f1, nfactors = 1, plot = FALSE))

  rows <- data.frame(
    field = c("omega_t"),
    surveyframe = c(sf$omega_t),
    reference = c(unname(ref$omega.tot)),
    reference_source = "psych::omega()"
  )
  sv_expect(rows)
})

# item_diagnostics: sframe_item_results()$item_rest_r vs psych::alpha()$item.stats$r.drop
# (the standard corrected item-total / item-rest correlation).
#
# *** GENUINE BUG FOUND, not a tolerance/config mismatch ***
# sframe_item_results() in R/psychometrics.R computes:
#     item_rest <- cor(vals, total_score - vals)
# where total_score is rowMeans() of ALL items (a MEAN, not a sum). So
# total_score - vals is NOT "the rest of the items summed" -- for a 4-item
# scale it equals (1/4)*rest_sum - (3/4)*vals, a quantity dominated by the
# item's own negative coefficient. The correct item-rest correlation is
# cor(vals, rowSums(other items)), which is what psych::alpha()$r.drop and
# jmv both compute. On this fixture the surveyframe formula returns a
# NEGATIVE item-rest correlation (~-0.45 to -0.54) for every one of a scale's
# 4 items despite alpha = 0.88, which is what first exposed the bug: a
# reliable scale cannot have every item negatively correlated with its rest.
# Fix: item_rest <- cor(vals, rowSums(scale_data[, setdiff(cols, col)])).
test_that("09_item_diagnostics matches its reference at 1e-6", {
  skip_if_not_installed("psych")
  instrument <- sv_fixture("instrument")
  scale_items <- sv_fixture("scale_items")
  f1 <- scale_items[complete.cases(scale_items[, c("i1", "i2", "i3", "i4")]),
                    c("i1", "i2", "i3", "i4")]

  sf <- sframe_item_results(scale_items, instrument, scales = "F1")$F1$diagnostics
  ref <- suppressWarnings(psych::alpha(f1))$item.stats$r.drop

  rows <- data.frame(
    field = paste0("item_rest_r_", sf$item_id),
    surveyframe = sf$item_rest_r,
    reference = ref,
    reference_source = "psych::alpha()$item.stats$r.drop"
  )
  sv_expect(rows)
})

# efa_readiness: sframe_efa_readiness_results()'s KMO/Bartlett vs psych::KMO()/psych::cortest.bartlett()
# called directly (sframe_efa_readiness_results() is a thin wrapper around these, so this checks
# the wrapper's data handling, not independent math).
test_that("10_efa_readiness matches its reference at 1e-6", {
  skip_if_not_installed("psych")
  instrument <- sv_fixture("instrument")
  scale_items <- sv_fixture("scale_items")
  complete_items <- scale_items[complete.cases(scale_items), ]

  sf <- sframe_efa_readiness_results(scale_items, instrument, nfactors = 3)
  ref_kmo <- suppressMessages(psych::KMO(complete_items))
  ref_bart <- psych::cortest.bartlett(cor(complete_items), n = nrow(complete_items))

  rows <- data.frame(
    field = c("KMO_MSA", "bartlett_chisq", "bartlett_p"),
    surveyframe = c(sf$kmo$MSA, sf$bartlett$chisq, sf$bartlett$p.value),
    reference = c(ref_kmo$MSA, unname(ref_bart$chisq), ref_bart$p.value),
    reference_source = "psych::KMO() / psych::cortest.bartlett()"
  )
  sv_expect(rows)
})

# efa_solution: sframe_efa_solution() vs psych::fa() called directly with the same
# extraction/rotation (surveyframe's sframe_efa_solution() wraps psych::fa()).
test_that("11_efa_solution matches its reference at 1e-6", {
  skip_if_not_installed("psych")
  instrument <- sv_fixture("instrument")
  scale_items <- sv_fixture("scale_items")
  complete_items <- scale_items[complete.cases(scale_items), ]

  sf <- sframe_efa_solution(scale_items, instrument, items = colnames(scale_items), nfactors = 3)
  ref <- suppressMessages(psych::fa(complete_items, nfactors = 3, rotate = "oblimin", fm = "minres"))

  rows <- data.frame(
    field = paste0("communality_", names(sf$communalities)),
    surveyframe = as.numeric(sf$communalities),
    reference = unname(ref$communality[names(sf$communalities)]),
    reference_source = "psych::fa()"
  )
  sv_expect(rows)
})

# htmt: sframe_henseler_htmt() vs an independently re-coded implementation of
# the published Henseler et al. (2015) HTMT formula (mean heterotrait
# correlation / sqrt(mean monotrait_1 x mean monotrait_2)).
test_that("14_htmt matches its reference at 1e-6", {
  scale_items <- sv_fixture("scale_items")
  complete_items <- scale_items[complete.cases(scale_items), ]

  items_by_construct <- list(
    F1 = complete_items[, c("i1", "i2", "i3", "i4")],
    F2 = complete_items[, c("i5", "i6", "i7", "i8")]
  )

  sf <- sframe_henseler_htmt(items_by_construct)["F1", "F2"]

  htmt_ref <- function(a, b) {
    mono_a <- mean(abs(cor(a))[lower.tri(cor(a))])
    mono_b <- mean(abs(cor(b))[lower.tri(cor(b))])
    hetero <- mean(abs(cor(a, b)))
    hetero / sqrt(mono_a * mono_b)
  }
  ref <- htmt_ref(items_by_construct$F1, items_by_construct$F2)

  rows <- data.frame(
    field = "htmt_F1_F2", surveyframe = sf, reference = ref,
    reference_source = "independent re-implementation of Henseler et al. (2015)"
  )
  sv_expect(rows)
})
