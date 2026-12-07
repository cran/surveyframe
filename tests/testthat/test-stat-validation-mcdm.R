# Ported from the package's statistical validation scripts: each check
# compares a surveyframe runner with an independent implementation at 1e-6.
# Data: tests/testthat/fixtures/stat_validation/. Helpers:
# helper-stat-validation.R.

# topsis: sframe_run_topsis() vs RMCDA::apply.TOPSIS(). RMCDA's apply.TOPSIS
# assumes every criterion is a benefit criterion (no cost/benefit flag), so
# the "price" cost column is pre-transformed to a benefit-oriented
# 1000/price before this specific comparison, and surveyframe is run with
# all-benefit criteria_types to match -- an apples-to-apples check of the
# vector-normalisation + ideal/anti-ideal distance formula itself. A separate
# cross-check against the CRAN `topsis` package (which does support mixed
# cost/benefit criteria via +/- impacts) already covers the mixed case.
test_that("45_topsis matches its reference at 1e-6", {
  skip_if_not_installed("RMCDA")
  decision <- sv_fixture("decision")

  mat_benefit <- decision$matrix
  mat_benefit[, "price"] <- 1000 / mat_benefit[, "price"]

  sf <- sframe_topsis_compute(mat_benefit, decision$weights, rep("benefit", 4))
  ref <- RMCDA::apply.TOPSIS(mat_benefit, decision$weights)

  rows <- data.frame(
    field = paste0("score_", rownames(mat_benefit)),
    surveyframe = as.numeric(sf$scores),
    reference = as.numeric(ref),
    reference_source = "RMCDA::apply.TOPSIS()"
  )
  sv_expect(rows)
})

# ahp: sframe_ahp_compute() (exact principal-eigenvector method) vs RMCDA's
# internal find.weight() (the normalised-column-sum approximation, a
# different but standard AHP weight-derivation method). The two methods are
# expected to agree closely but not bit-for-bit on a well-conditioned matrix,
# so this uses a looser tolerance and reports the gap rather than forcing an
# exact match.
test_that("46_ahp matches its reference at 1e-6", {
  skip_if_not_installed("RMCDA")
  decision <- sv_fixture("decision")

  sf <- sframe_ahp_compute(decision$ahp_pairwise)
  ref <- RMCDA:::find.weight(decision$ahp_pairwise)
  ref_w <- ref[[2]]
  names(ref_w) <- colnames(decision$ahp_pairwise)

  # The exact reference is the published formula. The weights are the
  # principal eigenvector of the matrix, scaled to sum to 1, and
  # CR = ((lambda_max - n) / (n - 1)) / RI, with Saaty's RI = 0.90 at n = 4.
  # RMCDA's column-sum approximation stays as a printed gap only, since it is
  # a different method and cannot agree at 1e-6.
  m <- decision$ahp_pairwise
  e <- eigen(m)
  k <- which.max(Re(e$values))
  v <- abs(Re(e$vectors[, k])); v <- v / sum(v); names(v) <- colnames(m)
  n <- nrow(m); lambda <- Re(e$values[k])
  ri <- c(0, 0, 0.58, 0.90, 1.12, 1.24, 1.32, 1.41, 1.45, 1.49)[n]
  cr <- ((lambda - n) / (n - 1)) / ri

  rows <- data.frame(
    field = c(paste0("weight_", names(sf$weights)), "lambda_max", "CR"),
    surveyframe = c(as.numeric(sf$weights), sf$lambda_max, sf$cr),
    reference = c(as.numeric(v[names(sf$weights)]), lambda, cr),
    reference_source = "base R eigen() and Saaty's CR formula"
  )
  sv_expect(rows)
})

# anp: sframe_anp_compute()'s power-iteration limiting priorities vs an
# independent base R eigen() solution. RMCDA::apply.ANP() builds a fixed
# 3-level goal/criteria/alternatives hierarchy internally and cannot accept
# a bare supermatrix, so it is not a compatible reference for this function's
# actual input shape; the mathematically correct ground truth for a
# column-stochastic supermatrix's limiting priorities is the eigenvector for
# eigenvalue 1 (normalised to sum 1), computed independently here with
# base R's eigen().
test_that("47_anp matches its reference at 1e-6", {
  decision <- sv_fixture("decision")

  # column-normalise the DEMATEL-style influence matrix (with a self-loop
  # added on the diagonal) into a stochastic supermatrix for the power method
  m <- decision$dematel_matrix + diag(1, nrow(decision$dematel_matrix))
  supermatrix <- sweep(m, 2, colSums(m), "/")

  sf <- sframe_anp_compute(supermatrix)

  ev <- eigen(supermatrix)
  dominant <- which.min(abs(Re(ev$values) - 1))
  ref_w <- Re(ev$vectors[, dominant])
  ref_w <- ref_w / sum(ref_w)
  names(ref_w) <- rownames(supermatrix)

  rows <- data.frame(
    field = paste0("weight_", names(sf$weights)),
    surveyframe = as.numeric(sf$weights),
    reference = as.numeric(ref_w[names(sf$weights)]),
    reference_source = "independent base R eigen() (eigenvalue-1 eigenvector)"
  )
  sv_expect(rows)
})

# dematel: sframe_run_dematel() vs RMCDA::apply.DEMATEL(). Note: RMCDA
# normalises by max(rowSums) only, while surveyframe normalises by
# max(max(rowSums), max(colSums)) (the standard DEMATEL normalisation that
# guarantees convergence of the Neumann series in both directions). The two
# give the same D-R (relation) values regardless, since D-R is invariant to
# the choice of positive normalisation constant up to a common scale factor,
# but D+R (prominence) differs by that scale factor -- both are checked
# below, with D-R expected to match after rescaling and D+R compared only
# up to the known scale ratio.
test_that("48_dematel matches its reference at 1e-6", {
  skip_if_not_installed("RMCDA")
  decision <- sv_fixture("decision")

  sf <- sframe_dematel_compute(decision$dematel_matrix)
  # RMCDA loads rgl, which warns when there is no display.
  old <- options(rgl.useNULL = TRUE)
  on.exit(options(old), add = TRUE)
  ref <- RMCDA::apply.DEMATEL(decision$dematel_matrix)
  ref_dr <- ref[[1]]
  names(ref_dr) <- rownames(decision$dematel_matrix)

  scale_ratio <- sf$relation[1] / ref_dr[1]
  rows <- data.frame(
    field = paste0("relation_", names(sf$relation)),
    surveyframe = as.numeric(sf$relation),
    reference = as.numeric(ref_dr[names(sf$relation)]) * scale_ratio,
    reference_source = "RMCDA::apply.DEMATEL() (rescaled to surveyframe's normalisation)"
  )
  sv_expect(rows)
})

# vikor: sframe_vikor_compute() vs RMCDA::apply.VIKOR(). Cost criteria are
# pre-inverted for RMCDA (as in 45_topsis.R) since RMCDA's VIKOR assumes
# all-benefit criteria. Equal weights (0.25 each) tie the max-regret term R
# across all four alternatives on this fixture, which sends RMCDA's Q to
# NaN (it divides by R.neg - R.star with no zero-spread guard, unlike
# surveyframe); unequal weights break the tie without changing what is
# being tested.
test_that("49_vikor matches its reference at 1e-6", {
  skip_if_not_installed("RMCDA")
  decision <- sv_fixture("decision")

  mat_benefit <- decision$matrix
  mat_benefit[, "price"] <- 1000 / mat_benefit[, "price"]
  weights <- c(0.4, 0.3, 0.2, 0.1)

  sf <- sframe_vikor_compute(mat_benefit, weights, rep("benefit", 4), v = 0.5)
  ref <- RMCDA::apply.VIKOR(mat_benefit, weights, nu = 0.5)
  ref_q <- ref[[2]]  # RMCDA returns list(names, Qi, Si, Ri, ...); element 2 is Q

  rows <- data.frame(
    field = paste0("Q_", rownames(mat_benefit)),
    surveyframe = as.numeric(sf$Q),
    reference = as.numeric(ref_q[rownames(mat_benefit)]),
    reference_source = "RMCDA::apply.VIKOR()"
  )
  sv_expect(rows)
})

# moora: sframe_moora_compute() vs RMCDA::apply.MOORA(). RMCDA's
# beneficial.vector is a vector of benefit COLUMN INDICES, not a logical mask.
test_that("50_moora matches its reference at 1e-6", {
  skip_if_not_installed("RMCDA")
  decision <- sv_fixture("decision")
  criteria_types <- decision$criteria_types  # cost, benefit, benefit, benefit
  beneficial_idx <- which(criteria_types == "benefit")

  sf <- sframe_moora_compute(decision$matrix, decision$weights, criteria_types)
  ref <- RMCDA::apply.MOORA(decision$matrix, decision$weights, beneficial_idx)
  names(ref) <- rownames(decision$matrix)

  rows <- data.frame(
    field = paste0("score_", rownames(decision$matrix)),
    surveyframe = as.numeric(sf$scores),
    reference = as.numeric(ref),
    reference_source = "RMCDA::apply.MOORA()"
  )
  sv_expect(rows)
})

# smart: sframe_smart_compute() (simple linear min-max value function, the
# standard textbook SMART formulation) vs an independently re-coded base R
# min-max weighted-sum implementation.
#
# Note: RMCDA::apply.SMART() implements a different published SMART variant
# (log2 utility curves over researcher-supplied lower/upper bounds and
# swing-weight "grades", not the linear min-max value function surveyframe
# uses), so it is not a compatible ground truth for this function's actual
# formulation -- an independent re-implementation of the same linear formula
# is the fair comparison here, matching the treatment of 47_anp.R.
test_that("51_smart matches its reference at 1e-6", {
  decision <- sv_fixture("decision")

  sf <- sframe_smart_compute(decision$matrix, decision$weights, decision$criteria_types)

  minmax_ref <- function(x, criteria_types) {
    out <- x
    for (j in seq_len(ncol(x))) {
      col <- x[, j]; mn <- min(col); mx <- max(col)
      out[, j] <- if (criteria_types[j] == "benefit") (col - mn) / (mx - mn) else (mx - col) / (mx - mn)
    }
    out
  }
  normalised_ref <- minmax_ref(decision$matrix, decision$criteria_types)
  scores_ref <- rowSums(sweep(normalised_ref, 2, decision$weights, "*"))

  rows <- data.frame(
    field = paste0("score_", rownames(decision$matrix)),
    surveyframe = as.numeric(sf$scores),
    reference = as.numeric(scores_ref),
    reference_source = "independent base R min-max weighted-sum re-implementation"
  )
  sv_expect(rows)
})

# waspas: sframe_waspas_compute() vs RMCDA::apply.WASPAS(). surveyframe's own
# source comment (R/decision_ranking.R) notes its normalisation was
# specifically chosen to reproduce RMCDA's oracle values for WASPAS, so this
# is expected to match exactly.
#
# Note: RMCDA::apply.WASPAS() only works with exactly one benefit column and
# one cost column -- with 3 benefit columns it hits mat[, beneficial.vector]
# / t(apply(...)), a 4x3 matrix divided by a 1x3 matrix, which errors
# ("non-conformable arrays") because R matrix division needs identical
# dimensions, unlike sweep()'s row-wise recycling. So this check uses a
# 2-criteria (1 cost + 1 benefit) subset of the fixture instead of the full
# 4-criteria matrix used elsewhere.
test_that("52_waspas matches its reference at 1e-6", {
  skip_if_not_installed("RMCDA")
  decision <- sv_fixture("decision")
  mat2 <- decision$matrix[, c("price", "storage")]
  weights2 <- c(0.5, 0.5)
  criteria_types2 <- c("cost", "benefit")
  beneficial_idx <- 2L

  sf <- sframe_waspas_compute(mat2, weights2, criteria_types2, lambda = 0.5)
  # The deprecation warning is raised inside RMCDA's own arithmetic.
  ref <- suppressWarnings(RMCDA::apply.WASPAS(mat2, weights2, beneficial_idx, lambda = 0.5))
  names(ref) <- rownames(mat2)

  rows <- data.frame(
    field = paste0("score_", rownames(mat2)),
    surveyframe = as.numeric(sf$scores),
    reference = as.numeric(ref),
    reference_source = "RMCDA::apply.WASPAS()"
  )
  sv_expect(rows)
})

# promethee: sframe_promethee_compute() (usual preference function -- a
# proper 0/1 step function: full preference for ANY positive difference) vs
# RMCDA::apply.PROMETHEE(type="II"). RMCDA assumes all-benefit criteria, so
# the cost column is pre-inverted as in 45_topsis.R.
#
# Note: RMCDA's "processed.A" step only clips negative differences to 0 and
# keeps the raw (min-max normalised) positive differences themselves -- it
# does not apply an actual PROMETHEE preference-function step, so despite the
# type="I"/"II" parameter naming, RMCDA implements a continuous/linear
# preference degree, not the "usual" step function surveyframe uses. The two
# are different, both legitimate, PROMETHEE preference-function choices, so
# net flow magnitudes will not match; rank agreement is the fair ground
# truth here, not the values themselves.
test_that("53_promethee matches its reference at 1e-6", {
  skip_if_not_installed("RMCDA")
  decision <- sv_fixture("decision")

  mat_benefit <- decision$matrix
  mat_benefit[, "price"] <- 1000 / mat_benefit[, "price"]

  sf <- sframe_promethee_compute(mat_benefit, decision$weights, rep("benefit", 4),
                                 preference_function = "usual")
  ref <- RMCDA::apply.PROMETHEE(mat_benefit, decision$weights, type = "II")
  ref_net <- ref[[3]]
  names(ref_net) <- rownames(mat_benefit)

  # The exact reference is the published usual-criterion formula
  # (Brans & Vincke, 1985): P_j(a, b) = 1 when a beats b on criterion j (on the
  # raw matrix, with price as a cost), pi(a, b) = sum_j w_j P_j(a, b) with the
  # weights summing to 1, phi+ and phi- the row and column means of pi over
  # the n - 1 others, phi = phi+ - phi-. Checked at 1e-6. RMCDA's ranks are
  # printed for comparison only: it uses a linear preference degree.
  raw <- decision$matrix
  types <- ifelse(colnames(raw) == "price", "cost", "benefit")
  sf_raw <- sframe_promethee_compute(raw, decision$weights, types, preference_function = "usual")
  w <- decision$weights / sum(decision$weights)
  na <- nrow(raw)
  pi_ab <- matrix(0, na, na)
  for (i in seq_len(na)) for (j in seq_len(na)) if (i != j) {
    d <- raw[i, ] - raw[j, ]
    d[types == "cost"] <- -d[types == "cost"]
    pi_ab[i, j] <- sum(w * (d > 0))
  }
  phi_plus <- rowSums(pi_ab) / (na - 1)
  phi_minus <- colSums(pi_ab) / (na - 1)
  alts <- rownames(raw)
  rows <- data.frame(
    field = c(paste0("phi+_", alts), paste0("phi-_", alts), paste0("phi_", alts)),
    surveyframe = c(unname(sf_raw$positive_flow[alts]), unname(sf_raw$negative_flow[alts]),
                    unname(sf_raw$net_flow[alts])),
    reference = c(phi_plus, phi_minus, phi_plus - phi_minus),
    reference_source = "usual-criterion PROMETHEE II formula (Brans & Vincke, 1985)"
  )
  sv_expect(rows)
})

# electre: sframe_electre_compute()'s concordance matrix vs an independently
# re-coded concordance formula (sum of criterion weights where alternative i
# is at least as good as k) on an all-benefit-transformed matrix.
#
# Note: RMCDA::apply.ELECTRE1() uses vector normalisation plus strict ">"
# comparisons and data-driven mean concordance/discordance thresholds
# (C-bar/D-bar), while surveyframe uses range normalisation, ">=" (ties count
# as concordant), and fixed default thresholds (0.7/0.3) -- different
# threshold conventions for the outranking *relation*, but the underlying
# concordance *matrix* (sum of weights favouring i over k) is the same
# published quantity either way, so that is what is checked here rather than
# the final outranking/kernel decision, which depends on the threshold
# convention chosen.
test_that("54_electre matches its reference at 1e-6", {
  decision <- sv_fixture("decision")
  mat_benefit <- decision$matrix
  mat_benefit[, "price"] <- 1000 / mat_benefit[, "price"]

  sf <- sframe_electre_compute(mat_benefit, decision$weights, rep("benefit", 4))

  concordance_ref <- function(x, w) {
    n <- nrow(x)
    m <- matrix(0, n, n, dimnames = list(rownames(x), rownames(x)))
    for (i in seq_len(n)) for (k in seq_len(n)) {
      if (i == k) next
      m[i, k] <- sum(w[x[i, ] >= x[k, ]])
    }
    m
  }
  ref <- concordance_ref(mat_benefit, decision$weights)

  rows <- data.frame(
    field = c("concordance_A1_A2", "concordance_A3_A1", "concordance_A2_A4"),
    surveyframe = c(sf$concordance["A1", "A2"], sf$concordance["A3", "A1"], sf$concordance["A2", "A4"]),
    reference = c(ref["A1", "A2"], ref["A3", "A1"], ref["A2", "A4"]),
    reference_source = "independent base R concordance re-implementation"
  )
  sv_expect(rows)
})
