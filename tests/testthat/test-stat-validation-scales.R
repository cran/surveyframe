# The scale and validity numbers surveyframe
# computes itself, against psych, semTools or the published formula, on
# psych::bfi (with its reverse-keyed items and missing answers) and
# lavaan::HolzingerSwineford1939, at 1e-6.

sv_bfi <- function() {
  d <- psych::bfi[, 1:25]
  keys <- list(A = paste0("A", 1:5), C = paste0("C", 1:5), E = paste0("E", 1:5),
               N = paste0("N", 1:5), O = paste0("O", 1:5))
  rev <- c("A1", "C4", "C5", "E1", "E2", "O2", "O5")
  cs <- sframe_choice_set("six", 1:6, paste("Point", 1:6))
  items <- lapply(names(d), function(i) {
    sframe_item(i, paste("Item", i), "likert", choice_set = "six",
                scale_id = substr(i, 1, 1), reverse = i %in% rev)
  })
  scales <- lapply(names(keys), function(k) {
    sframe_scale(k, k, keys[[k]], reverse_items = intersect(keys[[k]], rev))
  })
  ins <- sframe_instrument("bfi", components = c(list(cs), items, scales))
  # Each scale's items, reverse-keyed ones as 7 - x, gaps kept.
  oriented <- lapply(keys, function(k) {
    m <- d[, k]
    for (i in intersect(k, rev)) m[[i]] <- 7 - m[[i]]
    m
  })
  list(data = d, instrument = ins, keys = keys, oriented = oriented)
}

test_that("alpha, its Feldt interval, alpha if deleted and omega match psych on bfi", {
  skip_if_not_installed("psych")
  b <- sv_bfi()
  rr <- sframe_reliability_results(b$data, b$instrument)
  for (j in seq_along(b$keys)) {
    k <- names(b$keys)[j]
    m <- b$oriented[[k]]
    m <- m[complete.cases(m), ]
    a <- psych::alpha(m, check.keys = FALSE, warnings = FALSE)
    o <- suppressWarnings(suppressMessages(psych::omega(m, nfactors = 1, plot = FALSE)))
    ci <- psych::alpha.ci(a$total$raw_alpha, nrow(m), ncol(m), p.val = 0.05)
    expect_identical(rr[[j]]$n, nrow(m))
    expect_equal(rr[[j]]$alpha, a$total$raw_alpha, tolerance = 1e-6, info = k)
    expect_equal(rr[[j]]$alpha_std, a$total$std.alpha, tolerance = 1e-6, info = k)
    expect_equal(unname(rr[[j]]$alpha_if_deleted), a$alpha.drop$raw_alpha, tolerance = 1e-6, info = k)
    expect_equal(as.numeric(rr[[j]]$alpha_ci), unname(unlist(ci[c("lower.ci", "upper.ci")])),
                 tolerance = 1e-6, info = k)
    expect_equal(rr[[j]]$omega_t, o$omega.tot, tolerance = 1e-6, info = k)
    expect_equal(rr[[j]]$omega_h, o$omega_h, tolerance = 1e-6, info = k)
  }
})

test_that("item-rest correlations of reverse-keyed scales match psych's r.drop", {
  skip_if_not_installed("psych")
  b <- sv_bfi()
  ir <- sframe_item_results(b$data, b$instrument)
  for (k in names(b$keys)) {
    m <- b$oriented[[k]]
    m <- m[complete.cases(m), ]
    a <- psych::alpha(m, check.keys = FALSE, warnings = FALSE)
    expect_equal(ir[[k]]$diagnostics$item_rest_r, a$item.stats$r.drop, tolerance = 1e-6, info = k)
    expect_equal(ir[[k]]$diagnostics$mean, unname(colMeans(m)), tolerance = 1e-6, info = k)
  }
  # Every reverse-keyed item correlates positively with the rest once reversed.
  expect_true(all(unlist(lapply(ir, function(s) s$diagnostics$item_rest_r)) > 0))
})

test_that("HTMT is Henseler et al.'s (2015) arithmetic ratio, as semTools with htmt2 = FALSE", {
  skip_if_not_installed("lavaan")
  hs <- lavaan::HolzingerSwineford1939
  blocks <- list(visual = hs[, paste0("x", 1:3)], textual = hs[, paste0("x", 4:6)],
                 speed = hs[, paste0("x", 7:9)])
  h <- sframe_henseler_htmt(blocks)
  if (sv_has("semTools")) {
    ref <- sv_fun("semTools", "htmt")(
      "visual =~ x1 + x2 + x3\ntextual =~ x4 + x5 + x6\nspeed =~ x7 + x8 + x9",
      data = hs, htmt2 = FALSE)
    expect_equal(unname(h), unname(ref[rownames(h), colnames(h)]), tolerance = 1e-6)
  }
  # By the formula: the mean absolute heterotrait correlation over the
  # geometric mean of the 2 mean absolute monotrait correlations.
  R <- abs(cor(hs[, paste0("x", 1:9)]))
  mono <- function(i) mean(R[i, i][lower.tri(R[i, i])])
  expect_equal(h["visual", "speed"], mean(R[1:3, 7:9]) / sqrt(mono(1:3) * mono(7:9)), tolerance = 1e-6)
})

test_that("HTMT and the validity table on bfi use every respondent, with pairwise correlations", {
  skip_if_not_installed("psych")
  b <- sv_bfi()
  h <- sframe_henseler_htmt(b$oriented)
  all_items <- do.call(cbind, unname(b$oriented))
  R <- abs(cor(all_items, use = "pairwise.complete.obs"))
  idx <- split(seq_len(ncol(all_items)), rep(names(b$keys), each = 5))
  mono <- function(i) mean(R[i, i][lower.tri(R[i, i])])
  expect_equal(h["A", "E"], mean(R[idx$A, idx$E]) / sqrt(mono(idx$A) * mono(idx$E)), tolerance = 1e-6)
  # The scales lose different respondents to missing answers. The validity
  # summary stopped with "incompatible dimensions" here.
  v <- sframe_scale_validity(b$data, b$instrument)
  expect_identical(nrow(v$htmt), 10L)
  expect_identical(nrow(v$table), 5L)
})

test_that("composite reliability and AVE follow their formulas from the 1-factor loadings", {
  skip_if_not_installed("psych")
  b <- sv_bfi()
  m <- b$oriented$C
  m <- m[complete.cases(m), ]
  lam <- as.numeric(psych::fa(m, nfactors = 1, fm = "minres", warnings = FALSE)$loadings[, 1])
  lam <- if (sum(lam) < 0) -lam else lam
  vr <- sframe_validity_results(list(C = stats::setNames(lam, colnames(m))))
  expect_equal(vr$reliability$composite_reliability, sum(lam)^2 / (sum(lam)^2 + sum(1 - lam^2)), tolerance = 1e-6)
  expect_equal(vr$reliability$AVE, mean(lam^2), tolerance = 1e-6)
})

test_that("EFA readiness: KMO and Bartlett's test match psych on bfi", {
  skip_if_not_installed("psych")
  b <- sv_bfi()
  e <- sframe_efa_readiness_results(b$data, b$instrument)
  dd <- do.call(cbind, unname(b$oriented))[, names(b$data)]
  dc <- dd[complete.cases(dd), ]
  expect_identical(e$n, nrow(dc))
  expect_equal(e$kmo$MSA, psych::KMO(dc)$MSA, tolerance = 1e-6)
  bt <- psych::cortest.bartlett(cor(dc), n = nrow(dc))
  expect_equal(e$bartlett$chisq, bt$chisq, tolerance = 1e-6)
  expect_equal(e$bartlett$p.value, bt$p.value, tolerance = 1e-6)
})
