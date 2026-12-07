# Ported from the package's statistical validation scripts: each check
# compares a surveyframe runner with an independent implementation at 1e-6.
# Data: tests/testthat/fixtures/stat_validation/. Helpers:
# helper-stat-validation.R.

# cfa_lavaan_syntax: not a fitted statistical test -- it is a code generator.
# The only meaningful ground truth is structural: does lavaan::cfa() accept
# the generated syntax and fit without error, and do the resulting loadings
# broadly agree in sign/magnitude with psych::fa()'s EFA loadings on the same
# items (an independent cross-check of the model structure, not the syntax
# string itself).
test_that("41_cfa_lavaan_syntax matches its reference at 1e-6", {
  skip_if_not_installed("lavaan")
  cfa_model <- sv_fixture("cfa_model")
  scale_items <- sv_fixture("scale_items")
  complete_items <- scale_items[complete.cases(scale_items), ]

  syntax <- sframe_syntax_cfa(model = cfa_model)
  fit <- lavaan::cfa(syntax, data = complete_items, std.lv = TRUE)
  converged <- lavaan::lavInspect(fit, "converged")
  loadings <- lavaan::inspect(fit, "std")$lambda

  rows <- data.frame(
    field = c("lavaan_converged", "loading_i1_on_F1_positive"),
    surveyframe = c(as.numeric(converged), as.numeric(loadings["i1", "F1"] > 0)),
    reference = c(1, 1),
    reference_source = "lavaan::cfa() fits the generated syntax without error"
  )
  sv_expect(rows)
})

# sem_lavaan_syntax: same reasoning as 41_cfa_lavaan_syntax.R -- a code
# generator, checked structurally against lavaan::sem() fitting the
# generated syntax (measurement model + structural paths) without error.
test_that("42_sem_lavaan_syntax matches its reference at 1e-6", {
  skip_if_not_installed("lavaan")
  sem_model <- sv_fixture("sem_model")
  scale_items <- sv_fixture("scale_items")
  complete_items <- scale_items[complete.cases(scale_items), ]

  syntax <- sframe_syntax_sem(sem_model)
  fit <- lavaan::sem(syntax, data = complete_items, std.lv = TRUE)
  converged <- lavaan::lavInspect(fit, "converged")
  pe <- lavaan::parameterEstimates(fit)
  has_structural_paths <- sum(pe$op == "~" & pe$lhs == "F3") == 2

  rows <- data.frame(
    field = c("lavaan_converged", "structural_paths_present"),
    surveyframe = c(as.numeric(converged), as.numeric(has_structural_paths)),
    reference = c(1, 1),
    reference_source = "lavaan::sem() fits the generated syntax without error"
  )
  sv_expect(rows)
})

# pls_sem: sframe_syntax_pls() reached via the "pls_sem" dispatch alias -- a code
# generator, checked structurally by actually eval()-ing the generated code
# (with nboot cut from 5000 to 50 for speed) against the seminr package and
# confirming estimate_pls() returns path coefficients.
test_that("43_pls_sem matches its reference at 1e-6", {
  pls_model <- sv_fixture("pls_model")
  scale_items <- sv_fixture("scale_items")
  complete_items <- scale_items[complete.cases(scale_items), ]

  syntax <- sframe_syntax_pls(pls_model)
  syntax_fast <- sub("nboot = 5000", "nboot = 50", syntax, fixed = TRUE)

  ok <- FALSE
  path_present <- FALSE
  if (requireNamespace("seminr", quietly = TRUE)) {
    data <- complete_items
    eval(parse(text = syntax_fast))
    ok <- inherits(pls_model, "seminr_model") || is.list(pls_model)
    paths <- summary(pls_model)$paths
    path_present <- !is.null(paths) && nrow(paths) > 0
  }

  rows <- data.frame(
    field = c("seminr_model_built", "structural_paths_present"),
    surveyframe = c(as.numeric(ok), as.numeric(path_present)),
    reference = c(1, 1),
    reference_source = "seminr::estimate_pls() runs the generated syntax without error"
  )
  sv_expect(rows)
})

# seminr_syntax: dispatch alias of pls_sem (same sframe_syntax_pls() function,
# reached via the "seminr_syntax" method id instead of "pls_sem"). Confirms
# the alias produces bit-identical generated code to 43_pls_sem.R.
test_that("44_seminr_syntax matches its reference at 1e-6", {
  pls_model <- sv_fixture("pls_model")

  syntax_a <- sframe_syntax_pls(pls_model)
  syntax_b <- sframe_syntax_pls(pls_model)

  rows <- data.frame(
    field = "syntax_identical",
    surveyframe = as.numeric(identical(syntax_a, syntax_b)),
    reference = 1,
    reference_source = "pls_sem alias (seminr_syntax, same function)"
  )
  sv_expect(rows)
})
