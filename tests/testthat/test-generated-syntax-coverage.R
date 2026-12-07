# tests/testthat/test-generated-syntax-coverage.R
# Code a user copies and runs, which no test called: the EFA syntax, the
# covariance lines of the CFA and SEM syntax, the label cleaning that keeps
# lavaan labels legal, the omega fallback for a short scale, and the long
# form of an assumption report.

test_that("sframe_syntax_efa() writes runnable psych::fa() code for the items", {
  code <- sframe_syntax_efa(c("a1", "a2", "a3"), nfactors = 2L, extraction = "ml",
                            rotation = "varimax", data_name = "scored")
  expect_match(code, 'efa_items <- scored[, c("a1", "a2", "a3")]', fixed = TRUE)
  expect_match(code, 'psych::fa(efa_items, nfactors = 2, fm = "ml", rotate = "varimax")', fixed = TRUE)
  expect_silent(parse(text = code))
  expect_error(sframe_syntax_efa("a1", extraction = "kmeans"))
})

test_that("CFA syntax writes a declared latent covariance only when asked", {
  m <- sframe_model_spec("m", type = "cfa",
    constructs = list(sframe_construct("x", items = c("x1", "x2", "x3")),
                      sframe_construct("y", items = c("y1", "y2", "y3"))),
    covariances = list(sframe_covariance("x", "y")))
  with_cov <- paste(sframe_syntax_cfa(model = m, latent_covariances = TRUE), collapse = "\n")
  without <- paste(sframe_syntax_cfa(model = m, latent_covariances = FALSE), collapse = "\n")
  expect_match(with_cov, "x ~~ y", fixed = TRUE)
  expect_false(grepl("x ~~ y", without, fixed = TRUE))
})

test_that("SEM syntax writes a declared covariance", {
  m <- sframe_model_spec("m", type = "cb_sem",
    constructs = list(sframe_construct("x", items = c("x1", "x2", "x3")),
                      sframe_construct("y", items = c("y1", "y2", "y3")),
                      sframe_construct("z", items = c("z1", "z2", "z3"))),
    paths = list(sframe_path("x", "z"), sframe_path("y", "z")),
    covariances = list(sframe_covariance("x", "y")))
  code <- paste(sframe_syntax_sem(m), collapse = "\n")
  expect_match(code, "x ~~ y", fixed = TRUE)
})

test_that("labels are made legal for lavaan", {
  f <- surveyframe:::sframe_lavaan_safe_label
  expect_identical(f("H1: workload raises stress"), "H1")
  expect_identical(f("a label with spaces & signs"), "a_label_with_spaces_signs")
  expect_identical(f("2nd path"), "p_2nd_path")
  expect_identical(f("__lead"), "lead")
  expect_null(f(""))
})

test_that("omega is skipped, with a note, for a scale of 2 items", {
  skip_if_not_installed("psych")
  ins <- sframe_demo("input_types")$instrument
  d <- sframe_demo("input_types")$responses
  rr <- suppressWarnings(sframe_reliability_results(d, ins))
  two <- Filter(function(s) identical(s$n_items, 2L) || identical(as.integer(s$n_items), 2L), rr)
  expect_gt(length(two), 0)
  expect_match(two[[1]]$omega_note, "omega requires >= 3 items", fixed = TRUE)
})

test_that("an assumption report has a long form, and an empty one has 0 rows", {
  d <- sframe_demo("two_group")
  ar <- sframe_assumption_results(d$responses, variables = "sessions_attended", group = "format")
  df <- as.data.frame(ar)
  expect_true(all(c("family", "variable", "statistic") %in% names(df)))
  expect_gt(nrow(df), 0)
  empty <- structure(list(normality = NULL, homogeneity = NULL, regression = NULL),
                     class = "sframe_assumption_report")
  expect_identical(nrow(as.data.frame(empty)), 0L)
})
