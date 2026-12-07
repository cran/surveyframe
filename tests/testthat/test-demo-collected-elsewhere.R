# tests/testthat/test-demo-collected-elsewhere.R
# The data collected elsewhere demo: psych::bfi read through read_responses()
# with the IPIP Big Five instrument, never shipped, and surveyframe's
# reliability and factor results agreeing with psych on the same data.

test_that("the demo reads psych::bfi and its plan runs", {
  skip_if_not_installed("psych")
  d <- sframe_demo("collected_elsewhere", preview = FALSE)
  expect_identical(nrow(d$responses), 2800L)
  expect_true(isTRUE(validate_sframe(d$instrument, strict = FALSE)$valid))
  expect_true(is.na(d$responses_path))
})

test_that("alpha and the factor solution agree with psych on complete cases", {
  skip_if_not_installed("psych")
  d <- sframe_demo("collected_elsewhere", preview = FALSE)
  r <- suppressWarnings(run_analysis_plan(d$responses, d$instrument))
  items <- c("A1", "A2", "A3", "A4", "A5")
  complete <- stats::na.omit(psych::bfi[, items])
  ref <- psych::alpha(complete, keys = "A1")$total$raw_alpha
  expect_equal(r$RQ1$agree$alpha, ref, tolerance = 1e-6)
  all_items <- unlist(lapply(psych::bfi.keys[c("agree", "conscientious", "extraversion",
                                               "neuroticism", "openness")],
                             function(k) sub("^-", "", k)), use.names = FALSE)
  fa <- suppressWarnings(psych::fa(stats::na.omit(psych::bfi[, all_items]), nfactors = 5,
                                   fm = "minres", rotate = "oblimin"))
  ref_var <- utils::tail(fa$Vaccounted["Cumulative Var", ], 1)
  expect_equal(utils::tail(r$RQ4$variance_table$cumulative_var, 1), unname(ref_var), tolerance = 1e-4)
})
