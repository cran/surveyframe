# An EFA block with no number of factors in its plan used 1. It now uses
# parallel analysis's suggestion, seeded by the block so a rerun gives the
# same number, and says so; a declared options$nfactors is kept. The
# readiness block runs the same seeded parallel analysis, so the two agree.

skip_if_not_installed("psych")
efa_demo <- sframe_demo("factor_structure")

efa_block <- function(nfactors = NULL, method = "efa_solution") {
  instr <- efa_demo$instrument
  b <- Filter(function(x) identical(x$method, method), instr$analysis_plan)[[1]]
  if (!is.null(nfactors)) b$options <- c(b$options, list(nfactors = nfactors)) else b$options$nfactors <- NULL
  sframe_plan(instr) <- list(b)
  run_analysis_plan(efa_demo$responses, instr)[[1]]
}

test_that("with no number declared, parallel analysis chooses it, and the result says so", {
  r <- efa_block()
  expect_identical(r$nfactors_source, "parallel analysis")
  expect_match(r$advisory, "parallel analysis chose", fixed = TRUE)
  ready <- efa_block(method = "efa_readiness")
  expect_identical(as.integer(r$nfactors), as.integer(ready$suggested_nfactors))
})

test_that("the choice is the same on every run, and leaves the caller's random state alone", {
  a <- efa_block(); b <- efa_block()
  expect_identical(a$nfactors, b$nfactors)
  set.seed(99); x <- stats::runif(1)
  set.seed(99); invisible(efa_block()); y <- stats::runif(1)
  expect_identical(x, y)
})

test_that("a declared number of factors is kept", {
  r <- efa_block(nfactors = 1L)
  expect_identical(as.integer(r$nfactors), 1L)
  expect_identical(r$nfactors_source, "plan")
  expect_false(grepl("parallel analysis chose", r$advisory %||% "", fixed = TRUE))
})
