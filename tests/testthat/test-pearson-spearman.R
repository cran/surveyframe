# Pearson's r is reported with Spearman's rho beside it, and the advisory
# says when the 2 differ by more than .10: outliers, a curved but monotonic
# relationship or ties. The 2 measure different things, a straight-line and a
# monotonic association, so the gap is a diagnostic.

ps_instr <- sframe_instrument("Correlation", components = list(
  sframe_item("x", "X", type = "numeric"), sframe_item("y", "Y", type = "numeric")))
ps_run <- function(d) {
  instr <- ps_instr
  sframe_plan(instr) <- list(list(id = "RQ1", research_question = "Do X and Y go together?",
                                  method = "correlation_pearson", roles = list(x = "x", y = "y")))
  run_analysis_plan(d, instr)[[1]]
}

test_that("rho is reported beside r, as cor.test() gives it", {
  set.seed(8)
  d <- data.frame(x = stats::rnorm(50))
  d$y <- d$x + stats::rnorm(50)
  r <- ps_run(d)
  ref <- stats::cor.test(d$x, d$y, method = "spearman")
  expect_equal(r$rho, unname(ref$estimate), tolerance = 1e-12)
  expect_equal(r$rho_p, ref$p.value, tolerance = 1e-12)
  expect_match(r$advisory, "agrees with r within .10", fixed = TRUE)
  expect_match(r$advisory, "Spearman's rho = .", fixed = TRUE)
})

test_that("a curved but monotonic relationship is flagged", {
  set.seed(3)
  x <- stats::runif(60, 0, 5)
  d <- data.frame(x = x, y = exp(x) + stats::rnorm(60, 0, 0.5))
  r <- ps_run(d)
  expect_gt(abs(r$rho - r$r), 0.10)
  expect_match(r$advisory, "more than .10", fixed = TRUE)
  expect_match(r$advisory, "scatterplot", fixed = TRUE)
})
