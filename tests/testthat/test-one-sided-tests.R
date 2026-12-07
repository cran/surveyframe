# A plan can declare a one-sided test in options$alternative: "greater" (the
# first group or measure higher, a positive correlation) or "less". Every test
# ran two-sided, so a directional hypothesis could not be tested as
# preregistered. Each p is checked against base R; the result is marked and
# says what was expected; a direction on a method that cannot test one is
# refused, never dropped.

os_demo <- sframe_demo("two_group")
os_run <- function(method, roles, alt = NULL, data = os_demo$responses, instr = os_demo$instrument) {
  b <- list(id = "RQ1", research_question = "Do the groups differ?", method = method, roles = roles)
  if (!is.null(alt)) b$options <- list(alternative = alt)
  sframe_plan(instr) <- list(b)
  run_analysis_plan(data, instr)[[1]]
}
os_groups <- list(group = "format", outcome = "sessions_attended")
os_x <- os_demo$responses$sessions_attended
os_g <- os_demo$responses$format

test_that("the independent t test and Mann-Whitney U take the declared direction", {
  for (alt in c("greater", "less")) {
    tt <- os_run("t_test_ind", os_groups, alt)
    ref <- stats::t.test(os_x[os_g == "in_person"], os_x[os_g == "online"], alternative = alt)
    expect_equal(tt$p, ref$p.value, tolerance = 1e-12)
    expect_identical(tt$alternative, alt)
    expect_match(tt$apa, "(one-sided)", fixed = TRUE)
    mw <- os_run("mann_whitney", os_groups, alt)
    ref <- stats::wilcox.test(os_x[os_g == "in_person"], os_x[os_g == "online"], alternative = alt, conf.int = TRUE)
    expect_equal(mw$p, ref$p.value, tolerance = 1e-12)
  }
})

test_that("the advisory names what the plan expected, by label", {
  tt <- os_run("t_test_ind", os_groups, "greater")
  expect_match(tt$advisory, "One-sided test, as the plan declares: In person higher than Online expected.", fixed = TRUE)
})

test_that("the estimate's interval stays two-sided when the test is one-sided", {
  two <- os_run("mann_whitney", os_groups)
  one <- os_run("mann_whitney", os_groups, "greater")
  expect_equal(one$hl_conf_int, two$hl_conf_int)
  expect_true(all(is.finite(one$hl_conf_int)))
})

test_that("paired tests and correlations take the declared direction", {
  set.seed(5)
  d <- data.frame(pre = stats::rnorm(30, 5), post = stats::rnorm(30, 5.6))
  instr <- sframe_instrument("Paired", components = list(
    sframe_item("pre", "Before", type = "numeric"), sframe_item("post", "After", type = "numeric")))
  pr <- os_run("t_test_pair", list(before = "pre", after = "post"), "less", d, instr)
  expect_equal(pr$p, stats::t.test(d$pre, d$post, paired = TRUE, alternative = "less")$p.value, tolerance = 1e-12)
  wp <- os_run("wilcoxon_pair", list(before = "pre", after = "post"), "less", d, instr)
  expect_equal(wp$p, stats::wilcox.test(d$pre, d$post, paired = TRUE, alternative = "less")$p.value, tolerance = 1e-12)
  for (m in c("pearson", "spearman", "kendall")) {
    r <- os_run(paste0("correlation_", m), list(x = "pre", y = "post"), "greater", d, instr)
    ref <- suppressWarnings(stats::cor.test(d$pre, d$post, method = m, alternative = "greater"))
    expect_equal(r$p, ref$p.value, tolerance = 1e-12, info = m)
    expect_match(r$advisory, "a positive correlation expected", fixed = TRUE)
  }
})

test_that("two-sided is the default and is not marked", {
  tt <- os_run("t_test_ind", os_groups)
  expect_identical(tt$alternative, "two.sided")
  expect_false(grepl("one-sided", tt$apa, fixed = TRUE))
})

test_that("a direction a method cannot test, or a wrong value, is refused", {
  kw <- os_run("kruskal_wallis", os_groups, "greater")
  expect_match(kw$error, "A one-sided test is not available", fixed = TRUE)
  bad <- os_run("t_test_ind", os_groups, "up")
  expect_match(bad$error, "must be \"two.sided\", \"greater\" or \"less\"", fixed = TRUE)
  instr <- os_demo$instrument
  sframe_plan(instr) <- list(list(id = "RQ1", research_question = "Q?", method = "kruskal_wallis",
                                  roles = os_groups, options = list(alternative = "greater")))
  v <- validate_sframe(instr, strict = FALSE)
  expect_true(any(grepl("declares a one-sided test", unlist(v$problems), fixed = TRUE)))
})

test_that("the exported R code carries the direction", {
  tt <- os_run("t_test_ind", os_groups, "greater")
  code <- paste(sframe_syntax_result(tt), collapse = "\n")
  expect_match(code, "alternative = \"greater\")", fixed = TRUE)
})

test_that("a decision block's options$alternatives is not read as a direction", {
  # R's $ matches partially: options$alternative found options$alternatives,
  # so a valid TOPSIS plan was refused as a one-sided test.
  opts <- list(alternatives = c("A", "B", "C"))
  expect_identical(sframe_alternative(opts), "two.sided")
  instr <- os_demo$instrument
  sframe_plan(instr) <- list(list(id = "RQ1", research_question = "Q?", method = "kruskal_wallis",
                                  roles = os_groups, options = list(alternatives = c("A", "B"))))
  v <- validate_sframe(instr, strict = FALSE)
  expect_false(any(grepl("one-sided|alternative", unlist(v$problems))))
})
