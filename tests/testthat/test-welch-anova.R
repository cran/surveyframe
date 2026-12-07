# One-way ANOVA tests equal variances (Brown-Forsythe) and reports Welch's F
# when they differ; the classic F assumes them and was always reported. With
# Welch's F the post hoc comparisons are Games-Howell, not Tukey's HSD, which
# also assumes equal variances. options[["welch"]] declares the choice before
# the data: "auto", TRUE or FALSE. Checked against oneway.test() and jamovi.

welch_data <- function(equal = FALSE, seed = 9) {
  set.seed(seed)
  sds <- if (equal) c(1, 1, 1) else c(0.5, 1.5, 3)
  data.frame(g = rep(c("a", "b", "c"), c(15, 25, 30)),
             y = c(stats::rnorm(15, 5, sds[1]), stats::rnorm(25, 5.6, sds[2]), stats::rnorm(30, 6.2, sds[3])))
}

# oneway.test() and jamovi (which calls it) fail once logistf is loaded in
# the session: formula.tools changes formula indexing. The comparisons then
# use the reference values from a clean session, which is why surveyframe
# computes Welch's F itself.
oneway_ok <- function(d) !inherits(tryCatch(stats::oneway.test(y ~ g, d, var.equal = FALSE),
                                            error = function(e) e), "error")

test_that("unequal variances give Welch's F, as oneway.test() computes it", {
  d <- welch_data()
  r <- sframe_run_anova_one(d, c("g", "y"))
  # reference values from oneway.test() in a clean session
  ow <- if (oneway_ok(d)) stats::oneway.test(y ~ g, d, var.equal = FALSE) else
    list(p.value = 0.0429661764065215, parameter = c(2, 39.7814379402224))
  expect_true(r$welch)
  expect_equal(r$p, ow$p.value, tolerance = 1e-12)
  expect_equal(r$df2, unname(ow$parameter[2]), tolerance = 1e-10)
  expect_match(r$apa, "^Welch's F\\(2, [0-9]+\\.[0-9]{2}\\)")
  expect_match(r$p_note, "Welch's F is reported because the variances differ", fixed = TRUE)
  expect_true(r$brown_forsythe$p < 0.05)
})

test_that("Welch's F and Games-Howell agree with jamovi", {
  skip_if_not_installed("jmv")
  d <- welch_data()
  skip_if_not(oneway_ok(d), "oneway.test() fails in this session (logistf's formula.tools is loaded)")
  r <- sframe_run_anova_one(d, c("g", "y"), list(welch = TRUE, alpha = 0.99))
  jm <- jmv::anovaOneW(d, deps = "y", group = "g", welchs = TRUE, fishers = FALSE, phMethod = "gamesHowell")
  expect_equal(r$p, jm$anova$asDF[["p[welch]"]], tolerance = 1e-8)
  ph <- jm$postHoc[[1]]$asDF
  gh <- r$games_howell
  expect_equal(gh$p_adj[gh$comparison == "b - a"], as.numeric(ph[["b[p]"]][1]), tolerance = 1e-8)
  expect_equal(gh$p_adj[gh$comparison == "c - a"], as.numeric(ph[["c[p]"]][1]), tolerance = 1e-8)
  expect_equal(gh$p_adj[gh$comparison == "c - b"], as.numeric(ph[["c[p]"]][2]), tolerance = 1e-8)
})

test_that("equal variances keep the classic F and Tukey's HSD", {
  r <- sframe_run_anova_one(welch_data(equal = TRUE, seed = 2), c("g", "y"))
  expect_false(r$welch)
  expect_equal(r$p, r$p_classic)
  expect_match(r$p_note, "the classic F is reported", fixed = TRUE)
  expect_match(r$apa, "^F\\(2, 67\\)")
})

test_that("a choice declared in the plan is used", {
  d <- welch_data()
  classic <- sframe_run_anova_one(d, c("g", "y"), list(welch = FALSE))
  expect_false(classic$welch)
  expect_match(classic$p_note, "as the plan declares", fixed = TRUE)
  always <- sframe_run_anova_one(welch_data(equal = TRUE, seed = 2), c("g", "y"), list(welch = TRUE))
  expect_true(always$welch)
})

test_that("the results table names Welch's F", {
  d <- welch_data()
  instr <- sframe_instrument("Welch", components = list(
    sframe_choice_set("grp", c("a", "b", "c"), c("A", "B", "C")),
    sframe_item("g", "Group", type = "single_choice", choice_set = "grp"),
    sframe_item("y", "Score", type = "numeric")))
  sframe_plan(instr) <- list(list(id = "RQ1", research_question = "Do the groups differ?",
                                  method = "anova_one", roles = list(group = "g", outcome = "y")))
  res <- run_analysis_plan(d, instr)[[1]]
  expect_identical(res$table$Statistic, "Welch's F")
  expect_match(res$advisory, "Brown-Forsythe test of equal variances", fixed = TRUE)
})

test_that("the exported R code runs Welch's F when it is reported", {
  r <- sframe_run_anova_one(welch_data(), c("g", "y"))
  code <- paste(sframe_syntax_result(r), collapse = "\n")
  expect_match(code, "oneway.test(", fixed = TRUE)
  expect_match(code, "var.equal = FALSE", fixed = TRUE)
  classic <- sframe_run_anova_one(welch_data(equal = TRUE, seed = 2), c("g", "y"))
  expect_match(paste(sframe_syntax_result(classic), collapse = "\n"), "aov(", fixed = TRUE)
})

test_that("Welch's F still works after logistf is loaded", {
  skip_if_not_installed("logistf")
  loadNamespace("logistf")
  r <- sframe_run_anova_one(welch_data(), c("g", "y"), list(welch = TRUE))
  expect_true(r$welch)
  expect_equal(r$p, 0.0429661764065215, tolerance = 1e-9)
})
