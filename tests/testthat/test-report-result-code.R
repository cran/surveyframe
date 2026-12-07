# tests/testthat/test-report-result-code.R
# Every result in a report carries its R code: the surveyframe line that
# gives it and, where the package can write it, the same analysis in base R,
# after a setup printed once. Before, only results with a base R call had
# code, so all of open_text, mcdm_choice and sem_pls had none.

test_that("every result gets code, with the surveyframe line first", {
  for (nm in c("open_text", "mcdm_choice", "two_group")) {
    d <- sframe_demo(nm)
    r <- suppressWarnings(run_analysis_plan(d$responses, d$instrument))
    for (x in r) {
      code <- surveyframe:::sframe_report_result_code(x)
      expect_match(code[1], "^# With surveyframe")
      expect_match(code[2], sprintf("^results\\[\\[\"%s\"\\]\\]", x$block_id))
    }
  }
  d <- sframe_demo("two_group")
  r <- run_analysis_plan(d$responses, d$instrument)
  code <- surveyframe:::sframe_report_result_code(r$RQ1)
  expect_true("# Check it without surveyframe" %in% code)
  expect_true(any(grepl("t.test(", code, fixed = TRUE)))
})

test_that("the built-in report prints the setup once and code under every result", {
  d <- sframe_demo("open_text")
  out <- tempfile(fileext = ".html")
  old_opt <- options(surveyframe.use_quarto = FALSE)
  on.exit(options(old_opt), add = TRUE)
  # The topic model warns that K = 2 is a unidimensional scaling.
  suppressWarnings(suppressMessages(render_report(d$instrument, d$responses, output_file = out, open = FALSE)))
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  n_rq <- lengths(regmatches(html, gregexpr("<h3>RQ [0-9]+:", html)))
  n_code <- lengths(regmatches(html, gregexpr("<summary>Show R code</summary>", html, fixed = TRUE)))
  expect_gt(n_rq, 0)
  expect_identical(n_code, n_rq)
  expect_identical(lengths(regmatches(html, gregexpr("R setup for the code under each result", html, fixed = TRUE))), 1L)
  expect_match(html, "scored     &lt;- score_scales(", fixed = TRUE)
})

test_that("the template takes the same code lines and setup", {
  d <- sframe_demo("two_group")
  content <- surveyframe:::sframe_report_content(d$instrument, d$responses)
  expect_identical(content$code_setup, surveyframe:::sframe_report_code_setup)
  expect_match(content$results[[1]]$code_lines[1], "^# With surveyframe")
})

# A descriptives block names the function
# that computes it, and its check code, run on the rows the plan analysed,
# gives every number in the table.
test_that("descriptives check code reproduces the table", {
  d <- suppressWarnings(sframe_demo("first_survey"))
  results <- suppressWarnings(run_analysis_plan(d$responses, d$instrument))
  code <- surveyframe:::sframe_report_result_code(results$RQ2)
  expect_true(any(grepl("sframe_descriptives_results(analysed", code, fixed = TRUE)))
  scored <- score_scales(d$responses, d$instrument, keep_items = TRUE, keep_meta = TRUE)
  env <- new.env()
  assign("results", results, env); assign("scored", scored, env)
  setup <- surveyframe:::sframe_report_code_setup
  eval(parse(text = setup[grep("^(excluded|analysed)", setup)]), env)
  check <- code[(which(code == "# Check it without surveyframe") + 1):length(code)]
  got <- eval(parse(text = paste(check, collapse = "\n")), env)
  tb <- results$RQ2$table
  expect_equal(unname(got[1, c("M", "SD", "skewness", "kurtosis", "SE", "CI_lower", "CI_upper")]),
               unname(unlist(tb[1, c("Mean", "SD", "Skewness", "Kurtosis", "SE",
                                     "95% CI lower", "95% CI upper")])), tolerance = 1e-8)
  expect_equal(unname(got[1, c("N", "valid_n", "missing")]),
               unname(unlist(tb[1, c("N", "Valid N", "Missing")])))
})
