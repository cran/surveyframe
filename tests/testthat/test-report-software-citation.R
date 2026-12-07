# tests/testthat/test-report-software-citation.R
# Every report cites, in its text, the software that produced it, and lists
# surveyframe and R in its References. Before, surveyframe reached the list
# only in Quarto reports, and no report cited it in the text.

test_that("the built-in report cites surveyframe and R in the text and lists them", {
  d <- sframe_demo("first_survey")
  out <- tempfile(fileext = ".html")
  old_opt <- options(surveyframe.use_quarto = FALSE)
  on.exit(options(old_opt), add = TRUE)
  suppressMessages(render_report(d$instrument, d$responses, output_file = out, open = FALSE))
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_match(html, "This report was produced with surveyframe (Sharafuddin, ", fixed = TRUE)
  expect_match(html, "in R (R Core Team, ", fixed = TRUE)
  refs <- substring(html, regexpr("References</h2>", html, fixed = TRUE))
  expect_match(refs, "Design, Plan, Seal and Report Questionnaire Studies", fixed = TRUE)
  expect_match(refs, "R Core Team", fixed = TRUE)
  expect_false(grepl("[@surveyframe]", html, fixed = TRUE))
})

test_that("the template gets the sentence and the plain references", {
  d <- sframe_demo("first_survey")
  content <- surveyframe:::sframe_report_content(d$instrument, d$responses, include_analysis = FALSE)
  expect_match(content$software_sentence, "[@surveyframe]", fixed = TRUE)
  expect_match(content$software_sentence_plain, "surveyframe (Sharafuddin, ", fixed = TRUE)
  expect_length(content$software_refs, 2)
})

test_that("the Quarto report cites surveyframe in the text", {
  skip_on_cran()
  skip_if_not_slow()
  skip_if(!nzchar(Sys.which("quarto")), "Quarto is not installed")
  d <- sframe_demo("first_survey")
  out <- tempfile(fileext = ".html")
  suppressMessages(render_report(d$instrument, d$responses, output_file = out, open = FALSE))
  txt <- gsub("<[^>]+>", " ", paste(readLines(out, warn = FALSE), collapse = " "))
  # Citation spans leave spaces inside the brackets once the tags go.
  txt <- gsub("\\(\\s+", "(", gsub("\\s+\\)", ")", gsub("\\s+", " ", txt)))
  expect_match(txt, "This report was produced with surveyframe (Sharafuddin, ", fixed = TRUE)
  expect_match(txt, "Design, Plan, Seal and Report Questionnaire Studies", fixed = TRUE)
})
