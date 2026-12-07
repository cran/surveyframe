# tests/testthat/test-report-sections-standard.R
#
# render_report()'s sections = "standard" (the default) or "full".
# Standard is the report a student writes: the study
# with the sample, descriptives without what a research question already
# reports, reliability, the results and the references. Full is every
# section. The top of every report gives the questionnaire's short hash.

builtin_report <- function(..., sections = NULL) {
  d <- sframe_demo("first_survey")
  out <- tempfile(fileext = ".html")
  old <- options(surveyframe.use_quarto = FALSE)
  on.exit(options(old), add = TRUE)
  args <- list(d$instrument, d$responses, output_file = out, open = FALSE, ...)
  if (!is.null(sections)) args$sections <- sections
  suppressMessages(do.call(render_report, args))
  paste(readLines(out, warn = FALSE), collapse = "\n")
}

test_that("the presets name the sections a standard and a full report have", {
  std <- surveyframe:::sframe_report_section_defaults("standard")
  full <- surveyframe:::sframe_report_section_defaults("full")
  expect_identical(names(std), names(full))
  expect_true(all(full))
  expect_identical(names(std)[std],
                   c("study", "descriptives", "reliability", "analysis", "references"))
  expect_error(surveyframe:::sframe_report_section_defaults("brief"))
})

test_that("a standard report leaves out the data checks and the appendices", {
  old <- options(surveyframe.report_sections = NULL)
  on.exit(options(old), add = TRUE)
  html <- builtin_report()
  expect_no_match(html, "<h2>Data Quality</h2>", fixed = TRUE)
  expect_no_match(html, "<h2>Codebook</h2>", fixed = TRUE)
  expect_no_match(html, "<h2>Provenance</h2>", fixed = TRUE)
  expect_match(html, "<h2>Results</h2>", fixed = TRUE)
  # The short hash at the top, with Provenance left out.
  ins <- sframe_demo("first_survey")$instrument
  expect_match(html, paste0("Questionnaire hash <code>", surveyframe:::sframe_short_hash(ins), "</code>"),
               fixed = TRUE)
  expect_identical(nchar(surveyframe:::sframe_short_hash(ins)), 8L)
})

test_that("full, and an include_* argument, bring a section back", {
  html <- builtin_report(sections = "full")
  expect_match(html, "Data Quality", fixed = TRUE)
  html <- builtin_report(sections = "standard", include_quality = TRUE)
  expect_match(html, "Data Quality", fixed = TRUE)
  html <- builtin_report(sections = "full", include_quality = FALSE)
  expect_no_match(html, "<h2>Data Quality</h2>", fixed = TRUE)
})

test_that("the sample sentence gives the responses, the exclusions and the reasons", {
  d <- sframe_demo("first_survey")
  screened <- surveyframe:::sframe_screen_data(d$responses, d$instrument)
  s <- surveyframe:::sframe_report_sample_sentence(screened, d$instrument)
  n_all <- nrow(d$responses)
  n_used <- nrow(screened)
  expect_match(s, paste0("^Of ", n_all, " responses, the plan excludes ", n_all - n_used))
  expect_match(s, paste0("so the analyses use the remaining ", n_used, "\\.$"))
  expect_match(s, "answered too fast", fixed = TRUE)
  # No exclusions: all of them.
  plain <- d$responses[seq_len(10), ]
  attr(plain, "sframe_no_exclusions") <- TRUE
  expect_match(surveyframe:::sframe_report_sample_sentence(plain, d$instrument),
               "The analyses use all 10 responses, with the plan's exclusions switched off.",
               fixed = TRUE)
  expect_null(surveyframe:::sframe_report_sample_sentence(NULL, d$instrument))
  # In the report, once.
  html <- builtin_report()
  expect_identical(lengths(regmatches(html, gregexpr("class=\"sf-sample\"", html, fixed = TRUE))), 1L)
})

test_that("standard Descriptives leaves out what a research question reports", {
  d <- sframe_demo("first_survey")
  ins <- d$instrument
  reported <- surveyframe:::sframe_descriptives_reported(ins)
  skip_if(!length(reported), "the demo has no descriptive research question")
  full <- surveyframe:::sframe_report_descriptives(ins, d$responses)
  std <- surveyframe:::sframe_report_descriptives(ins, d$responses, skip = names(reported))
  rows <- function(x) unlist(lapply(x[c("centre", "categorical")], function(t) if (is.data.frame(t)) t[[1]]))
  labels <- vapply(names(reported), function(id)
    Filter(function(i) identical(i$id, id), ins$items)[[1]]$label, character(1))
  expect_true(all(labels %in% rows(full)))
  if (!is.null(std)) expect_false(any(labels %in% rows(std)))
  line <- surveyframe:::sframe_descriptives_not_repeated(ins, reported)
  for (k in names(reported)) expect_match(line, paste0("(RQ ", reported[[k]][1]), fixed = TRUE)
  expect_match(line, "not repeated here", fixed = TRUE)
})

test_that("Descriptives is left out when every item is reported by a research question", {
  ins <- sframe_instrument(
    "Two items", version = "1.0.0",
    components = list(
      sframe_item("age", "How old are you?", type = "numeric"),
      sframe_item("visits", "How many times have you come?", type = "numeric")),
    analysis_plan = list(
      list(id = "RQ1", research_question = "How old?", test = "descriptives", variables = "age"),
      list(id = "RQ2", research_question = "How often?", test = "descriptives", variables = "visits")))
  dat <- data.frame(respondent_id = sprintf("R%02d", 1:20), age = 20:39,
                    visits = rep(1:4, 5), stringsAsFactors = FALSE)
  expect_null(surveyframe:::sframe_report_descriptives(ins, dat, skip = c("age", "visits")))
  out <- tempfile(fileext = ".html")
  old <- options(surveyframe.use_quarto = FALSE)
  on.exit(options(old), add = TRUE)
  suppressMessages(render_report(ins, dat, output_file = out, open = FALSE, sections = "standard"))
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_no_match(html, "<h2>Descriptives</h2>", fixed = TRUE)
  suppressMessages(render_report(ins, dat, output_file = out, open = FALSE, sections = "full"))
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_match(html, "<h2>Descriptives</h2>", fixed = TRUE)
})

test_that("the Quarto report follows the standard sections", {
  skip_on_cran()
  skip_if_not_slow()
  skip_if(!nzchar(Sys.which("quarto")), "Quarto is not installed")
  d <- sframe_demo("first_survey")
  out <- tempfile(fileext = ".html")
  old <- options(surveyframe.use_quarto = TRUE, surveyframe.report_sections = NULL)
  on.exit(options(old), add = TRUE)
  suppressMessages(render_report(d$instrument, d$responses, output_file = out, open = FALSE))
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_no_match(html, "Quality summary", fixed = TRUE)
  expect_no_match(html, "id=\"sec-provenance\"", fixed = TRUE)
  expect_match(html, paste0("from the questionnaire with hash <code>",
                            surveyframe:::sframe_short_hash(d$instrument), "</code>"), fixed = TRUE)
  expect_match(html, "so the analyses use the remaining", fixed = TRUE)
  # Each research question carries the class that spaces it from the last.
  expect_match(html, "sf-rq", fixed = TRUE)
  expect_no_match(html, "References for this analysis", fixed = TRUE)
  expect_no_match(html, "Interpretation (written after the results)", fixed = TRUE)
})

test_that("a report source folder keeps Provenance in a standard report", {
  d <- sframe_demo("first_survey")
  dir <- tempfile("source-")
  old <- options(surveyframe.report_sections = NULL)
  on.exit(options(old), add = TRUE)
  suppressMessages(render_report(d$instrument, d$responses, output_file = dir,
                                 format = "qmd", open = FALSE))
  qmd <- readLines(file.path(dir, "report.qmd"), warn = FALSE)
  expect_true(any(grepl("^\\s*include_provenance:\\s*true", qmd)))
  expect_true(any(grepl("^\\s*include_quality:\\s*false", qmd)))
  unlink(dir, recursive = TRUE)
  suppressMessages(render_report(d$instrument, d$responses, output_file = dir,
                                 format = "qmd", open = FALSE, include_provenance = FALSE))
  qmd <- readLines(file.path(dir, "report.qmd"), warn = FALSE)
  expect_true(any(grepl("^\\s*include_provenance:\\s*false", qmd)))
})
