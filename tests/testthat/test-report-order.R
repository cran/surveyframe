# tests/testthat/test-report-order.R
# A report reads in the order a reader needs it: the study first, then the
# data checks, the results by research question and the References, then the
# appendices (codebook, models, provenance and reproducibility). The study
# used to sit inside the analysis section, after 7 others, and the codebook
# and provenance opened the report.

expected_order <- c("Study", "Data Quality", "Missing Data", "Descriptives",
                    "Response distributions", "Reliability and validity", "Results",
                    "References", "Codebook", "Model Appendix", "Full tables", "Provenance",
                    "Reproducibility")

test_that("the built-in engine puts the study first and the appendices last", {
  d <- sframe_demo("citing_sources")
  out <- tempfile(fileext = ".html")
  old_opt <- options(surveyframe.use_quarto = FALSE)
  on.exit(options(old_opt), add = TRUE)
  suppressMessages(render_report(sections = "full", d$instrument, d$responses, output_file = out, open = FALSE))
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  heads <- gsub("<[^>]+>", "", regmatches(html, gregexpr("<h2[^>]*>[^<]*</h2>", html))[[1]])
  expect_identical(heads, intersect(expected_order, heads))
  expect_identical(heads[1], "Study")
  expect_lt(match("Results", heads), match("References", heads))
  expect_lt(match("References", heads), match("Codebook", heads))
})

test_that("the report template has the same order", {
  qmd <- readLines(system.file("templates", "report.qmd", package = "surveyframe"), warn = FALSE)
  # Code lines only: a comment in the template names a section as an example.
  qmd <- qmd[!grepl("^#", qmd)]
  called <- regmatches(qmd, regexpr("(?<=sframe_report_section\\(report, \")[a-z_]+", qmd, perl = TRUE))
  heads <- vapply(called, function(s) {
    h <- regmatches(paste(deparse(surveyframe:::sframe_report_section_code[[s]]), collapse = "\n"),
                    regexpr("(?<=## )[A-Z][A-Za-z ]+(?= \\{#sec-)", paste(deparse(surveyframe:::sframe_report_section_code[[s]]), collapse = "\n"), perl = TRUE))
    if (length(h)) h else NA_character_
  }, character(1))
  heads <- unname(heads[!is.na(heads)])
  expect_identical(heads, expected_order)
})

test_that("an empty Model Appendix heading is left out of the template", {
  code <- paste(deparse(surveyframe:::sframe_report_section_code$models), collapse = "\n")
  expect_match(code, "length(instrument$models", fixed = TRUE)
})
