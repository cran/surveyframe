# tests/testthat/test-notebook-word-references.R
# The demo and analysis notebooks list Word first, so Render in RStudio gives
# a Word document, print the study's problem and objectives, and end with
# References citing surveyframe and R from a references file beside them.

test_that("the demo notebook is Word first and writes its references", {
  dir <- tempfile("nb-")
  p <- suppressMessages(sframe_demo_qmd("likert_scale", dir = dir))
  qmd <- readLines(p, warn = FALSE)
  formats <- grep("^  (docx|odt|html):$", qmd, value = TRUE)
  expect_identical(trimws(formats), c("docx:", "odt:", "html:"))
  expect_true(any(grepl("bibliography: likert_scale_references.json", qmd, fixed = TRUE)))
  expect_true(any(grepl("[@surveyframe]", qmd, fixed = TRUE)))
  expect_true(any(grepl("sframe_report_section(report, \"study\")", qmd, fixed = TRUE)))
  bib <- jsonlite::fromJSON(file.path(dir, "likert_scale_references.json"), simplifyVector = FALSE)
  ids <- vapply(bib, function(r) r$id, character(1))
  expect_true(all(c("surveyframe", "r_core") %in% ids))
})

test_that("the analysis notebook writes 4 files and lists the references", {
  d <- sframe_demo("two_group")
  dir <- tempfile("nb-")
  out <- suppressMessages(sframe_analysis_qmd(d$instrument, d$responses, dir = dir, basename = "tg"))
  expect_named(out, c("qmd", "sframe", "csv", "references"))
  expect_true(file.exists(out$references))
  expect_true(any(grepl("bibliography: tg_references.json", readLines(out$qmd, warn = FALSE), fixed = TRUE)))
})
