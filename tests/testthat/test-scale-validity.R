# Reliability and validity: composite reliability and AVE beside alpha and
# omega, from 1 factor per scale, and HTMT between scales, in SurveyStudio
# and both report engines.

test_that("CR and AVE come from psych's 1-factor loadings, and HTMT from the items", {
  skip_if_not_installed("psych")
  d <- sframe_demo("likert_scale", preview = FALSE)
  v <- surveyframe:::sframe_scale_validity(d$responses, d$instrument)
  expect_false(is.null(v))
  expect_identical(names(v$table), c("Scale", "Items", "CR", "AVE"))
  sc <- Filter(function(s) length(s$items) >= 3, d$instrument$scales)[[1]]
  m <- surveyframe:::sframe_scale_matrix(d$responses, d$instrument, sc, sc$items)
  m <- m[stats::complete.cases(m), , drop = FALSE]
  lam <- abs(as.numeric(suppressWarnings(psych::fa(m, nfactors = 1, fm = "minres"))$loadings[, 1]))
  cr <- sum(lam)^2 / (sum(lam)^2 + sum(1 - lam^2))
  row <- v$table[v$table$Scale == (sc$label %||% sc$id), ]
  expect_identical(row$CR, surveyframe:::sframe_apa_number(cr, 2, bounded = TRUE))
  expect_identical(row$AVE, surveyframe:::sframe_apa_number(mean(lam^2), 2, bounded = TRUE))
  if (length(d$instrument$scales) >= 2) expect_true(is.data.frame(v$htmt))
  expect_match(v$note, "[@fornell_1981; @henseler_2015; @hair_2019]", fixed = TRUE)
})

test_that("an instrument without scales, or without responses, has no validity section", {
  d <- sframe_demo("first_survey", preview = FALSE)
  expect_null(surveyframe:::sframe_scale_validity(d$responses, d$instrument))
  expect_null(surveyframe:::sframe_scale_validity(NULL, d$instrument))
})

test_that("the built-in report prints the validity tables and lists the references", {
  skip_if_not_installed("psych")
  d <- sframe_demo("likert_scale", preview = FALSE)
  old <- options(surveyframe.use_quarto = FALSE)
  on.exit(options(old), add = TRUE)
  out <- tempfile(fileext = ".html")
  suppressMessages(render_report(d$instrument, d$responses, output_file = out, open = FALSE,
                                 include_analysis = FALSE))
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_match(html, "<h2>Reliability and validity</h2>", fixed = TRUE)
  expect_match(html, "Composite reliability and average variance extracted", fixed = TRUE)
  expect_match(html, "Fornell", fixed = TRUE)
  expect_false(grepl("@fornell_1981", html, fixed = TRUE))
})

test_that("the report sections print the validity tables outside Quarto", {
  skip_if_not_installed("psych")
  d <- sframe_demo("likert_scale", preview = FALSE)
  r <- sframe_report_data(instrument = d$instrument, data = d$responses)
  out <- paste(utils::capture.output(sframe_report_section(r, "reliability")), collapse = "\n")
  expect_match(out, "## Reliability and validity", fixed = TRUE)
  expect_match(out, "Composite reliability and average variance extracted", fixed = TRUE)
})
