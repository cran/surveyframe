# Open answers are capped at 50,000 characters,
# because a Google Sheets cell holds no more. The cap is set where the
# respondent types: the static survey page, the builder's inlined copy of
# it, and the Shiny module. The browser check that a longer paste is cut is
# in test-static-survey-text-browser.R (slow tier).

test_that("the static survey page caps text, long-text and Other answers at 50,000", {
  tpl <- paste(readLines(system.file("static_survey", "template.html", package = "surveyframe"),
                         warn = FALSE), collapse = "\n")
  expect_match(tpl, "const TEXT_MAX = 50000;", fixed = TRUE)
  expect_match(tpl, "<input type=\"text\" class=\"inp-std\"[^\n]*\n[^\n]*maxlength=\"'\\+TEXT_MAX")
  expect_match(tpl, "<textarea class=\"inp-std\"[^\n]*maxlength=\"'\\+TEXT_MAX")
  expect_match(tpl, "class=\"other-txt\"[^\n]*maxlength=\"'\\+TEXT_MAX")
  builder <- paste(readLines(system.file("builder", "survey_builder.html", package = "surveyframe"),
                             warn = FALSE), collapse = "\n")
  expect_match(builder, "const TEXT_MAX = 50000;", fixed = TRUE)
})

test_that("the Shiny module caps text, long-text and Other answers at 50,000", {
  skip_if_not_installed("shiny")
  expect_identical(sframe_text_max, 50000L)
  short <- sframe_item("short", "One word", type = "text")
  long <- sframe_item("long", "Tell us more", type = "textarea")
  for (it in list(short, long)) {
    html <- as.character(sframe_render_input(it, list()))
    expect_match(html, "maxlength=\"50000\"", fixed = TRUE, info = it$id)
  }
  other <- as.character(sframe_with_other(short, list(), TRUE, shiny::tags$div()))
  expect_match(other, "maxlength=\"50000\"", fixed = TRUE)
})

test_that("Studio's Collect screen says why open answers are capped", {
  app <- paste(readLines(system.file("shiny", "app.R", package = "surveyframe"), warn = FALSE),
               collapse = "\n")
  expect_match(app, "holds at most 50,000 characters, so the survey caps each open answer at 50,000",
               fixed = TRUE)
})
