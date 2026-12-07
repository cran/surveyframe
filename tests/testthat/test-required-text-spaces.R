# A required text or long-text answer of only spaces counts as unanswered in
# the Shiny module, as on the respondent page.

test_that("sframe_missing_value() treats spaces and line breaks as no answer", {
  for (type in c("text", "textarea")) {
    item <- sframe_item("q", "Q", type = type, required = TRUE)
    expect_true(sframe_missing_value(item, "   "), info = type)
    expect_true(sframe_missing_value(item, " \n\t "), info = type)
    expect_true(sframe_missing_value(item, ""), info = type)
    expect_false(sframe_missing_value(item, "  ok  "), info = type)
  }
})

test_that("the respondent page's answered test trims before it checks", {
  src <- paste(readLines(system.file("static_survey", "template.html", package = "surveyframe"),
                         warn = FALSE), collapse = "\n")
  expect_match(src, "return v!==undefined&&v!==null&&String(v).trim()!=='';", fixed = TRUE)
})
