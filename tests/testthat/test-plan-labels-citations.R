# tests/testthat/test-plan-labels-citations.R
# The plan's Variables line gave bare
# ids, and a method with 2 references printed "(Field, 2018) (Cohen, 1988)".

test_that("the plan names each variable by its label, with its id", {
  ins <- sframe_demo("first_survey", preview = FALSE)$instrument
  md <- paste(surveyframe:::sframe_plan_md(surveyframe:::sframe_plan_blocks(ins)), collapse = "\n")
  vars <- grep("^\\*\\*Variables:\\*\\*", strsplit(md, "\n")[[1]], value = TRUE)
  expect_true(length(vars) > 0)
  expect_true(any(grepl("How old are you? (age)", vars, fixed = TRUE)))
  expect_true(any(grepl("? (attendee\\_type); How old are you? (age)", vars, fixed = TRUE)))
})

test_that("a method's references are one citation, in alphabetical order", {
  ins <- sframe_demo("first_survey", preview = FALSE)$instrument
  md <- paste(surveyframe:::sframe_plan_md(surveyframe:::sframe_plan_blocks(ins)), collapse = "\n")
  expect_match(md, "**Method references:** (Cohen, 1988; Field, 2018)", fixed = TRUE)
  expect_false(grepl("\\) \\((Cohen|Field)", md))
})

test_that("the built-in engine orders a citation group alphabetically, keeping prefixed ones in place", {
  refs <- list(
    list(id = "field", type = "book", title = "Discovering", author = list(list(family = "Field")),
         issued = list(`date-parts` = list(list(2018)))),
    list(id = "cohen", type = "book", title = "Power", author = list(list(family = "Cohen")),
         issued = list(`date-parts` = list(list(1988)))))
  idx <- stats::setNames(refs, c("field", "cohen"))
  expect_identical(surveyframe:::sframe_resolve_citations("[@field; @cohen]", idx), "(Cohen, 1988; Field, 2018)")
  expect_identical(surveyframe:::sframe_resolve_citations("[see @field; @cohen]", idx), "(see Field, 2018; Cohen, 1988)")
  expect_identical(surveyframe:::sframe_resolve_citations("[@field; @nobody]", idx), "(Field, 2018; @nobody)")
})
