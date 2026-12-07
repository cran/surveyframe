# tests/testthat/test-demo-objectives-model-labels.R
# sem_pls's moderation question served
# the mediation objective, and the reference datasets' models were labelled
# with their ids.

test_that("each sem_pls question serves an objective about what it tests", {
  ins <- sframe_demo("sem_pls", preview = FALSE)$instrument
  objs <- ins$study$objectives
  text_of <- stats::setNames(vapply(objs, function(o) o$text, character(1)),
                             vapply(objs, function(o) o$id, character(1)))
  b <- Filter(function(b) identical(b$method, "moderation"), ins$analysis_plan)[[1]]
  expect_identical(b$objective, "O3")
  expect_match(text_of[[b$objective]], "satisfaction changes the effect of content quality", fixed = TRUE)
  expect_match(b$research_question, "satisfaction", fixed = TRUE)
  expect_false(grepl("the moderator", b$hypotheses$null, fixed = TRUE))
  med <- Filter(function(b) identical(b$method, "mediation"), ins$analysis_plan)[[1]]
  expect_match(text_of[[med$objective]], "through satisfaction", fixed = TRUE)
  # Every objective is served by at least 1 question
  expect_setequal(unique(vapply(ins$analysis_plan, function(b) b$objective, character(1))), names(text_of))
})

test_that("the reference datasets' models are labelled by what they fit", {
  for (name in c("tourism_services", "input_types")) {
    ins <- sframe_demo(name, preview = FALSE)$instrument
    expect_length(ins$models, 3)
    for (m in ins$models) {
      expect_false(identical(m$label, m$id), info = paste(name, m$id))
      expect_false(grepl("_", m$label, fixed = TRUE), info = paste(name, m$id))
    }
    expect_true(validate_sframe(ins)$valid)
  }
})
