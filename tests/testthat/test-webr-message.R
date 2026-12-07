# In webR, R runs in a browser tab, where SurveyStudio cannot start. The
# message says so in plain words and offers no install prompt.

test_that("SurveyStudio, SurveyBuilder and run_survey() stop with 1 plain message in webR", {
  old <- options(surveyframe.webr = TRUE)
  on.exit(options(old), add = TRUE)
  e <- tryCatch(launch_studio(launch.browser = FALSE), error = function(e) e)
  expect_s3_class(e, "sframe_webr")
  msg <- conditionMessage(e)
  expect_match(msg, "web browser (webR)", fixed = TRUE)
  expect_match(msg, "to launch SurveyStudio", fixed = TRUE)
  expect_false(grepl("Would you like to install", msg, fixed = TRUE))
  expect_error(launch_builder(), class = "sframe_webr")
  ins <- sframe_demo("first_survey", preview = FALSE)$instrument
  expect_error(run_survey(ins), class = "sframe_webr")
})

test_that("outside webR nothing changes", {
  old <- options(surveyframe.webr = FALSE)
  on.exit(options(old), add = TRUE)
  expect_false(surveyframe:::sframe_stop_in_webr("to launch SurveyStudio"))
})
