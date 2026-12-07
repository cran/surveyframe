# Findings on the researcher-facing entry points.
#
# #22. SurveyStudio's preview gate told a researcher to add an item in "Build
#      Survey", a screen Studio does not have. The Open screen already routes
#      question design to the builder, so the gate contradicted it.
# #23. The RStudio addin called launch_dashboard() with no arguments, and the
#      launcher refuses a missing instrument, so an advertised menu entry
#      produced an error message where a dashboard was expected. The
#      tests moved to test-rstudio-addins.R when the add-in was redirected
#      to SurveyStudio.

app_source <- function() {
  sframe_installed_text("inst", "shiny", "app.R")
}

test_that("The preview route names a screen Studio has", {
  src <- app_source()
  expect_false(grepl("Build Survey", src, fixed = TRUE))
  # The Preview screen and its gate became Design's Try it. The old preview
  # address opens Design in Try it, and the builder offers Try it only once
  # the survey has questions.
  expect_match(src, "if (tab === 'preview') { tab = 'design'; nav = null; studioDesignTry = true; }", fixed = TRUE)
  builder <- sframe_installed_text("inst", "builder", "survey_builder.html")
  expect_match(builder, "var tryIt=centreM==='try'&&(S.items||[]).length>0;", fixed = TRUE)
})

test_that("Every screen the app names is one it has", {
  src <- app_source()
  # the tab set the navigation builds, as launch_studio() also validates
  screens <- sframe_studio_screens()
  expect_true(all(vapply(screens, function(s) {
    grepl(paste0('"', s, '"'), src, fixed = TRUE)
  }, logical(1))))
})

# #23 is now tested in test-rstudio-addins.R. The add-in opens SurveyStudio
# on the responses screen with the chosen instrument, and turns a cancelled
# dialog or an unreadable file into silence or one message, before anything
# launches.
