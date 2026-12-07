# tests/testthat/helper-interp-store.R
#
# SurveyStudio saves interpretations in R's user-data folder. Every test,
# and every Studio a test starts in a child process, saves them in a
# temporary folder instead, so a test run never writes to the user's own.
if (!nzchar(Sys.getenv("SURVEYFRAME_INTERP_STORE_DIR"))) {
  Sys.setenv(SURVEYFRAME_INTERP_STORE_DIR = file.path(tempdir(), "sf-interp-store"))
}
