# tests/testthat/test-studio-interp-store.R
#
# SurveyStudio keeps the interpretations as they are typed:
# one file per questionnaire, named from its title and creation
# time, so an edit or an amendment keeps them; never in the .sframe file.

test_that("interpretations are saved, read back and removed when emptied", {
  store_dir <- tempfile("store-")
  old <- options(surveyframe.interp_store_dir = store_dir)
  on.exit({ options(old); unlink(store_dir, recursive = TRUE) }, add = TRUE)
  ins <- sframe_demo("first_survey")$instrument
  expect_identical(surveyframe:::sframe_interp_store_read(ins), list())
  expect_true(surveyframe:::sframe_interp_store_write(ins, list(RQ1 = "Most were new. [@r_core]", RQ2 = "  ")))
  got <- surveyframe:::sframe_interp_store_read(ins)
  expect_identical(got, list(RQ1 = "Most were new. [@r_core]"))
  # An edit changes the hash, not the questionnaire's identity.
  edited <- ins
  edited$items[[1]]$label <- paste(edited$items[[1]]$label, "(edited)")
  expect_false(identical(surveyframe:::sframe_hash_value(edited), surveyframe:::sframe_hash_value(ins)))
  expect_identical(surveyframe:::sframe_interp_store_read(edited), got)
  # Another questionnaire has its own.
  expect_identical(surveyframe:::sframe_interp_store_read(sframe_demo("two_group")$instrument), list())
  # Emptied: the file goes.
  expect_true(surveyframe:::sframe_interp_store_write(ins, list()))
  expect_false(file.exists(surveyframe:::sframe_interp_store_path(ins)))
})

test_that("the store can be turned off", {
  old <- options(surveyframe.interp_store_dir = FALSE)
  on.exit(options(old), add = TRUE)
  ins <- sframe_demo("first_survey")$instrument
  expect_null(surveyframe:::sframe_interp_store_path(ins))
  expect_false(surveyframe:::sframe_interp_store_write(ins, list(RQ1 = "x")))
  expect_identical(surveyframe:::sframe_interp_store_read(ins), list())
})

test_that("files untouched for a year are removed on the next write", {
  store_dir <- tempfile("store-")
  old <- options(surveyframe.interp_store_dir = store_dir)
  on.exit({ options(old); unlink(store_dir, recursive = TRUE) }, add = TRUE)
  dir.create(store_dir)
  stale <- file.path(store_dir, "0123456789abcdef.json")
  recent <- file.path(store_dir, "fedcba9876543210.json")
  other <- file.path(store_dir, "notes.txt")
  writeLines("{}", stale); writeLines("{}", recent); writeLines("x", other)
  Sys.setFileTime(stale, Sys.time() - 400 * 86400)
  Sys.setFileTime(other, Sys.time() - 400 * 86400)
  ins <- sframe_demo("first_survey")$instrument
  expect_true(surveyframe:::sframe_interp_store_write(ins, list(RQ1 = "Kept.")))
  expect_false(file.exists(stale))
  expect_true(file.exists(recent))
  expect_true(file.exists(other))
  expect_true(file.exists(surveyframe:::sframe_interp_store_path(ins)))
})
