# A column holding a value the codebook does not
# accept kept its labels in neither format. In a .dta the whole column was
# written as unlabelled text, with no message.

test_that("an undeclared code is written as missing, the labels are kept and the message names it", {
  skip_if_not_installed("haven")
  dm <- sframe_demo("categorical", preview = FALSE)
  d <- dm$responses
  d$format[1] <- "hybrid"
  for (ext in c("dta", "sav")) {
    f <- tempfile(fileext = paste0(".", ext))
    on.exit(unlink(f), add = TRUE)
    expect_message(out <- export_responses(d, dm$instrument, f),
                   "value \\(format\\): \"hybrid\" -> missing \\(a code the choice set does not declare\\)")
    ch <- attr(out, "renamed")
    expect_true(any(ch$kind == "value" & ch$column == "format" & ch$old == "\"hybrid\""))
    back <- if (ext == "dta") haven::read_dta(f) else haven::read_sav(f)
    expect_true(haven::is.labelled(back$format), info = ext)
    labs <- attr(back$format, "labels")
    expect_identical(sort(names(labs)), c("In person", "Online"), info = ext)
    if (ext == "dta") {
      expect_true(is.na(back$format[1]))
      expect_identical(unname(labs), c(1, 2))
    } else {
      expect_identical(as.character(back$format[1]), "")
    }
    # Every other answer as the clean file writes it.
    clean <- tempfile(fileext = paste0(".", ext))
    on.exit(unlink(clean), add = TRUE)
    suppressMessages(export_responses(dm$responses, dm$instrument, clean))
    ref <- if (ext == "dta") haven::read_dta(clean) else haven::read_sav(clean)
    expect_identical(unclass(back$format)[-1], unclass(ref$format)[-1], info = ext)
  }
})

test_that("a number outside an item's limits is written as missing", {
  skip_if_not_installed("haven")
  dm <- sframe_demo("first_survey", preview = FALSE)
  f <- tempfile(fileext = ".sav")
  on.exit(unlink(f), add = TRUE)
  expect_message(export_responses(dm$responses, dm$instrument, f),
                 "value \\(age\\): \"330\" -> missing \\(outside the declared limits\\)")
  back <- haven::read_sav(f)
  expect_true(is.na(back$age[55]))
})
