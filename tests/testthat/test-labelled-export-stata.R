# tests/testthat/test-labelled-export-stata.R
#
# write_dta() received character value labels
# from export_responses(), so a choice set coded a and b with labels A
# and B read back in Stata as A = 0 and B = 0. SPSS was correct.

text_coded <- function() {
  sframe_instrument("Text codes", components = list(
    sframe_item("fmt", "Preferred format", type = "single_choice", choice_set = "f"),
    sframe_choice_set("f", values = c("online", "in_person", "hybrid"),
               labels = c("Online", "In person", "Hybrid"))))
}
answers <- data.frame(fmt = c("in_person", "online", NA, "hybrid", "online"))

test_that("Text codes reach Stata as 1, 2, 3 in the set's order, with labels", {
  skip_if_not_installed("haven")
  path <- tempfile(fileext = ".dta")
  export_responses(answers, text_coded(), path)
  back <- haven::read_dta(path)
  expect_identical(as.numeric(back$fmt), c(2, 1, NA, 3, 1))
  expect_identical(attr(back$fmt, "labels"),
                   c(Online = 1, `In person` = 2, Hybrid = 3))
  expect_identical(as.character(haven::as_factor(back$fmt)),
                   c("In person", "Online", NA, "Hybrid", "Online"))
})

test_that("SPSS keeps the text codes with their labels", {
  skip_if_not_installed("haven")
  path <- tempfile(fileext = ".sav")
  export_responses(answers, text_coded(), path)
  back <- haven::read_sav(path)
  expect_identical(as.character(haven::zap_labels(back$fmt)),
                   c("in_person", "online", "", "hybrid", "online"))
  expect_identical(unname(attr(back$fmt, "labels")), c("online", "in_person", "hybrid"))
})

# A code the set lacks left the whole column as
# unlabelled text, with no message. It is now missing, as every analysis
# treats it, the column keeps its labels, and the message names the code.
test_that("A code the set lacks is written as missing, and the Stata column keeps its labels", {
  skip_if_not_installed("haven")
  path <- tempfile(fileext = ".dta")
  odd <- data.frame(fmt = c("online", "elsewhere"))
  expect_message(export_responses(odd, text_coded(), path), "\"elsewhere\" -> missing")
  back <- haven::read_dta(path)
  expect_true(haven::is.labelled(back$fmt))
  expect_identical(names(attr(back$fmt, "labels")), c("Online", "In person", "Hybrid"))
  expect_identical(as.numeric(haven::zap_labels(back$fmt)), c(1, NA))
})
