# tests/testthat/test-reference-no-issue.R
# A journal article with no issue number printed its date in the issue's
# place, "70(list(list(2023)))", because ref$issue partially matched
# `issued`. Found preparing a real preregistration.

test_that("an article without an issue number prints volume and pages only", {
  r <- sframe_reference("chi_2023", "Customers' acceptance of artificially intelligent service robots",
                        author = c("Chi, O. H.", "Gursoy, D."), year = 2023,
                        container = "International Journal of Information Management",
                        volume = "70", pages = "102623", doi = "10.1016/j.ijinfomgt.2023.102623")
  out <- surveyframe:::sframe_format_reference_html(unclass(r))
  expect_false(grepl("list(", out, fixed = TRUE))
  expect_match(out, "<em>70</em>, 102623", fixed = TRUE)
})

test_that("an article with an issue number keeps it", {
  r <- sframe_reference("davis_1989", "Perceived usefulness", author = "Davis, F. D.", year = 1989,
                        container = "MIS Quarterly", volume = "13", issue = "3", pages = "319-340")
  out <- surveyframe:::sframe_format_reference_html(unclass(r))
  expect_match(out, "<em>13</em>(3)", fixed = TRUE)
})
