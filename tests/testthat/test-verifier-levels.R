# tests/testthat/test-verifier-levels.R
# The web verifier says what a matching hash shows and what no hash can, in
# 4 plain levels, and calls a pre-0.4.3 file in an unknown hash form "cannot
# be verified", not "changed".

verifier_page <- function() {
  page <- test_path("..", "..", "pkgdown", "extra", "verify", "index.html")
  skip_if(!file.exists(page), "the site source is not here")
  paste(readLines(page, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

test_that("the verifier lists the 4 levels", {
  html <- verifier_page()
  # The policy's short names, then the plain sentence.
  for (level in c("1. Integrity: the content is unchanged since it was saved",
                  "2. Precedence: the plan was fixed before the data",
                  "3. Collection witnessed: someone other than the researcher received each response",
                  "4. Respondents are people: each response came from a person")) {
    expect_match(html, level, fixed = TRUE)
  }
  expect_match(html, "Never shown, by a hash or by surveyframe.", fixed = TRUE)
  expect_false(grepl("label={ok:'Verified'", html, fixed = TRUE))
})

test_that("a mismatch is a change whether or not the file names its hash form", {
  # Deleting the hash form field must not soften the verdict; read_sframe()
  # gives the same.
  html <- verifier_page()
  expect_false(grepl("status='unknown'", html, fixed = TRUE))
  expect_match(html, "Files saved before surveyframe 0.4.3 do not say how their hash was made", fixed = TRUE)
})
