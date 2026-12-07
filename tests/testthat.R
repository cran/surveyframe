# tests/testthat.R
library(testthat)
library(surveyframe)

# CRAN's incoming check allows about 10 minutes for the whole check. The full
# suite took 29 of the 36 minutes on r-devel-windows on 6 December 2026, after
# the test files grew from 110 (0.4.2) to 405 (0.4.3).
#
# Off CRAN (NOT_CRAN = "true", as devtools and r-lib/actions set it) every
# file runs. On CRAN the 276 files named in tests/cran-skip.txt are left
# out: each was slow in a CRAN-like run, compares results with a reference
# package, or calls seminr, jmv, RMCDA, PROMETHEE, pagedown or chromote.
# The other 129 files run, and all 405 still run on GitHub Actions.

if (identical(Sys.getenv("NOT_CRAN"), "true")) {
  test_check("surveyframe")
} else {
  skip_list <- readLines("cran-skip.txt", warn = FALSE)
  skip_list <- trimws(skip_list[!grepl("^\\s*(#|$)", skip_list)])
  skip_list <- gsub(".", "\\.", skip_list, fixed = TRUE)
  test_check("surveyframe",
             filter = paste0("^(", paste(skip_list, collapse = "|"), ")$"),
             invert = TRUE)
}
