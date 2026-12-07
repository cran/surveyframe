# tests/testthat/test-demo-notebook-fences.R
# The reliability chunk of both demo notebooks had no closing fence, so the
# heading and the chunk after it were read as part of it. Every chunk opened
# in a bundled notebook is closed before the next one opens.

test_that("every chunk in the bundled notebooks is closed", {
  files <- list.files(system.file("demos", package = "surveyframe"),
                      pattern = "\\.qmd$", full.names = TRUE)
  skip_if(length(files) == 0, "notebooks not installed")
  for (f in files) {
    lines <- readLines(f, warn = FALSE)
    open <- FALSE
    for (k in seq_along(lines)) {
      if (grepl("^```\\{", lines[k])) {
        expect_false(open, info = sprintf("%s line %d opens a chunk inside a chunk", basename(f), k))
        open <- TRUE
      } else if (grepl("^```\\s*$", lines[k])) {
        open <- FALSE
      }
    }
    expect_false(open, info = sprintf("%s ends inside a chunk", basename(f)))
  }
})
