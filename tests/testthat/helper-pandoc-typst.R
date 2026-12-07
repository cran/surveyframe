# Pandoc writes Typst from 3.1.2 on. mac-builder's pandoc, and possibly a
# CRAN machine's, is older and refuses `-t typst`, so a test that calls
# pandoc for Typst checks for it first.
pandoc_has_typst <- function() {
  if (!nzchar(Sys.which("pandoc"))) return(FALSE)
  formats <- tryCatch(suppressWarnings(system2("pandoc", "--list-output-formats",
                                                stdout = TRUE, stderr = FALSE)),
                      error = function(e) character(0))
  "typst" %in% formats
}

skip_unless_pandoc_typst <- function() {
  testthat::skip_if_not(pandoc_has_typst(), "pandoc cannot write Typst (needs 3.1.2 or later)")
}
