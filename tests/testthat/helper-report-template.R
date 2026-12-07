# The Quarto report template and the section code it calls through
# sframe_report_section(), as 1 text, for tests that check what the Quarto
# report prints.
report_template_text <- function() {
  qmd <- readLines(system.file("templates", "report.qmd", package = "surveyframe"), warn = FALSE)
  code <- c(list(surveyframe:::sframe_report_setup_code), surveyframe:::sframe_report_section_code)
  paste(c(qmd, unlist(lapply(code, function(e) deparse(e, width.cutoff = 500L)))), collapse = "\n")
}
