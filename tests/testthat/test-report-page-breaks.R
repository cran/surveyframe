# tests/testthat/test-report-page-breaks.R
#
# A PDF page never ends with a heading, a table or figure number, or a
# chart's item label, with what it names on the next page. first_survey's
# Typst PDF ended a page with "Missing Data" and another with Table 14's
# number and title, and its LaTeX PDF one with the item label "How old are
# you?".

stranded_lines <- function(pdf, labels) {
  pages <- as.integer(sub("^Pages:\\s+", "", grep("^Pages:", suppressWarnings(
    system2("pdfinfo", shQuote(pdf), stdout = TRUE)), value = TRUE)))
  out <- character(0)
  for (p in seq_len(pages - 1L)) {
    txt <- suppressWarnings(system2("pdftotext", c("-layout", "-f", p, "-l", p, shQuote(pdf), "-"), stdout = TRUE))
    Encoding(txt) <- "UTF-8"
    txt <- trimws(gsub("\f", "", txt, fixed = TRUE))
    txt <- txt[nzchar(txt) & !grepl("^[0-9]+$", txt)]
    last <- txt[length(txt)]
    # A chart is an image, so only a table title counts here.
    title <- length(txt) > 1 && grepl("^Table [0-9]+$", txt[length(txt) - 1L])
    # A label such as "R code:" belongs with the code under it.
    colon <- length(last) && nchar(last) <= 30 && grepl(":$", last)
    # An item label after the page's last figure number, with no table, note
    # or code label between them, is the chart's axis title: the chart sits
    # whole on the page. Page 9 of the full LaTeX PDF ended with Figure 3's
    # "Have you attended this event before?" once RQ 2's heading moved onto
    # its table's landscape page (2260720c).
    fig <- grep("^Figure [0-9]+$", txt)
    in_chart <- length(fig) && max(fig) < length(txt) &&
      !any(grepl("^(Table [0-9]+$|Note\\.|R code:)", txt[(max(fig) + 1L):length(txt)]))
    label <- length(last) && last %in% labels && !in_chart
    if (length(last) && (grepl("^(Table|Figure) [0-9]+$", last) || label || title || colon))
      out <- c(out, sprintf("page %d ends with %s", p, last))
  }
  out
}

# The full report, as before sections = "standard" became the default
# (2587ac1f): the labels below name its sections, and the quality summary
# check needs it. A chart's axis title at the foot of a page, as Figure 1's
# at the foot of page 4 of the standard LaTeX PDF, is text inside a chart
# that sits whole on that page, and stranded_lines() reads it as such.
page_break_render <- function(latex) {
  old <- options(surveyframe.use_quarto = TRUE, surveyframe.latex = latex)
  on.exit(options(old), add = TRUE)
  d <- sframe_demo("first_survey")
  out <- tempfile(fileext = ".pdf")
  res <- suppressMessages(render_report(d$instrument, data = d$responses, output_file = out,
                                        format = "pdf", sections = "full", open = FALSE))
  list(out = out, converter = attr(res, "converter"),
       labels = c("Study", "Data Quality", "Missing Data", "Descriptives", "Response distributions",
                  "Results", "References", "Codebook", "Full tables", "Provenance", "Reproducibility",
                  unname(vapply(sframe_get_items(d$instrument), function(i) i$label, character(1)))))
}

test_that("no Typst PDF page ends with a heading, a number or an item label", {
  skip_on_cran()
  skip_if_not_slow()
  skip_if(!nzchar(Sys.which("quarto")), "Quarto is not installed")
  skip_if(!nzchar(Sys.which("pdftotext")) || !nzchar(Sys.which("pdfinfo")), "poppler is not installed")
  r <- page_break_render(FALSE)
  expect_identical(r$converter, "quarto-typst")
  expect_identical(stranded_lines(r$out, r$labels), character(0))
})

test_that("no LaTeX PDF page ends with a heading, a number or an item label", {
  skip_on_cran()
  skip_if_not_slow()
  skip_if(!nzchar(Sys.which("quarto")), "Quarto is not installed")
  skip_if(!surveyframe:::sframe_latex_available(), "no LaTeX engine")
  skip_if_latex_broken()
  skip_if(!nzchar(Sys.which("pdftotext")) || !nzchar(Sys.which("pdfinfo")), "poppler is not installed")
  r <- page_break_render(NULL)
  expect_identical(r$converter, "quarto-latex")
  expect_identical(stranded_lines(r$out, r$labels), character(0))
  # The 4-row quality summary is not broken after its last row, which left
  # its repeated header alone at the top of the next page.
  pages <- strsplit(paste(suppressWarnings(system2("pdftotext", c("-layout", shQuote(r$out), "-"), stdout = TRUE)),
                          collapse = "\n"), "\f", fixed = TRUE)[[1]]
  head_pages <- grep("Metric\\s+Value", pages)
  expect_length(head_pages, 1)
  expect_match(pages[head_pages], "Flag rate", fixed = TRUE)
})
