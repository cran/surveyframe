# tests/testthat/test-report-long-wide-tables.R
# Word and OpenDocument tables: a table too wide for a portrait page gets a
# landscape section, a table over 40 rows shows 20 with a note and appears in
# full in the Full tables appendix, and a Word row never splits across pages.

lw_render <- function(format) {
  d <- sframe_demo("input_types")
  out <- tempfile(fileext = paste0(".", format))
  suppressWarnings(suppressMessages(render_report(d$instrument, d$responses, output_file = out,
                                                  format = format, sections = "full", open = FALSE)))
  out
}

test_that("the filter and the reference documents ship with the template", {
  dir <- system.file("templates", package = "surveyframe")
  expect_true(file.exists(file.path(dir, "report-tables.lua")))
  qmd <- readLines(file.path(dir, "report.qmd"), warn = FALSE)
  expect_true(any(grepl("report-tables.lua", qmd, fixed = TRUE)))
  odt_styles <- paste(readLines(unz(file.path(dir, "apa-reference.odt"), "styles.xml"), warn = FALSE), collapse = "")
  expect_match(odt_styles, "SF_Landscape", fixed = TRUE)
  expect_match(odt_styles, "fo:page-width=\"21cm\"", fixed = TRUE)
  docx_doc <- paste(readLines(unz(file.path(dir, "apa-reference.docx"), "word/document.xml"), warn = FALSE), collapse = "")
  expect_match(docx_doc, "w:w=\"11906\"", fixed = TRUE)
})

test_that("the rules between report sections stay on the web page only", {
  # An APA paper has no rule between sections. In Word, LibreOffice drew
  # pandoc's rule as a stray tick under the table above it, and LaTeX as a
  # half-width line.
  skip_if(!nzchar(Sys.which("pandoc")), "pandoc is not installed")
  lua <- system.file("templates", "report-tables.lua", package = "surveyframe")
  md <- tempfile(fileext = ".md")
  on.exit(unlink(md), add = TRUE)
  writeLines(c("Before", "", "---", "", "After"), md)
  conv <- function(to) paste(suppressWarnings(system2("pandoc", c(shQuote(md), "-t", to, "--lua-filter", shQuote(lua)),
                                                      stdout = TRUE, stderr = TRUE)), collapse = "\n")
  expect_match(conv("html"), "<hr", fixed = TRUE)
  expect_no_match(conv("latex"), "rule", fixed = TRUE)
  if (pandoc_has_typst()) expect_no_match(conv("typst"), "horizontalrule", fixed = TRUE)
  expect_match(conv("latex"), "After", fixed = TRUE)
})

test_that("a heading just before a landscape table goes on the landscape page", {
  # first_survey's Codebook heading ended a portrait page in Word and ODT,
  # with its table alone on the landscape page after it.
  skip_if(!nzchar(Sys.which("pandoc")), "pandoc is not installed")
  lua <- system.file("templates", "report-tables.lua", package = "surveyframe")
  md <- tempfile(fileext = ".md")
  on.exit(unlink(md), add = TRUE)
  writeLines(c("## Codebook", "", "::: {.sf-landscape}", "", "| A | B |", "|---|---|", "| 1 | 2 |", "", ":::",
               "", "## Next", "", "Text"), md)
  conv <- function(to) paste(suppressWarnings(system2("pandoc", c(shQuote(md), "-t", to, "--lua-filter", shQuote(lua)),
                                                      stdout = TRUE, stderr = TRUE)), collapse = "\n")
  odt <- conv("opendocument")
  expect_lt(regexpr("SF_Landscape", odt, fixed = TRUE), regexpr(">Codebook<", odt, fixed = TRUE))
  expect_lt(regexpr("SF_Portrait", odt, fixed = TRUE), regexpr(">Next<", odt, fixed = TRUE))
  tex <- conv("latex")
  expect_lt(regexpr("\\begin{landscape}", tex, fixed = TRUE), regexpr("{Codebook}", tex, fixed = TRUE))
  # The web page keeps the heading outside the Div.
  html <- conv("html")
  expect_lt(regexpr(">Codebook<", html, fixed = TRUE), regexpr("sf-landscape", html, fixed = TRUE))
})

test_that("a Typst table is as wide as its content, with APA rules", {
  # first_survey's Typst PDF had only the rule under the header, and pandoc's
  # relative widths stretched a 1-row table across the page. Quarto renders
  # with its own pandoc, so the filter is run through it.
  skip_if(!nzchar(Sys.which("quarto")), "Quarto is not installed")
  lua <- system.file("templates", "report-tables.lua", package = "surveyframe")
  md <- tempfile(fileext = ".md")
  on.exit(unlink(md), add = TRUE)
  writeLines(c("| Variable | *n* | Valid *n* | Missing *n* | *M* | *SD* | *Mdn* | IQR | Min | Max |",
               "|:---------------------------|---------:|------------:|--------------:|-------:|-------:|-------:|------:|------:|------:|",
               "| How old are you? | 50 | 47 | 3 | 39.26 | 10.92 | 41.00 | 16.00 | 17.00 | 60.00 |"), md)
  typ <- paste(suppressWarnings(system2(Sys.which("quarto"), c("pandoc", shQuote(md), "-t", "typst", "--lua-filter", shQuote(lua)),
                                        stdout = TRUE, stderr = TRUE)), collapse = "\n")
  skip_if(!grepl("table.header(", typ, fixed = TRUE), "this pandoc writes no Typst table header")
  expect_match(typ, "columns: 10,", fixed = TRUE)
  expect_no_match(typ, "%", fixed = TRUE)
  rules <- gregexpr("table.hline(stroke: 1pt)", typ, fixed = TRUE)[[1]]
  expect_length(rules, 2)
  expect_lt(rules[1], regexpr("table.header(", typ, fixed = TRUE))
  expect_gt(rules[2], regexpr("[60.00]", typ, fixed = TRUE))
  # Not in a figure: a Typst figure does not break across pages.
  expect_no_match(typ, "#figure(", fixed = TRUE)
  expect_match(typ, "#align(center)[#table(", fixed = TRUE)
})

test_that("a Typst heading sticks to what follows it", {
  # Quarto put each heading in a block of its own, which does not stick, so
  # first_survey's "Missing Data" ended a page with Table 3 on the next.
  skip_if(!nzchar(Sys.which("quarto")), "Quarto is not installed")
  lua <- system.file("templates", "report-tables.lua", package = "surveyframe")
  md <- tempfile(fileext = ".md")
  on.exit(unlink(md), add = TRUE)
  writeLines(c("## Missing *Data* {#sec-missing .unnumbered}", "", "Text", "", "### RQ 1", "", "More"), md)
  typ <- paste(suppressWarnings(system2(Sys.which("quarto"), c("pandoc", shQuote(md), "-t", "typst", "--lua-filter", shQuote(lua)),
                                        stdout = TRUE, stderr = TRUE)), collapse = "\n")
  expect_match(typ, "#block(sticky: true)[#heading(level: 2, numbering: none)[Missing #emph[Data]] <sec-missing>]", fixed = TRUE)
  expect_match(typ, "#block(sticky: true)[#heading(level: 3)[RQ 1]", fixed = TRUE)
})

test_that("a label before code stays with the code in Typst and LaTeX", {
  # first_survey's Typst PDF ended a page with "R code:".
  skip_unless_pandoc_typst()
  lua <- system.file("templates", "report-tables.lua", package = "surveyframe")
  md <- tempfile(fileext = ".md")
  on.exit(unlink(md), add = TRUE)
  writeLines(c("*R code:*", "", "```r", "x", "```", "", "Not: a label", "", "Plain."), md)
  conv <- function(to) paste(suppressWarnings(system2("pandoc", c(shQuote(md), "-t", to, "--lua-filter", shQuote(lua)),
                                                      stdout = TRUE, stderr = TRUE)), collapse = "\n")
  expect_match(conv("typst"), "#block(sticky: true)[#emph[R code:]]", fixed = TRUE)
  expect_match(conv("latex"), "\\emph{R code:}\n\n\\nopagebreak[4]\n\n\\begin{Shaded}", fixed = TRUE)
  expect_no_match(conv("typst"), "sticky: true)[Not", fixed = TRUE)
  expect_no_match(conv("html"), "nopagebreak|sticky")
})

test_that("LaTeX tests the space for a table before the heading above it", {
  # After the heading, the page break left first_survey's "Data Quality" at
  # the foot of a page.
  skip_if(!nzchar(Sys.which("pandoc")), "pandoc is not installed")
  lua <- system.file("templates", "report-tables.lua", package = "surveyframe")
  md <- tempfile(fileext = ".md")
  on.exit(unlink(md), add = TRUE)
  writeLines(c("## Data Quality", "", "```{=latex}", "\\sfneedspace{7\\baselineskip}", "```", "", "**Table 2**"), md)
  tex <- paste(suppressWarnings(system2("pandoc", c(shQuote(md), "-t", "latex", "--lua-filter", shQuote(lua)),
                                        stdout = TRUE, stderr = TRUE)), collapse = "\n")
  space <- regexpr("\\sfneedspace{10\\baselineskip}", tex, fixed = TRUE)
  expect_gt(space, 0)
  expect_lt(space, regexpr("{Data Quality}", tex, fixed = TRUE))
  expect_length(gregexpr("sfneedspace", tex, fixed = TRUE)[[1]], 1)
})

test_that("a long Typst table runs on to the next page", {
  # first_survey's 50-row Full tables appendix in Typst printed rows 33 to 50
  # on top of each other at the foot of a page: the filter's table sat in a
  # figure, which does not break.
  skip_on_cran()
  skip_if_not_slow()
  quarto <- Sys.which("quarto")
  skip_if(!nzchar(quarto), "Quarto is not installed")
  skip_if(!nzchar(Sys.which("pdftotext")), "pdftotext is not installed")
  lua <- system.file("templates", "report-tables.lua", package = "surveyframe")
  dir <- tempfile("typ-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  md <- file.path(dir, "t.md")
  writeLines(c("| Respondent | Missing |", "|---:|---:|", sprintf("| R%02d | %d |", 1:60, 1:60)), md)
  typ <- file.path(dir, "t.typ")
  system2(quarto, c("pandoc", shQuote(md), "-s", "-t", "typst", "--lua-filter", shQuote(lua), "-o", shQuote(typ)),
          stdout = FALSE, stderr = FALSE)
  skip_if(!grepl("table.header(", paste(readLines(typ, warn = FALSE), collapse = "\n"), fixed = TRUE),
          "this pandoc writes no Typst table header")
  pdf <- file.path(dir, "t.pdf")
  system2(quarto, c("typst", "compile", shQuote(typ), shQuote(pdf)), stdout = FALSE, stderr = FALSE)
  expect_true(file.exists(pdf))
  txt <- paste(suppressWarnings(system2("pdftotext", c("-layout", shQuote(pdf), "-"), stdout = TRUE)), collapse = "\n")
  # Printed over each other, the last rows' cells came out of order.
  for (i in 55:60) expect_match(txt, sprintf("R%02d\\s+%d\\n", i, i), info = i)
})

test_that("Word gets landscape sections, whole rows and the Full tables appendix", {
  skip_on_cran()
  skip_if_not_slow()
  skip_if(!nzchar(Sys.which("quarto")), "Quarto is not installed")
  xml <- paste(readLines(unz(lw_render("docx"), "word/document.xml"), warn = FALSE), collapse = "")
  expect_match(xml, "w:orient=\"landscape\"", fixed = TRUE)
  expect_match(xml, "The first 20 of 120 rows", fixed = TRUE)
  expect_match(xml, "Full tables", fixed = TRUE)
  if (nzchar(Sys.which(Sys.getenv("R_ZIPCMD", "zip")))) expect_match(xml, "<w:cantSplit/>", fixed = TRUE)
})

test_that("OpenDocument switches to the Landscape page and back", {
  skip_on_cran()
  skip_if_not_slow()
  skip_if(!nzchar(Sys.which("quarto")), "Quarto is not installed")
  xml <- paste(readLines(unz(lw_render("odt"), "content.xml"), warn = FALSE), collapse = "")
  expect_match(xml, "SF_Landscape", fixed = TRUE)
  expect_match(xml, "SF_Portrait", fixed = TRUE)
})
