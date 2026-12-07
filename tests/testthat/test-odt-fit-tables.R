# tests/testthat/test-odt-fit-tables.R
#
# OpenDocument tables follow the same rules as Word's
# (test-docx-fit-tables.R). pandoc wrote every ODT table at the full text
# width with no rules at all, so first_survey's tables read as loose
# columns of text. Each table is now as wide as its content and centred,
# shrunk only past the page, with APA rules: above the table, under the
# header and at the foot.

odt_tbl <- function(name, head, body) {
  cell <- function(x, style) paste0("<table:table-cell table:style-name=\"", style,
                                    "\" office:value-type=\"string\"><text:p text:style-name=\"Table_20_Contents\">",
                                    x, "</text:p></table:table-cell>")
  row <- function(cells, style) paste0("<table:table-row>\n", paste0(vapply(cells, cell, "", style = style), collapse = "\n"),
                                       "\n</table:table-row>")
  cols <- paste0("<table:table-column table:style-name=\"", name, ".", LETTERS[seq_along(head)], "\" />", collapse = "")
  # Line breaks between elements, as pandoc writes content.xml.
  paste0("<table:table table:name=\"", name, "\" table:style-name=\"", name, "\">\n", cols,
         "\n<table:table-header-rows>\n", row(head, "TableHeaderRowCell"), "\n</table:table-header-rows>\n",
         paste0(vapply(body, row, "", style = "TableRowCell"), collapse = "\n"), "\n</table:table>")
}
odt_doc <- function(tables, names) {
  styles <- paste0(vapply(seq_along(names), function(k) paste0(
    "<style:style style:name=\"", names[k], "\" style:family=\"table\">\n<style:table-properties table:align=\"center\" style:rel-width=\"100%\" />\n</style:style>\n",
    paste0("<style:style style:name=\"", names[k], ".", LETTERS[1:3], "\" style:family=\"table-column\"><style:table-column-properties style:rel-column-width=\"1000*\" /></style:style>", collapse = "")), ""),
    collapse = "")
  paste0("<office:document-content><office:automatic-styles>", styles,
         "</office:automatic-styles><office:body><office:text>", paste(tables, collapse = ""),
         "</office:text></office:body></office:document-content>")
}
odt_in <- function(x, pattern) regmatches(x, regexpr(pattern, x, perl = TRUE))
inches <- function(x) as.numeric(sub("in$", "", x))

test_that("an ODT table is as wide as its content, centred, with APA rules", {
  xml <- odt_doc(odt_tbl("Table1", c("Variable", "n", "Mode %"),
                         list(c("Age", "50", "56"), c("Day", "50", "42"))), "Table1")
  out <- surveyframe:::sframe_odt_fit_tables(xml)
  tp <- odt_in(out, "<style:style style:name=\"Table1\" style:family=\"table\">.*?</style:style>")
  expect_match(tp, "table:align=\"center\"", fixed = TRUE)
  # 12 points below the table, so the next paragraph is clear of its rule.
  expect_match(tp, "fo:margin-bottom=\"0.1667in\"", fixed = TRUE)
  expect_no_match(tp, "rel-width", fixed = TRUE)
  width <- inches(odt_in(tp, "(?<=style:width=\")[0-9.]+in"))
  expect_lt(width, 9026 / 1440)
  cols <- inches(regmatches(out, gregexpr("(?<=style:column-width=\")[0-9.]+in", out, perl = TRUE))[[1]])
  expect_length(cols, 3)
  expect_equal(sum(cols), width, tolerance = 0.01)
  # A short header stays on 1 line.
  expect_gte(cols[3], (nchar("Mode %") * 130 + 216) / 1440 - 0.001)
  # The rules: the header row's cells carry a rule above and below, the last
  # row's a rule below, the other rows none.
  rows <- regmatches(out, gregexpr("(?s)<table:table-row>.*?</table:table-row>", out, perl = TRUE))[[1]]
  expect_match(rows[1], "table:style-name=\"SFHeadCell\"", fixed = TRUE)
  expect_match(rows[2], "table:style-name=\"SFBodyCell\"", fixed = TRUE)
  body_style <- odt_in(out, "<style:style style:name=\"SFBodyCell\".*?</style:style>")
  expect_match(body_style, "fo:border-top=\"none\" fo:border-bottom=\"none\"", fixed = TRUE)
  expect_match(rows[3], "table:style-name=\"SFLastCell\"", fixed = TRUE)
  head_style <- odt_in(out, "<style:style style:name=\"SFHeadCell\".*?</style:style>")
  expect_match(head_style, "fo:border-top=\"[0-9.]+pt solid #000000\"", perl = TRUE)
  expect_match(head_style, "fo:border-bottom=\"[0-9.]+pt solid #000000\"", perl = TRUE)
  last_style <- odt_in(out, "<style:style style:name=\"SFLastCell\".*?</style:style>")
  expect_match(last_style, "fo:border-bottom=\"[0-9.]+pt solid #000000\"", perl = TRUE)
  expect_no_match(last_style, "fo:border-top=\"[0-9.]+pt", perl = TRUE)
})

test_that("a wide ODT table is shrunk to the text width, words kept whole", {
  long <- strrep("question ", 14)
  xml <- odt_doc(odt_tbl("Table1", c("Variable", "n", "Mode"),
                         list(c(long, "50", long))), "Table1")
  out <- surveyframe:::sframe_odt_fit_tables(xml)
  cols <- inches(regmatches(out, gregexpr("(?<=style:column-width=\")[0-9.]+in", out, perl = TRUE))[[1]])
  expect_equal(sum(cols), 9026 / 1440, tolerance = 0.01)
  expect_gte(cols[2], (2 * 105 + 216) / 1440 - 0.001)
})

test_that("a table in a landscape section gets the landscape text width", {
  long <- strrep("question ", 40)
  xml <- odt_doc(c("<text:p text:style-name=\"SF_Landscape\"/>",
                   odt_tbl("Table1", c("Variable", "n", "Mode"), list(c(long, "50", long))),
                   "<text:p text:style-name=\"SF_Portrait\"/>",
                   odt_tbl("Table2", c("Variable", "n", "Mode"), list(c(long, "50", long)))),
                 c("Table1", "Table2"))
  out <- surveyframe:::sframe_odt_fit_tables(xml)
  w <- inches(regmatches(out, gregexpr("(?<=style:width=\")[0-9.]+in", out, perl = TRUE))[[1]])
  expect_equal(w, c(13958, 9026) / 1440, tolerance = 0.01)
})

test_that("a document with no table is unchanged", {
  xml <- odt_doc(character(0), character(0))
  expect_identical(surveyframe:::sframe_odt_fit_tables(xml), xml)
})

test_that("an ODT figure fits the text width and is not indented", {
  # first_survey's 7-inch charts ran past the right margin, pushed further
  # by the body text's first-line indent.
  fig <- function(w, h) paste0("<text:p text:style-name=\"Text_20_body\"><draw:frame draw:name=\"img1\" svg:width=\"",
                               w, "pt\" svg:height=\"", h, "pt\"><draw:image xlink:href=\"Pictures/0.png\" /></draw:frame></text:p>")
  xml <- odt_doc(c(fig(507.38, 231.95), fig(362.4, 289.9)), character(0))
  out <- surveyframe:::sframe_odt_fit_figures(xml)
  paras <- regmatches(out, gregexpr("<text:p [^>]*><draw:frame", out, perl = TRUE))[[1]]
  expect_identical(paras, rep("<text:p text:style-name=\"Figure\"><draw:frame", 2))
  w <- as.numeric(regmatches(out, gregexpr("(?<=svg:width=\")[0-9.]+(?=pt)", out, perl = TRUE))[[1]])
  h <- as.numeric(regmatches(out, gregexpr("(?<=svg:height=\")[0-9.]+(?=pt)", out, perl = TRUE))[[1]])
  expect_equal(w, c(9026 / 20, 362.4), tolerance = 0.01)
  expect_equal(h[1] / w[1], 231.95 / 507.38, tolerance = 0.001)
  expect_equal(h[2], 289.9, tolerance = 0.01)
})

test_that("an ODT table or figure stays with its number and title", {
  # first_survey's 2-row Table 9 broke across 2 pages, and Figure 2's number
  # ended a page with its title and chart on the next.
  head2 <- function(n) paste0("<text:p text:style-name=\"First_20_paragraph\"><text:span text:style-name=\"T2\">", n,
                              "</text:span></text:p>\n<text:p text:style-name=\"Text_20_body\"><text:span text:style-name=\"T1\">A title</text:span></text:p>\n")
  short <- odt_tbl("Table1", c("Value", "n", "%"), list(c("a", "1", "50"), c("b", "1", "50")))
  long <- odt_tbl("Table2", c("Value", "n", "%"), rep(list(c("a", "1", "50")), 25))
  fig <- "<text:p text:style-name=\"Figure\"><draw:frame draw:name=\"img1\" svg:width=\"100pt\" svg:height=\"50pt\"><draw:image xlink:href=\"Pictures/0.png\" /></draw:frame></text:p>"
  xml <- odt_doc(c(head2("Table 1"), short, head2("Table 2"), long, head2("Figure 1"), fig), c("Table1", "Table2"))
  out <- surveyframe:::sframe_odt_keep_together(surveyframe:::sframe_odt_fit_tables(xml))
  styles <- regmatches(out, gregexpr("(?<=<text:p text:style-name=\")[^\"]+", out, perl = TRUE))[[1]]
  expect_identical(styles[styles != "Table_20_Contents" & styles != "Figure"],
                   rep(c("SFKeep_First_20_paragraph", "SFKeep_Text_20_body"), 3))
  keep <- odt_in(out, "<style:style style:name=\"SFKeep_Text_20_body\".*?</style:style>")
  expect_match(keep, "style:parent-style-name=\"Text_20_body\"", fixed = TRUE)
  expect_match(keep, "fo:keep-with-next=\"always\"", fixed = TRUE)
  t1 <- odt_in(out, "<style:style style:name=\"Table1\" style:family=\"table\">.*?</style:style>")
  t2 <- odt_in(out, "<style:style style:name=\"Table2\" style:family=\"table\">.*?</style:style>")
  expect_match(t1, "style:may-break-between-rows=\"false\"", fixed = TRUE)
  expect_no_match(t2, "may-break-between-rows", fixed = TRUE)
})

test_that("an ODT label before a code block stays with the code", {
  xml <- odt_doc(c("<text:p text:style-name=\"Text_20_body\"><text:span text:style-name=\"T2\">To reproduce:</text:span></text:p>\n",
                   "<text:p text:style-name=\"Preformatted_20_Text\">\n<text:span>library(surveyframe)</text:span>\n</text:p>\n",
                   "<text:p text:style-name=\"Text_20_body\">Text.</text:p>\n",
                   "<text:p text:style-name=\"Preformatted_20_Text\">x</text:p>"), character(0))
  out <- surveyframe:::sframe_odt_keep_together(xml)
  styles <- regmatches(out, gregexpr("(?<=<text:p text:style-name=\")[^\"]+", out, perl = TRUE))[[1]]
  expect_identical(styles, c("SFKeep_Text_20_body", "Preformatted_20_Text", "Text_20_body", "Preformatted_20_Text"))
  expect_match(out, "<style:style style:name=\"SFKeep_Text_20_body\"", fixed = TRUE)
})

test_that("an ODT chart's item label stays with the chart's number", {
  p <- function(style, text, span = "T2") paste0("<text:p text:style-name=\"", style, "\"><text:span text:style-name=\"", span, "\">",
                                                 text, "</text:span></text:p>\n")
  fig <- "<text:p text:style-name=\"Figure\"><draw:frame draw:name=\"img1\" svg:width=\"100pt\" svg:height=\"50pt\"><draw:image xlink:href=\"Pictures/0.png\" /></draw:frame></text:p>"
  xml <- odt_doc(c("<text:p text:style-name=\"Text_20_body\">Plain text before.</text:p>\n",
                   p("Text_20_body", "How old are you?"), p("Text_20_body", "Figure 2"),
                   p("Text_20_body", "Answers to: How old are you?", "T1"), fig), character(0))
  out <- surveyframe:::sframe_odt_keep_together(xml)
  styles <- regmatches(out, gregexpr("(?<=<text:p text:style-name=\")[^\"]+", out, perl = TRUE))[[1]]
  expect_identical(styles, c("Text_20_body", rep("SFKeep_Text_20_body", 3), "Figure"))
})
