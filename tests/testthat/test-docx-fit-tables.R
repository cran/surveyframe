# tests/testthat/test-docx-fit-tables.R
#
# pandoc sets Word column widths on a fixed 5.5-inch basis, so a table in a
# landscape section filled half the page and its numbers wrapped (seen in
# LibreOffice); scaling every grid to the text width then
# stretched small tables across the page. Each column is
# now as wide as its longest cell, a table that fits keeps that width and is
# centred, a wider one is shrunk to its section's text width, and the rules
# are APA's: above the table, under the header and at the foot.

tbl <- function(headers, widths) {
  paste0("<w:tbl><w:tblPr><w:tblW w:type=\"pct\" w:w=\"5000\" /></w:tblPr><w:tblGrid>",
         paste0("<w:gridCol w:w=\"", widths, "\" />", collapse = ""), "</w:tblGrid><w:tr>",
         paste0("<w:tc><w:p><w:r><w:t>", headers, "</w:t></w:r></w:p></w:tc>", collapse = ""),
         "</w:tr></w:tbl>")
}
grid <- function(x) {
  as.numeric(regmatches(x, gregexpr("(?<=gridCol w:w=\")[0-9]+", x, perl = TRUE))[[1]])
}
sect <- function(landscape) {
  paste0("<w:p><w:pPr><w:sectPr><w:pgSz w:w=\"", if (landscape) "16838\" w:h=\"11906\" w:orient=\"landscape\"" else "11906\" w:h=\"16838\"",
         "/></w:sectPr></w:pPr></w:p>")
}

test_that("a small table keeps its natural width and is centred", {
  xml <- paste0(tbl(c("Variable", "Missing n"), c(2000, 2000)), sect(FALSE))
  out <- surveyframe:::sframe_docx_fit_tables(xml)
  w <- grid(out)
  expect_lt(sum(w), 9026)
  expect_gte(w[2], 7 * 105 + 216)
  expect_match(out, sprintf("<w:tblW w:type=\"dxa\" w:w=\"%d\" />", sum(w)), fixed = TRUE)
  expect_match(out, "<w:jc w:val=\"center\" />", fixed = TRUE)
  expect_match(out, "<w:sz w:val=\"20\" />", fixed = TRUE)
})

test_that("a table wider than the page is shrunk to its section's text width", {
  long <- strrep("word ", 40)
  xml <- paste0(tbl(c(long, "Skewness", "N"), c(3000, 400, 400)), sect(FALSE),
                tbl(c(paste(long, long), "Skewness", "N"), c(3000, 400, 400)), sect(TRUE))
  out <- surveyframe:::sframe_docx_fit_tables(xml)
  parts <- strsplit(out, "</w:sectPr>", fixed = TRUE)[[1]]
  expect_equal(sum(grid(parts[1])), 9026, tolerance = 3)
  expect_equal(sum(grid(parts[2])), 13958, tolerance = 3)
  # No column narrower than its header's longest word.
  expect_gte(grid(parts[2])[2], 8 * 105 + 216)
})

test_that("the rules are APA's: no grid, a line above, under the header and at the foot", {
  out <- surveyframe:::sframe_docx_fit_tables(paste0(tbl(c("A", "B"), c(2000, 2000)), sect(FALSE)))
  borders <- regmatches(out, regexpr("<w:tblBorders>.*?</w:tblBorders>", out, perl = TRUE))
  expect_match(borders, "<w:top w:val=\"single\"", fixed = TRUE)
  expect_match(borders, "<w:bottom w:val=\"single\"", fixed = TRUE)
  expect_match(borders, "<w:insideV w:val=\"nil\" />", fixed = TRUE)
  expect_match(borders, "<w:insideH w:val=\"nil\" />", fixed = TRUE)
  expect_match(borders, "<w:left w:val=\"nil\" />", fixed = TRUE)
  # The header row's cells carry the rule under them.
  expect_identical(lengths(regmatches(out, gregexpr("<w:tcBorders><w:bottom", out, fixed = TRUE))), 2L)
  # Word's order: the width, then jc, then the borders.
  expect_match(out, "<w:tblW [^>]*/><w:jc w:val=\"center\" /><w:tblBorders>")
})

test_that("a document with no section break is left as it is", {
  xml <- tbl(c("A", "B"), c(2000, 2000))
  expect_identical(surveyframe:::sframe_docx_fit_tables(xml), xml)
})

test_that("a shrunk table keeps every column at least its longest word, body rows too", {
  # first_survey's categorical descriptives: the n column, headed "n", was
  # shrunk below "50" and Word broke the number over 2 lines.
  row <- function(cells) paste0("<w:tr>", paste0("<w:tc><w:p><w:r><w:t>", cells,
                                                  "</w:t></w:r></w:p></w:tc>", collapse = ""), "</w:tr>")
  xml <- paste0("<w:tbl><w:tblPr><w:tblW w:type=\"pct\" w:w=\"5000\" /></w:tblPr><w:tblGrid>",
                strrep("<w:gridCol w:w=\"1000\" />", 3), "</w:tblGrid>",
                row(c("Variable", "n", "Mode")),
                row(c(strrep("question ", 9), "50", "This is my first time, every time")),
                row(c("RQ1", "RQ12", "x")),
                "</w:tbl>", sect(FALSE))
  w <- grid(surveyframe:::sframe_docx_fit_tables(xml))
  expect_equal(sum(w), 9026, tolerance = 3)
  # Capitals and digits are wide: RQ12 needs 130 twips a character.
  expect_gte(w[2], 4 * 130 + 216)
})

test_that("a header cell gets its rule inside its one cell-properties element", {
  # pandoc writes an empty <w:tcPr />; adding a second one before it made
  # 2 tcPr elements in each header cell, which the OOXML schema forbids.
  xml <- paste0("<w:tbl><w:tblPr><w:tblW w:type=\"pct\" w:w=\"5000\" /></w:tblPr><w:tblGrid>",
                "<w:gridCol w:w=\"2000\" /></w:tblGrid><w:tr><w:trPr><w:tblHeader w:val=\"on\" /></w:trPr>",
                "<w:tc><w:tcPr /><w:p><w:r><w:t>Variable</w:t></w:r></w:p></w:tc></w:tr>",
                "<w:tr><w:tc><w:tcPr /><w:p><w:r><w:t>Age</w:t></w:r></w:p></w:tc></w:tr></w:tbl>", sect(FALSE))
  out <- surveyframe:::sframe_docx_fit_tables(xml)
  cells <- regmatches(out, gregexpr("<w:tc>.*?</w:tc>", out, perl = TRUE))[[1]]
  expect_identical(lengths(regmatches(cells, gregexpr("<w:tcPr[ />]", cells))), c(1L, 1L))
  expect_match(cells[1], "<w:tcPr><w:tcBorders><w:bottom w:val=\"single\"", fixed = TRUE)
})

test_that("a short header stays on 1 line when its table is shrunk", {
  # first_survey's "Mode %" broke after "Mode".
  row <- function(cells) paste0("<w:tr>", paste0("<w:tc><w:p><w:r><w:t>", cells,
                                                  "</w:t></w:r></w:p></w:tc>", collapse = ""), "</w:tr>")
  xml <- paste0("<w:tbl><w:tblPr><w:tblW w:type=\"pct\" w:w=\"5000\" /></w:tblPr><w:tblGrid>",
                strrep("<w:gridCol w:w=\"1000\" />", 3), "</w:tblGrid>",
                row(c("Variable", "Mode %", "Missing proportion")),
                row(c(strrep("question ", 12), "56", ".00")),
                "</w:tbl>", sect(FALSE))
  w <- grid(surveyframe:::sframe_docx_fit_tables(xml))
  expect_equal(sum(w), 9026, tolerance = 3)
  expect_gte(w[2], nchar("Mode %") * 130 + 216)
  # A long header may still wrap at its words.
  expect_lt(w[3], nchar("Missing proportion") * 105 + 216)
})

test_that("tables in a section whose properties span lines are fitted too", {
  # pandoc writes the body's closing sectPr over several lines, so the plan's
  # only table, and the report's appendix tables after the last landscape
  # section, kept pandoc's full width and had no rule above or at the foot.
  multi <- "<w:sectPr>\n  <w:pgSz w:w=\"11906\" w:h=\"16838\" />\n</w:sectPr>"
  xml <- paste0(tbl(c("Objective", "Research questions"), c(3960, 3960)),
                "<w:p><w:pPr>", multi, "</w:pPr></w:p>")
  out <- surveyframe:::sframe_docx_fit_tables(xml)
  expect_match(out, "<w:jc w:val=\"center\" />", fixed = TRUE)
  expect_lt(sum(grid(out)), 9026)
  # A table after the last section's properties, as at the end of a body.
  xml2 <- paste0(tbl("A", 2000), sect(TRUE), tbl(c("Variable", "n"), c(4000, 4000)), "<w:body/>")
  out2 <- surveyframe:::sframe_docx_fit_tables(xml2)
  expect_length(gregexpr("<w:jc w:val=\"center\" />", out2, fixed = TRUE)[[1]], 2)
})

test_that("a Word table or figure stays with its number and title", {
  # first_survey's Table 1 number and title ended page 1 with the table on
  # page 2, and Figure 3's ended page 5 with the chart on page 6.
  para <- function(style, text, b = TRUE) paste0("<w:p><w:pPr><w:pStyle w:val=\"", style, "\" /></w:pPr><w:r><w:rPr>",
                                                 if (b) "<w:b /><w:bCs />" else "<w:i /><w:iCs />",
                                                 "</w:rPr><w:t xml:space=\"preserve\">", text, "</w:t></w:r></w:p>\n    ")
  row <- function(cells) paste0("<w:tr><w:trPr><w:cantSplit/></w:trPr>", paste0("<w:tc><w:p><w:r><w:t>", cells,
                                                  "</w:t></w:r></w:p></w:tc>", collapse = ""), "</w:tr>")
  table <- function(n) paste0("<w:tbl><w:tblPr></w:tblPr>", paste0(vapply(seq_len(n), function(i) row(c("a", i)), ""), collapse = ""), "</w:tbl>\n    ")
  fig <- "<w:p><w:pPr><w:pStyle w:val=\"BodyText\" /></w:pPr><w:r><w:drawing><wp:inline /></w:drawing></w:r></w:p>\n    "
  xml <- paste0(para("BodyText", "Table 1"), para("BodyText", "A title", FALSE), table(3),
                para("FirstParagraph", "Figure 1"), para("BodyText", "A title", FALSE), fig,
                para("BodyText", "Table 2"), para("BodyText", "A title", FALSE), table(25),
                para("BodyText", "Not a title"), para("BodyText", "Plain", FALSE))
  out <- surveyframe:::sframe_docx_keep_together(xml)
  outer <- gsub("(?s)<w:tbl>.*?</w:tbl>", "", out, perl = TRUE)
  paras <- regmatches(outer, gregexpr("<w:p>.*?</w:p>", outer, perl = TRUE))[[1]]
  keeps <- grepl("<w:pStyle w:val=\"[^\"]+\" /><w:keepNext />", paras)
  expect_identical(keeps, c(TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, FALSE, FALSE))
  tbls <- regmatches(out, gregexpr("(?s)<w:tbl>.*?</w:tbl>", out, perl = TRUE))[[1]]
  rows1 <- regmatches(tbls[1], gregexpr("<w:tr>.*?</w:tr>", tbls[1], perl = TRUE))[[1]]
  # Every row but the last keeps with the next, so a short table is not split.
  expect_identical(grepl("<w:keepNext />", rows1, fixed = TRUE), c(TRUE, TRUE, FALSE))
  expect_no_match(tbls[2], "keepNext", fixed = TRUE)
})

test_that("a label before a code block stays with the code", {
  # first_survey's "To reproduce:" ended page 15 with its code on page 16.
  xml <- paste0("<w:p><w:pPr><w:pStyle w:val=\"BodyText\" /></w:pPr><w:r><w:t xml:space=\"preserve\">To reproduce:</w:t></w:r></w:p>\n    ",
                "<w:p><w:pPr><w:pStyle w:val=\"SourceCode\" /></w:pPr><w:r><w:t>library(surveyframe)</w:t></w:r></w:p>\n    ",
                "<w:p><w:pPr><w:pStyle w:val=\"BodyText\" /></w:pPr><w:r><w:t>Text.</w:t></w:r></w:p>\n    ",
                "<w:p><w:pPr><w:pStyle w:val=\"SourceCode\" /></w:pPr><w:r><w:t>x</w:t></w:r></w:p>")
  out <- surveyframe:::sframe_docx_keep_together(xml)
  paras <- regmatches(out, gregexpr("<w:p>.*?</w:p>", out, perl = TRUE))[[1]]
  expect_identical(grepl("<w:keepNext />", paras, fixed = TRUE), c(TRUE, FALSE, FALSE, FALSE))
})

test_that("the paragraph after a Word table is set 12 points below it", {
  # first_survey's "Table 4" and "R code:" sat against the rule at the foot
  # of the table above.
  xml <- paste0("<w:tbl><w:tr><w:tc><w:p><w:r><w:t>1</w:t></w:r></w:p></w:tc></w:tr></w:tbl>\n    ",
                "<w:p><w:pPr><w:pStyle w:val=\"BodyText\" /><w:keepNext /></w:pPr><w:r><w:t>Table 4</w:t></w:r></w:p>\n    ",
                "<w:p><w:pPr><w:pStyle w:val=\"BodyText\" /></w:pPr><w:r><w:t>Text</w:t></w:r></w:p>")
  out <- surveyframe:::sframe_docx_space_after_tables(xml)
  paras <- regmatches(out, gregexpr("<w:p><w:pPr>.*?</w:pPr>", out, perl = TRUE))[[1]]
  expect_identical(paras[1], "<w:p><w:pPr><w:pStyle w:val=\"BodyText\" /><w:keepNext /><w:spacing w:before=\"240\" /></w:pPr>")
  expect_no_match(paras[2], "spacing", fixed = TRUE)
})

test_that("a chart's item label stays with the chart's number", {
  # first_survey's "How old are you?" ended page 4 with Figure 2 on page 5.
  p <- function(text, b = TRUE) paste0("<w:p><w:pPr><w:pStyle w:val=\"BodyText\" /></w:pPr><w:r><w:rPr>",
                                       if (b) "<w:b /><w:bCs />" else "<w:i /><w:iCs />",
                                       "</w:rPr><w:t xml:space=\"preserve\">", text, "</w:t></w:r></w:p>\n    ")
  fig <- "<w:p><w:pPr><w:pStyle w:val=\"BodyText\" /></w:pPr><w:r><w:drawing><wp:inline /></w:drawing></w:r></w:p>"
  xml <- paste0(p("Plain text before.", FALSE), p("How old are you?"), p("Figure 2"), p("Answers to: How old are you?", FALSE), fig)
  out <- surveyframe:::sframe_docx_keep_together(xml)
  paras <- regmatches(out, gregexpr("<w:p>.*?</w:p>", out, perl = TRUE))[[1]]
  expect_identical(grepl("<w:keepNext />", paras, fixed = TRUE), c(FALSE, TRUE, TRUE, TRUE, FALSE))
})
