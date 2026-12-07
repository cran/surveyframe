# tests/testthat/test-report-toc-filled.R
# pandoc left the Word TOC field and the
# OpenDocument index body empty, so the contents opened blank in
# LibreOffice, Word on the web and Google Docs.

docx_toc_xml <- paste0(
  "<w:body><w:sdt><w:sdtContent><w:p><w:pPr><w:pStyle w:val=\"TOCHeading\" /></w:pPr><w:r><w:t xml:space=\"preserve\">Table of contents</w:t></w:r></w:p>",
  "<w:p><w:r><w:fldChar w:fldCharType=\"begin\" w:dirty=\"true\" /><w:instrText xml:space=\"preserve\">TOC \\o &quot;1-3&quot; \\h \\z \\u</w:instrText><w:fldChar w:fldCharType=\"separate\" /><w:fldChar w:fldCharType=\"end\" /></w:r></w:p></w:sdtContent></w:sdt>",
  "<w:bookmarkStart w:id=\"21\" w:name=\"sec-study\" />",
  "<w:p><w:pPr><w:pStyle w:val=\"Heading2\" /></w:pPr><w:r><w:t xml:space=\"preserve\">Study &amp; aims</w:t></w:r></w:p>",
  "<w:p><w:pPr><w:pStyle w:val=\"Heading3\" /><w:keepNext /></w:pPr><w:r><w:t xml:space=\"preserve\">RQ 1</w:t></w:r></w:p>",
  "<w:p><w:pPr><w:pStyle w:val=\"Heading4\" /></w:pPr><w:r><w:t>Deep</w:t></w:r></w:p></w:body>")

test_that("the Word TOC field holds a linked entry for each heading of levels 1 to 3", {
  out <- sframe_docx_fill_toc(docx_toc_xml)
  expect_match(out, "<w:pStyle w:val=\"TOC1\" /></w:pPr><w:r><w:fldChar w:fldCharType=\"begin\" w:dirty=\"true\" />", fixed = TRUE)
  expect_match(out, "<w:hyperlink w:anchor=\"_TocSF0001\" w:history=\"1\"><w:r><w:t xml:space=\"preserve\">Study &amp; aims</w:t>", fixed = TRUE)
  expect_match(out, "<w:pStyle w:val=\"TOC2\" /></w:pPr><w:hyperlink w:anchor=\"_TocSF0002\"", fixed = TRUE)
  expect_match(out, "RQ 1</w:t></w:r></w:hyperlink><w:r><w:fldChar w:fldCharType=\"end\" /></w:r></w:p>", fixed = TRUE)
  expect_false(grepl(">Deep</w:t></w:r></w:hyperlink>", out, fixed = TRUE))
  # Each listed heading carries the bookmark its entry links to
  expect_match(out, "<w:pStyle w:val=\"Heading2\" /></w:pPr><w:bookmarkStart w:id=\"90001\" w:name=\"_TocSF0001\" /><w:bookmarkEnd w:id=\"90001\" />", fixed = TRUE)
  expect_match(out, "<w:keepNext /></w:pPr><w:bookmarkStart w:id=\"90002\" w:name=\"_TocSF0002\" />", fixed = TRUE)
  # The field opens and closes once
  expect_equal(lengths(regmatches(out, gregexpr("fldCharType=\"begin\"", out))), 1L)
  expect_equal(lengths(regmatches(out, gregexpr("fldCharType=\"end\"", out))), 1L)
  # A document with no TOC is left as it is
  expect_identical(sframe_docx_fill_toc("<w:p><w:pPr><w:pStyle w:val=\"Heading2\" /></w:pPr></w:p>"),
                   "<w:p><w:pPr><w:pStyle w:val=\"Heading2\" /></w:pPr></w:p>")
})

test_that("Word gets toc styles only where the reference document has none", {
  st <- sframe_docx_toc_styles("<w:styles><w:style w:styleId=\"TOC1\" /></w:styles>")
  expect_false(grepl("w:styleId=\"TOC1\"><w:name", st, fixed = TRUE))
  expect_match(st, "w:styleId=\"TOC2\"><w:name w:val=\"toc 2\" />", fixed = TRUE)
  expect_match(st, "<w:ind w:left=\"1440\" w:firstLine=\"0\" />", fixed = TRUE)
})

test_that("the OpenDocument contents gain a body that links each heading", {
  xml <- paste0(
    "<text:table-of-content><text:table-of-content-source text:outline-level=\"3\">",
    "<text:index-title-template text:style-name=\"Contents_20_Heading\">Table of contents</text:index-title-template>",
    "</text:table-of-content-source></text:table-of-content>",
    "<text:h text:style-name=\"Heading_20_2\" text:outline-level=\"2\"><text:bookmark-start text:name=\"sec-study\" />Study<text:bookmark-end text:name=\"sec-study\" /></text:h>",
    "<text:h text:style-name=\"Heading_20_3\" text:outline-level=\"3\">RQ 1</text:h>")
  out <- sframe_odt_fill_toc(xml)
  expect_match(out, "</text:table-of-content-source><text:index-body><text:index-title text:name=\"SFContentsTitle\"><text:p text:style-name=\"Contents_20_Heading\">Table of contents</text:p></text:index-title>", fixed = TRUE)
  expect_match(out, "<text:p text:style-name=\"Contents_20_1\"><text:a xlink:type=\"simple\" xlink:href=\"#sec-study\">Study</text:a></text:p>", fixed = TRUE)
  expect_match(out, "<text:p text:style-name=\"Contents_20_2\"><text:a xlink:type=\"simple\" xlink:href=\"#_TocSF0002\">RQ 1</text:a></text:p>", fixed = TRUE)
  expect_match(out, "text:outline-level=\"3\"><text:bookmark text:name=\"_TocSF0002\" />RQ 1</text:h>", fixed = TRUE)
  # Run twice, it adds nothing
  expect_identical(sframe_odt_fill_toc(out), out)
  st <- sframe_odt_toc_styles("<office:styles></office:styles>")
  expect_match(st, "style:name=\"Contents_20_3\"", fixed = TRUE)
  expect_match(st, "style:name=\"Contents_20_Heading\"", fixed = TRUE)
})

test_that("rendered Word and OpenDocument reports open with their contents listed", {
  skip_on_cran()
  skip_if_not_slow()
  skip_if(!nzchar(Sys.which("zip")), "zip is not installed")
  q <- sframe_quarto_find()$path
  skip_if(is.null(q) || is.na(q) || !nzchar(q), "Quarto is not installed")
  old <- options(surveyframe.use_quarto = TRUE)
  on.exit(options(old), add = TRUE)
  d <- sframe_demo("first_survey", preview = FALSE)
  part <- function(file, member) {
    x <- tempfile("toc-")
    on.exit(unlink(x, recursive = TRUE))
    utils::unzip(file, exdir = x)
    paste(readLines(file.path(x, member), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  }
  w <- tempfile(fileext = ".docx"); o <- tempfile(fileext = ".odt")
  on.exit(unlink(c(w, o)), add = TRUE)
  suppressMessages(render_report(d$instrument, d$responses, output_file = w, format = "docx", sections = "full", open = FALSE))
  suppressMessages(render_report(d$instrument, d$responses, output_file = o, format = "odt", sections = "full", open = FALSE))
  doc <- part(w, "word/document.xml")
  expect_match(doc, "<w:hyperlink w:anchor=\"_TocSF[0-9]+\" w:history=\"1\"><w:r><w:t xml:space=\"preserve\">Data Quality</w:t>")
  expect_match(part(w, "word/styles.xml"), "w:styleId=\"TOC2\"", fixed = TRUE)
  con <- part(o, "content.xml")
  expect_match(con, "xlink:href=\"#sec-quality\">Data Quality</text:a>", fixed = TRUE)
  expect_match(part(o, "styles.xml"), "style:name=\"Contents_20_1\"", fixed = TRUE)
})
