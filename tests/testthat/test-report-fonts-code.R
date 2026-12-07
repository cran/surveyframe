# tests/testthat/test-report-fonts-code.R
# Code in a Word or LaTeX report took the
# body's double spacing (and in Word, Times New Roman), and the LaTeX PDF was
# set in Latin Modern and the Typst PDF in Libertinus Serif, where APA 7 and
# the Word and ODT reports use Times.

test_that("the Word and ODT reference documents single-space code in a monospaced face", {
  ref <- function(file, part) {
    d <- tempfile("ref-")
    utils::unzip(system.file("templates", file, package = "surveyframe"), exdir = d)
    on.exit(unlink(d, recursive = TRUE))
    paste(readLines(file.path(d, part), warn = FALSE), collapse = "\n")
  }
  w <- ref("apa-reference.docx", "word/styles.xml")
  code <- regmatches(w, regexpr("(?s)<w:style [^>]*w:styleId=\"SourceCode\">.*?</w:style>", w, perl = TRUE))
  expect_length(code, 1)
  expect_match(code, "w:line=\"240\"", fixed = TRUE)
  expect_match(code, "Courier New", fixed = TRUE)
  verb <- regmatches(w, regexpr("(?s)<w:style [^>]*w:styleId=\"VerbatimChar\">.*?</w:style>", w, perl = TRUE))
  expect_match(verb, "Courier New", fixed = TRUE)
  o <- ref("apa-reference.odt", "styles.xml")
  pre <- regmatches(o, regexpr("(?s)<style:style style:name=\"Preformatted_20_Text\".*?</style:style>", o, perl = TRUE))
  expect_match(pre, "fo:line-height=\"100%\"", fixed = TRUE)
})

test_that("the LaTeX templates single-space code and ask for a Times face", {
  for (f in c("report.qmd", "plan.qmd")) {
    src <- paste(readLines(system.file("templates", f, package = "surveyframe"), warn = FALSE),
                 collapse = "\n")
    expect_match(src, "\\AtBeginEnvironment{Shaded}{\\ifdefined\\setstretch\\setstretch{1}\\fi}", fixed = TRUE)
    expect_match(src, "\\IfFontExistsTF{TeX Gyre Termes}", fixed = TRUE)
  }
})

test_that("the LaTeX templates wrap long code lines at the margin", {
  # A code line longer than the page ran off the right edge of the LaTeX PDF
  # and was cut. fvextra's breaklines wraps it, with a continuation mark.
  for (f in c("report.qmd", "plan.qmd")) {
    src <- paste(readLines(system.file("templates", f, package = "surveyframe"), warn = FALSE),
                 collapse = "\n")
    expect_match(src, "\\usepackage{fvextra}", fixed = TRUE)
    expect_match(src, "\\RecustomVerbatimEnvironment{Highlighting}{Verbatim}{breaklines,", fixed = TRUE)
  }
})

test_that("the Typst serif is the first Times face Typst has, else none", {
  have <- c("DejaVu Sans Mono", "Liberation Serif", "TeX Gyre Termes")
  expect_identical(sframe_typst_serif(fonts = have), "TeX Gyre Termes")
  expect_identical(sframe_typst_serif(fonts = c("Times New Roman", "TeX Gyre Termes")), "Times New Roman")
  expect_identical(sframe_typst_serif(fonts = "Liberation Serif"), "Liberation Serif")
  expect_identical(sframe_typst_serif(fonts = c("Libertinus Serif", "DejaVu Sans Mono")), "")
  expect_identical(sframe_typst_serif(fonts = character(0)), "")
})

test_that("a rendered LaTeX PDF uses a Times face and single-spaced code", {
  skip_on_cran()
  skip_if_not_slow()
  skip_if(!nzchar(Sys.which("quarto")) && is.na(sframe_quarto_find()$path), "Quarto is not installed")
  skip_if(!nzchar(sframe_latex_engine()), "no LaTeX engine")
  skip_if(!nzchar(Sys.which("pdffonts")) || !nzchar(Sys.which("pdftotext")), "poppler-utils missing")
  fonts <- system2("fc-list", c(":", "family"), stdout = TRUE)
  skip_if(!any(grepl("TeX Gyre Termes|Times New Roman", fonts)), "no Times face installed")
  old <- options(surveyframe.use_quarto = TRUE)
  on.exit(options(old), add = TRUE)
  d <- sframe_demo("first_survey", preview = FALSE)
  out <- tempfile(fileext = ".pdf")
  on.exit(unlink(out), add = TRUE)
  suppressMessages(render_report(d$instrument, d$responses, output_file = out,
                                 format = "pdf", open = FALSE))
  used <- system2("pdffonts", shQuote(out), stdout = TRUE)
  expect_true(any(grepl("TeXGyreTermes|TimesNewRoman", used)))
  # The reproduce block's first two lines sit about 1 line apart, not 2
  bbox <- system2("pdftotext", c("-bbox", shQuote(out), "-"), stdout = TRUE)
  words <- grep("<word ", bbox, value = TRUE)
  y <- as.numeric(sub(".*yMin=\"([0-9.]+)\".*", "\\1", words))
  at <- grep(">library\\(surveyframe\\)<", words)
  expect_true(length(at) >= 1)
  at <- at[length(at)]
  nxt <- which(seq_along(y) > at & y > y[at])[1]
  gap <- y[nxt] - y[at]
  expect_gt(gap, 0)
  expect_lt(gap, 16)
})

test_that("the Typst serif is read from Quarto's font list, which it prints on stderr", {
  skip_on_cran()
  q <- sframe_quarto_find()$path
  skip_if(is.null(q) || is.na(q) || !nzchar(q), "Quarto is not installed")
  listed <- suppressWarnings(system2(q, c("typst", "fonts"), stdout = TRUE, stderr = TRUE))
  skip_if(!any(trimws(listed) %in% c("Times New Roman", "TeX Gyre Termes", "Liberation Serif")),
          "no Times face available to Typst")
  old <- surveyframe:::.sframe_quarto_env$typst_fonts
  rm(list = intersect("typst_fonts", ls(surveyframe:::.sframe_quarto_env)),
     envir = surveyframe:::.sframe_quarto_env)
  on.exit(assign("typst_fonts", old, envir = surveyframe:::.sframe_quarto_env), add = TRUE)
  expect_true(nzchar(sframe_typst_serif(q)))
})

test_that("a rendered Typst PDF sets body and title in a Times face", {
  skip_on_cran()
  skip_if_not_slow()
  q <- sframe_quarto_find()$path
  skip_if(is.null(q) || is.na(q) || !nzchar(q), "Quarto is not installed")
  skip_if(!nzchar(Sys.which("pdffonts")), "poppler-utils missing")
  skip_if(!nzchar(sframe_typst_serif(q)), "no Times face available to Typst")
  old <- options(surveyframe.use_quarto = TRUE, surveyframe.latex = FALSE)
  on.exit(options(old), add = TRUE)
  d <- sframe_demo("first_survey", preview = FALSE)
  out <- tempfile(fileext = ".pdf")
  on.exit(unlink(out), add = TRUE)
  suppressMessages(render_report(d$instrument, d$responses, output_file = out,
                                 format = "pdf", open = FALSE))
  used <- system2("pdffonts", shQuote(out), stdout = TRUE)[-(1:2)]
  serif <- grep("Mono", used, value = TRUE, invert = TRUE)
  expect_true(length(serif) > 0)
  expect_false(any(grepl("Libertinus", serif)))
})
