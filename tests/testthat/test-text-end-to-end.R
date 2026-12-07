# Open-ended answers followed from storage to the report,
# on a set written to break each stage.

sv_hostile <- function() {
  h <- c(
    comma = "Good, but slow; very \"slow\" and 'odd'",
    newline = "Line one\nLine two\n\nAfter a blank line",
    spaces = "  padded answer\t ",
    only_spaces = "   ",
    latin = "Caf\u00e9 cr\u00e8me br\u00fbl\u00e9e na\u00efve",
    arabic = "\u0627\u0644\u062e\u062f\u0645\u0629 \u0645\u0645\u062a\u0627\u0632\u0629",
    dhivehi = "\u078e\u07ab\u078b\u07aa \u0796\u07ac\u0780\u07ac\u0787\u07b0",
    chinese = "\u670d\u52a1\u5f88\u597d",
    emoji = "Great \U0001F600 service \U0001F44D",
    long = paste(rep("word", 1250), collapse = " "),
    formula1 = "=SUM(A1)", formula2 = "+1", formula3 = "-2", formula4 = "@x",
    html = "<b>bold</b> <script>alert(1)</script>",
    markdown = "**x** and [a](b)",
    digits = "5", na_text = "NA", na2 = "N/A", none = "none", dash = "-", empty = "",
    email = "me@example.com", phone = "+960 777-1234")
  list(answers = h,
       data = data.frame(respondent_id = sprintf("r%02d", seq_along(h)), fb = unname(h),
                         stringsAsFactors = FALSE),
       instrument = sframe_instrument("t", components = list(
         sframe_item("fb", "Your feedback", "textarea"))))
}

sv_expected_back <- function(h) {
  want <- unname(h)
  want[!nzchar(trimws(want))] <- NA_character_
  want
}

test_that("a CSV round trip keeps every answer, and a blank answer reads as missing", {
  hs <- sv_hostile()
  f <- tempfile(fileext = ".csv")
  on.exit(unlink(f), add = TRUE)
  utils::write.csv(hs$data, f, row.names = FALSE, fileEncoding = "UTF-8", na = "")
  r <- suppressWarnings(read_responses(f, hs$instrument))
  expect_identical(as.character(r$fb), sv_expected_back(hs$answers))
  # "NA" typed by a respondent stays text.
  expect_identical(r$fb[names(hs$answers) == "na_text"], "NA")
  expect_identical(nchar(r$fb[names(hs$answers) == "long"]), 6249L)
})

test_that("Stata and SPSS files keep every answer, SPSS apart from trailing spaces", {
  skip_if_not_installed("haven")
  hs <- sv_hostile()
  want <- sv_expected_back(hs$answers)
  for (fmt in c("dta", "sav")) {
    f <- tempfile(fileext = paste0(".", fmt))
    export_responses(hs$data, hs$instrument, f)
    raw <- if (fmt == "dta") haven::read_dta(f) else haven::read_sav(f)
    r <- suppressWarnings(read_responses(as.data.frame(raw), hs$instrument))
    got <- as.character(r$fb)
    if (fmt == "sav") want[names(hs$answers) == "spaces"] <- sub(" +$", "", want[names(hs$answers) == "spaces"])
    expect_identical(got, want, info = fmt)
    # A path to the binary file is refused with the reader to use.
    expect_error(read_responses(f, hs$instrument), "haven::read_")
    unlink(f)
  }
})

test_that("every script keeps its letters and marks, and the note says how text is split", {
  hs <- sv_hostile()
  cl <- sframe_clean_text(hs$data, "fb", instrument = hs$instrument)
  toks <- surveyframe:::.sframe_tokenise(cl)
  by_name <- stats::setNames(toks, names(hs$answers)[attr(cl, "respondent")])
  # Thaana vowels are combining marks: each word stays whole.
  expect_identical(by_name$dhivehi, c("\u078e\u07ab\u078b\u07aa", "\u0796\u07ac\u0780\u07ac\u0787\u07b0"))
  expect_identical(by_name$arabic, c("\u0627\u0644\u062e\u062f\u0645\u0629", "\u0645\u0645\u062a\u0627\u0632\u0629"))
  expect_identical(by_name$latin, c("caf\u00e9", "cr\u00e8me", "br\u00fbl\u00e9e", "na\u00efve"))
  # No spaces, no division into words.
  expect_identical(by_name$chinese, "\u670d\u52a1\u5f88\u597d")
  expect_identical(by_name$emoji, c("great", "service"))
  # Blank and punctuation-only answers are not analysed.
  expect_false(any(c("only_spaces", "dash", "empty") %in% names(by_name)))
  expect_identical(length(cl), 21L)
})

test_that("each text result counts the answers analysed and blank, and names the stop list", {
  hs <- sv_hostile()
  run <- function(m, opt = list()) sframe_run_one_block(list(id = "b", method = m, roles = list(item = "fb"),
                                                            options = opt), hs$data, hs$instrument)
  r <- run("term_freq")
  expect_identical(c(r$n_total, r$n_used, r$n_blank), c(24L, 21L, 3L))
  expect_match(r$table_note, "21 of 24 answers analysed. 3 were blank")
  expect_match(r$table_note, "174 words of the Snowball English stop-word list")
  expect_match(r$table_note, "top_n = 30 \\(default\\)")
  expect_match(run("term_freq", list(stop_words = character(0)))$table_note, "No stop words are removed")
  expect_match(run("term_context", list(term = "slow", window = 3))$table_note, "window = 3 \\(declared\\)")
  expect_match(run("tidy_sentiment")$table_note, "Stop words are kept")
  # A table that quotes answers says they may identify a person, and the
  # others do not.
  expect_match(run("term_context", list(term = "slow"))$table_note, "may name or identify a person")
  expect_no_match(r$table_note, "identify a person")
  expect_no_match(r$table_note, "  ")
  full <- data.frame(fb = rep("good coffee", 12), stringsAsFactors = FALSE)
  r0 <- sframe_run_one_block(list(id = "b", method = "term_freq", roles = list(item = "fb"), options = list()),
                             full, hs$instrument)
  expect_match(r0$table_note, "12 of 12 answers analysed. None was blank")
})

test_that("HTML and Markdown in an answer print as text in the HTML report", {
  hs <- sv_hostile()
  blk <- list(id = "b", method = "term_context", roles = list(item = "fb"),
              options = list(term = "bold", window = 3),
              research_question = "Where does bold appear?")
  r <- sframe_run_one_block(blk, hs$data, hs$instrument)
  h <- sframe_format_result(r, hs$instrument, data = hs$data, format = "html")$html
  expect_false(grepl("<script>", h, fixed = TRUE))
  expect_false(grepl("<b>bold", h, fixed = TRUE))
})

test_that("keyword in context names each respondent as the responses file does, after exclusions", {
  txt <- c("the coffee was hot", "no coffee today", "coffee and cake", "tea only",
           "coffee again", "more coffee", "coffee is fine", "just tea", "coffee time",
           "good coffee", "coffee coffee", "cold coffee")
  ins <- sframe_instrument("t", components = list(sframe_item("fb", "Your feedback", "textarea")))
  blk <- list(id = "b", method = "term_context", roles = list(item = "fb", term = "coffee"),
              options = list())
  with_id <- data.frame(respondent_id = sprintf("R%02d", seq_along(txt)), fb = txt,
                        stringsAsFactors = FALSE)
  # run_analysis_plan() drops excluded rows this way, keeping row names.
  kept <- with_id[-c(1, 3), , drop = FALSE]
  r <- sframe_run_one_block(blk, kept, ins)
  expect_false(any(c("R01", "R03") %in% r$table$respondent))
  expect_identical(r$table$respondent[1:2], c("R02", "R05"))
  # Without an id column, the row in the responses as read.
  no_id <- data.frame(fb = txt, stringsAsFactors = FALSE)[-c(1, 3), , drop = FALSE]
  r2 <- sframe_run_one_block(blk, no_id, ins)
  expect_identical(r2$table$respondent[1:2], c(2L, 5L))
})
