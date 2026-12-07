# tests/testthat/test-read-excel-files.R
# Files as Excel writes them: "Unicode text" (UTF-16), a first line
# "sep=;", and respondent ids given twice or left empty. The first stopped
# with "input string 1 is invalid", the second gave undeclared headers, and
# repeated ids passed without a word.

excel_fixture <- function() {
  sframe_instrument("Excel", components = list(
    sframe_item("age", "Age?", type = "numeric"),
    sframe_item("note", "Note?", type = "text")))
}

test_that("a UTF-16 file is read as UTF-8, with a message", {
  path <- tempfile(fileext = ".csv")
  txt <- "respondent_id\tage\tnote\r\nR1\t30\tcafé\r\nR2\t41\tfine\r\n"
  con <- file(path, "wb")
  writeBin(as.raw(c(0xff, 0xfe)), con)
  writeBin(iconv(txt, from = "UTF-8", to = "UTF-16LE", toRaw = TRUE)[[1]], con)
  close(con)
  expect_message(d <- read_responses(path, excel_fixture(), respondent_id = "respondent_id"),
                 "UTF-16")
  expect_identical(as.character(d$note), c("café", "fine"))
  expect_equal(as.numeric(d$age), c(30, 41))
})

test_that("Excel's sep=; line sets the separator and is dropped", {
  path <- tempfile(fileext = ".csv")
  writeLines(c("sep=;", "respondent_id;age;note", "R1;30;a", "R2;41;b"), path)
  expect_message(d <- read_responses(path, excel_fixture(), respondent_id = "respondent_id"),
                 "sep=;")
  expect_identical(nrow(d), 2L)
  expect_equal(as.numeric(d$age), c(30, 41))
})

test_that("repeated and empty respondent ids are named", {
  data <- data.frame(respondent_id = c("R1", "R1", "", "R3"), age = c(1, 2, 3, 4),
                     note = "x", stringsAsFactors = FALSE)
  # The repeated id is also in the problems table, with its 1 warning.
  expect_warning(
    msgs <- testthat::capture_messages(read_responses(data, excel_fixture(), respondent_id = "respondent_id")),
    "a respondent id given more than once", class = "sframe_problems_warning")
  expect_true(any(grepl("1 respondent id appears more than once in `respondent_id`: 'R1'", msgs, fixed = TRUE)))
  expect_true(any(grepl("1 row has no respondent id", msgs, fixed = TRUE)))
})

test_that("haven's tagged missing values read as missing", {
  skip_if_not_installed("haven")
  data <- data.frame(respondent_id = c("R1", "R2", "R3"), note = "x", stringsAsFactors = FALSE)
  data$age <- haven::labelled(c(30, haven::tagged_na("a"), haven::tagged_na("b")),
                              labels = c(Refused = haven::tagged_na("a")))
  d <- read_responses(data, excel_fixture(), respondent_id = "respondent_id")
  expect_identical(sum(is.na(d$age)), 2L)
  qr <- suppressMessages(sframe_quality_results(d, excel_fixture()))
  expect_equal(unname(qr$missing$item_miss_rate[["age"]]), 2 / 3)
})
