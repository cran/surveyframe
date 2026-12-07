# read_responses() checks every value against the
# codebook, lists the problems in an attribute and warns once. The file
# loads, and values = "error" stops instead. It recodes nothing but spaces
# around a code.

rp_instrument <- function() {
  sframe_instrument("Intake check", components = list(
    sframe_choice_set("agree", 1:5, c("Strongly disagree", "Disagree", "Neutral",
                                      "Agree", "Strongly agree")),
    sframe_choice_set("format", c("in_person", "online"), c("In person", "Online")),
    sframe_item("q1", "The course was useful.", "likert", choice_set = "agree"),
    sframe_item("format", "How did you attend?", "single_choice", choice_set = "format"),
    sframe_item("visits", "How many visits?", "numeric", slider_min = 0),
    sframe_item("stars", "Your rating", "rating", rating_max = 5),
    sframe_item("note", "Anything else?", "textarea")))
}

rp_data <- function() {
  data.frame(
    respondent_id = c("R1", "R2", "R3", "R4", "R5", "R6", "R2", "R8"),
    started_at = c("2026-06-01T09:00:00Z", "2026-06-01T09:00:00Z", "yesterday",
                   "2026-06-01T09:00:00Z", "2026-06-01T09:00:00Z", "2026-06-01T09:00:00Z",
                   "2026-06-01T09:00:00Z", "2026-06-01T09:00:00Z"),
    submitted_at = c("2026-06-01T09:10:00Z", "2026-06-01T09:10:00Z", "2026-06-01T09:10:00Z",
                     "2026-06-01T08:50:00Z", "2026-06-01T09:10:00Z", "2026-06-01T09:10:00Z",
                     "2026-06-01T09:10:00Z", "2026-06-01T09:10:00Z"),
    q1 = c("1", "7", "99", "-9", "0", "2.5", "4", "5"),
    format = c("in_person", "hybrid", "Online", "online ", "online", "in_person", "online", "in_person"),
    visits = c("3", "-2", "1", "0", "4", "2", "5", "1"),
    stars = c("5", "4", "6", "3.5", "1", "2", "3", "4"),
    note = c("  kept as typed  ", "", "fine", "ok", "x", "y", "z", "w"),
    stringsAsFactors = FALSE)
}

test_that("each value the codebook does not accept is named, with its rows", {
  p <- suppressWarnings(suppressMessages(read_responses(rp_data(), rp_instrument(), strict = FALSE)))
  pr <- attr(p, "sframe_problems")
  key <- paste(pr$column, pr$problem, pr$value)
  expect_true(all(c("q1 undeclared 7", "q1 undeclared 99", "q1 undeclared -9", "q1 undeclared 0",
                    "q1 fraction 2.5", "format undeclared hybrid", "format label Online",
                    "format spaces online ", "visits limits -2", "stars limits 6",
                    "stars fraction 3.5", "respondent_id duplicate R2",
                    "started_at time yesterday") %in% key))
  expect_true(any(pr$column == "submitted_at" & pr$problem == "order" & pr$rows == "4"))
  expect_identical(pr$rows[key == "q1 undeclared 99"], "3")
  expect_identical(pr$rows[key == "respondent_id duplicate R2"], "2, 7")
  expect_true(all(c("column", "problem", "description", "value", "count", "rows") %in% names(pr)))
  # Text answers are not checked, and keep their spaces.
  expect_false("note" %in% pr$column)
  expect_identical(p$note[1], "  kept as typed  ")
})

test_that("nothing is recoded but the spaces around a code", {
  p <- suppressWarnings(suppressMessages(read_responses(rp_data(), rp_instrument(), strict = FALSE)))
  expect_identical(p$q1, c(1, 7, 99, -9, 0, 2.5, 4, 5))
  expect_identical(p$format, c("in_person", "hybrid", "Online", "online", "online",
                               "in_person", "online", "in_person"))
  expect_identical(p$visits, c(3, -2, 1, 0, 4, 2, 5, 1))
})

test_that("read_responses() warns once and loads, and stops only under values = \"error\"", {
  # Value problems warn and the file loads by
  # default, under strict = TRUE too. strict concerns columns only.
  w <- testthat::capture_warnings(r <- suppressMessages(read_responses(rp_data(), rp_instrument())))
  hits <- grep("values the instrument does not accept", w, value = TRUE)
  expect_length(hits, 1)
  expect_match(hits, "sframe_problems")
  expect_identical(nrow(r), 8L)
  expect_gt(nrow(attr(r, "sframe_problems")), 0)
  expect_error(suppressWarnings(suppressMessages(
    read_responses(rp_data(), rp_instrument(), values = "error"))),
    class = "sframe_import_error", regexp = "values = \"warn\"")
  expect_error(read_responses(rp_data(), rp_instrument(), values = "stop"))
  # Spaces alone do not stop a read, even under values = "error".
  clean <- rp_data()[c(1, 8), ]
  clean$format <- c("in_person ", "online")
  r <- suppressWarnings(suppressMessages(read_responses(clean, rp_instrument(), values = "error")))
  expect_identical(r$format, c("in_person", "online"))
  expect_identical(attr(r, "sframe_problems")$problem, "spaces")
  # A repeated respondent id is a value problem: it warns by default and
  # stops under values = "error".
  dup <- rp_data()[c(1, 8), ]
  dup$respondent_id <- c("R1", "R1")
  r <- suppressWarnings(suppressMessages(read_responses(dup, rp_instrument())))
  expect_identical(attr(r, "sframe_problems")$problem, "duplicate")
  expect_error(suppressWarnings(suppressMessages(
    read_responses(dup, rp_instrument(), values = "error"))),
    class = "sframe_import_error", regexp = "respondent id given more than once")
})

test_that("a clean file has an empty problems table and no warning", {
  clean <- rp_data()[c(1, 8), ]
  expect_no_warning(r <- suppressMessages(read_responses(clean, rp_instrument())))
  expect_identical(nrow(attr(r, "sframe_problems")), 0L)
})

test_that("sframe_response_problems() checks a data frame without reading it", {
  pr <- sframe_response_problems(data.frame(q1 = c(1, 4, 7, 99, 2.5)), rp_instrument())
  expect_identical(pr$value, c("7", "99", "2.5"))
  expect_identical(pr$problem, c("undeclared", "undeclared", "fraction"))
})

test_that("matrix rows, multiple choice and ranking columns are checked by their item", {
  ins <- sframe_instrument("Batteries", components = list(
    sframe_choice_set("agree", 1:5, c("SD", "D", "N", "A", "SA")),
    sframe_choice_set("opts", c("a", "b", "c"), c("A", "B", "C")),
    sframe_item("session", "Rate each session", "matrix", choice_set = "agree",
                matrix_items = c("Lectures", "Labs")),
    sframe_item("pick", "Pick any", "multiple_choice", choice_set = "opts"),
    sframe_item("order", "Rank these", "ranking", choice_set = "opts")))
  d <- data.frame(session__Lectures = c(1, 7), session__Labs = c(2, 3),
                  pick__a = c(1, 2), pick__b = c(0, 1), pick__c = c(1, 0),
                  order__a = c(1, 4), order__b = c(2, 1), order__c = c(3, 2), check.names = FALSE)
  pr <- sframe_response_problems(d, ins)
  expect_identical(paste(pr$column, pr$value),
                   c("session__Lectures 7", "pick__a 2", "order__a 4"))
})

test_that("codes such as 01 stay text: 01 is accepted and 1 is not", {
  ins <- sframe_instrument("Zero codes", components = list(
    sframe_choice_set("site", c("01", "02"), c("North", "South")),
    sframe_item("site", "Which site?", "single_choice", choice_set = "site")))
  pr <- sframe_response_problems(data.frame(site = c("01", "1", "02")), ins)
  expect_identical(pr$value, "1")
  cleaned <- sframe_clean_column(c("01", "1", "02"), "site", ins)
  expect_identical(as.vector(cleaned), c("01", NA, "02"))
})
