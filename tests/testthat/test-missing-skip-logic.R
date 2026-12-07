# tests/testthat/test-missing-skip-logic.R
# A question skip logic did not show a respondent leaves an empty cell that
# is not a missing answer. sframe_quality_results() and the missing_data method used
# to count it as missing, so a question shown to 14 of 120 respondents read
# as 88 percent missing.

skip_logic_fixture <- function() {
  ins <- sframe_instrument("Skip logic", components = list(
    sframe_choice_set("who", c("delegate", "visitor"), c("Delegate", "Visitor")),
    sframe_item("who", "Who are you?", type = "single_choice", choice_set = "who"),
    sframe_item("sessions", "How many sessions?", type = "numeric"),
    sframe_item("note", "Anything else?", type = "text"),
    sframe_branch(item_id = "sessions", depends_on = "who", operator = "==",
                  value = "delegate", action = "show")))
  data <- data.frame(
    who = c("delegate", "delegate", "delegate", "delegate", "visitor", "visitor"),
    sessions = c(3, NA, 5, 2, NA, NA),
    note = c("a", "b", NA, "c", "d", "e"),
    stringsAsFactors = FALSE)
  list(ins = ins, data = data)
}

test_that("a question hidden by skip logic is not counted as missing", {
  f <- skip_logic_fixture()
  hidden <- surveyframe:::sframe_hidden_cells(f$data, f$ins, c("sessions", "note"))
  expect_identical(unname(hidden[, "sessions"]), c(FALSE, FALSE, FALSE, FALSE, TRUE, TRUE))
  expect_false(any(hidden[, "note"]))

  res <- surveyframe:::sframe_missing_data_results(f$data, f$ins, c("sessions", "note"))
  tab <- res$item_missing
  # 1 of the 4 delegates asked left it empty: 25 percent, not 3 of 6.
  expect_identical(tab$missing_n[tab$variable == "sessions"], 1L)
  expect_equal(tab$missing_prop[tab$variable == "sessions"], 0.25)
  expect_identical(tab$not_shown_n[tab$variable == "sessions"], 2L)
  expect_equal(tab$missing_prop[tab$variable == "note"], 1 / 6)
  # The visitors were asked 1 question and answered it.
  expect_equal(res$respondent_missing$missing_prop[5:6], c(0, 0))
})

test_that("sframe_quality_results() leaves skipped questions out of its missingness", {
  f <- skip_logic_fixture()
  qr <- suppressMessages(sframe_quality_results(f$data, f$ins))
  expect_equal(unname(qr$missing$item_miss_rate[["sessions"]]), 0.25)
  expect_equal(unname(qr$missing$respondent_miss[5:6]), c(0, 0))
  expect_identical(unname(qr$missing$not_shown[["sessions"]]), 2)
})

test_that("without skip logic the figures are as before", {
  f <- skip_logic_fixture()
  f$ins$branching <- list()
  res <- surveyframe:::sframe_missing_data_results(f$data, f$ins, c("sessions", "note"))
  expect_equal(res$item_missing$missing_prop[1], 3 / 6)
  expect_false("not_shown_n" %in% names(res$item_missing))
})

test_that("a multi-select controls a question through its option columns", {
  ins <- sframe_instrument("Multi", components = list(
    sframe_choice_set("ch", c("web", "friend"), c("Web", "A friend")),
    sframe_item("heard", "How did you hear?", type = "multiple_choice", choice_set = "ch"),
    sframe_item("who_friend", "Who told you?", type = "text"),
    sframe_branch(item_id = "who_friend", depends_on = "heard", operator = "%in%",
                  value = "friend", action = "show")))
  data <- data.frame(heard__web = c(1, 0, 1), heard__friend = c(0, 1, 1),
                     who_friend = c(NA, "Sam", NA), stringsAsFactors = FALSE)
  hidden <- surveyframe:::sframe_hidden_cells(data, ins, "who_friend")
  expect_identical(unname(hidden[, 1]), c(TRUE, FALSE, FALSE))
})
