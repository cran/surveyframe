# A scale whose choices carry a non-substantive answer ("Don't know" and the
# like) is named, with whether its code is scored.

ns_instrument <- function(values, labels) {
  cs <- sframe_choice_set("cs", values = values, labels = labels)
  sframe_instrument("T", components = list(
    cs,
    sframe_item("a", "A", type = "likert", choice_set = "cs", scale_id = "s"),
    sframe_item("b", "B", type = "likert", choice_set = "cs", scale_id = "s"),
    sframe_scale("s", "S", items = c("a", "b"))))
}

test_that("a non-substantive code inside the run of scores is named as scored", {
  ins <- ns_instrument(1:6, c("Poor", "Fair", "Good", "Very good", "Excellent", "Don\u2019t know"))
  ns <- sframe_scale_nonsubstantive_choices(ins)
  expect_identical(nrow(ns), 1L)
  expect_identical(ns$code, "6")
  expect_true(ns$scored)
  s <- sframe_nonsubstantive_sentences(ns)
  expect_match(s, "Scale 's' scores code 6", fixed = TRUE)
  expect_match(s, "A code declared in a scale's choices is scored as a value. Leave non-substantive answers out of the scale's choices, or treat them as missing before scoring.", fixed = TRUE)
  # score_scales() does score it: a 6 enters the mean.
  d <- data.frame(a = c(6, 1), b = c(6, 1))
  sc <- suppressMessages(score_scales(d, ins))
  expect_equal(sc$s, c(6, 1))
})

test_that("a non-substantive code outside the run is named as read as missing", {
  ins <- ns_instrument(c(1:5, 99), c("SD", "D", "N", "A", "SA", "PREFER NOT TO SAY"))
  ns <- sframe_scale_nonsubstantive_choices(ins)
  expect_identical(ns$code, "99")
  expect_false(ns$scored)
  expect_match(sframe_nonsubstantive_sentences(ns), "reads code 99, \"PREFER NOT TO SAY\", as missing", fixed = TRUE)
})

test_that("the labels are matched without regard to case, and a plain scale is quiet", {
  for (lab in c("Not applicable", "N/A", "Refused", "do not know", "No opinion", "Can't say")) {
    ins <- ns_instrument(1:4, c("Low", "Mid", "High", lab))
    expect_identical(nrow(sframe_scale_nonsubstantive_choices(ins)), 1L, info = lab)
  }
  plain <- ns_instrument(1:5, c("SD", "D", "N", "A", "SA"))
  expect_identical(nrow(sframe_scale_nonsubstantive_choices(plain)), 0L)
})

test_that("the quality results carry and print the line", {
  ins <- ns_instrument(1:6, c("Poor", "Fair", "Good", "Very good", "Excellent", "Don't know"))
  d <- data.frame(respondent_id = c("r1", "r2", "r3"), a = c(1, 6, 3), b = c(2, 6, 4))
  qr <- sframe_quality_results(d, ins)
  expect_identical(nrow(qr$nonsubstantive), 1L)
  out <- paste(utils::capture.output(print(qr)), collapse = "\n")
  expect_match(out, "Non-substantive answers in scale choices:", fixed = TRUE)
  expect_match(out, "scores code 6", fixed = TRUE)
})

test_that("the Check screen shows the line", {
  src <- paste(readLines(system.file("shiny", "app.R", package = "surveyframe"), warn = FALSE), collapse = "\n")
  expect_match(src, "sframe_nonsubstantive_sentences(qr$nonsubstantive)", fixed = TRUE)
  expect_match(src, "check-nonsubstantive", fixed = TRUE)
})
