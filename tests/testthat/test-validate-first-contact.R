# tests/testthat/test-validate-first-contact.R
# Mistakes a first instrument makes, which validate_sframe() let through:
# each is now named with its fix.

fc_base <- function(extra = list()) {
  comps <- c(list(
    sframe_choice_set("agree", 1:3, c("Low", "Mid", "High")),
    sframe_choice_set("abc", c("a", "b", "c"), c("A", "B", "C")),
    sframe_choice_set("dup", 1:2, c("Same", "Same")),
    sframe_item("q1", "Q1", type = "likert", choice_set = "agree"),
    sframe_item("q2", "Q2", type = "likert", choice_set = "agree"),
    sframe_item("t1", "Free text", type = "text"),
    sframe_item("l1", "Letters", type = "single_choice", choice_set = "abc"),
    sframe_item("d1", "Dup labels", type = "single_choice", choice_set = "dup")), extra)
  sframe_instrument("First contact", components = comps)
}
fc_messages <- function(ins) {
  v <- validate_sframe(ins, strict = FALSE)
  paste(c(unlist(v$problems %||% v$errors %||% list()), v$notes %||% character(0),
          capture.output(print(v))), collapse = "\n")
}

test_that("a free-text item or letter codes in a scale are refused", {
  ins <- fc_base()
  ins$scales <- list(list(id = "s", label = "S", items = c("q1", "t1", "l1"), method = "mean"))
  out <- fc_messages(ins)
  expect_match(out, "a text item, whose answers are words", fixed = TRUE)
  expect_match(out, "are not numbers, so it cannot be scored", fixed = TRUE)
})

test_that("2 answers with the same label are noted", {
  expect_match(fc_messages(fc_base()), "gives 2 answers the label 'Same'", fixed = TRUE)
})

test_that("a branch value outside the codes, or on a later question, is refused", {
  ins <- fc_base()
  ins$branching <- list(list(item_id = "q2", depends_on = "l1", operator = "==", value = "z", action = "show"))
  expect_match(fc_messages(ins), "waits for 'z' from 'l1'", fixed = TRUE)
  # On the same page a rule may wait for a question further down; on a later
  # page it cannot.
  ins$branching <- list(list(item_id = "q1", depends_on = "l1", operator = "==", value = "a", action = "show"))
  expect_false(grepl("later page", fc_messages(ins), fixed = TRUE))
  ins$items <- append(ins$items, list(list(id = "p2", label = "Page 2", type = "section_break")), after = 2)
  expect_match(fc_messages(ins), "which is on a later page", fixed = TRUE)
})

test_that("a check with no pass value and a plan with 2 methods or 2 alphas are refused", {
  ins <- fc_base()
  ins$checks <- list(list(id = "chk", item_id = "q1", type = "attention"))
  ins$analysis_plan <- list(list(id = "RQ1", method = "frequency", test = "descriptives",
                                 alpha = 0.05, options = list(alpha = 0.01),
                                 roles = list(variable = "q1")))
  out <- fc_messages(ins)
  expect_match(out, "has no pass value", fixed = TRUE)
  expect_match(out, "names 2 methods", fixed = TRUE)
  expect_match(out, "Keep 1 significance level", fixed = TRUE)
})

test_that("every bundled demo passes the new checks", {
  for (nm in sframe_list_demos()$name) {
    v <- validate_sframe(sframe_demo(nm)$instrument, strict = FALSE)
    out <- paste(capture.output(print(v)), collapse = "\n")
    expect_false(grepl("first_contact", out, fixed = TRUE), info = nm)
  }
})
