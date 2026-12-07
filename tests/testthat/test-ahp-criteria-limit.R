# AHP stays within 10 criteria. An 11th criterion stays refused, as an
# error, and
# every refusal and note says why: past 10 the consistency ratio cannot be
# computed (R. W. Saaty, 1987, p. 171), and R. W. Saaty (1987, p. 172) advises comparing
# fewer than 10 elements. The builder's message is in
# test-ahp-criteria-limit-browser.R (slow tier).

ahp_instrument <- function(n) {
  sframe_instrument("AHP limit", components = list(
    sframe_item("pw", "Compare the criteria", type = "pairwise_comparison",
                comparison_items = paste("Criterion", seq_len(n)))),
    analysis_plan = list(list(id = "RQ1", family = "decision", method = "ahp",
                              research_question = "Which criterion matters most?",
                              roles = list(pairwise = "pw"))))
}

test_that("sframe_item() refuses an 11th criterion and says why", {
  expect_error(suppressWarnings(sframe_item("pw", "Compare", type = "pairwise_comparison",
                                            comparison_items = paste("C", 1:11))),
               class = "sframe_validation_error",
               regexp = "The maximum is 10. The consistency ratio cannot be computed past 10 criteria")
  err <- tryCatch(suppressWarnings(sframe_item("pw", "Compare", type = "pairwise_comparison",
                                               comparison_items = paste("C", 1:11))),
                  error = conditionMessage)
  expect_match(err, "(R. W. Saaty, 1987, p. 171)", fixed = TRUE)
  expect_match(err, "Saaty (1987, p. 172) advises comparing fewer than 10 elements", fixed = TRUE)
  # DEMATEL and criteria weights keep the limit with their own reason.
  err <- tryCatch(sframe_item("cw", "Weights", type = "criteria_weight",
                              comparison_items = paste("C", 1:11)), error = conditionMessage)
  expect_match(err, "The maximum is 10. Each added item lengthens", fixed = TRUE)
})

test_that("validate_sframe() names the limit and the reason for a hand-edited item", {
  ins <- suppressWarnings(ahp_instrument(10))
  ins$items[[1]]$comparison_items <- paste("Criterion", 1:11)
  # The plan block that uses the item is warned about too.
  expect_warning(v <- validate_sframe(ins, strict = FALSE), class = "sframe_design_warning")
  txt <- paste(as.character(unlist(v$problems)), collapse = "\n")
  expect_match(txt, "declares 11 `comparison_items`. The maximum is 10.", fixed = TRUE)
  expect_match(txt, "Saaty (1987, p. 172) advises comparing fewer than 10 elements", fixed = TRUE)
  expect_error(suppressWarnings(validate_sframe(ins)),
               regexp = "The consistency ratio cannot be computed past 10")
})

test_that("the plan document notes the limit, and lists a block past it to complete", {
  ins <- suppressWarnings(ahp_instrument(8))
  note <- sframe_ahp_plan_note(8)
  expect_match(note, "The pairwise item compares 8 criteria.", fixed = TRUE)
  expect_match(note, "[@saaty_1987, p. 172]", fixed = TRUE)
  blocks <- sframe_plan_blocks(ins)
  kv <- Filter(function(x) identical(x$type, "kv") && identical(x$label, "Note"), blocks)
  expect_length(kv, 1)
  # The document resolves the citations to author, year and page.
  expect_match(kv[[1]]$text, "The pairwise item compares 8 criteria.", fixed = TRUE)
  expect_match(kv[[1]]$text, "ends (Saaty, 1987, p. 171)", fixed = TRUE)
  expect_match(kv[[1]]$text, "do not change the order (Saaty, 1987, p. 172).", fixed = TRUE)
  expect_false(any(grepl("^Criteria, RQ", sframe_plan_todo(ins))))
  ins$items[[1]]$comparison_items <- paste("Criterion", 1:11)
  expect_true("Criteria, RQ 1: 11 is more than AHP's limit of 10" %in% sframe_plan_todo(ins))
  expect_match(sframe_ahp_plan_note(11), "That is more than the limit of 10.", fixed = TRUE)
})

test_that("Studio's Check screen sentence names the item, its criteria and the reason", {
  ins <- suppressWarnings(ahp_instrument(8))
  s <- sframe_ahp_check_sentences(ins)
  expect_length(s, 1)
  expect_match(s, "AHP, RQ1: item pw compares 8 criteria, within the limit of 10.", fixed = TRUE)
  expect_match(s, "Saaty (1987, p. 172)", fixed = TRUE)
  app <- paste(readLines(system.file("shiny", "app.R", package = "surveyframe"), warn = FALSE),
               collapse = "\n")
  expect_match(app, "check-ahp-limit", fixed = TRUE)
})

test_that("Saaty (1987) is a built-in reference cited by AHP", {
  expect_true("saaty_1987" %in% sframe_method_citation_keys("ahp"))
  ref <- sframe_builtin_reference("saaty_1987")
  expect_identical(ref$author[[1]]$given, "R. W.")
  expect_identical(ref$page, "161-176")
  expect_identical(sframe_saaty_ri, c(0, 0, 0.58, 0.90, 1.12, 1.24, 1.32, 1.41, 1.45, 1.49))
})
