# tests/testthat/test-ahp-criteria-limit-block.R
# AHP stays within 10 criteria (R. W. Saaty, 1987, p. 172), and the
# researcher learns it at design time.

ahp_limit_instrument <- function(n_crit) {
  crits <- paste0("c", seq_len(n_crit))
  v <- seq_len(n_crit)
  m <- outer(v, v, "/")
  sframe_instrument(
    title = "AHP limit", version = "1.0.0",
    components = list(
      sframe_item("pw", "Compare each pair of criteria", type = "pairwise_comparison",
                  comparison_items = c("a", "b", "c"), comparison_scale = "saaty")),
    analysis_plan = list(list(
      id = "RQ1", research_question = "Which criterion weighs most?",
      family = "decision", method = "ahp", roles = list(),
      options = list(criteria = crits,
                     matrix = unname(lapply(seq_len(n_crit), function(i) m[i, ])))))
  )
}

test_that("validate_sframe() warns, never refuses, an AHP block past 10 criteria", {
  ins <- ahp_limit_instrument(11)
  expect_warning(v <- validate_sframe(ins, strict = TRUE), class = "sframe_design_warning")
  expect_true(sframe_is_valid(v))
  expect_true(any(grepl("runs AHP on 11 criteria", v$notes, fixed = TRUE)))
  expect_true(any(grepl("R. W. Saaty (1987, p. 172)", v$notes, fixed = TRUE)))
  expect_true(any(grepl("consistency ratio not available", v$notes, fixed = TRUE)))
})

test_that("10 criteria raise no warning", {
  ins <- ahp_limit_instrument(10)
  expect_no_warning(v <- validate_sframe(ins, strict = FALSE))
  expect_false(any(grepl("runs AHP on", v$notes, fixed = TRUE)))
})

test_that("an AHP block's criteria come from its pairwise item when it brings no matrix", {
  ins <- ahp_limit_instrument(3)
  ins$analysis_plan[[1]]$options <- list()
  ins$analysis_plan[[1]]$roles <- list(pairwise = "pw")
  expect_identical(sframe_ahp_block_criteria(ins$analysis_plan[[1]], ins), 3L)
  ins$items[[1]]$comparison_items <- paste0("k", 1:11)
  expect_identical(sframe_ahp_limit_notes(ins)[1],
                   sframe_ahp_limit_message("RQ1", 11))
})

test_that("a Saaty comparison item past 10 is refused with the reason", {
  expect_error(
    sframe_item("pw", "Compare", type = "pairwise_comparison",
                comparison_items = paste0("k", 1:11), comparison_scale = "saaty"),
    "R. W. Saaty (1987, p. 172)", fixed = TRUE, class = "sframe_validation_error")
  # An influence item keeps the plain message: the reason is AHP's.
  err <- tryCatch(sframe_item("pw", "Compare", type = "pairwise_comparison",
                              comparison_items = paste0("k", 1:11),
                              comparison_scale = "influence"),
                  error = conditionMessage)
  expect_false(grepl("Saaty", err, fixed = TRUE))
  expect_match(err, "Each added item lengthens", fixed = TRUE)
})

test_that("the plan document lists the warning", {
  ins <- ahp_limit_instrument(11)
  blocks <- sframe_plan_blocks(ins)
  warn <- Filter(function(b) identical(b$type, "kv") && identical(b$label, "Warning"), blocks)
  expect_length(warn, 1)
  expect_match(warn[[1]]$text, "runs AHP on 11 criteria", fixed = TRUE)
  expect_length(Filter(function(b) identical(b$label, "Warning"),
                       sframe_plan_blocks(ahp_limit_instrument(4))), 0)
})

test_that("the AHP references carry R. W. Saaty (1987) for the rule, the index and the limit", {
  keys <- sframe_method_citation_keys("ahp")
  expect_true(all(c("saaty_1980", "saaty_1987") %in% keys))
  apa <- .sframe_citations$saaty_1987$apa
  expect_match(apa, "^Saaty, R. W. \\(1987\\)")
  expect_match(apa, "*Mathematical Modelling*, *9*(3-5), 161-176.", fixed = TRUE)
  expect_match(.sframe_method_notes[["ahp"]], "R. W. Saaty (1987,", fixed = TRUE)
})
