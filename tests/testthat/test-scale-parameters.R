# tests/testthat/test-scale-parameters.R
#
# Scale declarations and the values scoring reads.
#
# sframe_scale() accepted non-numeric, infinite and negative
#   weights, repeated item ids, and a min_valid that was negative, fractional
#   or larger than the scale, such as min_valid = 3 on 2 items, a threshold no
#   respondent can reach.
# A constructed item passed inside a scale's items was
#   accepted and silently dropped from the instrument's items.
# min_valid = NULL means every declared item, but scoring
#   counted only the columns present in the data, so a 3-item scale with 1
#   absent column was scored on 2 items with no warning.
# as.numeric() on a factor returns level positions, so a
#   factor holding 10 and 20 was scored as 1 and 2.

agree <- function() sframe_choice_set("ag5", 1:5, c("SD", "D", "N", "A", "SA"))

test_that("sframe_scale() rejects weights that are not positive finite numbers", {
  expect_error(sframe_scale("s", "S", items = c("a", "b"), weights = c("1", "2")),
               class = "sframe_error")
  expect_error(sframe_scale("s", "S", items = c("a", "b"), weights = c(1, Inf)),
               class = "sframe_error")
  expect_error(sframe_scale("s", "S", items = c("a", "b"), weights = c(1, -1)),
               class = "sframe_error")
  expect_error(sframe_scale("s", "S", items = c("a", "b"), weights = c(1, 0)),
               class = "sframe_error")
})

test_that("sframe_scale() rejects repeated items and an unreachable min_valid", {
  expect_error(sframe_scale("s", "S", items = c("a", "a")), class = "sframe_error")
  expect_error(sframe_scale("s", "S", items = c("a", "b"), min_valid = 3),
               class = "sframe_error")
  expect_error(sframe_scale("s", "S", items = c("a", "b"), min_valid = 0),
               class = "sframe_error")
  expect_error(sframe_scale("s", "S", items = c("a", "b"), min_valid = 1.5),
               class = "sframe_error")
  expect_s3_class(sframe_scale("s", "S", items = c("a", "b"), min_valid = 1L),
                  "sf_scale")
})

test_that("Validation reports the same problems in a scale that skipped the constructor", {
  ins <- sframe_instrument(title = "Params", components = list(
    agree(),
    sframe_item("a", "A", "likert", choice_set = "ag5", scale_id = "s"),
    sframe_item("b", "B", "likert", choice_set = "ag5", scale_id = "s"),
    sframe_scale("s", "S", items = c("a", "b"))
  ))
  ins$scales[[1]]$min_valid <- 5
  ins$scales[[1]]$weights <- c(1, -2)
  v <- validate_sframe(ins, strict = FALSE)
  expect_false(v$valid)
  expect_true("scale_parameters" %in% v$checks$check)
  expect_match(paste(v$problems, collapse = " "), "min_valid")
  expect_match(paste(v$problems, collapse = " "), "weights")
})

test_that("A constructed item inside a scale's items is rejected", {
  item <- sframe_item("a", "A", "likert", choice_set = "ag5")
  expect_error(sframe_scale("s", "S", items = list(item)), class = "sframe_error")
})

three_items <- function(min_valid = NULL) {
  sframe_instrument(title = "Absent", components = list(
    agree(),
    sframe_item("a", "A", "likert", choice_set = "ag5", scale_id = "s"),
    sframe_item("b", "B", "likert", choice_set = "ag5", scale_id = "s"),
    sframe_item("c", "C", "likert", choice_set = "ag5", scale_id = "s"),
    sframe_scale("s", "S", items = c("a", "b", "c"), min_valid = min_valid)
  ))
}

test_that("An absent column is warned about and counts toward the threshold", {
  d <- data.frame(a = c(4, 2), b = c(4, 2))
  expect_warning(scored <- score_scales(d, three_items()), "c")
  # min_valid = NULL requires all 3 declared items, and 1 is absent
  expect_true(all(is.na(scored$s)))
})

test_that("An explicit min_valid still scores when enough items are present", {
  d <- data.frame(a = c(4, 2), b = c(4, 2))
  expect_warning(scored <- score_scales(d, three_items(min_valid = 2L)), "c")
  expect_equal(scored$s, c(4, 2))
})

test_that("A factor of numeric labels is scored on its labels", {
  ins <- sframe_instrument(title = "Factor", components = list(
    sframe_item("x", "X", "numeric", scale_id = "s"),
    sframe_item("y", "Y", "numeric", scale_id = "s"),
    sframe_scale("s", "S", items = c("x", "y"), method = "sum")
  ))
  d <- data.frame(x = factor(c("10", "20")), y = c(1, 2))
  expect_equal(score_scales(d, ins)$s, c(11, 22))
})

test_that("A factor of text labels is an error, never level positions", {
  ins <- sframe_instrument(title = "Nominal", components = list(
    # A numeric item: a text item is refused as a scale item (V-01). The
    # factor of labels below is what this test is about.
    sframe_item("x", "X", "numeric", scale_id = "s"),
    sframe_item("y", "Y", "numeric", scale_id = "s"),
    sframe_scale("s", "S", items = c("x", "y"))
  ))
  d <- data.frame(x = factor(c("low", "high")), y = c(1, 2))
  expect_error(score_scales(d, ins), class = "sframe_error")
})
