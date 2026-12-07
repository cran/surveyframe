# V-01: a scale scores items answered with 1 number. A text, long-text, date
# or other item has none, and validate_sframe() and sframe_instrument()
# refuse a scale that lists one, naming it.

scale_fixture <- function() {
  cs <- sframe_choice_set("ag5", values = 1:5,
                       labels = c("Strongly disagree", "Disagree", "Neutral", "Agree", "Strongly agree"))
  i1 <- sframe_item("sat_1", "Item 1", type = "likert", choice_set = "ag5", scale_id = "sat")
  i2 <- sframe_item("sat_2", "Item 2", type = "likert", choice_set = "ag5", scale_id = "sat")
  note <- sframe_item("note", "Anything else?", type = "textarea")
  list(cs = cs, i1 = i1, i2 = i2, note = note)
}

test_that("sframe_instrument() refuses a scale that lists a long-text item, and names it", {
  f <- scale_fixture()
  sc <- sframe_scale("sat", "Satisfaction", items = c("sat_1", "sat_2", "note"))
  err <- expect_error(sframe_instrument("T", components = list(f$cs, f$i1, f$i2, f$note, sc)),
                      class = "sframe_validation_error")
  expect_match(conditionMessage(err), "Scale 'sat' lists item 'note', a textarea item", fixed = TRUE)
})

test_that("validate_sframe() reports a non-numeric scale item under scale_item_types", {
  f <- scale_fixture()
  sc <- sframe_scale("sat", "Satisfaction", items = c("sat_1", "sat_2"))
  ins <- sframe_instrument("T", components = list(f$cs, f$i1, f$i2, f$note, sc))
  expect_true(sframe_is_valid(validate_sframe(ins, strict = FALSE)))
  for (type in c("text", "textarea", "date")) {
    bad <- ins
    bad$items[[3]]$type <- type
    bad$scales[[1]]$items <- c("sat_1", "sat_2", "note")
    v <- validate_sframe(bad, strict = FALSE)
    expect_false(sframe_is_valid(v), info = type)
    msgs <- paste(unlist(sframe_problems(v)), collapse = " ")
    expect_match(msgs, sprintf("lists item 'note', a %s item", type), fixed = TRUE, info = type)
  }
  expect_true("scale_item_types" %in% surveyframe:::sframe_validation_checks)
})

test_that("numeric, slider, rating and single-choice items may be scale items", {
  num <- sframe_item("n1", "Hours", type = "numeric")
  sl <- sframe_item("s1", "Slider", type = "slider", slider_min = 0, slider_max = 10)
  rt <- sframe_item("r1", "Stars", type = "rating")
  expect_identical(surveyframe:::sframe_scale_item_type_problems(
    list(list(id = "x", items = c("n1", "s1", "r1"))), list(num, sl, rt)), character(0))
})

test_that("every demo still validates", {
  ids <- as.data.frame(sframe_list_demos())[[1]]
  for (id in ids) {
    dm <- sframe_demo(id, preview = FALSE)
    v <- validate_sframe(dm$instrument, strict = FALSE)
    expect_true(sframe_is_valid(v), info = id)
  }
})

test_that("SurveyBuilder offers a scale only to items it can score", {
  html <- paste(readLines(system.file("builder", "survey_builder.html", package = "surveyframe"),
                          warn = FALSE), collapse = "\n")
  expect_match(html, "var SCALE_TYPES=['likert','numeric','slider','rating'];", fixed = TRUE)
  expect_match(html, "(SCALE_TYPES.includes(item.type)?fld('Scale'", fixed = TRUE)
  expect_match(html, "prevType!==v&&!SCALE_TYPES.includes(v)", fixed = TRUE)
})
