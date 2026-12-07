# tests/testthat/test-numeric-limits.R
#
# A numeric question may declare the lowest and highest accepted answer, in
# slider_min and slider_max as a slider does. The constructor and the
# validator check them, the respondent pages refuse an answer outside them,
# the quality check flags one that arrives anyway, and the codebook and the
# plan state the range. The builder had given every new question a 0 to 100
# range, so a numeric question made there refused any answer above 100.

limits_instrument <- function(lo = 18, hi = 99) {
  sframe_instrument(title = "Limits", version = "1.0.0", components = list(
    sframe_item("age", "How old are you?", type = "numeric",
                slider_min = lo, slider_max = hi),
    sframe_item("visits", "How many visits?", type = "numeric")))
}

test_that("sframe_item() keeps limits on a numeric question, alone or as a pair", {
  both <- sframe_item("age", "Age", type = "numeric", slider_min = 18, slider_max = 99)
  expect_identical(c(both$slider_min, both$slider_max), c(18, 99))
  lo <- sframe_item("n", "Count", type = "numeric", slider_min = 0)
  expect_identical(lo$slider_min, 0)
  expect_null(lo$slider_max)
  hi <- sframe_item("n", "Count", type = "numeric", slider_max = 52)
  expect_null(hi$slider_min)
  expect_identical(hi$slider_max, 52)
  expect_length(surveyframe:::sframe_item_config_problems(lo), 0)
  expect_length(surveyframe:::sframe_item_config_problems(hi), 0)
})

test_that("sframe_item() refuses reversed, equal or non-number limits", {
  expect_error(sframe_item("age", "Age", type = "numeric", slider_min = 99, slider_max = 18),
               "minimum has to be below the maximum", class = "sframe_validation_error")
  expect_error(sframe_item("age", "Age", type = "numeric", slider_min = 5, slider_max = 5),
               "minimum has to be below the maximum", class = "sframe_validation_error")
  expect_error(sframe_item("age", "Age", type = "numeric", slider_min = "young"),
               "has to be 1 number", class = "sframe_validation_error")
  expect_error(sframe_item("age", "Age", type = "numeric", slider_max = c(1, 2)),
               "has to be 1 number", class = "sframe_validation_error")
  expect_error(sframe_item("sl", "Slider", type = "slider", slider_min = 10, slider_max = 0),
               "slider runs from 10 to 0", class = "sframe_validation_error")
})

test_that("validate_sframe() catches limits changed after construction", {
  ins <- limits_instrument()
  ins$items[[1]]$slider_min <- 120
  res <- validate_sframe(ins, strict = FALSE)
  expect_false(isTRUE(res$valid))
  expect_true(any(grepl("numeric question runs from 120 to 99",
                        res$problems, fixed = TRUE)))
})

test_that("a numeric question without limits is saved without limit fields", {
  path <- tempfile(fileext = ".sframe")
  on.exit(unlink(path), add = TRUE)
  write_sframe(limits_instrument(), path)
  j <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  expect_identical(j$items[[1]]$slider_min, 18L)
  expect_identical(j$items[[1]]$slider_max, 99L)
  expect_false(any(c("slider_min", "slider_max") %in% names(j$items[[2]])))
  back <- read_sframe(path)
  expect_identical(as.numeric(back$items[[1]]$slider_min), 18)
})

test_that("the quality check flags answers below and above the range, not NA or in-range ones", {
  ins <- limits_instrument()
  d <- data.frame(respondent_id = c("R1", "R2", "R3", "R4", "R5"),
                  age = c(40, 12, 150, NA, 18), visits = c(1, 900, 2, 3, 4),
                  stringsAsFactors = FALSE)
  # A blank age is a missing answer, and missingness is not under test here.
  qr <- sframe_quality_results(d, ins, respondent_id = "respondent_id",
                               missing_threshold = 1)
  expect_true(qr$range$checked)
  expect_identical(qr$range$items, "age")
  expect_identical(qr$range$values$row, c(2L, 3L))
  expect_identical(qr$range$values$value, c(12, 150))
  fl <- qr$flags[qr$flags$check == "Outside the accepted range", ]
  expect_identical(fl$respondent, c("R2", "R3"))
  expect_identical(fl$reason[1],
                   "Answered 12 to “How old are you?”, outside the accepted range 18 to 99")
  expect_match(fl$reason[2], "Answered 150", fixed = TRUE)
  # Flagged, not excluded, unless the plan says so.
  expect_false(any(fl$excluded))
  expect_identical(qr$summary$n_flagged, 2L)
  ex <- sframe_quality_results(d, ins, respondent_id = "respondent_id",
                               missing_threshold = 1, exclude = "range")
  expect_identical(ex$exclusions$respondent, c("R2", "R3"))
  expect_output(print(qr), "Outside the accepted range: 2 answers")
})

test_that("a single limit is checked on its own side only", {
  ins <- sframe_instrument(title = "One limit", components = list(
    sframe_item("n", "Count", type = "numeric", slider_min = 0)))
  qr <- sframe_quality_results(data.frame(n = c(-1, 0, 1e6)), ins)
  expect_identical(qr$range$values$row, 1L)
  expect_match(qr$flags$reason, "accepted range 0 or more", fixed = TRUE)
})

test_that("an instrument without limits reports the check as not run", {
  ins <- limits_instrument()
  ins$items[[1]]$slider_min <- NULL
  ins$items[[1]]$slider_max <- NULL
  qr <- sframe_quality_results(data.frame(age = c(1, 500), visits = c(2, 3)), ins)
  expect_false(qr$range$checked)
  expect_identical(nrow(qr$flags), 0L)
})

test_that("the codebook and the plan state each range", {
  ins <- limits_instrument()
  cb <- sframe_codebook(ins)
  expect_identical(cb$items_table$accepted_range, c("18 to 99", ""))
  shown <- surveyframe:::sframe_codebook_items_display(cb)
  expect_identical(shown$choice_set[1], "Accepted values 18 to 99")
  expect_false("accepted_range" %in% names(shown))
  plan <- paste(surveyframe:::sframe_plan_md(surveyframe:::sframe_plan_blocks(ins)),
                collapse = "\n")
  expect_match(plan, "How old are you? (Number). Accepted values 18 to 99.", fixed = TRUE)
  expect_match(plan, "How many visits? (Number).\n", fixed = TRUE)
})

test_that("a Shiny-run survey refuses an answer outside the range", {
  ins <- limits_instrument()
  bl <- surveyframe:::sframe_branch_lookup(ins)
  outside <- surveyframe:::sframe_out_of_range_items(ins$items, list(age = 150, visits = 9), bl)
  expect_identical(vapply(outside, `[[`, character(1), "id"), "age")
  expect_length(surveyframe:::sframe_out_of_range_items(ins$items, list(age = 40), bl), 0)
  expect_length(surveyframe:::sframe_out_of_range_items(ins$items, list(age = NA), bl), 0)
  expect_identical(surveyframe:::sframe_out_of_range_message(outside),
                   "Please enter an accepted value: How old are you? (a number from 18 to 99)")
})

test_that("the builder saves and reopens a numeric question's limits", {
  ctx <- builder_context()
  builder_open(ctx, limits_instrument())
  # visits has no limits: set 0 and 52 through the 2 fields.
  ctx$eval("selId = 'visits';
    document.getElementById('fi-nmin').value = '0'; updF('fi-nmin');
    document.getElementById('fi-nmax').value = '52'; updF('fi-nmax');
    selId = 'age'; document.getElementById('fi-nmax').value = ''; updF('fi-nmax');")
  saved <- read_sframe(builder_save(ctx))
  expect_identical(as.numeric(saved$items[[2]]$slider_min), 0)
  expect_identical(as.numeric(saved$items[[2]]$slider_max), 52)
  # A blank field is no limit.
  expect_identical(as.numeric(saved$items[[1]]$slider_min), 18)
  expect_null(saved$items[[1]]$slider_max)
  # Reopened, the limits come back as they were saved.
  ctx2 <- builder_context()
  builder_open(ctx2, saved)
  expect_identical(ctx2$get("S.items[1].slider_max"), 52L)
  expect_null(ctx2$get("S.items[0].slider_max"))
  # A reversed pair is refused with a message.
  ctx$eval("selId = 'visits'; document.getElementById('fi-nmin').value = '60'; updF('fi-nmin');")
  expect_true(any(grepl("lowest accepted value has to be below",
                        builder_toasts(ctx)$msg)))
})

test_that("a new numeric question in the builder starts without limits", {
  ctx <- builder_context()
  ctx$eval("qAdd('numeric'); qAdd('slider');")
  items <- ctx$get("S.items", simplifyVector = FALSE)
  num <- Filter(function(i) identical(i$type, "numeric"), items)[[1]]
  sl <- Filter(function(i) identical(i$type, "slider"), items)[[1]]
  expect_null(num$slider_min)
  expect_null(num$slider_max)
  expect_identical(c(sl$slider_min, sl$slider_max), c(0L, 100L))
  # Turning the slider into a numeric question drops the slider's range.
  ctx$eval(sprintf("selId = '%s'; document.getElementById('fi-type').value = 'numeric'; updF('fi-type');", sl$id))
  changed <- ctx$get("S.items", simplifyVector = FALSE)
  changed <- Filter(function(i) identical(i$type, "numeric"), changed)
  expect_true(all(vapply(changed, function(i) is.null(i$slider_max), logical(1))))
})
