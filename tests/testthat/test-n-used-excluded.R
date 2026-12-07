# A result from a method that analyses complete cases only states N used and
# N excluded. Responses missing any of the block's variables were dropped
# without a word.

nx_demo <- sframe_demo("two_group")

test_that("incomplete responses are counted and named in the advisory", {
  d <- nx_demo$responses
  d$sessions_attended[c(3, 8, 20)] <- NA
  d$format[5] <- NA
  r <- run_analysis_plan(d, nx_demo$instrument)[[1]]
  expect_identical(c(r$n_used, r$n_excluded, r$n_total), c(56L, 4L, 60L))
  expect_match(r$advisory, "N = 56 of 60 responses: 4 excluded for a missing answer on", fixed = TRUE)
  expect_match(r$advisory, "How many sessions did you attend?", fixed = TRUE)
})

test_that("complete data reports N with nothing excluded, and adds no sentence", {
  r <- run_analysis_plan(nx_demo$responses, nx_demo$instrument)[[1]]
  expect_identical(c(r$n_used, r$n_excluded), c(60L, 0L))
  expect_false(grepl("excluded for a missing answer", r$advisory %||% "", fixed = TRUE))
})

test_that("every listwise method is a plan method", {
  expect_true(all(sframe_listwise_methods %in% sframe_dispatch_methods()))
})
