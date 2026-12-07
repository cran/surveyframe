# tests/testthat/test-readable-labels-checks.R
# A question-length label ran into the
# words around it in the moderation and mediation tables, a "To check"
# reason began with the item's id, and the attention-check tables showed
# the check's id.

test_that("a label is quoted when it is a question or runs past 5 words", {
  expect_identical(sframe_quote_long_label("Service quality"), "Service quality")
  expect_identical(sframe_quote_long_label("How old are you?"), "\u201cHow old are you?\u201d")
  expect_identical(sframe_quote_long_label("I would pay to attend again soon"),
                   "\u201cI would pay to attend again soon\u201d")
  expect_identical(sframe_quote_long_label(c("Age", NA)), c("Age", NA))
})

test_that("moderation and mediation tables quote question-length labels", {
  d <- sframe_demo("mediation_moderation", preview = FALSE)
  r <- suppressMessages(run_analysis_plan(d$responses, d$instrument))
  med <- Filter(function(x) identical(x$test, "mediation"), r)[[1]]
  mod <- Filter(function(x) identical(x$test, "moderation"), r)[[1]]
  expect_match(med$table$Effect[1],
               "^a \\(\u201cHow heavy has your workload been this month\\? \\(0 to 100\\)\u201d \u2192 \u201cHow stressed")
  sup <- sframe_result_supplement(mod)
  expect_match(sup$caption, "^Conditional effect of \u201cHow heavy has your workload .*\u201d at values of \u201cHow much support")
  expect_true(any(startsWith(names(sup$table), "Slope of \u201c")))
  # Short construct names stay plain
  t <- sframe_demo("tourism_services", preview = FALSE)
  rt <- suppressMessages(run_analysis_plan(t$responses, t$instrument))
  tm <- Filter(function(x) identical(x$test, "moderation"), rt)[[1]]
  expect_identical(sframe_result_supplement(tm)$caption,
                   "Conditional effect of Digital marketing effectiveness at values of Service quality")
})

test_that("a low loading names the item by its wording and id, and its scale", {
  skip_if_not_installed("psych")
  d <- sframe_demo("likert_scale", preview = FALSE)
  v <- sframe_scale_validity(d$responses, d$instrument)
  hit <- grep("standardised loading", v$flags, value = TRUE)
  expect_true(length(hit) > 0)
  expect_match(hit[1], "^\u201c[^\u201d]+\u201d \\(org_4\\): standardised loading \\.[0-9]+ in Perceived organisation, below \\.50$")
})

test_that("attention checks are shown by their label, else their item's wording", {
  d <- sframe_demo("tourism_services", preview = FALSE)
  q <- suppressMessages(sframe_quality_results(d$responses, d$instrument))
  a <- q$attention[[1]]
  expect_identical(a$check_id, "attention_agree")
  expect_identical(a$label, "For quality control, please select Agree.")
  tbl <- sframe_quality_checks_table(q)
  expect_true("For quality control, please select Agree." %in% tbl$Check)
  expect_false("attention_agree" %in% tbl$Check)
  # A check with its own label uses it
  i <- sframe_demo("input_types", preview = FALSE)
  qi <- suppressMessages(sframe_quality_results(i$responses, i$instrument))
  expect_identical(qi$attention[[1]]$label, "Instructional attention check")
  # The Studio table heads its column Check and shows the label
  app <- paste(readLines(system.file("shiny", "app.R", package = "surveyframe"), warn = FALSE), collapse = "\n")
  expect_match(app, "tags$td(chk$label %||% chk$check_id)", fixed = TRUE)
  expect_false(grepl("\"Check ID\", \"Type\"", app, fixed = TRUE))
})
