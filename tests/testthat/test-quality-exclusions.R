# The quality screen's speed cut-off as a share of the median, duplicate
# submissions under a new id, the table of who was flagged and why, and the
# plan's exclusion rule as run_analysis_plan() and the reports apply it.

excl_instrument <- function(options = list(), checks = TRUE) {
  comps <- list(
    sframe_choice_set("agree", 1:5, c("Strongly disagree", "Disagree", "Neither",
                                      "Agree", "Strongly agree")),
    sframe_choice_set("grp", c("a", "b"), c("Group A", "Group B")),
    sframe_item("group", "Which group are you in?", type = "single_choice",
                choice_set = "grp"),
    sframe_item("q1", "Item 1", type = "likert", choice_set = "agree"),
    sframe_item("q2", "Item 2", type = "likert", choice_set = "agree"),
    sframe_item("q3", "Item 3", type = "likert", choice_set = "agree"),
    sframe_item("q4", "Item 4", type = "likert", choice_set = "agree"),
    sframe_item("attn", "Choose Agree for this question.", type = "likert",
                choice_set = "agree"),
    sframe_scale("sc", "The scale", items = c("q1", "q2", "q3", "q4"))
  )
  if (checks) {
    comps <- c(comps, list(sframe_attention_check("chk", "attn", type = "instructional",
                                                  pass_values = 4, fail_action = "flag")))
  }
  sframe_instrument(
    title = "Exclusions", version = "1.0.0", components = comps,
    analysis_plan = list(
      list(id = "RQ1", research_question = "Do respondents meet the quality checks?",
           family = "data_quality", method = "quality", roles = list(),
           options = options),
      list(id = "RQ2", research_question = "Do the groups differ on item 1?",
           family = "group_comparison", method = "t_test_ind",
           roles = list(group = "group", outcome = "q1"))))
}

excl_data <- function() {
  set.seed(11)
  n <- 30
  start <- as.POSIXct("2026-06-01 09:00:00", tz = "UTC") + (seq_len(n) - 1) * 3600
  dur <- round(stats::rlnorm(n, log(60), 0.2))
  d <- data.frame(
    respondent_id = sprintf("R-%02d", seq_len(n)),
    started_at = format(start, "%Y-%m-%dT%H:%M:%SZ"),
    submitted_at = format(start + dur, "%Y-%m-%dT%H:%M:%SZ"),
    group = rep(c("a", "b"), length.out = n),
    stringsAsFactors = FALSE)
  for (k in 1:4) d[[paste0("q", k)]] <- sample(1:5, n, TRUE)
  d$attn <- 4L
  d
}

add_row <- function(d, id, start, seconds, values) {
  row <- d[1, ]
  row$respondent_id <- id
  st <- as.POSIXct(start, tz = "UTC")
  row$started_at <- format(st, "%Y-%m-%dT%H:%M:%SZ")
  row$submitted_at <- format(st + seconds, "%Y-%m-%dT%H:%M:%SZ")
  for (k in names(values)) row[[k]] <- values[[k]]
  rbind(d, row)
}

test_that("speed_ratio flags anyone under that share of the median time", {
  d <- excl_data()
  d <- add_row(d, "R-31", "2026-06-03 10:00:00", 10,
               list(group = "a", q1 = 2, q2 = 4, q3 = 1, q4 = 5))
  qr <- sframe_quality_results(d, excl_instrument(), respondent_id = "respondent_id",
                               submitted_at = "submitted_at", speed_ratio = 1/3)
  dur <- as.numeric(difftime(as.POSIXct(d$submitted_at, "UTC", format = "%Y-%m-%dT%H:%M:%SZ"),
                             as.POSIXct(d$started_at, "UTC", format = "%Y-%m-%dT%H:%M:%SZ"),
                             units = "secs"))
  expect_equal(qr$timing$threshold_seconds, stats::median(dur) / 3)
  expect_identical(qr$timing$flagged_rows, which(dur < stats::median(dur) / 3))
  expect_true(31L %in% qr$timing$flagged_rows)
  # The larger of a cut-off in seconds and the share applies.
  qr2 <- sframe_quality_results(d, excl_instrument(), submitted_at = "submitted_at",
                                speed_ratio = 1/3, time_min = 50)
  expect_equal(qr2$timing$threshold_seconds, max(50, stats::median(dur) / 3))
  # Neither: no one is too fast.
  qr3 <- sframe_quality_results(d, excl_instrument(), submitted_at = "submitted_at")
  expect_length(qr3$timing$flagged_rows, 0)
})

test_that("a submission repeating an earlier one's answers soon after is a duplicate", {
  d <- excl_data()
  # R-31 resends R-05's answers 4 minutes after R-05 started, under a new id.
  vals <- as.list(d[5, c("group", "q1", "q2", "q3", "q4", "attn")])
  d <- add_row(d, "R-31", as.POSIXct(d$started_at[5], "UTC", format = "%Y-%m-%dT%H:%M:%SZ") + 240,
               60, vals)
  qr <- sframe_quality_results(d, excl_instrument(), respondent_id = "respondent_id",
                               submitted_at = "submitted_at")
  expect_identical(qr$duplicates$answer_rows, 31L)
  expect_identical(qr$duplicates$answer_of, 5L)
  expect_equal(qr$duplicates$answer_minutes, 4)
  expect_true(31L %in% qr$duplicates$flagged_rows)
  expect_false(5L %in% qr$duplicates$flagged_rows)
  expect_match(qr$flags$reason[qr$flags$row == 31L], "Same answers as R-05, started 4 minutes later")
  # The same answers a day apart are left alone, and so is a window of 0.
  d2 <- d
  d2$started_at[31] <- format(as.POSIXct(d$started_at[5], "UTC", format = "%Y-%m-%dT%H:%M:%SZ") + 86400,
                              "%Y-%m-%dT%H:%M:%SZ")
  d2$submitted_at[31] <- d2$started_at[31]
  qr2 <- sframe_quality_results(d2, excl_instrument(), submitted_at = "submitted_at")
  expect_length(qr2$duplicates$answer_rows, 0)
  qr3 <- sframe_quality_results(d, excl_instrument(), submitted_at = "submitted_at",
                                duplicate_window = 0)
  expect_false(isTRUE(qr3$duplicates$answers_checked))
  # Without a start time the answers are not compared.
  qr4 <- sframe_quality_results(d[setdiff(names(d), "started_at")], excl_instrument(),
                                submitted_at = "submitted_at")
  expect_false(isTRUE(qr4$duplicates$answers_checked))
})

test_that("exclude names the flags that exclude, and a check's fail_action its own", {
  d <- excl_data()
  d$attn[3] <- 1L
  d[7, c("q1", "q2", "q3", "q4")] <- 3L
  ins <- excl_instrument()
  qr <- sframe_quality_results(d, ins, respondent_id = "respondent_id",
                               exclude = "straightline")
  expect_identical(qr$exclusions$row, 7L)
  expect_match(qr$exclusions$reasons, "same answer to every item of The scale")
  expect_identical(qr$summary$n_excluded, 1L)
  # The attention failure is flagged and kept: its check says "flag".
  expect_true(3L %in% qr$flags$row)
  expect_false(any(qr$flags$excluded[qr$flags$row == 3L]))
  ins$checks[[1]]$fail_action <- "exclude"
  qr2 <- sframe_quality_results(d, ins, exclude = "straightline")
  expect_identical(qr2$exclusions$row, c(3L, 7L))
  expect_error(sframe_quality_results(d, ins, exclude = "slow"), "takes")
})

test_that("run_analysis_plan leaves out the plan's exclusions, checked against base R", {
  d <- excl_data()
  d[7, c("q1", "q2", "q3", "q4")] <- 5L
  d[12, c("q1", "q2", "q3", "q4")] <- 1L
  ins <- excl_instrument(options = list(exclude = "straightline"))
  res <- suppressMessages(run_analysis_plan(d, ins))
  expect_identical(attr(res, "status")$excluded, 2L)
  expect_identical(attr(res, "exclusions")$row, c(7L, 12L))
  keep <- d[-c(7, 12), ]
  ref <- stats::t.test(q1 ~ group, data = keep)
  expect_equal(unname(res$RQ2$statistic %||% res$RQ2$t), unname(ref$statistic), tolerance = 1e-6)
  expect_equal(res$RQ2$p_value %||% res$RQ2$p, ref$p.value, tolerance = 1e-6)
  # The quality check itself still sees everyone.
  expect_identical(res$RQ1$summary$n_respondents, nrow(d))
  # Switched off, everyone is analysed.
  all <- suppressMessages(run_analysis_plan(d, ins, exclusions = FALSE))
  ref_all <- stats::t.test(q1 ~ group, data = d)
  expect_equal(all$RQ2$p_value %||% all$RQ2$p, ref_all$p.value, tolerance = 1e-6)
  expect_identical(attr(all, "status")$excluded, 0L)
  off <- surveyframe:::sframe_with_exclusions(FALSE, suppressMessages(run_analysis_plan(d, ins)))
  expect_identical(attr(off, "status")$excluded, 0L)
  # A plan without a rule excludes no one.
  none <- suppressMessages(run_analysis_plan(d, excl_instrument()))
  expect_identical(attr(none, "status")$excluded, 0L)
})

test_that("the report says whom the plan excluded and describes the rest", {
  skip_if_not_installed("rmarkdown")
  d <- excl_data()
  d[7, c("q1", "q2", "q3", "q4")] <- 5L
  ins <- excl_instrument(options = list(exclude = "straightline"))
  out <- tempfile(fileext = ".html")
  on.exit(unlink(out), add = TRUE)
  suppressMessages(render_report(sections = "full", ins, d, output_file = out, open = FALSE,
                                 include_analysis = FALSE))
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_match(html, "Respondents excluded under the plan", fixed = TRUE)
  expect_match(html, "R-07", fixed = TRUE)
  expect_match(html, "remaining 29 respondents", fixed = TRUE)
})

test_that("screened responses carry everyone, so screening twice changes nothing", {
  d <- excl_data()
  d[7, c("q1", "q2", "q3", "q4")] <- 5L
  ins <- excl_instrument(options = list(exclude = "straightline"))
  s1 <- surveyframe:::sframe_screen_data(d, ins)
  expect_identical(nrow(s1), nrow(d) - 1L)
  expect_identical(surveyframe:::sframe_screen_data(s1, ins), s1)
  expect_identical(surveyframe:::sframe_unscreened(s1), d)
})
