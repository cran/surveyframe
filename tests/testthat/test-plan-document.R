# render_report(instrument) with no data is the pre-analysis plan: a document to
# submit to OSF, Zenodo or an ethics committee, not a results page.

plan_md <- function(name, edit = identity) {
  ins <- edit(sframe_demo(name, preview = FALSE)$instrument)
  paste(surveyframe:::sframe_plan_md(surveyframe:::sframe_plan_blocks(ins)), collapse = "\n")
}

test_that("the plan has its sections in order, and no results rows", {
  md <- plan_md("two_group")
  heads <- regmatches(md, gregexpr("(?m)^## .*$", md, perl = TRUE))[[1]]
  expect_identical(heads, paste("##", c("Study", "Participant information", "The questionnaire",
    "Scales and scoring", "Pre-declared analysis plan", "Amendments", "References")))
  expect_false(grepl("Results record|Analysis seed|Not specified", md))
})

test_that("the title page carries the hash and how to verify it", {
  ins <- sframe_demo("two_group", preview = FALSE)$instrument
  md <- plan_md("two_group")
  expect_match(md, surveyframe:::sframe_hash_value(ins), fixed = TRUE)
  expect_match(md, "https://surveyframe.org/verify", fixed = TRUE)
  expect_identical(surveyframe:::sframe_plan_title(ins), "Pre-analysis plan: In person or online?")
})

test_that("methods are in words with their reference, and alpha only for tests", {
  md <- plan_md("two_group")
  expect_match(md, "**Method:** Independent samples t-test", fixed = TRUE)
  expect_match(md, "**Method:** Mann-Whitney U test", fixed = TRUE)
  expect_match(md, "**Method references:** (Cohen, 1988; Field, 2018)", fixed = TRUE)
  expect_match(md, "alpha = .05, the package default", fixed = TRUE)
  expect_false(grepl("t_test_ind", md, fixed = TRUE))
  br <- plan_md("branching")
  expect_false(grepl("Significance level:** alpha", br, fixed = TRUE))
})

test_that("the questionnaire is in order with its branching in words", {
  md <- plan_md("branching")
  expect_match(md, "1. In what role did you attend? (Single choice, required). Options: Delegate, Speaker", fixed = TRUE)
  expect_match(md, "Shown only when 'In what role did you attend?' is one of Delegate or Speaker.", fixed = TRUE)
})

test_that("scales show items, reverse keys and the missing-answer rule", {
  md <- plan_md("likert_scale", function(ins) { ins$scales[[1]]$min_valid <- 3L; ins })
  expect_match(md, "org\\_4", fixed = TRUE)
  expect_match(md, "at least 3 of 4 items", fixed = TRUE)
  expect_match(plan_md("likert_scale"), "all 4 items needed", fixed = TRUE)
})

test_that("participant text, study and amendments print as written", {
  md <- plan_md("instrument_revision", function(ins) {
    ins$study <- list(problem = "Why attendance fell.",
                      sampling = list(population = "Attendees", method = "convenience", planned_n = 80L))
    ins
  })
  expect_match(md, "**Consent (required to start):** I agree to take part", fixed = TRUE)
  expect_match(md, "**Research problem:** Why attendance fell.", fixed = TRUE)
  expect_match(md, "**Planned sample size:** 80", fixed = TRUE)
  expect_match(md, "Reworded the open question", fixed = TRUE)
  expect_match(plan_md("two_group"), "None. This is the questionnaire as first planned.", fixed = TRUE)
})

test_that("what a preregistration also asks for is listed apart, never printed in the plan", {
  ins <- sframe_demo("two_group", preview = FALSE)$instrument
  todo <- surveyframe:::sframe_plan_todo(ins)
  for (f in c("Exclusion rules", "Stopping rule", "Primary outcomes", "Secondary outcomes",
              "Multiplicity", "Contingency decisions", "Significance level")) {
    expect_true(f %in% todo, info = f)
  }
  md <- plan_md("two_group")
  expect_false(grepl("To complete", md, fixed = TRUE))
  expect_false(grepl("**Exclusion rules:**", md, fixed = TRUE))
  expect_false(grepl("## Preregistration", md, fixed = TRUE))
  held <- plan_md("two_group", function(ins) { ins$analysis_plan[[1]]$options$alpha <- 0.01; ins })
  expect_match(held, "## Preregistration\n\n**Significance level:** alpha = 0.01", fixed = TRUE)
})

test_that("declared preregistration fields print in their own section and leave the list", {
  edit <- function(ins) {
    ins$study <- list(preregistration = list(stopping_rule = "At 120 responses.",
                                             multiplicity = "Holm correction."))
    ins
  }
  md <- plan_md("two_group", edit)
  expect_match(md, "**Stopping rule:** At 120 responses.", fixed = TRUE)
  expect_match(md, "**Multiplicity:** Holm correction.", fixed = TRUE)
  todo <- surveyframe:::sframe_plan_todo(edit(sframe_demo("two_group", preview = FALSE)$instrument))
  expect_false(any(c("Stopping rule", "Multiplicity") %in% todo))
  expect_true("Exclusion rules" %in% todo)
  ins <- sframe_demo("two_group", preview = FALSE)$instrument
  ins$study <- list(preregistration = as.list(stats::setNames(rep("Declared.", length(surveyframe:::sframe_preregistration_fields)),
                                                              surveyframe:::sframe_preregistration_fields)))
  ins$analysis_plan[[1]]$options$alpha <- 0.05
  expect_identical(surveyframe:::sframe_plan_todo(ins), character(0))
})

test_that("render_report() names the missing fields in a message when it writes the plan", {
  old <- options(surveyframe.use_quarto = FALSE)
  on.exit(options(old), add = TRUE)
  ins <- sframe_demo("two_group", preview = FALSE)$instrument
  msgs <- character(0)
  withCallingHandlers(
    render_report(ins, output_file = tempfile(fileext = ".html"), open = FALSE),
    message = function(m) {
      if (inherits(m, "sframe_plan_todo")) msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    })
  expect_length(msgs, 1L)
  expect_match(msgs, "Exclusion rules", fixed = TRUE)
  expect_match(msgs, "Study tab", fixed = TRUE)
})

test_that("instrument text cannot inject Markdown or HTML", {
  md <- plan_md("two_group", function(ins) { ins$meta$description <- "*bold* <script>x</script>"; ins })
  expect_match(md, "\\*bold\\* \\<script\\>", fixed = TRUE)
  ins <- sframe_demo("two_group", preview = FALSE)$instrument
  ins$meta$description <- "<script>x</script>"
  html <- surveyframe:::sframe_plan_html(surveyframe:::sframe_plan_blocks(ins))
  expect_false(grepl("<script>", html, fixed = TRUE))
})

test_that("the built-in plan page is the plan, titled as one", {
  old <- options(surveyframe.use_quarto = FALSE)
  on.exit(options(old), add = TRUE)
  ins <- sframe_demo("two_group", preview = FALSE)$instrument
  out <- suppressMessages(render_report(ins, output_file = tempfile(fileext = ".html"), open = FALSE))
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_match(html, "Pre-analysis plan: In person or online?", fixed = TRUE)
  expect_false(grepl("To complete", html, fixed = TRUE))
  expect_false(grepl("Results record|Analysis seed|short results page", html))
  expect_match(html, "plain version of the plan", fixed = TRUE)
  expect_match(html, surveyframe:::sframe_hash_value(ins), fixed = TRUE)
})

test_that("a report with data is unchanged", {
  d <- sframe_demo("two_group", preview = FALSE)
  out <- suppressMessages(render_report(d$instrument, d$responses,
                                        output_file = tempfile(fileext = ".html"), open = FALSE))
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_false(grepl("Pre-analysis plan", html, fixed = TRUE))
})

plan_formats_check <- function(fmts) {
  ins <- sframe_demo("two_group", preview = FALSE)$instrument
  hash <- surveyframe:::sframe_hash_value(ins)
  for (fmt in fmts) {
    out <- suppressMessages(render_report(ins, output_file = tempfile(fileext = paste0(".", fmt)),
                                          format = fmt, open = FALSE))
    expect_identical(attr(out, "engine"), "quarto", info = fmt)
    txt <- switch(fmt,
      html = paste(readLines(out, warn = FALSE), collapse = "\n"),
      docx = { d <- tempfile(); utils::unzip(out, "word/document.xml", exdir = d)
               gsub("<[^>]+>", "", paste(readLines(file.path(d, "word", "document.xml"), warn = FALSE), collapse = "")) },
      pdf = { skip_if(!nzchar(Sys.which("pdftotext")), "pdftotext not found")
              paste(system2("pdftotext", c("-layout", shQuote(out), "-"), stdout = TRUE), collapse = " ") })
    txt <- gsub("\\s+", " ", txt)
    expect_match(txt, "Pre-analysis plan", fixed = TRUE, info = fmt)
    expect_false(grepl("To complete", txt, fixed = TRUE), info = fmt)
    expect_match(txt, "Independent samples t-test", fixed = TRUE, info = fmt)
    expect_match(gsub("\\s+", "", txt), hash, fixed = TRUE, info = fmt)
  }
}

test_that("the plan renders through Quarto in HTML and Word", {
  skip_on_cran()
  skip_if_not_slow()
  skip_if(!nzchar(Sys.which("quarto")), "Quarto is not installed")
  plan_formats_check(c("html", "docx"))
})

# The same guards as the report's PDF test (test-report-formats.R): CI's
# TinyTeX had no Latin Modern font, so lualatex could not compile there.
test_that("the plan renders through Quarto in PDF when LaTeX works", {
  skip_on_cran()
  skip_if_not_slow()
  skip_if(!nzchar(Sys.which("quarto")), "Quarto is not installed")
  skip_if(!surveyframe:::sframe_latex_available(), "no LaTeX engine")
  skip_if_latex_broken()
  plan_formats_check("pdf")
})

test_that("the title and the body write the same date, in words", {
  expect_identical(surveyframe:::sframe_plan_date(as.Date("2026-11-04")), "4 November 2026")
  md <- plan_md("two_group")
  expect_match(md, paste0("**Date:** ", surveyframe:::sframe_plan_date()), fixed = TRUE)
  tpl <- sframe_installed_text("inst", "templates", "plan.qmd")
  expect_match(tpl, "date: today\ndate-format: \"D MMMM YYYY\"", fixed = TRUE)
})

test_that("the Quarto plan's title page shows the date as the body does", {
  skip_if_not_slow()
  ins <- sframe_demo("two_group", preview = FALSE)$instrument
  out <- suppressMessages(render_report(ins, output_file = tempfile(fileext = ".html"), open = FALSE))
  skip_if(!identical(attr(out, "engine"), "quarto"), "Quarto not used")
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  # The ISO date stays in the dcterms.date meta tag, for machines.
  shown <- gsub("<meta[^>]*>", "", html)
  expect_false(grepl(format(Sys.Date(), "%Y-%m-%d"), shown, fixed = TRUE))
  expect_match(html, paste0("<p class=\"date\">", surveyframe:::sframe_plan_date(), "</p>"), fixed = TRUE)
  expect_gte(lengths(regmatches(html, gregexpr(surveyframe:::sframe_plan_date(), html, fixed = TRUE))), 2L)
})

test_that("surveyframe, R and the study's own references are cited in the text", {
  md <- plan_md("two_group", function(ins) {
    sframe_add_references(ins, list(sframe_reference("davis_1989", "Perceived usefulness",
      author = "Davis, F. D.", year = 1989, container = "MIS Quarterly", volume = "13",
      pages = "319-340", cited_by = c("study", "plan:RQ1"))))
  })
  expect_match(md, "This plan was written by [^.]+ using surveyframe \\(Sharafuddin, ")
  anon <- plan_md("two_group", function(ins) { ins$meta$authors <- NULL; ins })
  expect_match(anon, "This plan was written using surveyframe (Sharafuddin, ", fixed = TRUE)
  expect_false(grepl("Add the study's|Write each answer", md))
  expect_match(md, "in R (R Core Team, ", fixed = TRUE)
  expect_match(md, "**The study draws on:** (Davis, 1989)", fixed = TRUE)
  rq1 <- substring(md, regexpr("### RQ 1:", md, fixed = TRUE), regexpr("### RQ 2:", md, fixed = TRUE))
  # The study's reference joins the method's in one citation
  expect_match(rq1, "(Cohen, 1988; Davis, 1989; Field, 2018)", fixed = TRUE)
})

test_that("a skip rule on a list of answers prints their labels", {
  ins <- sframe_demo("branching", preview = FALSE)$instrument
  dep <- ins$branching[[1]]$depends_on
  it <- Filter(function(i) identical(i$id, dep), ins$items)[[1]]
  cs <- Filter(function(c) identical(c$id, it$choice_set), ins$choices)[[1]]
  ins$branching[[1]]$operator <- "%in%"
  ins$branching[[1]]$value <- paste(cs$values[1:2], collapse = ",")
  md <- gsub("\\", "", paste(surveyframe:::sframe_plan_md(surveyframe:::sframe_plan_blocks(ins)), collapse = "\n"), fixed = TRUE)
  expect_match(md, paste0("is one of ", cs$labels[[1]], " or ", cs$labels[[2]], "."), fixed = TRUE)
})

test_that("a model prints its label, constructs and paths", {
  md <- gsub("\\", "", plan_md("sem_pls"), fixed = TRUE)
  expect_match(md, "- Content quality to intention (covariance-based SEM). Constructs: content_quality: cq_1, cq_2, cq_3",
               fixed = TRUE)
  expect_match(md, "Paths: content_quality -> satisfaction", fixed = TRUE)
  expect_false(grepl("- m1 (cb sem)", md, fixed = TRUE))
})

test_that("a block with hypotheses and no decision rule is listed to complete", {
  ins <- sframe_demo("first_survey", preview = FALSE)$instrument
  k <- which(vapply(ins$analysis_plan, function(b) length(b$hypotheses) > 0, logical(1)))[1]
  ins$analysis_plan[[k]]$decision_rule <- NULL
  expect_true(paste0("Decision rule, RQ ", k) %in% surveyframe:::sframe_plan_todo(ins))
})
