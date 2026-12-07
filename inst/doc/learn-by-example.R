## ----setup, include = FALSE---------------------------------------------------
# On surveyframe.org (pkgdown sets IN_PKGDOWN) the code shows but its printed
# results and plots do not: the site shows no numbers from demonstration data
# Installed copies show everything.
# A screenshot chunk sets results = "markup", since results = "hide" would
# drop include_graphics() output and the SurveyStudio screenshots with it.
if (identical(Sys.getenv("IN_PKGDOWN"), "true")) knitr::opts_chunk$set(results = "hide", fig.show = "hide")
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.path = "figures/")
library(surveyframe)

## ----index--------------------------------------------------------------------
head(sframe_list_demos()[, c("name", "teaches")], 5)

## ----five-minute-start, eval = FALSE------------------------------------------
# demo <- sframe_demo("first_survey")
# results <- run_analysis_plan(demo$responses, demo$instrument)
# sframe_demo_qmd("first_survey") # write an editable Quarto notebook

## ----first-survey-------------------------------------------------------------
demo <- sframe_demo("first_survey")
demo$instrument

## ----first-survey-shot, echo = FALSE, results = "markup", fig.show = "asis", out.width = "100%", fig.alt = "The Event feedback survey as a respondent sees it: a required question on whether they attended before, age, the day attended, an attention check that asks for Agree, then an optional section asking what to do differently next year."----
knitr::include_graphics("figures/survey-first-survey.png")

## ----first-survey-plan--------------------------------------------------------
do.call(rbind, lapply(sframe_plan(demo$instrument), function(b) {
  data.frame(id = b$id, question = b$research_question, method = b$method)
}))

## ----first-survey-run---------------------------------------------------------
results <- run_analysis_plan(demo$responses, demo$instrument)
results[[1]]$apa

## ----two-group-shot, echo = FALSE, results = "markup", fig.show = "asis", out.width = "100%", fig.alt = "The In person or online survey: a required question on how the respondent attended, with 2 options, and a number field for how many sessions they attended."----
knitr::include_graphics("figures/survey-two-group.png")

## ----two-group----------------------------------------------------------------
tg <- sframe_demo("two_group")
res <- run_analysis_plan(tg$responses, tg$instrument)
for (b in res) cat(b$test, ": ", b$apa, "\n", sep = "")

## ----paired-shot, echo = FALSE, results = "markup", fig.show = "asis", out.width = "100%", fig.alt = "The Before and after the workshop survey: 2 sliders from 0 to 100 for confidence before and after the training, then 2 yes or no questions on recommending it to a colleague, before and after."----
knitr::include_graphics("figures/survey-paired.png")

## ----paired-------------------------------------------------------------------
pr <- sframe_demo("paired")
for (b in run_analysis_plan(pr$responses, pr$instrument)) {
  cat(b$test, ": ", b$apa, "\n", sep = "")
}

## ----multi-group-shot, echo = FALSE, results = "markup", fig.show = "asis", out.width = "100%", fig.alt = "The Who attends the most survey: role with 3 options (student, practitioner, academic), how the respondent attended, age, and number of sessions attended."----
knitr::include_graphics("figures/survey-multi-group.png")

## ----multi-group--------------------------------------------------------------
mg <- sframe_demo("multi_group")
for (b in run_analysis_plan(mg$responses, mg$instrument)[1:2]) {
  cat(b$test, ": ", b$apa, "\n", sep = "")
}

## ----likert-shot, echo = FALSE, results = "markup", fig.show = "asis", out.width = "100%", fig.alt = "The Was the event well organised survey: 4 statements and an attention check that asks for Disagree, each rated on 5 labelled buttons from 1, strongly disagree, to 5, strongly agree."----
knitr::include_graphics("figures/survey-likert-scale.png")

## ----likert-------------------------------------------------------------------
ls_demo <- sframe_demo("likert_scale")
rel <- sframe_reliability_results(ls_demo$responses, ls_demo$instrument)
as.data.frame(rel)[, c("scale_id", "n_items", "alpha")]

## ----sem----------------------------------------------------------------------
sem <- sframe_demo("sem_pls")
vapply(sframe_get_models(sem$instrument), function(m) m$type, character(1))

## ----matrix-shot, echo = FALSE, results = "markup", fig.show = "asis", out.width = "100%", fig.alt = "The Rate each part of the course survey: a grid with lectures, seminars, assessment and reading materials as rows and 5 rating columns from poor to excellent, an attention check that asks for Good, then how the respondent took the course."----
knitr::include_graphics("figures/survey-matrix-likert.png")

## ----matrix-------------------------------------------------------------------
ml <- sframe_demo("matrix_likert")
grep("^session__", names(ml$responses), value = TRUE)

## ----branching-shot, echo = FALSE, results = "markup", fig.show = "asis", out.width = "100%", fig.alt = "The Questions that depend on who you are survey: 1 required question, the role the respondent attended in, with 4 options. Later questions appear only for some answers."----
knitr::include_graphics("figures/survey-branching.png")

## ----branching----------------------------------------------------------------
br <- sframe_demo("branching")
sframe_get_branches(br$instrument)[[1]]

## ----open-text----------------------------------------------------------------
ot <- sframe_demo("open_text")
tf <- run_analysis_plan(ot$responses, ot$instrument)[[1]]
head(tf$table, 5)

## ----branding-----------------------------------------------------------------
sframe_demo("two_group", branded = TRUE)$instrument$render

## ----branded, eval = FALSE----------------------------------------------------
# sframe_demo("two_group", branded = TRUE)

## ----plain-shot, echo = FALSE, results = "markup", fig.show = "asis", out.width = "100%", fig.alt = "The plain Event feedback survey: all 5 questions on 1 page with a Submit button and no branding."----
knitr::include_graphics("figures/presentation-plain.png")

## ----welcome-shot, echo = FALSE, results = "markup", fig.show = "asis", out.width = "100%", fig.alt = "A welcome page headed Thank you for coming, with the Riverside Conference Centre name, the expected time, a consent checkbox and a Start button."----
knitr::include_graphics("figures/presentation-welcome.png")

## ----branded-shot, echo = FALSE, results = "markup", fig.show = "asis", out.width = "100%", fig.alt = "The same 5 questions in the branded version: the conference centre name above the title and a Send my feedback button."----
knitr::include_graphics("figures/presentation-branded.png")

## ----conversational-shot, echo = FALSE, results = "markup", fig.show = "asis", out.width = "100%", fig.alt = "Conversational mode: 1 question per screen, here question 1 of 7 with 2 options, a progress bar at the top and a Next button."----
knitr::include_graphics("figures/presentation-conversational.png")

## ----conv-branch-shot, echo = FALSE, results = "markup", fig.show = "asis", out.width = "100%", fig.alt = "Conversational mode with skip logic: question 1 of 3, the role the respondent attended in, with 4 options and a Next button."----
knitr::include_graphics("figures/presentation-conversational-branching.png")

## ----routes, eval = FALSE-----------------------------------------------------
# # 1. One self-contained HTML file you can host or email
# export_survey(demo$instrument, "survey.html")
# 
# # 2. A Shiny app
# run_survey(demo$instrument, mode = "shiny")
# 
# # 3. A Google Sheets collector, generated as an Apps Script
# export_google_sheet(demo$instrument, sheet_url = "https://...")

## ----report, eval = FALSE-----------------------------------------------------
# render_report(demo$instrument, demo$responses, output_path = "report.html")

## ----amend--------------------------------------------------------------------
rev <- sframe_demo("instrument_revision")
log <- as.data.frame(sframe_get_amendments(rev$instrument))
log[, c("reason_code", "tier", "reason_text")]

## ----verify, error = TRUE-----------------------------------------------------
try({
v <- sframe_demo("verification")
tampered <- file.path(dirname(v$instrument_path), "verification_tampered.sframe")
read_sframe(tampered)
})

## ----artefacts----------------------------------------------------------------
d <- sframe_demo("two_group")
basename(unlist(d[c("instrument_path", "responses_path",
                    "codebook_path", "results_path")]))

## ----labelled, eval = FALSE---------------------------------------------------
# export_responses(d$responses, d$instrument, "two_group.sav")

## ----qmd, eval = FALSE--------------------------------------------------------
# sframe_demo_qmd("two_group")

