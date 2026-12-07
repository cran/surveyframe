## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", eval = FALSE)

## -----------------------------------------------------------------------------
# library(surveyframe)
# d <- sframe_demo("paired")
# d

## -----------------------------------------------------------------------------
# ins <- read_sframe("my_study.sframe")

## -----------------------------------------------------------------------------
# write_sframe(d$instrument, "paired.sframe")

## -----------------------------------------------------------------------------
# d$instrument$analysis_plan[[1]]

## -----------------------------------------------------------------------------
# render_report(d$instrument, output_file = "paired-plan.pdf", format = "pdf")

## -----------------------------------------------------------------------------
# export_survey(d$instrument, "paired-survey.html",
#               endpoint_url = "https://script.google.com/macros/s/.../exec")
# export_google_sheet(d$instrument, sheet_url = "https://docs.google.com/spreadsheets/d/...")

## -----------------------------------------------------------------------------
# responses <- read_responses("paired-responses.csv", d$instrument,
#                             respondent_id = "respondent_id")
# sframe_quality_results(responses, d$instrument)

## -----------------------------------------------------------------------------
# results <- run_analysis_plan(d$responses, d$instrument)
# results

## -----------------------------------------------------------------------------
# render_report(d$instrument, d$responses, output_file = "paired-report.docx",
#               format = "docx")

## -----------------------------------------------------------------------------
# sframe_get_references(d$instrument)
# sframe_get_amendments(d$instrument)

