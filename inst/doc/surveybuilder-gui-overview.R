## ----setup, include = FALSE---------------------------------------------------
# On surveyframe.org (pkgdown sets IN_PKGDOWN) the code shows but its printed
# results and plots do not: the site shows no numbers from demonstration data
# Installed copies show everything.
# A screenshot chunk sets results = "markup", since results = "hide" would
# drop include_graphics() output and the SurveyStudio screenshots with it.
if (identical(Sys.getenv("IN_PKGDOWN"), "true")) knitr::opts_chunk$set(results = "hide", fig.show = "hide")
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")
library(surveyframe)

## ----input-types--------------------------------------------------------------
demo      <- sframe_demo("input_types")
instr     <- demo$instrument
responses <- demo$responses

table(vapply(instr$items, function(x) x$type, character(1)))
dim(responses)

## ----fig-builder-analyse, echo = FALSE, results = "markup", fig.show = "asis", out.width = "100%", fig.alt = "SurveyBuilder in Plan mode with the Edit Analysis Plan dialog open. The dialog shows the research question, Variable X and Variable Y role dropdowns, Pearson correlation as the method, a significance level of 0.05, the null and alternative hypotheses, the reporting references, the planned output and assumptions, and the decision rule."----
knitr::include_graphics("figures/gui-builder-analyse-plan.png")

## ----fig-studio-responses, echo = FALSE, results = "markup", fig.show = "asis", out.width = "100%", fig.alt = "SurveyStudio's Responses screen. The left navigation lists the screens in their groups. The main panel reads responses from a deployed Google Sheet, with fields for the sheet's ID or URL, its tab and the response ID and time columns, and below it loads a CSV file, with fields for the respondent ID and submitted-at columns and a strict column check."----
knitr::include_graphics("figures/gui-studio-responses.png")

## ----amend-script, eval = requireNamespace("psych", quietly = TRUE)-----------
d <- sframe_demo("likert_scale")
results <- run_analysis_plan(d$responses, d$instrument)
flags <- sframe_item_flags(results[[2]])
flags[, c("item", "reason")]

revised <- sframe_drop_items(d$instrument, "org_4", from = "organisation")
amended <- amend_sframe(d$instrument, revised,
  reason_code = "model_respecification",
  reason_text = flags$reason[1], tier = "design",
  deviation_report = "org_4 dropped from organisation after the reliability check flagged it.",
  version = "1.1.0")
sframe_get_amendments(amended)[, c("tier", "reason_text", "changed_fields")]

path <- tempfile(fileext = ".sframe")
write_sframe(amended, path)
rerun <- run_analysis_plan(d$responses, read_sframe(path))

## ----fig-studio-analysis, echo = FALSE, out.width = "100%", fig.alt = "A SurveyStudio result card on the Analyse screen: research question 1 asks whether digital experience is associated with behavioural intention, with the result r(118) = .60, 95% CI [.48, .71], p < .001, a one-row table of the statistic, and a scatter plot with a fitted line."----
knitr::include_graphics("figures/gui-studio-analysis.png")

## ----fig-rstudio-addins, echo = FALSE, results = "markup", fig.show = "asis", fig.alt = "The RStudio Addins menu, searched for sur, listing 5 commands under SURVEYFRAME: Try a demo, Build a new questionnaire, Open a questionnaire, Analyse a saved questionnaire, and Insert starter questionnaire."----
knitr::include_graphics("figures/gui-rstudio-addins.png")

## ----gui-demo, eval = FALSE---------------------------------------------------
# launch_builder(demo = "input_types")
# launch_studio(demo = "first_survey", screen = "preview")
# launch_studio(demo = "first_survey", screen = "dashboard")

## ----builder-path, eval = FALSE-----------------------------------------------
# builder_file <- launch_builder(open = FALSE)
# builder_file

## ----studio, eval = FALSE-----------------------------------------------------
# launch_studio(
#   instrument     = instr,
#   responses      = responses,
#   screen         = "analysis",
#   launch.browser = FALSE
# )

## ----dashboard, eval = FALSE--------------------------------------------------
# launch_studio(
#   instrument     = instr,
#   responses      = responses,
#   screen         = "dashboard",
#   launch.browser = FALSE
# )

## ----fig-dashboard, echo = FALSE, results = "markup", fig.show = "asis", out.width = "100%", fig.alt = "SurveyStudio's Explore screen on its Overview tab: 3 filters named by their questions and a date range on submitted_at, tiles for 120 responses, 120 filtered responses, 22 items, 2 scales, 1 check and the date range, and the questionnaire summary."----
knitr::include_graphics("figures/gui-dashboard.png")

