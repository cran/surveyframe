# R/demo_library.R
# The demo library: 22 small, single-purpose demos that serve twice over, as
# fixtures that point at one method when something breaks, and as worked
# examples somebody can follow for their own survey.
#
# Every demo belongs to one study of an event, its attendees and its sessions,
# so a reader meets a single setting. An event reads as a conference, a
# training day, a health promotion event, a product launch or a community
# meeting, so marketing, management, psychology, public health and health
# science each meet a recognisable version of it.

# The index. Kept here rather than derived from the files so the order and the
# teaching notes are deliberate, and checked against the files by
# tests/testthat/test-demo-library.R, which fails when the 2 drift apart.
sframe_demo_index <- function() {
  d <- function(name, focus, teaches, fields, technique, reuse = NA_character_) {
    data.frame(name = name, focus = focus, teaches = teaches, fields = fields,
               technique = technique, reuse = reuse, stringsAsFactors = FALSE)
  }
  rbind(
    d("first_survey", "analysis", "Design, export, collect, describe",
      "single_choice, numeric, date, text, section_break, text_block",
      "frequency, descriptives, t_test_ind"),
    d("likert_scale", "analysis", "A scale and whether it holds together",
      "likert", "scale_descriptives, reliability_alpha, reliability_omega, item_diagnostics"),
    d("matrix_likert", "analysis", "A matrix item and the columns it expands into",
      "matrix, single_choice", "descriptives, frequency, crosstab"),
    d("two_group", "analysis", "Two groups on one outcome",
      "single_choice, numeric", "t_test_ind, mann_whitney"),
    d("paired", "analysis", "The same people measured twice",
      "slider, single_choice", "t_test_pair, wilcoxon_pair, mcnemar"),
    d("multi_group", "analysis", "Three groups, a second factor, a covariate",
      "single_choice, numeric", "anova_one, kruskal_wallis, anova_two, ancova"),
    d("repeated", "analysis", "Three measurements on the same people",
      "rating", "repeated_anova, friedman"),
    d("categorical", "analysis", "Two categorical items and their association",
      "single_choice", "crosstab, chi_square, fisher_exact"),
    d("correlation_regression", "analysis", "What goes with what, and how much it explains",
      "numeric, slider",
      "correlation_pearson, correlation_spearman, correlation_kendall, partial_correlation, regression_linear"),
    d("logistic", "analysis", "One predictor against 3 outcome shapes",
      "numeric, single_choice, likert",
      "regression_logistic_binary, regression_logistic_ordinal, regression_logistic_multinomial"),
    d("factor_structure", "analysis", "Whether the data supports the factors you assumed",
      "likert", "efa_readiness, efa_solution"),
    d("sem_pls", "analysis", "A declared path model, and the syntax it generates",
      "likert", "sem_lavaan_syntax, seminr_syntax, mediation"),
    d("branching", "analysis", "Skip logic, and why a skipped question differs from a missing answer",
      "single_choice, numeric, text", "frequency, descriptives, missing_data"),
    d("open_text", "analysis", "What surveyframe can do with free text",
      "textarea, single_choice",
      "term_freq, ngram_freq, term_context, co_occurrence"),
    d("mcdm_choice", "analysis", "One decision, 10 methods, and whether they agree",
      "pairwise_comparison, criteria_weight",
      "ahp, anp, dematel, topsis, vikor, moora, smart, waspas, promethee, electre"),
    d("small_sample", "analysis", "A defensible answer when n is below 30",
      "single_choice, numeric", "mann_whitney, fisher_exact, firth_logistic"),
    d("multi_response", "analysis", "Items that expand into one column per option",
      "multiple_choice, ranking", "descriptives, cochran_q"),
    d("weighted_survey", "analysis", "Design weights that bring a sample back to its population",
      "single_choice, likert", "frequency, descriptives, chi_square"),
    d("mediation_moderation", "analysis", "A mediator that carries an effect and a moderator that changes it",
      "slider", "mediation, moderation"),
    d("branded_survey", "presentation", "A welcome page, a logo, a colour and a thank you page",
      "as first_survey", "frequency", "first_survey"),
    d("conversational_survey", "presentation", "One question at a time",
      "as first_survey", "frequency", "first_survey"),
    d("conversational_branching", "presentation", "One question at a time, with skip logic",
      "as branching", "frequency", "branching"),
    d("instrument_revision", "provenance", "Changing an instrument mid-study, on the record",
      "as first_survey", "frequency, descriptives, t_test_ind", "first_survey"),
    d("verification", "provenance", "Proving a file is the one you think it is",
      "as first_survey", "frequency, descriptives, t_test_ind", "first_survey"),
    d("citing_sources", "provenance", "Citing the sources of a scale and a method where they are used",
      "likert, single_choice", "scale_descriptives, reliability_alpha, t_test_ind")
  )
}

# The 2 reference datasets. They predate the teaching library, live in
# inst/extdata rather than inst/extdata/demos, and have no codebook or results
# table, so they are listed apart with focus "reference".
sframe_reference_demo_index <- function() {
  data.frame(
    name = c("tourism_services", "input_types", "collected_elsewhere"),
    focus = "reference",
    teaches = c("A realistic multi-scale instrument with 120 responses",
                "Every input type SurveyBuilder and SurveyStudio support",
                "Data collected elsewhere: 2,800 published responses (psych::bfi), read and analysed"),
    fields = c("likert, single_choice, textarea", "every input type", "likert, single_choice, numeric"),
    technique = c("34 plan blocks",
                  "36 plan blocks",
                  "reliability_alpha, reliability_omega, efa_readiness, efa_solution"),
    reuse = NA_character_,
    stringsAsFactors = FALSE)
}

sframe_reference_demo_files <- function(name) {
  switch(name,
    tourism_services = c("tourism_services_demo.sframe",
                         "tourism_services_responses.csv"),
    input_types = c("surveyframe_input_types_demo.sframe",
                    "surveyframe_input_types_responses.csv"))
}

# Loads a reference dataset the way its old loader did: submitted_at is the
# submission time, and the input-types responses are read strictly.
sframe_reference_demo <- function(name) {
  if (identical(name, "collected_elsewhere")) return(sframe_collected_elsewhere_demo())
  files <- sframe_reference_demo_files(name)
  instrument_path <- system.file("extdata", files[[1]], package = "surveyframe")
  responses_path <- system.file("extdata", files[[2]], package = "surveyframe")
  if (!nzchar(instrument_path) || !nzchar(responses_path) ||
      !file.exists(instrument_path) || !file.exists(responses_path)) {
    rlang::abort(
      paste0("Bundled demo '", name, "' not found. Please reinstall surveyframe."),
      class = "sframe_error")
  }
  instrument <- read_sframe(instrument_path)
  responses <- read_responses(
    responses_path, instrument,
    respondent_id = "respondent_id",
    submitted_at = "submitted_at",
    meta_cols = c("started_at", "data_status"),
    strict = identical(name, "input_types"))
  list(instrument = instrument, responses = responses,
       instrument_path = instrument_path, responses_path = responses_path,
       codebook_path = NA_character_, results_path = NA_character_)
}

#' List the bundled demos
#'
#' Lists the demos that ship with the package. Every demo does one job, so a
#' failure points at one method and a reader can hold the whole questionnaire
#' in view. Use [sframe_demo()] to load one.
#'
#' The 25 teaching demos come first. The last 3 rows, with focus
#' `"reference"`, are larger datasets: `"tourism_services"`, a realistic
#' multi-scale instrument, `"input_types"`, which uses every input type
#' SurveyBuilder and SurveyStudio support, and `"collected_elsewhere"`, which
#' reads 2,800 published responses from `psych::bfi`.
#'
#' @return A data frame of class `sframe_demo_list` with 1 row per demo: its
#'   `name`, whether its `focus` is analysis, presentation, provenance or
#'   reference, what it `teaches`, the input `fields` it uses, the statistical
#'   `technique` it demonstrates and the demo whose responses it reuses, if
#'   any. Printed, it shows 1 line per demo, grouped by focus, with
#'   `two_group` named as the place to start. `as.data.frame()` gives the
#'   full table.
#' @export
#' @seealso [sframe_demo()], [sframe_demo_qmd()]
#' @examples
#' sframe_list_demos()
#' head(as.data.frame(sframe_list_demos())[, c("name", "focus")], 3)
#' @family Demo functions
sframe_list_demos <- function() {
  structure(rbind(sframe_demo_index(), sframe_reference_demo_index()),
            class = c("sframe_demo_list", "data.frame"))
}

#' @export
print.sframe_demo_list <- function(x, ...) {
  groups <- c(analysis = "Analysis", presentation = "Presentation",
              provenance = "Provenance", reference = "Reference datasets")
  width <- max(nchar(x$name), 1)
  out <- if ("two_group" %in% x$name) {
    c(paste0("Start here: ", sframe_run_link("sframe_demo(\"two_group\")")), "")
  }
  for (g in intersect(names(groups), unique(x$focus))) {
    rows <- x[x$focus == g, , drop = FALSE]
    out <- c(out, paste0(groups[[g]], " (", nrow(rows), ")"))
    for (i in seq_len(nrow(rows))) {
      nm <- rows$name[i]
      pad <- formatC(nm, width = -width)
      link <- sub(nm, sframe_run_link(paste0("sframe_demo(\"", nm, "\")"), nm),
                  pad, fixed = TRUE)
      out <- c(out, paste0("  ", link, "  ", gsub("[\r\n]+", " ", rows$teaches[i])))
    }
  }
  out <- c(out, "", "Load one with sframe_demo(name). as.data.frame() gives the full table.")
  cat(out, sep = "\n")
  invisible(x)
}

sframe_demo_dir <- function() {
  p <- system.file("extdata", "demos", package = "surveyframe")
  if (!nzchar(p) || !dir.exists(p)) {
    rlang::abort(
      "Bundled demos not found. Please reinstall surveyframe.",
      class = "sframe_error")
  }
  p
}

#' Load one bundled demo
#'
#' One of the 25 demos in the teaching library: 19 analysis examples, 3
#' presentation examples and 3 provenance examples. Or 1 of the 3 reference
#' datasets: `"tourism_services"`, a realistic multi-scale instrument,
#' `"input_types"`, which uses every input type SurveyBuilder and
#' SurveyStudio support in a single instrument, and `"collected_elsewhere"`,
#' which reads 2,800 published responses from `psych::bfi`.
#'
#' @param name Character. A demo name, as listed by [sframe_list_demos()].
#' @param branded Logical. When `TRUE`, the instrument comes back with the
#'   standard welcome page, logo, theme colour and thank-you page spliced into
#'   its `render` block. The bundled file on disk is left unchanged, so the
#'   same branding can be shown on whichever demo matches your own survey.
#' @param preview Logical. When `TRUE`, in an interactive session, the survey
#'   opens as a respondent sees it, in the viewer of RStudio, Positron or VS
#'   Code, else the browser, through [sframe_show()]. It is a preview, so
#'   answers go nowhere. Nothing opens in a script, a knitr or Quarto render,
#'   or with `options(surveyframe.demo_preview = FALSE)`.
#'
#' @return A list of class `sframe_demo` with `instrument`, `responses` and
#'   the paths behind them. Printed, it shows a short card: what the demo
#'   teaches, its size, its files and the commands to try next. The parts are
#'   `instrument`, `responses`,
#'   `instrument_path`, `responses_path`, `codebook_path` and `results_path`.
#'   The codebook carries variable and value labels, so the data means
#'   something outside R. The results table is what surveyframe reports for
#'   this demo, which is the reference to compare against when you run the
#'   same data through another package. The 3 reference datasets omit
#'   codebook or results table, so those 2 paths are `NA`.
#' @section How the demos may be used:
#' The responses of the 25 teaching demos and of `"tourism_services"` and
#' `"input_types"` are simulated. Each respondent id starts with `DEMO-`, and
#' a `data_status` column says
#' "Demonstration data, not collected from participants". Every output made
#' from data that carries it says so too: each APA sentence from
#' [run_analysis_plan()] ends with "(demonstration data)", and a report's
#' title, its opening line and each table and figure title carry the same,
#' also after the data is copied into another project. The demos are made
#' for learning, teaching and testing a method or an instrument, and for
#' comparing surveyframe with another package on the same data. Their
#' results describe simulated respondents, so they are not findings about
#' anyone. The stamp keeps that clear to every reader of a copied output.
#' `"collected_elsewhere"` holds 2,800 published responses from
#' `psych::bfi`, so its ids, its data and its outputs carry no such stamp.
#'
#' @export
#' @seealso [sframe_list_demos()], [export_responses()]
#' @examples
#' demo <- sframe_demo("two_group")
#' demo
#' head(demo$responses)
#' @family Demo functions
sframe_demo <- function(name, branded = FALSE, preview = interactive()) {
  idx <- sframe_demo_index()
  if (missing(name)) {
    rlang::abort(
      paste0(
        "`name` is required: pick one of the ", length(idx$name),
        " demo names from sframe_list_demos(), e.g. sframe_demo(\"",
        idx$name[[1]], "\")."
      ),
      class = "sframe_error")
  }
  if (isTRUE(name %in% sframe_reference_demo_index()$name)) {
    demo <- sframe_reference_demo(name)
    if (isTRUE(branded)) {
      demo$instrument$render <- unclass(sframe_demo_branding())
    }
    return(sframe_demo_preview(sframe_demo_object(demo, name), preview))
  }
  if (!isTRUE(name %in% idx$name)) {
    rlang::abort(
      paste0("Unknown demo: '", name, "'. See sframe_list_demos() for the ",
             nrow(sframe_list_demos()), " available."),
      class = "sframe_error")
  }
  dir <- sframe_demo_dir()
  row <- idx[match(name, idx$name), ]
  data_name <- if (is.na(row$reuse)) name else row$reuse

  instrument_path <- file.path(dir, paste0(name, ".sframe"))
  responses_path  <- file.path(dir, paste0(data_name, "_responses.csv"))
  instrument <- read_sframe(instrument_path)
  if (isTRUE(branded)) {
    instrument$render <- unclass(sframe_demo_branding())
  }
  # check.names = FALSE matters. A matrix item whose rows carry spaces expands
  # into columns like `session__Reading materials`, and read.csv()'s default
  # turns that into `session__Reading.materials`, which no longer matches the
  # column contract the instrument declares. Anyone reading a surveyframe CSV
  # by hand needs the same argument.
  raw <- utils::read.csv(responses_path, stringsAsFactors = FALSE,
                         check.names = FALSE)
  # A demo's columns that are not questions, such as a design weight.
  extra_meta <- intersect(c("data_status", "survey_weight"), names(raw))
  # Some demos carry a value the instrument does not accept, on purpose,
  # so the intake check has something to show. The default read keeps the
  # value and names it in attr(responses, "sframe_problems").
  # The warning naming them is left out here: the demo's data quality
  # section and the Check screen show the same table.
  responses <- withCallingHandlers(
    read_responses(raw, instrument, respondent_id = "respondent_id",
                   meta_cols = c("started_at", "submitted_at", extra_meta)),
    sframe_problems_warning = function(w) invokeRestart("muffleWarning"))
  sframe_demo_preview(sframe_demo_object(list(
    instrument = instrument, responses = responses,
    instrument_path = instrument_path, responses_path = responses_path,
    codebook_path = file.path(dir, paste0(name, "_codebook.csv")),
    results_path  = file.path(dir, paste0(name, "_results.csv"))), name), preview)
}

# Opens the demo's survey as a respondent sees it, where sframe_show() would
# show a file, and returns the demo either way.
sframe_demo_preview <- function(demo, preview) {
  if (isTRUE(preview) && sframe_is_interactive() &&
      !isTRUE(getOption("knitr.in.progress")) &&
      !isFALSE(getOption("surveyframe.demo_preview"))) {
    path <- suppressMessages(preview_survey(demo$instrument, open = FALSE))
    sframe_show(path, quiet = TRUE, option = "surveyframe.demo_preview")
  }
  demo
}

# The value of the data_status column in every demo's responses. Outputs made
# from data that carries it are stamped, also after the
# data is copied into another project.
sframe_demo_data_status <- "Demonstration data, not collected from participants"

# Whether responses are surveyframe's demonstration data: their data_status
# column says so. Only that column is read.
sframe_is_demo_data <- function(data) {
  is.data.frame(data) && "data_status" %in% names(data) &&
    any(as.character(data$data_status) == sframe_demo_data_status, na.rm = TRUE)
}

# The stamp every output made from demonstration data carries: each APA
# sentence, the report title, and each table and figure title. On while
# render_report() works on demo data, so the captions both engines build
# carry it.
sframe_demo_stamp_text <- " (demonstration data)"
.sframe_demo_env <- new.env(parent = emptyenv())

sframe_demo_stamp <- function(x, on = isTRUE(.sframe_demo_env$on)) {
  if (!on || is.null(x)) return(x)
  x <- as.character(x)
  todo <- !is.na(x) & nzchar(x) & !endsWith(x, sframe_demo_stamp_text)
  x[todo] <- paste0(x[todo], sframe_demo_stamp_text)
  x
}

# A demo is the plain list sframe_demo() has always returned, with the class
# sframe_demo and its name as an attribute, so printing it shows a short card
# instead of every response.
sframe_demo_object <- function(demo, name) {
  structure(demo, class = c("sframe_demo", "list"), demo_name = name)
}

#' @export
print.sframe_demo <- function(x, ...) {
  name <- attr(x, "demo_name") %||% "demo"
  idx <- sframe_list_demos()
  teaches <- idx$teaches[match(name, idx$name)]
  ins <- x$instrument
  plan <- ins$analysis_plan %||% list()
  methods <- unique(vapply(plan, function(b) {
    as.character(b$method %||% b$test %||% NA_character_)[1]
  }, character(1)))
  methods <- methods[!is.na(methods)]
  if (length(methods) > 3) {
    methods <- c(methods[1:3], paste(length(methods) - 3, "more"))
  }
  n_q <- sum(!vapply(ins$items, function(it) {
    isTRUE(it$type %in% c("section_break", "text_block"))
  }, logical(1)))
  files <- c(x$instrument_path, x$responses_path, x$codebook_path,
             x$results_path)
  files <- basename(files[!is.na(files)])
  q <- paste0("\"", name, "\"")
  head <- paste0("-- Demo: ", name, " ")
  lines <- c(
    paste0(head, strrep("-", max(3, 60 - nchar(head)))),
    paste0(ins$meta$title %||% name,
           if (!is.na(teaches %||% NA)) paste0("   ", teaches)),
    paste0(n_q, " questions, ", NROW(x$responses), " responses, ",
           length(plan), " planned analyses",
           if (length(methods)) paste0(" (", paste(methods, collapse = ", "), ")")),
    paste0("Files: ", paste(files, collapse = ", ")),
    "Demonstration data, not collected from participants.",
    "",
    "Try next:",
    "Take the tour: demo(\"tour\", package = \"surveyframe\")"
  )
  is_ref <- name %in% sframe_reference_demo_index()$name
  screens <- any(vapply(plan, function(b) identical(tryCatch(sframe_analysis_method(b),
                                                           error = function(e) ""), "quality") &&
                                  length(b$options$exclude %||% NULL) > 0, logical(1)))
  cmd <- c(if (screens) "sframe_plan_quality(d$responses, d$instrument)",
           if (length(plan)) "run_analysis_plan(d$responses, d$instrument)",
           paste0("launch_studio(demo = ", q, ")"),
           paste0("preview_survey(", q, ")"),
           if (!is_ref) paste0("sframe_demo_qmd(", q, ")"),
           "d$instrument", "d$responses")
  note <- c(if (screens) "who was flagged, and whom the plan excludes",
            if (length(plan)) "run the planned analyses",
            "open it in SurveyStudio", "the respondent view",
            if (!is_ref) "the whole study as a notebook",
            "the instrument", "the data")
  pad <- formatC(cmd, width = -max(nchar(cmd)))
  shown <- vapply(seq_along(cmd), function(i) {
    sub(cmd[i], sframe_run_link(cmd[i]), pad[i], fixed = TRUE)
  }, character(1))
  cat(c(lines, paste0("  ", shown, "   ", note)), sep = "\n")
  invisible(x)
}

# A command as a link that runs it, where the console supports run links
# (RStudio with cli installed), and as plain text everywhere else, so the card reads
# the same without cli.
sframe_run_link <- function(cmd, text = cmd) {
  if (!sframe_has_run_links()) return(text)
  cli::style_hyperlink(text, paste0("x-r-run:", cmd))
}

sframe_has_run_links <- function() {
  requireNamespace("cli", quietly = TRUE) &&
    isTRUE(cli::ansi_hyperlink_types()$run)
}

# The welcome, consent and thank-you screens every unbranded demo ships with
# so a demo opened as a starting point already asks for
# consent. Plain wording and the default look, which branded = TRUE replaces.
# Used by data-raw/build_demo_library.R on dev.
sframe_demo_screens <- function(title) {
  list(
    welcome = list(
      title = title,
      intro_text = "Thank you for taking part. This survey takes a few minutes.",
      consent_text = "I agree to take part, and for my answers to be used for this study.",
      consent_required = TRUE,
      start_label = "Start"),
    thankyou = list(message = "Thank you for participating.")
  )
}

#' The standard demo branding
#'
#' The `render` block [sframe_demo()] splices in when `branded = TRUE`. Read
#' it, change a colour and paste it into your own instrument.
#'
#' @return A named list of class `sframe_branding`, suitable for
#'   `sframe_instrument(render = )`: the display `mode`, the `theme` colour, the
#'   `submit_label` and the `welcome`, `thankyou` and `header` blocks.
#'   Printing it shows each setting as a respondent meets it.
#'   [sframe_instrument()] and [sframe_demo()] store it as a plain list.
#' @noRd
#' @seealso [preview_survey()] to see the branding applied to a demo.
#' @examples
#' branding <- sframe_demo_branding()
#' branding
#' branding$welcome$title
#' branding$theme
#' @family Demo functions
sframe_demo_branding <- function() {
  structure(list(
    mode = "standard",
    theme = "#2563eb",
    submit_label = "Send my feedback",
    welcome = list(
      title = "Thank you for coming",
      intro_text = paste("This takes about 3 minutes. Your answers help us",
                         "plan next year's event."),
      consent_text = "I am happy for my answers to be used in the event report.",
      consent_required = TRUE,
      start_label = "Start"),
    thankyou = list(
      message = "Thank you for your feedback.",
      redirect_url = "",
      show_download = TRUE),
    header = list(
      institution = "Riverside Conference Centre",
      logo_base64 = "",
      show_progress = TRUE)
  ), class = c("sframe_branding", "list"))
}

#' @export
print.sframe_branding <- function(x, ...) {
  w <- x$welcome %||% list()
  ty <- x$thankyou %||% list()
  h <- x$header %||% list()
  quoted <- function(s) if (length(s) && nzchar(s)) paste0("\"", s, "\"") else "(none)"
  lines <- c(
    "<sframe demo branding>",
    paste0("  Theme:         ", x$theme %||% "(default)"),
    paste0("  Mode:          ", x$mode %||% "standard"),
    paste0("  Header:        ", if (length(h$institution) && nzchar(h$institution)) h$institution else "(no institution)",
           if (isTRUE(h$show_progress)) ", progress bar shown" else ""),
    paste0("  Welcome:       ", quoted(w$title)),
    if (length(w$intro_text) && nzchar(w$intro_text)) paste0("                 ", w$intro_text),
    paste0("  Consent:       ", quoted(w$consent_text),
           if (isTRUE(w$consent_required)) ", required" else ""),
    paste0("  Start button:  ", quoted(w$start_label)),
    paste0("  Submit button: ", quoted(x$submit_label)),
    paste0("  Thank you:     ", quoted(ty$message)),
    "",
    "A render block for sframe_instrument(render = ). See it applied with",
    "preview_survey(\"two_group\"), or use sframe_demo(name, branded = TRUE)."
  )
  cat(lines, sep = "\n")
  invisible(x)
}

#' Write responses to SPSS or Stata with the labels attached
#'
#' Writes response data to an SPSS `.sav` or Stata `.dta` file, with variable
#' and value labels taken from the instrument. A plain CSV carries codes:
#' `dm_1` arrives in SPSS as a column of integers
#' with empty variable and value labels, and the reader has to
#' reconstruct all of it from the questionnaire. This attaches both from the
#' instrument: the variable label is the item's `label`, and the value labels
#' come from the item's choice set, which stores its `values` and `labels`
#' side by side.
#'
#' @param data A response data frame, as returned by [read_responses()].
#' @param instrument The `sframe` the responses were collected with.
#' @param path Output file. An `.sav` is written for SPSS, a `.dta` for Stata,
#'   chosen from the extension.
#'
#' @section Text codes in Stata:
#' Stata attaches value labels to numbers alone. In a `.dta`, a choice set
#' coded with text, such as `"a"` and `"b"`, is written as 1, 2, 3 in the
#' set's declared order, each carrying its label, so the file reads back in
#' Stata with the labels intact. A `.sav` keeps the text codes, which SPSS
#' labels directly. Codes such as `"01"` and `"02"` are text, as
#' [read_responses()] reads them, since as numbers they would lose their
#' leading zero and differ from the instrument.
#'
#' @section How names and labels are adapted for each format:
#' SPSS and Stata use column names that start with a letter and stay within
#' their format limits of 64 bytes for SPSS and 32 characters for Stata.
#' Matrix row columns such as
#' `session__Reading materials` are renamed to valid names, with illegal
#' characters turned into `_`, a leading `v` where the first character is other than
#' a letter, and a number added where 2 names would otherwise match. Variable
#' labels are cut at 256 bytes for SPSS and 80 characters for Stata, and value
#' labels at 120 bytes for SPSS and 80 characters for Stata. Everything else
#' keeps its full label. One message lists each change as old -> new.
#'
#' @section Values outside the codebook:
#' A value the instrument does not accept, such as a code its choice set
#' does not declare or a number outside an item's limits (see
#' [sframe_response_problems()]), is written as missing, as every analysis
#' treats it, so the column keeps its value labels. The message lists each
#' such value, and `attr(path, "renamed")` holds it with `kind = "value"`.
#'
#' @section Text answers:
#' Open-ended answers are written as they are, in UTF-8, with line breaks,
#' quotes, non-Latin scripts and long answers kept. Both files read back
#' with `haven::read_sav()` or `haven::read_dta()`, and then
#' [read_responses()], as written, with one exception: SPSS pads text to a
#' fixed width, so a `.sav` loses the spaces at the end of an answer.
#'
#' @return The path, invisibly. When any name, label or value was changed, the path
#'   carries an attribute `"renamed"`, a data frame with the columns `kind`
#'   (`"name"`, `"variable label"`, `"value label"` or `"value"`), `column`, `old` and
#'   `new`. An unchanged file returns silently with an empty attribute.
#' @export
#' @seealso [sframe_demo()], [read_responses()]
#' @examples
#' \donttest{
#' demo <- sframe_demo("two_group")
#' out <- file.path(tempdir(), "two_group.sav")
#' if (requireNamespace("haven", quietly = TRUE)) {
#'   export_responses(demo$responses, demo$instrument, out)
#'   sframe_show(out)
#' }
#' }
#' @family Responses functions
export_responses <- function(data, instrument, path) {
  rlang::check_installed("haven", reason = "to write a labelled SPSS or Stata file.")
  sframe_check_instrument(instrument)
  stopifnot(is.data.frame(data), is.character(path), length(path) == 1)

  ext <- tolower(tools::file_ext(path))
  if (!ext %in% c("sav", "dta")) {
    rlang::abort(
      paste0("`path` must end in .sav for SPSS or .dta for Stata, not '",
             ext, "'."),
      class = "sframe_error")
  }

  # sframe_get_choice_sets() gives the sf_choices objects, whose `values` and
  # `labels` sit side by side. sframe_choices_lookup() returns a named
  # character vector instead, which is a different shape.
  lookup <- sframe_get_choice_sets(instrument)
  # The option label for a code, or the code itself when the set lacks it.
  option_label <- function(set, code) {
    i <- match(as.character(code), as.character(set$values))
    if (is.na(i)) as.character(code) else as.character(set$labels[i])
  }
  # A column of choice codes as a labelled vector. Numeric codes held as text,
  # as read from Google Sheets, are read as the numbers the set declares.
  # Codes such as "01" are text, by the reader's test.
  with_value_labels <- function(x, set) {
    vals <- set$values
    labs <- as.character(set$labels)
    v <- suppressWarnings(as.numeric(as.character(vals)))
    if (sframe_codes_are_numbers(vals)) {
      xn <- suppressWarnings(as.numeric(as.character(x)))
      if (!all(is.na(x) | !is.na(xn))) return(x)
      return(haven::labelled(xn, stats::setNames(v, labs)))
    }
    # Stata attaches value labels to numbers alone: text codes labelled for
    # Stata read back as A = 0 and B = 0. For a .dta the
    # codes become 1, 2, 3 in the set's order, each with its label. A column
    # holding a code the set lacks keeps its text, unlabelled. SPSS takes
    # labelled text, so a .sav keeps the codes.
    if (identical(ext, "dta")) {
      pos <- match(as.character(x), as.character(vals))
      if (any(is.na(pos) & !is.na(x))) return(as.character(x))
      return(haven::labelled(pos, stats::setNames(seq_along(vals), labs)))
    }
    haven::labelled(as.character(x), stats::setNames(as.character(vals), labs))
  }
  # A value the codebook does not accept is written as missing, by the rule
  # every analysis uses (sframe_clean_column()), and named in the message.
  # A column holding 1 such code ("hybrid" in a set of in_person and
  # online) was written as unlabelled text, with no word.
  rules <- sframe_column_rules(instrument)
  value_changes <- list()
  for (cn in intersect(names(rules), names(data))) {
    before <- data[[cn]]
    kinds <- sframe_value_problems(if (is.character(before)) trimws(before) else before, rules[[cn]])
    cleaned <- sframe_clean_column(before, cn, rule = rules[[cn]])
    attr(cleaned, "n_invalid") <- NULL
    for (val in unique(as.character(before[!is.na(kinds)]))) {
      k <- kinds[!is.na(kinds) & as.character(before) == val][1]
      value_changes[[length(value_changes) + 1]] <- data.frame(
        kind = "value", column = cn, old = paste0("\"", val, "\""),
        new = paste0("missing (", .sframe_problem_kinds[[k]], ")"), stringsAsFactors = FALSE)
    }
    data[[cn]] <- cleaned
  }
  for (item in instrument$items) {
    if (item$type %in% c("section_break", "text_block")) next
    set <- if (!is.null(item$choice_set)) lookup[[item$choice_set]] else NULL
    expansions <- sframe_item_expansion_columns(instrument, list(item))
    cols <- intersect(c(item$id, expansions), names(data))
    for (cn in cols) {
      x <- data[[cn]]
      part <- if (identical(cn, item$id)) NULL else sub(paste0("^", item$id, "__"), "", cn)
      # An expansion column names its row, option, pair or criterion, so each
      # variable is distinguishable where every one used to carry the parent
      # question alone.
      label <- item$label
      if (!is.null(part)) {
        part_label <- if (item$type %in% c("multiple_choice", "ranking") && !is.null(set)) {
          option_label(set, part)
        } else {
          gsub("__", " ", part, fixed = TRUE)
        }
        label <- paste0(item$label, ": ", part_label)
      }
      # Value labels go wherever a column holds the choice codes: a base
      # single-answer column and every matrix cell. Multiple-choice and ranking
      # expansions hold an indicator or a rank.
      holds_codes <- !is.null(set) &&
        ((is.null(part) && !item$type %in% c("multiple_choice", "ranking")) ||
           (!is.null(part) && identical(item$type, "matrix")))
      if (holds_codes) x <- with_value_labels(x, set)
      attr(x, "label") <- label
      data[[cn]] <- x
    }
  }

  fit <- sframe_fit_labelled(data, ext)
  data <- fit$data
  if (length(value_changes)) fit$changes <- rbind(do.call(rbind, value_changes), fit$changes)
  if (identical(ext, "sav")) haven::write_sav(data, path)
  else haven::write_dta(data, path)
  if (nrow(fit$changes)) {
    rlang::inform(sframe_labelled_message(fit$changes, ext))
    attr(path, "renamed") <- fit$changes
  }
  invisible(path)
}

# Makes column names, variable labels and value labels fit the target format.
# Returns the data and a data frame of every change (kind, column, old, new).
sframe_fit_labelled <- function(data, ext) {
  limits <- if (identical(ext, "dta")) {
    list(name = 32L, label = 80L, value = 80L)
  } else {
    list(name = 64L, label = 256L, value = 120L)
  }
  # Stata counts characters and SPSS counts bytes.
  unit <- if (identical(ext, "dta")) "chars" else "bytes"
  cut_text <- function(x, n) {
    if (is.na(x) || nchar(x, unit) <= n) return(x)
    out <- substr(x, 1L, n)
    while (nchar(out, unit) > n) out <- substr(out, 1L, nchar(out) - 1L)
    out
  }
  changes <- data.frame(kind = character(), column = character(),
                        old = character(), new = character(),
                        stringsAsFactors = FALSE)
  note <- function(kind, column, old, new) {
    if (!identical(old, new)) {
      changes[nrow(changes) + 1L, ] <<- list(kind, column, old, new)
    }
  }
  # Value labels first, while the columns still carry their original names.
  for (cn in names(data)) {
    x <- data[[cn]]
    lab <- attr(x, "label", exact = TRUE)
    if (is.character(lab) && length(lab) == 1L) {
      new <- cut_text(lab, limits$label)
      note("variable label", cn, lab, new)
      attr(x, "label") <- new
    }
    vl <- attr(x, "labels", exact = TRUE)
    if (!is.null(vl) && length(names(vl))) {
      old <- names(vl)
      new <- vapply(old, cut_text, character(1), n = limits$value,
                    USE.NAMES = FALSE)
      for (i in which(old != new)) note("value label", cn, old[i], new[i])
      names(vl) <- new
      attr(x, "labels") <- vl
    }
    data[[cn]] <- x
  }
  old_names <- names(data)
  clean <- gsub("[^A-Za-z0-9_]", "_", old_names)
  bad_start <- !grepl("^[A-Za-z]", clean)
  clean[bad_start] <- paste0("v", clean[bad_start])
  clean <- vapply(clean, cut_text, character(1), n = limits$name,
                  USE.NAMES = FALSE)
  # Names that collide once cleaned get a number, kept inside the limit.
  # Names already valid are never renamed, so they claim their place first.
  untouched <- old_names == clean
  taken <- tolower(clean[untouched])
  for (i in which(!untouched)) {
    cand <- clean[i]
    k <- 1L
    while (tolower(cand) %in% taken) {
      k <- k + 1L
      suffix <- paste0("_", k)
      cand <- paste0(cut_text(clean[i], limits$name - nchar(suffix)), suffix)
    }
    clean[i] <- cand
    taken <- c(taken, tolower(cand))
  }
  for (i in which(!untouched)) note("name", old_names[i], old_names[i], clean[i])
  names(data) <- clean
  # Label changes are keyed by the new column name once renamed.
  if (nrow(changes)) {
    m <- match(changes$column, old_names)
    changes$column <- ifelse(changes$kind == "name", changes$column,
                             clean[m])
  }
  list(data = data, changes = changes)
}

sframe_labelled_message <- function(changes, ext) {
  fmt <- if (identical(ext, "dta")) "Stata" else "SPSS"
  paste0(
    "export_responses() changed ", nrow(changes), " item",
    if (nrow(changes) == 1L) "" else "s", " in writing the ", fmt, " file (old -> new):\n",
    paste0("  ", changes$kind, " (", changes$column, "): ", changes$old,
           " -> ", changes$new, collapse = "\n"),
    "\nThe full table is in attr(path, \"renamed\")."
  )
}

#' Copy a demo's Quarto notebook so you can run and change it
#'
#' The code route through a demo is a notebook that renders to a report, which
#' is what a research workflow looks like. This writes one for the named demo:
#' load and validate the instrument and responses, inspect the complete ordered
#' analysis plan, screen data quality, run the plan with status and plots,
#' inspect each result and its reproducible syntax, compare the bundled expected
#' results, render analysis and full reports, and export the data for checking
#' elsewhere.
#'
#' @param name Character. A demo name, as listed by [sframe_list_demos()].
#' @param dir Directory to write into. Defaults to the working directory.
#' @param overwrite Logical. Whether to overwrite an existing file of the
#'   same name. Defaults to `FALSE`.
#'
#' @return The path written, invisibly.
#' @export
#' @seealso [sframe_demo()], [sframe_list_demos()]
#' @examples
#' out <- sframe_demo_qmd("two_group", dir = tempfile("demo-qmd-"))
#' sframe_show(out)
#' @family Demo functions
sframe_demo_qmd <- function(name, dir = ".", overwrite = FALSE) {
  idx <- sframe_demo_index()
  if (missing(name)) {
    rlang::abort(
      paste0(
        "`name` is required: pick one of the ", length(idx$name),
        " demo names from sframe_list_demos(), e.g. sframe_demo_qmd(\"",
        idx$name[[1]], "\")."
      ),
      class = "sframe_error")
  }
  if (!isTRUE(name %in% idx$name)) {
    rlang::abort(
      paste0("Unknown demo: '", name, "'. See sframe_list_demos()."),
      class = "sframe_error")
  }
  tpl <- system.file("demos", "analysis.qmd", package = "surveyframe")
  if (!nzchar(tpl)) {
    rlang::abort("Notebook template not found. Please reinstall surveyframe.",
                 class = "sframe_error")
  }
  row <- idx[match(name, idx$name), ]
  txt <- readLines(tpl, warn = FALSE)
  # One skeleton filled per demo rather than 22 near-identical files, so the
  # notebook a reader opens is theirs and there is 1 template to keep current.
  txt <- gsub("{{DEMO_NAME}}", name, txt, fixed = TRUE)
  demo_title <- gsub("[\r\n]+", " ", row$teaches)
  demo_title <- gsub("\\", "\\\\", demo_title, fixed = TRUE)
  demo_title <- gsub("\"", "\\\"", demo_title, fixed = TRUE)
  txt <- gsub("{{DEMO_TITLE}}", demo_title, txt, fixed = TRUE)
  txt <- gsub("{{DEMO_TEACHES}}", row$teaches, txt, fixed = TRUE)
  bib_name <- paste0(name, "_references.json")
  txt <- gsub("{{BIB_FILE}}", bib_name, txt, fixed = TRUE)
  demo_instrument <- sframe_demo(name, preview = FALSE)$instrument
  txt <- gsub("{{NOCITE}}", sframe_notebook_nocite(demo_instrument), txt, fixed = TRUE)

  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  dest <- file.path(dir, paste0(name, ".qmd"))
  if (file.exists(dest) && !isTRUE(overwrite)) {
    rlang::abort(
      paste0("'", dest, "' already exists. Use overwrite = TRUE to replace it."),
      class = "sframe_error")
  }
  writeLines(txt, dest)
  sframe_notebook_bibliography(demo_instrument, file.path(dir, bib_name))
  message(sframe_path_line("Notebook written", dest))
  invisible(dest)
}

#' Write a Quarto analysis notebook for any instrument
#'
#' Unlike [sframe_demo_qmd()], which only works for one of the bundled demo
#' instruments (it looks `name` up in [sframe_list_demos()]), this writes a
#' runnable Quarto notebook for any instrument, using its own responses. It
#' exposes the complete ordered plan, screening, run status, detailed results,
#' plots and reports. The notebook reads the instrument and its responses back from 2 companion
#' files written alongside it, and lists its references from a third, so all
#' 4 files must stay together. Word is its first format, so Render in RStudio
#' gives a Word document, and it prints the study's problem and objectives
#' and ends with References citing surveyframe and R.
#'
#' @param instrument An `sframe` object.
#' @param data A `data.frame` of responses, read by [read_responses()] when
#'   the notebook runs.
#' @param dir Directory to write into. Defaults to the working directory.
#' @param basename Character or `NULL`. File base name shared by the `.qmd`,
#'   `.sframe` and `_responses.csv` files. Defaults to a slug of the
#'   instrument's title.
#' @param overwrite Logical. Whether to overwrite existing files of the same
#'   name. Defaults to `FALSE`.
#'
#' @return A list with `qmd`, `sframe`, `csv` and `references` paths, invisibly.
#' @export
#' @seealso [sframe_demo_qmd()], [write_sframe()], [read_responses()]
#' @examples
#' item  <- sframe_item("q1", "How satisfied are you?", type = "text")
#' instr <- sframe_instrument("Demo", components = list(item))
#' resp  <- data.frame(q1 = c("Great", "Fine"))
#' out <- sframe_analysis_qmd(instr, resp, dir = tempfile("analysis-qmd-"))
#' sframe_show(out$qmd)
#' @family Report functions
sframe_analysis_qmd <- function(instrument, data, dir = ".", basename = NULL,
                                 overwrite = FALSE) {
  if (missing(instrument)) {
    rlang::abort(
      "`instrument` is required: an sframe object, e.g. from sframe_instrument() or read_sframe().",
      class = "sframe_error")
  }
  sframe_check_instrument(instrument)
  if (missing(data)) {
    rlang::abort(
      "`data` is required: a data.frame of responses, e.g. from read_responses().",
      class = "sframe_error")
  }
  if (!is.data.frame(data)) {
    rlang::abort("`data` must be a data.frame of responses.",
                 class = "sframe_error")
  }
  tpl <- system.file("demos", "analysis_general.qmd", package = "surveyframe")
  if (!nzchar(tpl)) {
    rlang::abort("Notebook template not found. Please reinstall surveyframe.",
                 class = "sframe_error")
  }

  title <- sframe_meta(instrument)$title %||% "survey"
  # The slug becomes file names inside R strings in the notebook, so it is
  # reduced to safe characters whether it came from the title or `basename`.
  slug  <- gsub("[^A-Za-z0-9_.-]+", "_", basename %||% title)
  slug  <- gsub("^_+|_+$", "", slug)
  if (!nzchar(slug)) slug <- "survey"

  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE, showWarnings = FALSE)

  sframe_path <- file.path(dir, paste0(slug, ".sframe"))
  csv_path    <- file.path(dir, paste0(slug, "_responses.csv"))
  qmd_path    <- file.path(dir, paste0(slug, ".qmd"))
  for (dest in c(sframe_path, csv_path, qmd_path)) {
    if (file.exists(dest) && !isTRUE(overwrite)) {
      rlang::abort(
        paste0("'", dest, "' already exists. Use overwrite = TRUE to replace it."),
        class = "sframe_error")
    }
  }

  write_sframe(instrument, sframe_path, overwrite = overwrite)
  utils::write.csv(data, csv_path, row.names = FALSE, na = "")

  # sframe_path/csv_path are file.path(dir, "<slug>.<ext>"), so their file
  # names are exactly these 2 suffixes on slug; built this way instead of via
  # base::basename() because the `basename` argument above shadows it.
  txt <- readLines(tpl, warn = FALSE)
  # The title sits in a double-quoted YAML scalar, so backslashes and quotes
  # are escaped and line breaks flattened. Unescaped, a title with a quote
  # broke the notebook header.
  yaml_title <- gsub("[\r\n]+", " ", title)
  yaml_title <- gsub("\\", "\\\\", yaml_title, fixed = TRUE)
  yaml_title <- gsub("\"", "\\\"", yaml_title, fixed = TRUE)
  txt <- gsub("{{TITLE}}", yaml_title, txt, fixed = TRUE)
  txt <- gsub("{{SFRAME_FILE}}", paste0(slug, ".sframe"), txt, fixed = TRUE)
  txt <- gsub("{{CSV_FILE}}", paste0(slug, "_responses.csv"), txt, fixed = TRUE)
  bib_path <- file.path(dir, paste0(slug, "_references.json"))
  txt <- gsub("{{BIB_FILE}}", paste0(slug, "_references.json"), txt, fixed = TRUE)
  txt <- gsub("{{NOCITE}}", sframe_notebook_nocite(instrument), txt, fixed = TRUE)
  writeLines(txt, qmd_path)
  sframe_notebook_bibliography(instrument, bib_path)

  message(
    sframe_path_line("Notebook written", qmd_path), "\n",
    "Instrument, responses and references written alongside it: ",
    paste0(slug, ".sframe"), ", ", paste0(slug, "_responses.csv"), ", ",
    paste0(slug, "_references.json"), "\n",
    "Keep all 4 files together, then open and render the notebook."
  )
  invisible(list(qmd = qmd_path, sframe = sframe_path, csv = csv_path, references = bib_path))
}

# The analysis methods sframe_run_one_block_core() actually dispatches on, read out
# of the function itself rather than transcribed into a list beside it.
#
# A hand-maintained list shares the blind spot of the code it claims to
# describe: it looks complete right up to the moment somebody adds a method and
# forgets to add it here. Walking the parsed body keeps the coverage test in
# tests/testthat/test-demo-library.R honest, because a method added tomorrow
# appears here on the next run and fails that test until it has a demo.
#
# The AST is walked rather than the deparsed text. Deparsing reflows long
# branches onto continuation lines, so a text scan found 17 of 59 methods and
# picked up a field name that is not a method at all.
sframe_dispatch_methods <- function() {
  found <- character(0)
  walk <- function(node) {
    if (is.call(node)) {
      if (identical(node[[1]], as.name("switch")) && length(node) > 2) {
        nms <- names(node)[-c(1, 2)]
        found <<- c(found, nms[nzchar(nms %||% "")])
      }
      for (i in seq_along(node)) {
        # A switch branch can be empty, the fall-through form `a = ,`, and
        # indexing one gives the missing argument rather than an error.
        el <- tryCatch(node[[i]], error = function(e) NULL)
        ok <- tryCatch({ force(el); TRUE }, error = function(e) FALSE)
        if (ok && !is.null(el)) walk(el)
      }
    }
  }
  walk(body(sframe_run_one_block_core))
  setdiff(unique(found), c("error", ""))
}

# The headline numbers a demo reports, in long form, one row per APA string or
# numeric table cell. The shipped <demo>_results.csv files are this table, and
# test-demo-results-parity.R holds them equal to what the package computes now,
# so a changed computation cannot leave a stale reference result behind. The
# demo generator in data-raw builds the same table.
sframe_demo_results_table <- function(res) {
  rows <- lapply(seq_along(res), function(i) {
    b <- res[[i]]
    blk <- b$block_id %||% names(res)[i] %||% as.character(i)
    meth <- b$test %||% NA_character_
    out <- list()
    if (!is.null(b$apa) && nzchar(b$apa)) {
      out[[length(out) + 1L]] <- data.frame(
        block = blk, method = meth, quantity = "apa",
        value = sframe_apa_plain(b$apa), stringsAsFactors = FALSE)
    }
    tb <- b$table
    # A descriptives block shows display headings, and the snapshot keeps the
    # report's own column names, so its quantities stay stable keys.
    if (identical(meth, "descriptives") &&
        is.data.frame(sframe_runtime(b, "report")$table)) {
      tb <- sframe_runtime(b, "report")$table
    }
    if (is.data.frame(tb) && nrow(tb) > 0) {
      tb <- sframe_drop_old_share_cols(tb)
      num <- names(tb)[vapply(tb, is.numeric, logical(1))]
      # Force-directed coordinates are rendering state rather than analysis
      # results. Even with a fixed seed, igraph may place the same graph at
      # different coordinates across platforms, so they do not belong in a
      # portable reference-results snapshot.
      if (identical(meth, "co_occurrence_network")) {
        num <- setdiff(num, c("x", "y"))
      }
      for (cn in num) {
        for (r in seq_len(nrow(tb))) {
          lab <- if (!is.null(rownames(tb)) && nzchar(rownames(tb)[r]) &&
                     !identical(rownames(tb)[r], as.character(r))) {
            paste0(rownames(tb)[r], ": ", cn)
          } else if (nrow(tb) > 1) paste0(cn, " [", r, "]") else cn
          out[[length(out) + 1L]] <- data.frame(
            block = blk, method = meth, quantity = lab,
            value = format(tb[[cn]][r], digits = 6), stringsAsFactors = FALSE)
        }
      }
    }
    if (!length(out)) {
      out[[1]] <- data.frame(block = blk, method = meth,
                             quantity = "no numeric output",
                             value = NA_character_, stringsAsFactors = FALSE)
    }
    do.call(rbind, out)
  })
  do.call(rbind, rows)
}


# The references a notebook lists at its end, as CSL-JSON beside it: the
# instrument's own, and surveyframe and R, which the notebook cites.
sframe_notebook_bibliography <- function(instrument, path) {
  # surveyframe and R, and every method reference a result may cite. Only
  # those cited, and those nocite names, are listed.
  keys <- unique(c("surveyframe", "r_core", names(.sframe_citation_csl)))
  extra <- Filter(Negate(is.null), lapply(keys, sframe_builtin_reference))
  sframe_bibliography(instrument, extra = extra, file = path)
}

# The references a notebook lists without citing them: surveyframe, R and
# the instrument's own.
sframe_notebook_nocite <- function(instrument) {
  ids <- vapply(instrument$references %||% list(), function(r) as.character(r$id %||% ""), character(1))
  paste0("@", unique(c("surveyframe", "r_core", ids[nzchar(ids)])), collapse = ", ")
}


# The data collected elsewhere demo: the IPIP Big Five instrument, with the
# responses of psych::bfi (Revelle) read through read_responses() as a
# researcher reads any export. The responses are loaded from psych, so none
# ship with surveyframe. psych is in Suggests. Its age question declares no
# accepted range: the published ages run from 3 to 86, and a limit would flag
# respondents the dataset reports as they are.
sframe_collected_elsewhere_demo <- function() {
  if (!requireNamespace("psych", quietly = TRUE)) {
    rlang::abort(paste0("The 'collected_elsewhere' demo reads its responses from the psych ",
                        "package's bfi data. Install psych with install.packages(\"psych\")."),
                 class = "sframe_error")
  }
  instrument_path <- system.file("extdata", "collected_elsewhere.sframe", package = "surveyframe")
  if (!nzchar(instrument_path)) {
    rlang::abort("Bundled demo 'collected_elsewhere' not found. Please reinstall surveyframe.",
                 class = "sframe_error")
  }
  instrument <- read_sframe(instrument_path)
  bfi <- psych::bfi
  raw <- data.frame(respondent_id = rownames(bfi), as.data.frame(bfi), check.names = FALSE,
                    stringsAsFactors = FALSE)
  responses <- read_responses(raw, instrument, respondent_id = "respondent_id")
  list(instrument = instrument, responses = responses,
       instrument_path = instrument_path, responses_path = NA_character_,
       codebook_path = NA_character_, results_path = NA_character_)
}
