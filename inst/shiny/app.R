# inst/shiny/app.R
# SurveyStudio - build, edit, preview, and analyse surveyframe instruments.

`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

tags <- shiny::tags
HTML <- shiny::HTML
fluidPage <- shiny::fluidPage
fluidRow <- shiny::fluidRow
column <- shiny::column
uiOutput <- shiny::uiOutput
renderUI <- shiny::renderUI
actionButton <- shiny::actionButton
checkboxInput <- shiny::checkboxInput
checkboxGroupInput <- shiny::checkboxGroupInput
dateInput <- shiny::dateInput
downloadButton <- shiny::downloadButton
downloadHandler <- shiny::downloadHandler
fileInput <- shiny::fileInput
numericInput <- shiny::numericInput
observe <- shiny::observe
observeEvent <- shiny::observeEvent
radioButtons <- shiny::radioButtons
reactive <- shiny::reactive
reactiveValues <- shiny::reactiveValues
req <- shiny::req
selectInput <- shiny::selectInput
showNotification <- shiny::showNotification
shinyApp <- shiny::shinyApp
tagList <- shiny::tagList
textAreaInput <- shiny::textAreaInput
textInput <- shiny::textInput
updateCheckboxGroupInput <- shiny::updateCheckboxGroupInput
updateSelectInput <- shiny::updateSelectInput
updateTextAreaInput <- shiny::updateTextAreaInput
updateTextInput <- shiny::updateTextInput
selectizeInput <- shiny::selectizeInput
updateSelectizeInput <- shiny::updateSelectizeInput
plotOutput <- shiny::plotOutput
reactiveVal <- shiny::reactiveVal
actionLink <- shiny::actionLink
debounce <- shiny::debounce
isolate <- shiny::isolate
modalButton <- shiny::modalButton
modalDialog <- shiny::modalDialog
outputOptions <- shiny::outputOptions
removeModal <- shiny::removeModal
removeNotification <- shiny::removeNotification
showModal <- shiny::showModal
updateActionButton <- shiny::updateActionButton
updateCheckboxInput <- shiny::updateCheckboxInput
updateRadioButtons <- shiny::updateRadioButtons

builder_empty_state <- sframe_builder_empty_state
builder_state_from_instrument <- sframe_builder_state_from_instrument
builder_validate_draft <- sframe_builder_validate_draft

status_badge <- function(ok, label_ok = "Ready", label_no = "Pending") {
  if (ok) {
    tags$span(class = "badge badge-ok", label_ok)
  } else {
    tags$span(class = "badge badge-wait", label_no)
  }
}

trim_or_null <- function(x) {
  x <- trimws(x %||% "")
  if (nzchar(x)) x else NULL
}

parse_lines <- function(text) {
  if (is.null(text) || !nzchar(text)) {
    return(character(0))
  }
  values <- trimws(unlist(strsplit(text, "\n", fixed = TRUE), use.names = FALSE))
  values[nzchar(values)]
}

# Hypothesis helpers for the plan editor. Placeholders are examples only and
# are never saved. Only text the researcher wrote becomes a hypothesis.
studio_old_hypothesis_text <- c(
  null = "No effect or association is present.",
  alternative = "An effect or association is present."
)

studio_hypothesis_placeholder <- function(method, which = c("null", "alternative")) {
  which <- match.arg(which)
  ex <- if (grepl("^t_test", method %||% "")) {
    c(null = "The mean of [outcome] does not differ between [group A] and [group B].",
      alternative = "The mean of [outcome] differs between [group A] and [group B].")
  } else if (grepl("correlation", method %||% "")) {
    c(null = "[X] and [Y] are not correlated.",
      alternative = "[X] and [Y] are correlated.")
  } else if (grepl("^(anova|kruskal)", method %||% "")) {
    c(null = "The mean of [outcome] is the same in every [group].",
      alternative = "The mean of [outcome] differs in at least one [group].")
  } else if (grepl("chi", method %||% "")) {
    c(null = "[X] and [Y] are independent.",
      alternative = "[X] and [Y] are associated.")
  } else {
    c(null = "Write what you expect if there is no effect.",
      alternative = "Write what you expect if there is an effect.")
  }
  unname(ex[[which]])
}

studio_build_hypotheses <- function(null, alternative) {
  out <- list()
  n <- trim_or_null(null)
  a <- trim_or_null(alternative)
  if (!is.null(n)) out$null <- n
  if (!is.null(a)) out$alternative <- a
  if (length(out) > 0) out else NULL
}

studio_block_hypothesis <- function(block, which = c("null", "alternative")) {
  which <- match.arg(which)
  text <- trimws(as.character(block$hypotheses[[which]] %||% "")[1])
  if (is.na(text) || identical(text, studio_old_hypothesis_text[[which]])) "" else text
}
# The interpretation a saved block already holds. One identical to the
# decision rule came from the old single-box editor, so it counts as unwritten.
studio_saved_interpretation <- function(block) {
  text <- trimws(as.character(block$interpretation %||% "")[1])
  rule <- trimws(as.character(block$decision_rule %||% "")[1])
  if (is.na(text) || identical(text, rule)) "" else text
}
# end studio plan helpers

parse_csv <- function(text) {
  if (is.null(text) || !nzchar(trimws(text))) {
    return(character(0))
  }
  values <- trimws(unlist(strsplit(text, ",", fixed = TRUE), use.names = FALSE))
  values[nzchar(values)]
}

parse_choice_values <- function(text) {
  values <- parse_lines(text)
  if (length(values) == 0) {
    return(values)
  }
  utils::type.convert(values, as.is = TRUE)
}

parse_branch_value <- function(text, operator) {
  raw <- trimws(text %||% "")
  if (!nzchar(raw)) {
    return(NULL)
  }
  if (identical(operator, "%in%")) {
    values <- parse_csv(raw)
    if (length(values) == 0) {
      return(NULL)
    }
    return(utils::type.convert(values, as.is = TRUE))
  }
  utils::type.convert(raw, as.is = TRUE)
}

parse_check_values <- function(text) {
  values <- parse_csv(text %||% "")
  if (length(values) == 0) {
    return(NULL)
  }
  utils::type.convert(values, as.is = TRUE)
}

sframe_upload_ext <- function(upload) {
  tolower(tools::file_ext(upload$name %||% ""))
}

# What Open Questionnaire says when a chosen file does not open: it names the
# file the researcher chose, not the temporary copy shiny reads, and tells a
# file that is not an instrument (a .png, a .csv) from an instrument whose
# hash does not match, where both read "Integrity check failed" before.
studio_open_error_message <- function(e, upload) {
  name <- upload$name %||% "The chosen file"
  msg <- conditionMessage(e)
  if (!is.null(upload$datapath)) {
    for (p in unique(c(upload$datapath, normalizePath(upload$datapath, mustWork = FALSE),
                       sframe_show_path(upload$datapath)))) {
      msg <- gsub(p, name, msg, fixed = TRUE)
    }
  }
  ext <- tolower(tools::file_ext(name))
  not_instrument <- !identical(ext, "sframe") ||
    grepl("^(Unsupported file type|Upload a \\.sframe|Uploaded \\.sframe file must)", msg) ||
    grepl("parse error|lexical error|not valid JSON|premature EOF", msg, ignore.case = TRUE)
  if (not_instrument) {
    return(paste0(name, " is not a questionnaire file. Open a .sframe file, ",
                  "as SurveyBuilder, SurveyStudio or write_sframe() saves it."))
  }
  if (grepl("Integrity check failed", msg, fixed = TRUE)) {
    return(paste0("Integrity check failed for ", name, ". The file may have ",
                  "been modified after it was written."))
  }
  paste0(name, " could not be opened: ", msg)
}

sframe_validate_upload <- function(upload, extensions, max_size = 10 * 1024^2) {
  if (is.null(upload) || is.null(upload$datapath) || !file.exists(upload$datapath)) {
    stop("No file was uploaded. Select a .sframe file and try again.", call. = FALSE)
  }

  ext <- sframe_upload_ext(upload)
  if (!ext %in% extensions) {
    stop(
      paste0(
        "Unsupported file type '.", ext, "'. Expected: .",
        paste(extensions, collapse = ", ."), "."
      ),
      call. = FALSE
    )
  }

  size <- file.info(upload$datapath)$size
  if (is.na(size) || size <= 0 || size > max_size) {
    stop("Uploaded file is empty or too large.", call. = FALSE)
  }

  con <- file(upload$datapath, open = "rb")
  on.exit(close(con), add = TRUE)
  bytes <- readBin(con, what = "raw", n = min(size, 512))
  if (length(bytes) == 0 || any(bytes == as.raw(0))) {
    stop("Upload a .sframe or JSON text file.", call. = FALSE)
  }

  text_start <- sub("^\ufeff", "", rawToChar(bytes))
  if (identical(ext, "sframe") && !startsWith(trimws(text_start), "{")) {
    stop("Uploaded .sframe file must contain JSON.", call. = FALSE)
  }

  normalizePath(upload$datapath, mustWork = TRUE)
}

format_value <- function(x) {
  if (is.null(x) || length(x) == 0) {
    return("")
  }
  paste(as.character(x), collapse = ", ")
}

upsert_component <- function(components, component) {
  if (length(components) == 0) {
    return(list(component))
  }

  ids <- vapply(components, function(x) x$id, character(1))
  idx <- match(component$id, ids)
  if (is.na(idx)) {
    c(components, list(component))
  } else {
    components[[idx]] <- component
    components
  }
}

remove_component <- function(components, id) {
  if (length(components) == 0) {
    return(components)
  }
  Filter(function(component) !identical(component$id, id), components)
}

drop_item_from_builder <- function(builder, item_id) {
  builder$items <- remove_component(builder$items, item_id)

  if (length(builder$scales) > 0) {
    builder$scales <- Filter(function(scale) {
      scale$items <- setdiff(scale$items %||% character(0), item_id)
      scale$reverse_items <- intersect(scale$reverse_items %||% character(0), scale$items)
      length(scale$items) > 0
    }, builder$scales)
  }

  if (length(builder$branching) > 0) {
    builder$branching <- Filter(function(rule) {
      !identical(rule$item_id, item_id) && !identical(rule$depends_on, item_id)
    }, builder$branching)
  }

  if (length(builder$checks) > 0) {
    builder$checks <- Filter(function(check) !identical(check$item_id, item_id), builder$checks)
  }

  builder
}

optional_choices <- function(ids, none_label = "(None)") {
  choices <- stats::setNames(ids, ids)
  c(stats::setNames("", none_label), choices)
}

# A table that may be wider than its card scrolls sideways inside a region a
# keyboard can focus, with a name for assistive technology (WCAG 2.1.1). The
# table itself was the scroll box at 390 px, with nothing in it to focus.
# "Field (2018)" or "Smith & Jones (2020)" or "Lee et al. (2019)" for a
# CSL reference, as the References screen lists it.
studio_ref_short <- function(r) {
  who <- vapply(r$author %||% list(), function(a) a$family %||% a$literal %||% "", character(1))
  who <- if (length(who) > 2) paste(who[1], "et al.") else paste(who, collapse = " & ")
  year <- tryCatch(r$issued[["date-parts"]][[1]][[1]], error = function(e) NULL) %||%
    r$issued$literal %||% "n.d."
  paste0(if (nzchar(who)) who else "No author", " (", year, ")")
}

studio_scroll <- function(table, label) {
  tags$div(class = "sf-scroll", tabindex = "0", role = "region",
           `aria-label` = label, table)
}

table_card <- function(title, headers, rows, empty_label, wide = FALSE) {
  tags$div(class = "card",
    tags$div(class = "card-title", title),
    if (length(rows) == 0) {
      tags$p(class = "hint", empty_label)
    } else {
      studio_scroll(tags$table(class = if (wide) "sf-table sf-table-wide" else "sf-table",
        tags$thead(tags$tr(do.call(tagList, lapply(headers, tags$th)))),
        tags$tbody(rows)
      ), title)
    }
  )
}

# The Check screen's list of who was flagged and why, and what the plan's
# exclusion rule does with them. `apply` is the session's switch: Analyse and
# Report leave out the excluded respondents while it is on.
studio_exclusion_card <- function(qr, instrument, apply) {
  flags <- qr$flags
  has_rule <- isTRUE((qr$summary$n_excluded %||% 0L) > 0)
  has_quality_rq <- any(vapply(instrument$analysis_plan %||% list(), function(b)
    identical(tryCatch(sframe_analysis_method(b), error = function(e) ""), "quality"),
    logical(1)))
  rows <- if (!is.null(flags) && nrow(flags) > 0) lapply(seq_len(nrow(flags)), function(k) {
    tags$tr(tags$td(flags$respondent[k]), tags$td(flags$check[k]),
            tags$td(flags$reason[k]), tags$td(if (isTRUE(flags$excluded[k])) "Yes" else "No"))
  })
  n <- qr$summary$n_respondents
  n_ex <- qr$summary$n_excluded %||% 0L
  tags$div(class = "card",
    tags$div(class = "card-title", "Who was flagged, and why"),
    if (length(rows) == 0) tags$p(class = "hint", "No respondent was flagged.")
    else studio_scroll(tags$table(class = "sf-table sf-table-wide",
      tags$thead(tags$tr(tags$th("Respondent"), tags$th("Check"), tags$th("Reason"),
                         tags$th("Excluded by the plan"))),
      tags$tbody(rows)), "Who was flagged, and why"),
    if (has_rule) tagList(
      checkboxInput("apply_exclusions", "Apply the plan's exclusions",
                    value = !isFALSE(apply)),
      tags$p(class = "hint", if (!isFALSE(apply)) sprintf(
        "Analyse and Report leave out the %s marked Excluded and use the remaining %s. Untick to see the results with everyone, for this session only.",
        sframe_count_noun(n_ex, "respondent"), sframe_count_noun(n - n_ex, "respondent"))
        else sprintf("Analyse and Report use all %s. The plan's exclusions are switched off for this session.",
                     sframe_count_noun(n, "respondent"))))
    else if (length(rows) > 0) tags$p(class = "hint", if (has_quality_rq)
      "The plan excludes no one, so Analyse and Report use every respondent. To exclude flagged respondents, choose which flags exclude on the plan's data quality question, on the Plan screen."
      else "The plan has no data quality question, so Analyse and Report use every respondent. Add a Quality report research question on the Plan screen to set the cut-offs and which flags exclude.")
  )
}

analysis_role <- function(id, label, min = 1, max = 1, levels = "any") {
  list(id = id, label = label, min = min, max = max, levels = levels)
}

analysis_registry <- local({
  role <- analysis_role
  list(
    frequency = list(
      family = "descriptive", label = "Frequency table",
      roles = list(role("variable", "Variables", max = 99, levels = c("nominal", "ordinal", "likert"))),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      assumptions = character(0),
      output = "Counts, percentages, valid percentages, and missing values.",
      refs = character(0)
    ),
    descriptives = list(
      family = "descriptive", label = "Descriptives",
      roles = list(
        role("variables", "Variables", max = 99, levels = c("continuous", "scale", "ordinal", "likert")),
        role("split_by", "Split by", min = 0, max = 1, levels = c("nominal", "ordinal"))
      ),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      assumptions = character(0),
      output = "N, valid N, missing N, mean, SD, median, IQR, range, skewness, kurtosis, SE, and CI.",
      refs = character(0)
    ),
    missing_data = list(
      family = "data_quality", label = "Missing values",
      roles = list(role("variables", "Variables", min = 0, max = 99, levels = "any")),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      assumptions = character(0),
      output = "Item missingness, respondent missingness, missing patterns, and deletion summary.",
      refs = character(0)
    ),
    quality = list(
      family = "data_quality", label = "Quality report",
      roles = list(role("variables", "Variables", min = 0, max = 99, levels = "any")),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      assumptions = character(0),
      output = "Attention checks, response quality flags, and quality summary.",
      refs = character(0)
    ),
    scale_descriptives = list(
      family = "descriptive", label = "Scale descriptives",
      roles = list(role("scales", "Scale scores", min = 0, max = 99, levels = "scale")),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      assumptions = character(0),
      output = "Scale means, variability, missingness, and confidence intervals.",
      refs = character(0)
    ),
    crosstab = list(
      family = "categorical", label = "Cross-tab",
      roles = list(
        role("row", "Row variable", levels = c("nominal", "ordinal")),
        role("column", "Column variable", levels = c("nominal", "ordinal"))
      ),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = TRUE,
      assumptions = "Expected cell counts",
      output = "Cross-tabulation with association measures when run.",
      refs = "field_2018"
    ),
    chi_square = list(
      family = "categorical", label = "Chi-square",
      roles = list(
        role("row", "Variable X", levels = c("nominal", "ordinal")),
        role("column", "Variable Y", levels = c("nominal", "ordinal"))
      ),
      show_alpha = TRUE, show_hypotheses = TRUE, show_effect_size = TRUE,
      assumptions = "Expected-count check",
      output = "Chi-square, p value, Cramer's V or phi.",
      refs = c("field_2018", "cohen_1988")
    ),
    fisher_exact = list(
      family = "categorical", label = "Fisher's exact",
      roles = list(
        role("row", "Variable X", levels = c("nominal", "ordinal")),
        role("column", "Variable Y", levels = c("nominal", "ordinal"))
      ),
      show_alpha = TRUE, show_hypotheses = TRUE, show_effect_size = TRUE,
      assumptions = "Sparse-table handling",
      output = "Fisher's exact p value and odds ratio for 2 x 2 tables.",
      refs = "field_2018"
    ),
    mcnemar = list(
      family = "related_samples", label = "McNemar",
      roles = list(
        role("before", "Before or condition 1", levels = "nominal"),
        role("after", "After or condition 2", levels = "nominal")
      ),
      show_alpha = TRUE, show_hypotheses = TRUE, show_effect_size = FALSE,
      assumptions = "Paired binary categories",
      output = "McNemar chi-square and p value.",
      refs = "field_2018"
    ),
    cochran_q = list(
      family = "related_samples", label = "Cochran's Q",
      roles = list(role("measures", "Binary repeated measures", min = 2, max = 99, levels = "nominal")),
      show_alpha = TRUE, show_hypotheses = TRUE, show_effect_size = FALSE,
      assumptions = "Related binary measures",
      output = "Cochran's Q and pairwise McNemar plan.",
      refs = "field_2018"
    ),
    mann_whitney = list(
      family = "group_comparison", label = "Mann-Whitney U",
      roles = list(
        role("group", "Grouping variable", levels = c("nominal", "ordinal")),
        role("outcome", "Outcome variable", levels = c("ordinal", "continuous", "scale", "likert"))
      ),
      show_alpha = TRUE, show_hypotheses = TRUE, show_effect_size = TRUE,
      assumptions = "Exactly two groups",
      output = "U statistic, p value, and rank-biserial effect size.",
      refs = c("mann_1947", "cohen_1988")
    ),
    t_test_ind = list(
      family = "group_comparison", label = "Independent t-test",
      roles = list(
        role("group", "Grouping variable", levels = "nominal"),
        role("outcome", "Outcome variable", levels = c("continuous", "scale"))
      ),
      show_alpha = TRUE, show_hypotheses = TRUE, show_effect_size = TRUE,
      assumptions = c("Normality", "Equal variance"),
      output = "t, df, p value, and Cohen's d.",
      refs = c("field_2018", "cohen_1988")
    ),
    t_test_pair = list(
      family = "related_samples", label = "Paired t-test",
      roles = list(
        role("before", "Measure 1", levels = c("continuous", "scale")),
        role("after", "Measure 2", levels = c("continuous", "scale"))
      ),
      show_alpha = TRUE, show_hypotheses = TRUE, show_effect_size = TRUE,
      assumptions = "Normality of differences",
      output = "Paired t, df, p value, and dz.",
      refs = "field_2018"
    ),
    wilcoxon_pair = list(
      family = "related_samples", label = "Wilcoxon signed-rank",
      roles = list(
        role("before", "Measure 1", levels = c("ordinal", "continuous", "scale", "likert")),
        role("after", "Measure 2", levels = c("ordinal", "continuous", "scale", "likert"))
      ),
      show_alpha = TRUE, show_hypotheses = TRUE, show_effect_size = TRUE,
      assumptions = "Paired ordinal or continuous measures",
      output = "V, p value, and r effect size.",
      refs = "cohen_1988"
    ),
    kruskal_wallis = list(
      family = "group_comparison", label = "Kruskal-Wallis",
      roles = list(
        role("group", "Grouping variable", levels = c("nominal", "ordinal")),
        role("outcome", "Outcome variable", levels = c("ordinal", "continuous", "scale", "likert"))
      ),
      show_alpha = TRUE, show_hypotheses = TRUE, show_effect_size = TRUE,
      assumptions = "Independent groups",
      output = "H, p value, eta-squared, and pairwise plan.",
      refs = c("kruskal_1952", "cohen_1988")
    ),
    anova_one = list(
      family = "group_comparison", label = "One-way ANOVA",
      roles = list(
        role("group", "Grouping variable", levels = "nominal"),
        role("outcome", "Outcome variable", levels = c("continuous", "scale"))
      ),
      show_alpha = TRUE, show_hypotheses = TRUE, show_effect_size = TRUE,
      assumptions = c("Normality", "Homogeneity of variance"),
      output = "F, p value, eta-squared, and post-hoc plan.",
      refs = c("field_2018", "cohen_1988")
    ),
    anova_two = list(
      family = "group_comparison", label = "Two-way ANOVA",
      roles = list(
        role("factor1", "Factor 1", levels = "nominal"),
        role("factor2", "Factor 2", levels = "nominal"),
        role("outcome", "Outcome", levels = c("continuous", "scale"))
      ),
      show_alpha = TRUE, show_hypotheses = TRUE, show_effect_size = TRUE,
      assumptions = c("Interaction interpretation", "Homogeneity of variance"),
      output = "Main effects, interaction, and partial eta-squared.",
      refs = c("field_2018", "cohen_1988")
    ),
    ancova = list(
      family = "group_comparison", label = "ANCOVA",
      roles = list(
        role("group", "Group", levels = "nominal"),
        role("covariates", "Covariates", min = 1, max = 99, levels = c("continuous", "scale")),
        role("outcome", "Outcome", levels = c("continuous", "scale"))
      ),
      show_alpha = TRUE, show_hypotheses = TRUE, show_effect_size = TRUE,
      assumptions = "Homogeneity of regression slopes",
      output = "Adjusted group effects and slope warning.",
      refs = "field_2018"
    ),
    repeated_anova = list(
      family = "related_samples", label = "Repeated-measures ANOVA",
      roles = list(role("measures", "Repeated measures", min = 2, max = 99, levels = c("continuous", "scale"))),
      show_alpha = TRUE, show_hypotheses = TRUE, show_effect_size = TRUE,
      assumptions = "Within-subject design",
      output = "Within-subject ANOVA summary.",
      refs = "field_2018"
    ),
    friedman = list(
      family = "related_samples", label = "Friedman",
      roles = list(role("measures", "Repeated ordinal measures", min = 2, max = 99, levels = c("ordinal", "continuous", "scale", "likert"))),
      show_alpha = TRUE, show_hypotheses = TRUE, show_effect_size = FALSE,
      assumptions = "Related measures",
      output = "Friedman chi-square and p value.",
      refs = "field_2018"
    ),
    correlation_pearson = list(
      family = "association", label = "Pearson correlation",
      roles = list(
        role("x", "Variable X", levels = c("continuous", "scale")),
        role("y", "Variable Y", levels = c("continuous", "scale"))
      ),
      show_alpha = TRUE, show_hypotheses = TRUE, show_effect_size = TRUE,
      assumptions = c("Linearity", "Bivariate normality"),
      output = "r, p value, and confidence interval where feasible.",
      refs = c("field_2018", "cohen_1988")
    ),
    correlation_spearman = list(
      family = "association", label = "Spearman correlation",
      roles = list(
        role("x", "Variable X", levels = c("ordinal", "continuous", "scale", "likert")),
        role("y", "Variable Y", levels = c("ordinal", "continuous", "scale", "likert"))
      ),
      show_alpha = TRUE, show_hypotheses = TRUE, show_effect_size = TRUE,
      assumptions = "Monotonic association",
      output = "rho and p value.",
      refs = c("spearman_1904", "cohen_1988")
    ),
    correlation_kendall = list(
      family = "association", label = "Kendall tau",
      roles = list(
        role("x", "Variable X", levels = c("ordinal", "likert")),
        role("y", "Variable Y", levels = c("ordinal", "likert"))
      ),
      show_alpha = TRUE, show_hypotheses = TRUE, show_effect_size = TRUE,
      assumptions = "Ordinal association",
      output = "tau and p value.",
      refs = "kendall_1938"
    ),
    partial_correlation = list(
      family = "association", label = "Partial correlation",
      roles = list(
        role("x", "Variable X", levels = c("continuous", "scale")),
        role("y", "Variable Y", levels = c("continuous", "scale")),
        role("controls", "Control variables", min = 1, max = 99, levels = c("continuous", "scale"))
      ),
      show_alpha = TRUE, show_hypotheses = TRUE, show_effect_size = TRUE,
      assumptions = "Linear control model",
      output = "Partial r and p value.",
      refs = "field_2018"
    ),
    regression_linear = list(
      family = "regression", label = "Linear regression",
      roles = list(
        role("dependent", "Dependent variable", levels = c("continuous", "scale")),
        role("predictors", "Predictors", min = 1, max = 99, levels = c("nominal", "ordinal", "continuous", "scale", "likert"))
      ),
      show_alpha = TRUE, show_hypotheses = TRUE, show_effect_size = TRUE,
      assumptions = c("Residual normality", "VIF", "Cook distance"),
      output = "Model fit, coefficients, and assumptions.",
      refs = "field_2018"
    ),
    regression_logistic_binary = list(
      family = "regression", label = "Binary logistic",
      roles = list(
        role("dependent", "Binary outcome", levels = "nominal"),
        role("predictors", "Predictors", min = 1, max = 99, levels = c("nominal", "ordinal", "continuous", "scale"))
      ),
      show_alpha = TRUE, show_hypotheses = TRUE, show_effect_size = TRUE,
      assumptions = c("Sparse cells", "Separation warning"),
      output = "Odds ratios, pseudo R-squared, and classification table.",
      refs = "hosmer_2013"
    ),
    regression_logistic_ordinal = list(
      family = "regression", label = "Ordinal logistic",
      roles = list(
        role("dependent", "Ordinal outcome", levels = c("ordinal", "likert")),
        role("predictors", "Predictors", min = 1, max = 99, levels = c("nominal", "ordinal", "continuous", "scale"))
      ),
      show_alpha = TRUE, show_hypotheses = TRUE, show_effect_size = TRUE,
      assumptions = "Ordered outcome",
      output = "MASS::polr model plan, odds ratios, and fit table.",
      refs = "hosmer_2013"
    ),
    regression_logistic_multinomial = list(
      family = "regression", label = "Multinomial logistic",
      roles = list(
        role("dependent", "Nominal outcome", levels = "nominal"),
        role("predictors", "Predictors", min = 1, max = 99, levels = c("nominal", "ordinal", "continuous", "scale"))
      ),
      show_alpha = TRUE, show_hypotheses = TRUE, show_effect_size = TRUE,
      assumptions = "Reference category",
      output = "nnet::multinom plan, odds ratios, and classification table.",
      refs = "hosmer_2013"
    ),
    firth_logistic = list(
      family = "regression", label = "Firth penalised logistic",
      roles = list(
        role("dependent", "Binary outcome", levels = "nominal"),
        role("predictors", "Predictors", min = 1, max = 99, levels = c("nominal", "ordinal", "continuous", "scale"))
      ),
      show_alpha = TRUE, show_hypotheses = TRUE, show_effect_size = TRUE,
      assumptions = c("Small sample", "Separation warning"),
      output = "Penalised odds ratios with profile-likelihood confidence intervals. Requires the logistf package.",
      refs = c("firth_1993", "heinze_2002")
    ),
    mediation = list(
      family = "regression", label = "Mediation",
      roles = list(
        role("predictor", "Predictor", levels = c("continuous", "scale", "nominal")),
        role("mediator", "Mediator", levels = c("continuous", "scale")),
        role("outcome", "Outcome", levels = c("continuous", "scale"))
      ),
      show_alpha = TRUE, show_hypotheses = TRUE, show_effect_size = TRUE,
      assumptions = c("Regression assumptions", "Bootstrap CI"),
      output = "Direct, indirect, total effects, and bootstrap CI.",
      refs = "mackinnon_2008"
    ),
    moderation = list(
      family = "regression", label = "Moderation",
      roles = list(
        role("predictor", "Predictor", levels = c("continuous", "scale")),
        role("moderator", "Moderator", levels = c("continuous", "scale")),
        role("outcome", "Outcome", levels = c("continuous", "scale"))
      ),
      show_alpha = TRUE, show_hypotheses = TRUE, show_effect_size = TRUE,
      assumptions = "Interaction model",
      output = "Interaction coefficient and conditional effects.",
      refs = "aiken_1991"
    ),
    reliability_alpha = list(
      family = "measurement", label = "Reliability alpha",
      roles = list(role("items", "Scale items", min = 2, max = 99, levels = c("ordinal", "likert", "continuous"))),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      assumptions = character(0),
      output = "Alpha, item-total correlations, and alpha if deleted.",
      refs = "cronbach_1951"
    ),
    reliability_omega = list(
      family = "measurement", label = "Reliability omega",
      roles = list(role("items", "Scale items", min = 2, max = 99, levels = c("ordinal", "likert", "continuous"))),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      assumptions = character(0),
      output = "Omega estimate when the optional psych package is available.",
      refs = "cronbach_1951"
    ),
    item_diagnostics = list(
      family = "measurement", label = "Item diagnostics",
      roles = list(role("items", "Items", min = 1, max = 99, levels = c("ordinal", "likert", "continuous"))),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      assumptions = character(0),
      output = "Item distributions, item-total correlations, and floor or ceiling checks.",
      refs = "field_2018"
    ),
    efa_readiness = list(
      family = "measurement", label = "EFA readiness",
      roles = list(role("items", "Items", min = 3, max = 99, levels = c("ordinal", "likert", "continuous"))),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      assumptions = c("KMO", "Bartlett test"),
      output = "KMO, Bartlett, and parallel-analysis planning.",
      refs = "field_2018"
    ),
    efa_solution = list(
      family = "measurement", label = "EFA solution",
      roles = list(role("items", "Items", min = 3, max = 99, levels = c("ordinal", "likert", "continuous"))),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      assumptions = c("Factor retention", "Cross-loadings"),
      output = "Loadings, communalities, uniqueness, and cross-loading flags.",
      refs = "field_2018"
    ),
    cfa_lavaan_syntax = list(
      family = "model", label = "CFA lavaan syntax",
      roles = list(role("model", "Saved model", min = 0, max = 1, levels = "model")),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      assumptions = "Construct indicators",
      output = "lavaan measurement model syntax.",
      refs = "field_2018"
    ),
    sem_lavaan_syntax = list(
      family = "model", label = "CB-SEM lavaan syntax",
      roles = list(role("model", "Saved model", levels = "model")),
      show_alpha = TRUE, show_hypotheses = TRUE, show_effect_size = TRUE,
      assumptions = "Measurement and structural paths",
      output = "lavaan measurement, structural, indirect, and total-effect syntax.",
      refs = "field_2018"
    ),
    seminr_syntax = list(
      family = "model", label = "PLS-SEM seminr syntax",
      roles = list(role("model", "Saved model", levels = "model")),
      show_alpha = TRUE, show_hypotheses = TRUE, show_effect_size = TRUE,
      assumptions = "Construct modes and bootstrapping",
      output = "seminr measurement, structural, bootstrap, reliability, AVE, and HTMT syntax.",
      refs = "field_2018"
    ),
    topsis = list(
      family = "decision", label = "TOPSIS",
      roles = list(
        role("performance_items", "Performance matrix items (one per criterion)", min = 1, max = 99, levels = "matrix"),
        role("weights_item", "Weights item", levels = c("pairwise_saaty", "criteria_weight"))
      ),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      assumptions = c("Weights sum to 1 (renormalised if not)", "Criteria labelled benefit or cost"),
      output = "Ranking table (alternative, score, rank) by closeness to the ideal solution.",
      refs = "hwang_1981"
    ),
    vikor = list(
      family = "decision", label = "VIKOR",
      roles = list(
        role("performance_items", "Performance matrix items (one per criterion)", min = 1, max = 99, levels = "matrix"),
        role("weights_item", "Weights item", levels = c("pairwise_saaty", "criteria_weight"))
      ),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      assumptions = c("Weights sum to 1 (renormalised if not)", "Criteria labelled benefit or cost"),
      output = "Compromise ranking (S, R, Q) with acceptable-advantage and acceptable-stability checks.",
      refs = character(0)
    ),
    moora = list(
      family = "decision", label = "MOORA",
      roles = list(
        role("performance_items", "Performance matrix items (one per criterion)", min = 1, max = 99, levels = "matrix"),
        role("weights_item", "Weights item", levels = c("pairwise_saaty", "criteria_weight"))
      ),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      assumptions = c("Weights sum to 1 (renormalised if not)", "Criteria labelled benefit or cost"),
      output = "Ranking table (alternative, score, rank) by the ratio system.",
      refs = character(0)
    ),
    smart = list(
      family = "decision", label = "SMART",
      roles = list(
        role("performance_items", "Performance matrix items (one per criterion)", min = 1, max = 99, levels = "matrix"),
        role("weights_item", "Weights item", levels = c("pairwise_saaty", "criteria_weight"))
      ),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      assumptions = c("Weights sum to 1 (renormalised if not)", "Criteria labelled benefit or cost"),
      output = "Ranking table (alternative, score, rank) by normalised weighted value.",
      refs = character(0)
    ),
    waspas = list(
      family = "decision", label = "WASPAS",
      roles = list(
        role("performance_items", "Performance matrix items (one per criterion)", min = 1, max = 99, levels = "matrix"),
        role("weights_item", "Weights item", levels = c("pairwise_saaty", "criteria_weight"))
      ),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      assumptions = c("Weights sum to 1 (renormalised if not)", "Criteria labelled benefit or cost"),
      output = "Ranking table (alternative, score, rank) by the WSM/WPM blend.",
      refs = character(0)
    ),
    promethee = list(
      family = "decision", label = "PROMETHEE II",
      roles = list(
        role("performance_items", "Performance matrix items (one per criterion)", min = 1, max = 99, levels = "matrix"),
        role("weights_item", "Weights item", levels = c("pairwise_saaty", "criteria_weight"))
      ),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      assumptions = c("Weights sum to 1 (renormalised if not)", "Criteria labelled benefit or cost"),
      output = "Ranking table (alternative, score, rank) by net preference flow.",
      refs = character(0)
    ),
    electre = list(
      family = "decision", label = "ELECTRE I",
      roles = list(
        role("performance_items", "Performance matrix items (one per criterion)", min = 1, max = 99, levels = "matrix"),
        role("weights_item", "Weights item", levels = c("pairwise_saaty", "criteria_weight"))
      ),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      assumptions = c("Weights sum to 1 (renormalised if not)", "Criteria labelled benefit or cost"),
      output = "Outranking relation and best-effort ranking (ELECTRE I does not always produce a total order).",
      refs = character(0)
    ),
    ahp = list(
      family = "decision", label = "AHP",
      roles = list(role("pairwise", "Pairwise comparison item", levels = "pairwise_saaty")),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      assumptions = c("Reciprocal pairwise matrix", "Consistency ratio below 0.10 recommended"),
      output = "Criterion weights and consistency ratio.",
      refs = c("saaty_1980", "saaty_1987")
    ),
    anp = list(
      family = "decision", label = "ANP",
      roles = list(role("pairwise", "Pairwise comparison item", levels = "pairwise_saaty")),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      assumptions = c("Reciprocal pairwise matrix", "Supermatrix must converge"),
      output = "Limiting priority weights from the supermatrix.",
      refs = character(0)
    ),
    dematel = list(
      family = "decision", label = "DEMATEL",
      roles = list(role("pairwise", "Influence comparison item", levels = "pairwise_influence")),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      assumptions = "Directed 0-4 influence matrix",
      output = "Cause-effect table (prominence, relation, cause or effect group) and influence map.",
      refs = character(0)
    ),
    term_freq = list(
      family = "text", label = "Term frequency",
      roles = list(
        role("item", "Text item", levels = "text"),
        role("group", "Group by", min = 0, max = 1, levels = c("nominal", "ordinal"))
      ),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      show_wordcloud = TRUE, show_top_n = TRUE, default_top_n = 30L,
      assumptions = "At least 10 usable responses",
      output = "Top terms by frequency, optionally split by a group variable, and a bar chart or word cloud.",
      refs = character(0)
    ),
    co_occurrence = list(
      family = "text", label = "Co-occurrence",
      roles = list(role("item", "Text item", levels = "text")),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      show_top_n = TRUE, default_top_n = 20L,
      assumptions = c("At least 10 usable responses", "At least 1 co-occurring term pair"),
      output = "Pairwise within-response co-occurrence counts on the top terms, and a heatmap.",
      refs = character(0)
    ),
    ngram_freq = list(
      family = "text", label = "N-gram frequency",
      roles = list(role("item", "Text item", levels = "text")),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      show_ngram_n = TRUE, show_top_n = TRUE, default_top_n = 30L,
      assumptions = "At least 10 usable responses",
      output = "Top bigrams or trigrams by frequency, and a bar chart.",
      refs = character(0)
    ),
    term_context = list(
      family = "text", label = "Keyword in context",
      roles = list(role("item", "Text item", levels = "text")),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      show_term = TRUE,
      assumptions = c("At least 10 usable responses"),
      output = "A keyword-in-context concordance table (before/match/after) for a chosen term.",
      refs = character(0)
    ),
    co_occurrence_network = list(
      family = "text", label = "Co-occurrence network",
      roles = list(role("item", "Text item", levels = "text")),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      show_top_n = TRUE, default_top_n = 20L, show_seed = TRUE,
      assumptions = c("At least 10 usable responses",
                      "At least 5 distinct terms with 1 co-occurrence edge",
                      "Requires the optional igraph package"),
      output = "A Louvain-clustered, force-directed term co-occurrence network (node table plus edge list).",
      refs = c("blondel_2008", "fruchterman_1991")
    ),
    tidy_sentiment = list(
      family = "text", label = "Sentiment",
      roles = list(
        role("item", "Text item", levels = "text"),
        role("group", "Group by", min = 0, max = 1, levels = c("nominal", "ordinal"))
      ),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      show_wordcloud = TRUE,
      assumptions = c("At least 10 usable responses", "Requires the optional tidytext package"),
      output = paste("Positive/negative sentiment counts and proportion positive (bing lexicon),",
                     "optionally split by a group variable, and a diverging bar chart or a",
                     "positive/negative comparison cloud (options$wordcloud = TRUE)."),
      refs = character(0)
    ),
    quanteda_dfm = list(
      family = "text", label = "Document-feature matrix",
      roles = list(role("item", "Text item", levels = "text")),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      show_top_n = TRUE, default_top_n = 30L,
      assumptions = c("At least 10 usable responses", "Requires the optional quanteda package"),
      output = "Document-feature matrix summary: feature count, sparsity, and top features.",
      refs = character(0)
    ),
    topic_model_lda = list(
      family = "text", label = "Topic model (LDA)",
      roles = list(role("item", "Text item", levels = "text")),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      show_k = TRUE, default_k = 4L, show_seed = TRUE,
      assumptions = c("At least 10 usable responses", "Enough documents to support k topics",
                      "Requires the optional tidytext and topicmodels packages"),
      output = "Top terms per topic (LDA, Gibbs-free VEM) as a ranked table, and a faceted bar chart.",
      refs = character(0)
    ),
    stm_topics = list(
      family = "text", label = "Topic model (STM)",
      roles = list(role("item", "Text item", levels = "text")),
      show_alpha = FALSE, show_hypotheses = FALSE, show_effect_size = FALSE,
      show_k = TRUE, default_k = 3L, show_seed = TRUE,
      assumptions = c("At least 10 usable responses", "Enough documents to support k topics",
                      "Requires the optional stm and tidytext packages"),
      output = "Top terms per topic (structural topic model) as a ranked table, and a faceted bar chart.",
      refs = character(0)
    )
  )
})

analysis_method_choices <- function() {
  stats::setNames(names(analysis_registry), vapply(analysis_registry, function(x) x$label, character(1)))
}

studio_level_meta <- function(item = NULL, scale = NULL, ordered = FALSE) {
  if (!is.null(scale)) {
    return(list(level = "scale", code = "SCL", type = "scale score"))
  }
  type <- item$type %||% "text"
  if (identical(type, "likert")) {
    return(list(level = "likert", code = "LIK", type = type))
  }
  # A single-choice item on a set declared ordered is ordinal (0.4.3).
  if (identical(type, "single_choice") && isTRUE(ordered)) {
    return(list(level = "ordinal", code = "ORD", type = type))
  }
  if (type %in% c("single_choice", "multiple_choice")) {
    return(list(level = "nominal", code = "NOM", type = type))
  }
  if (identical(type, "ranking")) {
    return(list(level = "ordinal", code = "ORD", type = type))
  }
  if (type %in% c("numeric", "slider", "rating")) {
    return(list(level = "continuous", code = "CON", type = type))
  }
  if (type %in% c("text", "textarea")) {
    return(list(level = "text", code = "TXT", type = type))
  }
  # Decision-family items. The 2 comparison scales get separate levels because
  # they are not interchangeable: AHP and ANP read reciprocal Saaty importance,
  # DEMATEL reads a directed 0-4 influence matrix, and a weights source must
  # express importance rather than influence. The builder's varLevel() and
  # validate_sframe() enforce the same split.
  if (identical(type, "pairwise_comparison")) {
    influence <- identical(item$comparison_scale %||% "saaty", "influence")
    return(list(
      level = if (influence) "pairwise_influence" else "pairwise_saaty",
      code  = "PWC",
      type  = if (influence) "influence matrix" else "pairwise comparison"
    ))
  }
  if (identical(type, "criteria_weight")) {
    return(list(level = "criteria_weight", code = "WGT", type = "criteria weights"))
  }
  # A matrix item is how the rated performance matrix gets collected: one
  # matrix item per criterion, rows are the alternatives. That is what the 7
  # ranking methods read through their performance_items role, which declares
  # levels = "matrix". Without this branch a matrix item fell through to
  # "identifier", so nothing ever carried the level the role wanted and the
  # dropdown was empty for all 7 methods, leaving the whole rated-matrix path
  # unwirable here. Same failure shape as the decision item types before A6.
  if (identical(type, "matrix")) {
    return(list(level = "matrix", code = "MTX", type = type))
  }
  list(level = "identifier", code = "ID", type = type)
}

studio_variable_catalog <- function(instrument) {
  if (is.null(instrument)) {
    return(list())
  }
  # Display-only items are not response variables and must not appear as
  # analysis variables or role choices.
  question_items <- Filter(
    function(item) !(item$type %in% c("section_break", "text_block")),
    instrument$items %||% list()
  )
  item_rows <- lapply(question_items, function(item) {
    meta <- studio_level_meta(item = item,
                              ordered = sframe_choice_set_ordered(instrument, item$choice_set))
    scale_membership <- item$scale_id %||% ""
    if (!nzchar(scale_membership) && length(instrument$scales %||% list()) > 0) {
      hits <- vapply(instrument$scales, function(scale) item$id %in% (scale$items %||% character(0)), logical(1))
      scale_membership <- paste(vapply(instrument$scales[hits], function(scale) scale$id, character(1)), collapse = ", ")
    }
    list(
      id = item$id,
      label = item$label %||% item$id,
      kind = "item",
      level = meta$level,
      code = meta$code,
      type = meta$type,
      choice_set = item$choice_set %||% "",
      scale = scale_membership,
      required = isTRUE(item$required)
    )
  })
  scale_rows <- lapply(instrument$scales %||% list(), function(scale) {
    meta <- studio_level_meta(scale = scale)
    list(
      id = scale$id,
      label = scale$label %||% scale$id,
      kind = "scale",
      level = meta$level,
      code = meta$code,
      type = meta$type,
      choice_set = "",
      scale = scale$id,
      required = FALSE
    )
  })
  c(item_rows, scale_rows)
}

studio_role_choices <- function(role, catalog, models) {
  if ("model" %in% (role$levels %||% character(0))) {
    ids <- vapply(models %||% list(), function(model) model$id %||% "", character(1))
    labels <- vapply(models %||% list(), function(model) {
      paste0(model$id %||% "", " (", model$type %||% "model", ")")
    }, character(1))
    return(stats::setNames(ids[nzchar(ids)], labels[nzchar(ids)]))
  }
  keep <- vapply(catalog, function(v) {
    "any" %in% role$levels || v$level %in% role$levels || v$kind %in% role$levels
  }, logical(1))
  vars <- catalog[keep]
  ids <- vapply(vars, function(v) v$id, character(1))
  labels <- vapply(vars, function(v) paste0(v$id, " - ", substr(v$label, 1, 48)), character(1))
  stats::setNames(ids, labels)
}

studio_flatten_roles <- function(roles) {
  vals <- unlist(roles, use.names = FALSE)
  unique(vals[nzchar(vals)])
}

studio_validate_plan_roles <- function(method, roles) {
  reg <- analysis_registry[[method]] %||% list(roles = list())
  messages <- character(0)
  for (role in reg$roles %||% list()) {
    vals <- roles[[role$id]] %||% character(0)
    vals <- vals[nzchar(vals)]
    n <- length(vals)
    if (n < role$min) {
      messages <- c(messages, paste0("Select ", role$min, " ", tolower(role$label), "."))
    }
    if (!is.null(role$max) && n > role$max) {
      messages <- c(messages, paste0(role$label, " allows at most ", sframe_count_noun(role$max, "selection"), "."))
    }
  }
  guidance <- switch(
    method,
    frequency = "Select one variable for the frequency table.",
    mann_whitney = "Mann-Whitney U requires one grouping variable and one ordinal or continuous outcome.",
    chi_square = "Chi-square requires categorical variables.",
    fisher_exact = "Fisher's exact test is intended for sparse categorical tables.",
    correlation_pearson = "Pearson correlation requires continuous or scale-score variables.",
    correlation_spearman = "Spearman is safer for ordinal or Likert variables.",
    correlation_kendall = "Kendall tau is safer for ordinal or Likert variables.",
    regression_linear = "Regression requires one dependent variable and at least one predictor.",
    reliability_alpha = "Reliability requires at least two items in a scale.",
    efa_readiness = "EFA readiness usually requires at least three indicators.",
    efa_solution = "EFA solution usually requires at least three indicators.",
    cfa_lavaan_syntax = "CFA requires a saved model or construct plan; constructs with fewer than three indicators should be justified.",
    sem_lavaan_syntax = "CB-SEM requires a saved model with measurement and structural paths.",
    seminr_syntax = "PLS-SEM requires at least one construct and one structural path.",
    topsis = ,
    vikor = ,
    moora = ,
    smart = ,
    waspas = ,
    promethee = ,
    electre = "Needs a performance matrix (either supplied directly or one matrix item per criterion) and a weights item or supplied weights.",
    ahp = ,
    anp = "Needs a pairwise comparison item (Saaty 1-9 scale) or a supplied reciprocal matrix.",
    dematel = "Needs a pairwise comparison item using the influence (0-4) scale, or a supplied directed matrix.",
    "Review compatibility before saving."
  )
  list(valid = length(messages) == 0, messages = messages, guidance = guidance)
}

studio_next_plan_id <- function(plan) {
  paste0("RQ", length(plan %||% list()) + 1L)
}

# Deterministic Shiny input id for a plan block's Export-screen
# interpretation field. The queue index keeps ids unique even when two
# sanitised block ids collide.
studio_interp_input_id <- function(i, block_id, key = "") {
  # The questionnaire's lasting key in the id, so another questionnaire's
  # boxes never pass their text on to this one's.
  paste0("rpt_interp_", i, "_", studio_safe_id(block_id, prefix = "rq"),
         if (nzchar(key)) paste0("_", key))
}

# Embed a ggplot as a base64 PNG tag so result cards can carry their charts
# inside renderUI without registering one dynamic plot output per research
# question. Same sizing as the report's HTML fallback.
# Drawn at `width` inches, the width of the pane it sits in, so a chart is
# laid out again for a narrow window rather than shrunk, at 150 dpi.
studio_ggplot_img <- function(gg, alt = "result chart", width = 7.2) {
  if (is.null(gg) || !requireNamespace("ggplot2", quietly = TRUE)) {
    return(NULL)
  }
  tmp <- tempfile(fileext = ".png")
  ok <- tryCatch({
    ggplot2::ggsave(tmp, gg, width = width, height = width * 4.2 / 7.2, dpi = 150, bg = "white")
    TRUE
  }, error = function(e) FALSE)
  if (!isTRUE(ok) || !file.exists(tmp)) {
    return(NULL)
  }
  raw <- readBin(tmp, "raw", file.info(tmp)$size)
  unlink(tmp)
  # Drawn at 150 dpi for sharpness, shown at its size in inches (96 px
  # each), so a 7.2-inch chart is 690 px wide and never fills a wide screen.
  tags$img(alt = alt, class = "sf-chart",
           style = sprintf("width:%dpx;max-width:100%%;height:auto", round(width * 96)),
           src = paste0("data:image/png;base64,", openssl::base64_encode(raw)))
}

# Render a result's $table data frame as the same APA-styled table used
# elsewhere in the studio, so the results canvas shows the actual numbers
# instead of just the prose APA string.
studio_result_table_tag <- function(tbl, label = "Result table") {
  if (!is.data.frame(tbl) || nrow(tbl) == 0) {
    return(NULL)
  }
  # A Code column of words (first_time) is an internal id; the report drops
  # it, and so does Studio.
  tbl <- sframe_report_result_table(tbl)
  # A table whose rows are named, as a cross-tab's are by its row levels,
  # shows the names as its first column. They were dropped, so a cross-tab's
  # counts stood without the channels they belong to.
  rn <- rownames(tbl)
  if (!is.null(rn) && !identical(rn, as.character(seq_len(nrow(tbl))))) {
    tbl <- cbind(stats::setNames(data.frame(rn, stringsAsFactors = FALSE), " "),
                 tbl, stringsAsFactors = FALSE)
  }
  # The cells and headings as both report engines print them (APA 7): p as
  # .032 or <.001, a bounded value such as r without its leading zero, other
  # numbers to 2 decimals, and the headings' symbols in italics.
  tbl <- sframe_apa_cells(tbl)
  cols <- attr(tbl, "sframe_table_spec")$columns
  num <- cols$align == "right"
  header <- tags$tr(do.call(tagList, lapply(seq_along(tbl), function(j)
    tags$th(class = if (num[j]) "num", HTML(cols$heading_html[j])))))
  body_rows <- lapply(seq_len(nrow(tbl)), function(r) {
    cells <- tbl[r, , drop = TRUE]
    tags$tr(do.call(tagList, lapply(seq_along(cells), function(j) {
      tags$td(class = if (num[j]) "num", as.character(cells[[j]]))
    })))
  })
  # A result table keeps its natural width, as an APA table does, and does
  # not stretch across a wide screen.
  studio_scroll(tags$table(class = "sf-table sf-result-table", tags$thead(header),
                           tags$tbody(do.call(tagList, body_rows))), label)
}

# A result's table, then the table the report sets beside it, such as a
# cross-tab's counts with the declared row percentages, under its caption,
# as both report engines show it.
studio_result_tables <- function(result, label) {
  sup <- tryCatch(sframe_result_supplement(result), error = function(e) NULL)
  # Each table and its note sit in 1 block as wide as the table, so the note
  # wraps at the table's edge, as an APA table note does, and not at the
  # card's.
  tagList(
    studio_table_block(studio_result_table_tag(result$table, label),
                       note = sframe_result_table_note(result)),
    if (!is.null(sup) && is.data.frame(sup$table) && nrow(sup$table) > 0)
      studio_table_block(studio_result_table_tag(sup$table, paste(label, sup$caption %||% "")),
                         caption = sup$caption, note = sup$note)
  )
}

# A table with its caption above and its note below, the note opening with
# an italic "Note." as both report engines print it.
studio_table_block <- function(table, caption = NULL, note = NULL) {
  has <- function(x) length(x) && !is.na(x[1]) && nzchar(x[1])
  tags$div(class = "sf-table-block",
    if (has(caption)) tags$p(class = "hint sf-table-caption", caption),
    table,
    if (has(note)) tags$p(class = "hint sf-table-note", tags$em("Note."), " ", note))
}

# The chart(s) attached to one analysis-plan result: the main chart, plus a
# regression's four diagnostic panels stacked beneath it, matching the
# report's table-plus-plot pairing.
# A result card's heading. "RQ 4" when the block id only repeats the
# number ("RQ4", "rq 4"), which printed as "RQ 4: RQ4". Any other id is shown.
studio_rq_heading <- function(i, block_id) {
  id <- trimws(if (is.null(block_id)) "" else as.character(block_id))
  if (!nzchar(id) ||
      identical(gsub("[^0-9A-Z]", "", toupper(id)), paste0("RQ", i))) {
    return(sprintf("RQ %d", i))
  }
  sprintf("RQ %d: %s", i, id)
}

studio_result_plot_tags <- function(result, width = 7.2) {
  plot_tags <- list(studio_ggplot_img(result$plot, width = width),
                    # What the chart was drawn from, as the report's figure note says it.
                    if (length(result$figure_note) && nzchar(result$figure_note))
                      tags$p(class = "hint sf-figure-note", result$figure_note))
  if (is.list(result$diagnostic_plots)) {
    plot_tags <- c(plot_tags,
      lapply(result$diagnostic_plots, studio_ggplot_img, alt = "regression diagnostic", width = width))
  }
  Filter(Negate(is.null), plot_tags)
}

# The canvas's "Copy result" button: a JASP/jamovi output canvas lets you
# copy one output block without generating a whole report, so the same
# affordance belongs here. The click handler (window.studioCopyResultBlock,
# defined once in the page's <script> block) builds the clipboard content
# client-side from the block's live DOM, including the current
# interpretation text, the table, and the chart image, not just an APA
# string, so it survives a paste into Word or LibreOffice as a rich block.
studio_copy_result_btn <- function() {
  tags$button(
    type = "button", class = "btn sf-tertiary studio-copy-btn",
    onclick = "studioCopyResultBlock(this)",
    "Copy result"
  )
}

studio_safe_id <- function(x, prefix = "M") {
  x <- gsub("[^A-Za-z0-9_]", "_", trimws(x %||% ""))
  if (!nzchar(x)) {
    x <- prefix
  }
  if (!grepl("^[A-Za-z]", x)) {
    x <- paste0(prefix, "_", x)
  }
  x
}

studio_parse_paths <- function(text) {
  lines <- parse_lines(text %||% "")
  Filter(Negate(is.null), lapply(lines, function(line) {
    parts <- trimws(strsplit(line, "->", fixed = TRUE)[[1]])
    if (length(parts) != 2 || any(!nzchar(parts))) {
      return(NULL)
    }
    sframe_path(parts[1], parts[2])
  }))
}

studio_parse_covariances <- function(text) {
  lines <- parse_lines(text %||% "")
  Filter(Negate(is.null), lapply(lines, function(line) {
    parts <- trimws(strsplit(line, "~~", fixed = TRUE)[[1]])
    if (length(parts) != 2 || any(!nzchar(parts))) {
      return(NULL)
    }
    sframe_covariance(parts[1], parts[2])
  }))
}

studio_parse_indirect <- function(text) {
  lines <- parse_lines(text %||% "")
  Filter(Negate(is.null), lapply(lines, function(line) {
    parts <- trimws(strsplit(line, "->", fixed = TRUE)[[1]])
    if (length(parts) < 3 || any(!nzchar(parts))) {
      return(NULL)
    }
    sframe_indirect_effect(parts[1], parts[2:(length(parts) - 1)], parts[length(parts)])
  }))
}

INITIAL_INSTRUMENT <- shiny::getShinyOption("surveyframe_instrument", NULL)
INITIAL_RESPONSES <- shiny::getShinyOption("surveyframe_responses", NULL)
INITIAL_SCREEN <- shiny::getShinyOption("surveyframe_initial_screen", "auto")

if (is.null(INITIAL_SCREEN) || !nzchar(INITIAL_SCREEN)) {
  INITIAL_SCREEN <- "auto"
}

initial_builder <- if (inherits(INITIAL_INSTRUMENT, "sframe")) {
  builder_state_from_instrument(INITIAL_INSTRUMENT)
} else {
  builder_empty_state()
}

initial_tab <- INITIAL_SCREEN
if (identical(initial_tab, "data")) {
  initial_tab <- "responses"
}
if (identical(initial_tab, "auto")) {
  initial_tab <- if (!is.null(INITIAL_RESPONSES)) {
    "dashboard"
  } else if (inherits(INITIAL_INSTRUMENT, "sframe")) {
    "preview"
  } else {
    "design"
  }
}
# launch_studio() has already checked the screen.
if (!initial_tab %in% sframe_studio_screens()) {
  initial_tab <- if (inherits(INITIAL_INSTRUMENT, "sframe")) {
    "preview"
  } else {
    "design"
  }
}

tab_link_class <- function(tab) {
  if (identical(initial_tab, tab)) "active" else NULL
}

screen_class <- function(tab) {
  paste("screen", if (identical(initial_tab, tab)) "active")
}

studio_nav_entry <- function(tab, label) {
  tags$li(class = "studio-nav-item",
    tags$a(href = paste0("#", tab), `data-tab` = tab, class = tab_link_class(tab),
           `aria-current` = if (identical(initial_tab, tab)) "page", label))
}

# The open instrument's schema status, from validate_sframe() run on it now. The
# stored meta$validated is a cache only, which Studio never trusts: a valid demo
# read "Draft" from it and a changed file could read valid. Returns valid, a
# label, the problem count and a line naming the first problem, "" when valid.
studio_schema_status <- function(instr) {
  check <- tryCatch(validate_sframe(instr, strict = FALSE),
                    error = function(e) list(valid = FALSE, problems = conditionMessage(e)))
  problems <- as.character(check$problems %||% character(0))
  valid <- isTRUE(check$valid) && length(problems) == 0
  list(valid = valid,
       # Warnings that never fail the check, such as an AHP plan past 10
       # criteria, said before the survey is deployed.
       warnings = tryCatch(sframe_ahp_limit_notes(instr), error = function(e) character(0)),
       label = if (valid) "Schema valid" else "Fix in Design",
       n = length(problems),
       detail = if (valid) "" else paste0(
         sframe_count_noun(max(length(problems), 1L), "problem"),
         ". The first: ", if (length(problems)) problems[1] else "the questionnaire could not be checked."))
}

studio_nav_heading <- function(label) {
  # A group heading folds its entries (item 12a), so it is a button.
  # No whitespace around the button, so the heading's text is its label.
  tags$li(class = "studio-nav-heading", `data-group` = tolower(label),
    tags$button(type = "button", class = "studio-nav-fold", `aria-expanded` = "true", label), .noWS = c("after-begin", "before-end"))
}

# The Report screen's local tabs: a tab button and its pane. The
# panes are hidden, never redrawn, so their inputs keep their values.
# A screen's 1 primary action (item 12e): a link to its next step, drawn
# with the shared .sf-primary level in inst/builder/design_tokens.css.
studio_next_primary <- function(tab, label) {
  tags$a(href = paste0("#", tab), `data-tab` = tab, class = "btn btn-primary sf-primary", label)
}
studio_primary_file <- function(tag) {
  htmltools::tagQuery(tag)$find(".btn")$addClass("btn-primary sf-primary")$allTags()
}

# A version token for a file under sfbuilder/, from the package version and
# the first 8 characters of the file's MD5, so a browser that cached an
# older builder or field_tools.js fetches the new one after an upgrade or an
# edit (item 12g).
studio_asset_token <- function(file) {
  path <- system.file("builder", file, package = "surveyframe")
  hash <- if (nzchar(path)) substr(unname(tools::md5sum(path)), 1L, 8L) else "0"
  paste0(utils::packageVersion("surveyframe"), "-", hash)
}
studio_asset_src <- function(file, query = NULL) {
  paste0("sfbuilder/", file, "?", paste(c(query, paste0("v=", studio_asset_token(file))),
                                        collapse = "&"))
}

# A colour from the shared design tokens (inst/builder/design_tokens.css),
# for the charts R draws, which cannot read a CSS variable. A token defined
# as another variable or a mix falls back to its plain hex value given here.
studio_token <- function(name, fallback) {
  path <- system.file("builder", "design_tokens.css", package = "surveyframe")
  css <- if (nzchar(path)) readLines(path, warn = FALSE) else character(0)
  hit <- regmatches(css, regexpr(paste0("^\\s*", name, ":\\s*#[0-9a-fA-F]{6}"), css))
  if (length(hit)) sub(".*(#[0-9a-fA-F]{6}).*", "\\1", hit[1]) else fallback
}
# The chart colours, from the tokens.
dash_theme <- studio_token("--sf-primary", "#0a6f6d")
dash_muted <- studio_token("--sf-text-3", "#5b6b80")
dash_danger <- studio_token("--sf-danger", "#dc2626")
dash_surface <- studio_token("--sf-surface", "#ffffff")

# The class of a tile's value: a long one takes a smaller size.
studio_stat_class <- function(v) {
  if (nchar(paste(as.character(v), collapse = " ")) > 10) "stat-val stat-val-long" else "stat-val"
}

studio_report_tab <- function(id, label, on = FALSE) {
  tags$button(type = "button", id = paste0("rtab-", id),
    class = paste("report-tab", if (on) "active"), role = "tab",
    `aria-selected` = if (on) "true" else "false",
    `aria-controls` = paste0("rpane-", id), `data-rtab` = id, label)
}
studio_report_pane <- function(id, on, ...) {
  tags$div(id = paste0("rpane-", id), class = paste("report-pane", if (on) "active"),
    role = "tabpanel", `aria-labelledby` = paste0("rtab-", id), ...)
}

ui <- fluidPage(
  # The interface is in English, so assistive technology reads it as such
  # (WCAG 3.1.1).
  lang = "en",
  tags$head(
    tags$title("SurveyStudio"),
    tags$script(src = studio_asset_src("field_tools.js")),
    tags$link(rel = "stylesheet", href = studio_asset_src("design_tokens.css")),
    tags$style(HTML("
      body { font-family: var(--sf-font);
             background: var(--sf-canvas); color: var(--sf-ink); margin: 0; }
      .studio-shell { display: flex; min-height: 100vh; }
      .studio-sidebar {
        width: 240px; min-width: 240px; background: var(--sf-nav);
        color: var(--sf-nav-text); padding: 0; display: flex; flex-direction: column;
        position: fixed; top: 0; bottom: 0; left: 0; overflow-y: auto; z-index: 100;
      }
      .studio-logo {
        padding: 24px 20px 16px; font-size: 18px; font-weight: 700;
        color: var(--sf-surface); letter-spacing: 0.02em; border-bottom: 1px solid var(--sf-nav-line);
      }
      .studio-logo span { color: var(--sf-primary-on-dark); }
      .studio-logo img { height: 22px; margin-right: 8px; vertical-align: middle; }
      .studio-nav { list-style: none; margin: 0; padding: 12px 0; flex: 1; }
      .studio-nav-wrap { flex: 1; display: flex; flex-direction: column; }
      .studio-nav-item a {
        display: flex; align-items: center; gap: 10px;
        padding: 10px 20px; color: var(--sf-nav-muted); text-decoration: none;
        font-size: 14px; border-left: 3px solid transparent;
        transition: background 0.15s, color 0.15s;
      }
      /* Only the open screen has the teal bar and white text. Hover is a
         lighter tint, so the entry under the mouse is never mistaken for
         the selected one. */
      .studio-nav-item a:hover { background: color-mix(in srgb, var(--sf-nav-hover) 45%, var(--sf-nav)); color: var(--sf-nav-text); }
      .studio-nav-item a.active {
        background: var(--sf-nav-hover); color: var(--sf-white); border-left-color: var(--sf-primary-on-dark);
        font-weight: 700;
      }
      /* A group heading is a label, with nothing to click. */
      .studio-nav-heading {
        padding: 10px 20px 0; font-size: 11px; font-weight: 600;
        letter-spacing: 0.08em; text-transform: uppercase; color: var(--sf-nav-muted);
        user-select: none;
      }
      /* 24 px tall, the WCAG 2.5.8 target size, with the
         heading's padding cut by as much so the sidebar keeps its height. */
      .studio-nav-fold { background: none; border: none; padding: 0; width: 100%; text-align: left;
        min-height: 24px; font: inherit; line-height: 24px; letter-spacing: inherit; text-transform: inherit; color: inherit; cursor: pointer; }
      .studio-nav-fold::after { content: '\\25BE'; float: right; }
      .studio-nav-fold[aria-expanded='false']::after { content: '\\25B8'; }
      .studio-nav-item.folded { display: none; }
      /* Item 12c: each screen is 1 panel, its title and context line 1
         compact row at the top of it, in place of a band above the cards. */
      .screen.active { background: var(--sf-surface); border-radius: 10px; box-shadow: var(--sf-shadow-1); padding: 16px 20px; }
      .screen .card { box-shadow: none; border: 1px solid var(--sf-border); }
      .screen-head { display: flex; align-items: center; gap: 12px; flex-wrap: wrap;
        padding-bottom: 10px; margin-bottom: 16px; border-bottom: 1px solid var(--sf-border); }
      .screen-head > :last-child:not(:first-child) { margin-left: auto; }
      .screen-head .hint { margin-top: 0; }
      /* Code, such as a citation key, in the ink colour on a light ground,
         not Bootstrap's pink. */
      .studio-main code { color: var(--sf-ink); background: var(--sf-canvas); border: 1px solid var(--sf-border); }
      .design-actions { display: flex; align-items: center; gap: 8px; flex-wrap: wrap; justify-content: flex-end; }
      .btn.sf-tertiary.design-hist { min-width: 36px; min-height: 36px; justify-content: center; font-size: 18px; text-decoration: none; color: var(--sf-text-2); }
      .btn.sf-tertiary.design-hist:hover:not(:disabled) { background: var(--sf-canvas); color: var(--sf-ink); }
      .btn.sf-tertiary.design-hist:disabled { color: var(--sf-border-strong); }
      .design-save-state { font-size: 12px; }
      .report-tabs { display: flex; gap: 4px; border-bottom: 1px solid var(--sf-border); margin-bottom: 16px; flex-wrap: wrap; }
      .report-tab { background: none; border: none; border-bottom: 3px solid transparent; padding: 8px 14px; font-weight: 600; color: var(--sf-text-2); }
      .report-tab.active { border-bottom-color: var(--sf-ink); color: var(--sf-ink); }
      .screen.screen-gated > :not(.screen-title):not(.screen-head):not(.screen-gate) { display: none !important; }
      .screen.screen-gated > .screen-head > :not(.screen-title) { display: none !important; }
      .report-pane { display: none; }
      .report-pane.active { display: block; }
      .flag-list { margin-top: 12px; border-top: 1px solid var(--sf-border); padding-top: 8px; }
      .flag-head { font-weight: 600; margin-bottom: 4px; }
      .flag-row { display: flex; gap: 12px; align-items: center; justify-content: space-between; padding: 4px 0; }
      .studio-status {
        padding: 16px 20px; font-size: 12px;
        border-top: 1px solid var(--sf-nav-line); color: var(--sf-nav-muted);
      }
      .studio-main {
        margin-left: 240px; flex: 1; padding: 32px;
        min-height: 100vh; box-sizing: border-box;
        min-width: 0;
      }
      /* Narrow screens: below 800 px the sidebar is a drawer
         behind a labelled Menu button, cards stack, and a wide table or code
         block scrolls inside its own region, so no page is wider than the
         viewport. */
      .studio-menu-btn { display: none; }
      @media (max-width: 799px) {
        .studio-sidebar { transform: translateX(-100%); transition: transform .2s; visibility: hidden; }
        .studio-shell.drawer-open .studio-sidebar { transform: none; visibility: visible; box-shadow: var(--sf-shadow-2); }
        .studio-main { margin-left: 0; padding: 12px; width: 100%; }
        .studio-menu-btn { display: inline-flex; align-items: center; gap: 6px; position: sticky; top: 0; z-index: 90;
          margin: 0 0 12px; padding: 8px 14px; border: none; border-radius: 6px; background: var(--sf-nav); color: var(--sf-white); font-weight: 600; }
        .studio-main .row { margin-left: 0; margin-right: 0; }
        .studio-main .row > [class*='col-'] { width: 100%; float: none; padding-left: 0; padding-right: 0; }
        .opt-row, .stat-row, .screen-head, .flag-row { flex-direction: column; align-items: stretch; }
        .studio-main table { display: block; max-width: 100%; overflow-x: auto; }
        .studio-main .sf-scroll table { display: table; overflow: visible; }
        .studio-main pre, .studio-main .sf-code { max-width: 100%; overflow-x: auto; }
        .studio-main img, .studio-main iframe, .studio-main svg { max-width: 100%; }
        .studio-main .form-group, .studio-main .shiny-input-container { width: 100% !important; max-width: 100%; }
        .card { padding: 14px; }
        .modal-dialog { width: auto; margin: 8px; }
      }
      .screen { display: none; }
      .screen.active { display: block; }
      .card {
        background: var(--sf-surface); border-radius: 8px;
        box-shadow: var(--sf-shadow-1);
        padding: 24px; margin-bottom: 20px;
      }
      .card-title {
        font-size: 16px; font-weight: 600; margin: 0 0 16px;
        color: var(--sf-ink);
      }
      .card-actions {
        display: flex; gap: 10px; flex-wrap: wrap; margin-top: 12px;
      }
      .badge {
        display: inline-block; padding: 3px 10px; border-radius: 12px;
        font-size: 12px; font-weight: 600;
      }
      .badge-ok { background: var(--sf-success-tint); color: var(--sf-success-ink); }
      .badge-wait { background: var(--sf-warning-tint); color: var(--sf-warning-ink); }
      .badge-warn { background: var(--sf-danger-tint); color: var(--sf-danger-ink); }
      /* A link inside running text is underlined, not told apart by colour
         alone (WCAG 1.4.1, axe link-in-text-block on Design). */
      .screen p a:not(.btn), .screen li a:not(.btn), .hint a:not(.btn) { text-decoration: underline; }
      .sf-error-card { border-left: 4px solid var(--sf-danger-ink); }
      /* The blank-CSV label is long; at 390 px it wraps inside the screen. */
      #download_sample_csv, #load_sample_btn { white-space: normal; max-width: 100%; height: auto; }
      .sf-error-card p { margin: 4px 0; overflow-wrap: anywhere; }
      .filter-bar { background: var(--sf-surface); border-radius: 10px; padding: 14px 16px; box-shadow: var(--sf-shadow-1); margin-bottom: 16px; }
      .filter-grid { display: grid; grid-template-columns: repeat(auto-fit, minmax(210px, 1fr)); gap: 12px; align-items: end; }
      .filter-grid label { font-size: 12px; font-weight: 600; color: var(--sf-text-2); }
      .filter-note { font-size: 11px; color: var(--sf-text-3); margin-top: 8px; }
      .filter-head { display: flex; align-items: center; justify-content: space-between; gap: 12px; flex-wrap: wrap; margin-bottom: 8px; }
      .filter-head .card-title { margin-bottom: 0; }
      .dash-actions { display: flex; align-items: center; gap: 10px; flex-wrap: wrap; margin-bottom: 12px; }
      .filter-head .dash-actions { margin-bottom: 0; }
      .dash-actions .hint { margin-top: 0; }
      .stat-row { display: flex; gap: 16px; flex-wrap: wrap; margin-bottom: 16px; }
      .stat-box {
        flex: 1; min-width: 120px; background: var(--sf-surface-2); border-radius: 8px;
        padding: 16px; text-align: center;
      }
      .stat-box .stat-val { font-size: 28px; font-weight: 700; color: var(--sf-ink); }
      /* A value longer than a number, such as a version or a date range,
         takes a smaller size, so it stays inside its tile. */
      .stat-box .stat-val.stat-val-long { font-size: 17px; line-height: 1.3; padding-top: 6px; overflow-wrap: anywhere; }
      .stat-box .stat-lbl { font-size: 12px; color: var(--sf-text-3); margin-top: 4px; }
      table.sf-table { width: auto; max-width: 100%; border-collapse: collapse; font-size: 14px;
        display: block; overflow-x: auto; max-width: 100%; }
      /* The scroll region round a table: it scrolls, so the
         table inside it is a table again. */
      .sf-scroll { max-width: 100%; overflow-x: auto; }
      .sf-table-block { width: fit-content; max-width: 100%; }
      .sf-table-block > .sf-table-note, .sf-table-block > .sf-table-caption { width: 0; min-width: 100%; }
      .sf-scroll > table, .sf-scroll .shiny-html-output > table, .sf-scroll table.sf-table { display: table; overflow: visible; }
      .sf-scroll:focus-visible { outline: 2px solid var(--sf-primary); outline-offset: 2px; }
      /* Academic (APA) tables: horizontal rules only, no shading, no vertical lines */
      .sf-table th {
        background: none; text-align: left; padding: 8px 12px;
        font-weight: 700; color: var(--sf-ink);
        border-top: 2px solid var(--sf-ink); border-bottom: 1px solid var(--sf-ink);
      }
      .sf-table td { padding: 8px 12px; border: none; vertical-align: top; overflow-wrap: anywhere; }
      .sf-table tbody tr:last-child td { border-bottom: 2px solid var(--sf-ink); }
      /* A table of short ids beside long text, such as the saved analysis
         plans: words never break mid-word, so a narrow screen scrolls the
         table sideways and RQ1 stays on one line */
      .sf-table-wide td { overflow-wrap: break-word; min-width: 4em; }
      .sf-table-wide td:first-child { white-space: nowrap; min-width: 0; }
      /* Explore's view tabs look like the Report's local tabs:
         1 tab style in Studio, the open tab underlined, not shown by colour alone. */
      .studio-tabs .shiny-options-group {
        display: flex; gap: 4px; flex-wrap: wrap; border-bottom: 1px solid var(--sf-border);
        margin: 4px 0 16px;
      }
      .studio-tabs .control-label { display: none; }
      .studio-tabs .radio-inline { margin: 0; padding: 0; }
      .studio-tabs .radio-inline input[type=radio] {
        position: absolute; opacity: 0; pointer-events: none;
      }
      .studio-tabs .radio-inline span {
        display: inline-block; padding: 8px 14px; border-bottom: 3px solid transparent;
        font-weight: 600; color: var(--sf-text-2); cursor: pointer;
      }
      .studio-tabs .radio-inline:hover span { color: var(--sf-ink); }
      .studio-tabs .radio-inline input[type=radio]:checked + span {
        border-bottom-color: var(--sf-ink); color: var(--sf-ink);
      }
      .studio-tabs .radio-inline input[type=radio]:focus-visible + span,
      .report-tab:focus-visible { outline: var(--sf-focus-ring); outline-offset: var(--sf-focus-offset); }
      h2.screen-title {
        font-size: 18px; font-weight: 700; margin: 0; color: var(--sf-ink);
      }
      .hint { font-size: 13px; color: var(--sf-text-3); margin-top: 6px; }
      .problem-list { margin: 0; padding-left: 18px; }
      .problem-list li { margin-bottom: 6px; }
      .sf-code {
        white-space: pre-wrap; background: var(--sf-surface-2); border: 1px solid var(--sf-border);
        border-radius: 6px; padding: 12px; overflow-x: auto;
      }
      .role-card { border: 1px solid var(--sf-border); border-radius: 8px; padding: 12px; margin-bottom: 12px; }
      .role-card label { font-size: 13px; font-weight: 600; color: var(--sf-ink); }
      .vmeta { border-bottom: 1px solid var(--sf-border); padding: 10px 0; }
      .vmeta:last-child { border-bottom: none; }
      .vmeta-id { font-size: 13px; font-weight: 700; color: var(--sf-ink); }
      .vmeta-lbl { font-size: 12px; color: var(--sf-text-2); margin: 2px 0 5px; display: block; }
      .result-canvas-block .sf-table { margin: 10px 0; }
      table.sf-table th.num, table.sf-table td.num { text-align: right; }
      .studio-main img.sf-chart { display: block; margin: 8px 0; }
      .result-canvas-block img { margin: 8px 0; border: 1px solid var(--sf-border); border-radius: 6px; }
      .result-canvas-block textarea {
        min-height: 160px; resize: vertical; font-size: 14px; line-height: 1.5;
      }
      .studio-copy-btn { margin: 10px 0; font-size: 13px; }
      /* Every fold is a 24 px target at least (WCAG 2.5.8). */
      details > summary { min-height: 24px; }
      details.amend-import > summary { line-height: 24px; cursor: pointer; }
      /* A result card folds: the whole head is the control, with a chevron
         on the right that turns when the card opens. */
      details.result-canvas-block > summary { cursor: pointer; list-style: none; padding-right: 36px;
        position: relative; border-radius: 6px; }
      details.result-canvas-block > summary::-webkit-details-marker { display: none; }
      details.result-canvas-block > summary::after {
        content: ''; position: absolute; right: 8px; top: 6px; width: 9px; height: 9px;
        border-right: 2px solid var(--sf-ink); border-bottom: 2px solid var(--sf-ink);
        transform: rotate(45deg); transition: transform .15s;
      }
      details.result-canvas-block[open] > summary::after { transform: rotate(-135deg); top: 11px; }
      details.result-canvas-block > summary:focus { outline: none; }
      details.result-canvas-block > summary:focus-visible { outline: 2px solid var(--sf-ink); outline-offset: 6px; }
      details.result-canvas-block > summary .card-title { display: inline; margin: 0; }
      details.result-canvas-block > summary .hint { display: block; margin: 4px 0 0; }
      details.result-canvas-block[open] > summary { margin-bottom: 10px; }
      /* The Interpret card: the question, its result and whether it has an
         interpretation yet, with the action on the right. */
      .sf-interp-q { display: block; }
      .sf-interp-q .card-title { margin-right: 10px; }
      .sf-interp-text { color: var(--sf-ink); font-weight: 600; }
      .sf-interp-result { margin: 6px 0 0; color: var(--sf-text-2); font-size: 14px; }
      .sf-interp-head .hint { margin: 6px 0 0; }
      .sf-interp-more { margin: 10px 0 0; }
      .sf-interp-more > summary { font-size: 14px; font-weight: 600; color: var(--sf-primary-ink); }
      /* Writing an interpretation: the box and the report's reading side by
         side, stacked when the screen is narrow. */
      .sf-interp-write .form-group { display: grid; grid-template-columns: minmax(0, 1fr) minmax(0, 1fr);
        column-gap: 20px; align-items: stretch; margin-bottom: 0; }
      .sf-interp-write .form-group > * { grid-column: 1; }
      .sf-interp-write .form-group > .sfcp-pv { grid-column: 2; grid-row: 1 / span 4; margin: 0;
        padding: 12px 16px; font-size: 15px; line-height: 1.55; color: var(--sf-ink);
        background: var(--sf-surface-2); border-left: 3px solid var(--sf-primary-border);
        border-radius: 0 6px 6px 0; overflow-wrap: anywhere; }
      .sf-interp-write .sfcp-pv .sfcp-pv-l { font-size: 12px; font-weight: 600; text-transform: none;
        letter-spacing: 0; color: var(--sf-text-2); margin-bottom: 6px; }
      .sf-interp-write .sfcp-pv p { margin: 0 0 8px; }
      .sf-interp-write .sfcp-pv code { font-size: 13px; }
      @media (max-width: 900px) {
        .sf-interp-write .form-group { display: block; }
        .sf-interp-write .form-group > .sfcp-pv { margin-top: 8px; }
      }
      .sf-interp-foot { display: flex; align-items: center; justify-content: space-between;
        gap: 12px; margin-top: 10px; }
      .sf-interp-status { font-size: 13px; color: var(--sf-text-2); }
      .sf-interp-status::before { content: '\\25CB'; margin-right: 6px; }
      .sf-interp-status[data-written='true'] { color: var(--sf-ink); }
      .sf-interp-status[data-written='true']::before { content: '\\2713'; }
      .opt-row { display: flex; flex-wrap: wrap; column-gap: 20px; }
      .opt-row > div { flex: 1 1 220px; }
      .opt-grid { display: grid; grid-template-columns: repeat(auto-fill, minmax(240px, 1fr)); column-gap: 12px; }
      .opt-grid .checkbox, .opt-grid .form-group { margin: 2px 0; }
      .opt-grid .rpt-off label { color: var(--sf-text-3); }
      .preview-actions { display: flex; align-items: center; gap: 12px; margin-bottom: 12px; flex-wrap: wrap; }
      iframe.rpt-preview { width: 100%; height: 75vh; border: 1px solid var(--sf-border); border-radius: var(--sf-radius); background: var(--sf-surface); }
      .opt-grid .rpt-why { display: block; margin: 0 0 4px 20px; font-size: 12px; }
      details.opt-more > summary { cursor: pointer; font-weight: 600; margin: 10px 0; list-style: none; }
      details.opt-more > summary::-webkit-details-marker { display: none; }
      details.opt-more > summary::before { content: '\\25B8 '; color: var(--sf-primary); }
      details.opt-more[open] > summary::before { content: '\\25BE '; }
      .vbadge {
        display: inline-block; border: 1px solid var(--sf-border); border-radius: 999px;
        padding: 2px 7px; margin: 2px 3px 2px 0; font-size: 11px;
        color: var(--sf-text-2); background: var(--sf-surface-2);
      }
      .plan-msg { border-radius: 6px; padding: 10px; background: var(--sf-warning-tint); color: var(--sf-warning-ink); }
      .plan-msg.ok { background: var(--sf-success-tint); color: var(--sf-success-ink); }
    "))
  ),
  tags$div(class = "studio-shell",
    tags$div(class = "studio-sidebar", id = "studio_sidebar",
      tags$div(class = "studio-logo",
        tags$img(src = "sfstudio/surveyframe-shiny-square-icon.png", alt = "surveyframe"),
        "Survey", tags$span("Studio", .noWS = "before")
      ),
      # The study's order, in groups under headings that cannot be clicked.
      # Plan is an entry, not a screen: it opens Design with the builder in
      # its Plan mode. The screen ids stay as they were for launch_studio().
      tags$nav(class = "studio-nav-wrap", `aria-label` = "Studio screens",
      tags$ul(class = "studio-nav",
        studio_nav_entry("open", "Open Questionnaire"),
        studio_nav_heading("Build"),
        studio_nav_entry("design", "Design"),
        tags$li(class = "studio-nav-item",
          tags$a(href = "#plan", `data-nav` = "plan", "Plan")),
        studio_nav_heading("Collect"),
        studio_nav_entry("collect", "Collect"),
        studio_nav_entry("responses", "Responses"),
        studio_nav_heading("Analyse"),
        studio_nav_entry("quality", "Quality"),
        studio_nav_entry("dashboard", "Explore"),
        studio_nav_entry("reliability", "Reliability and validity"),
        studio_nav_entry("analysis", "Analyse"),
        studio_nav_heading("Report"),
        studio_nav_entry("export", "Report"),
        studio_nav_heading("Record"),
        studio_nav_entry("references", "References"),
        studio_nav_entry("amendments", "Amendments")
      )),
      tags$div(class = "studio-status", uiOutput("sidebar_status"))
    ),
    tags$div(class = "studio-main",
      tags$button(type = "button", id = "studio_menu_btn", class = "studio-menu-btn",
        `aria-controls` = "studio_sidebar", `aria-expanded` = "false",
        `aria-label` = "Menu: Studio screens", "Menu"),
      tags$script(HTML("
        // Screens are shown and hidden with CSS classes, which Shiny cannot
        // see. Shiny suspends an output while it is hidden, so the switch
        // fires the 'hidden' and 'shown' events Shiny listens for, and the
        // opened screen's outputs draw at once.
        // Plan is the Design screen with the builder in its Plan mode, and
        // the entry marked active is the one picked. Any other way to Design
        // opens the builder in Build mode.
        // Sidebar groups fold (item 12a). Each choice is kept in localStorage,
        // and the group holding the open screen always stays open.
        function studioGroupOf(a) { return $(a).closest('li').prevAll('.studio-nav-heading').first(); }
        function studioFold(h, open, save) {
          h = $(h);
          if (!open && h.nextUntil('.studio-nav-heading').find('a.active').length) open = true;
          h.find('.studio-nav-fold').attr('aria-expanded', open ? 'true' : 'false');
          h.nextUntil('.studio-nav-heading').toggleClass('folded', !open);
          if (save) try { localStorage.setItem('sfstudio-fold-' + h.data('group'), open ? '1' : '0'); } catch (e) {}
        }
        $(document).on('click', '.studio-nav-fold', function() {
          var h = $(this).closest('.studio-nav-heading');
          studioFold(h, $(this).attr('aria-expanded') !== 'true', true);
        });
        $(function() {
          $('.studio-nav-heading').each(function() {
            var v = null; try { v = localStorage.getItem('sfstudio-fold-' + $(this).data('group')); } catch (e) {}
            if (v === '0') studioFold(this, false, false);
          });
        });

        // Preview became Design's Try it:
        // the screen id still opens, as launch_studio(screen = 'preview')
        // and old links ask for it, and lands on Design with the whole
        // survey working.
        var studioDesignTry = false;
        function studioShowScreen(link, tab, nav, fromHistory) {
          if (tab === 'preview') { tab = 'design'; nav = null; studioDesignTry = true; }
          $('.studio-nav-item a').removeClass('active').removeAttr('aria-current');
          if (nav === 'plan') {
            $('.studio-nav-item a[data-nav=\"plan\"]').addClass('active').attr('aria-current', 'page');
          } else {
            $('.studio-nav-item a[data-tab=\"' + tab + '\"]').addClass('active').attr('aria-current', 'page');
          }
          $('.studio-nav-item a.active').each(function() { var h = studioGroupOf(this); if (h.length) studioFold(h, true, false); });
          if (tab === 'design') studioDesignSetMode(nav === 'plan' ? 'analyse' : 'build');
          if (tab === 'design' && studioDesignTry && nav !== 'plan') studioDesignPost({type: 'centre-mode', mode: 'try'});
          $('.screen.active').not('#screen-' + tab)
            .removeClass('active').trigger('hidden');
          $('#screen-' + tab).addClass('active').trigger('shown');
          Shiny.setInputValue('current_tab', tab, {priority: 'event'});
          // Each screen is a fragment in the browser history, so Back and
          // Forward move between screens.
          var key = nav === 'plan' ? 'plan' : tab;
          if (!fromHistory && location.hash !== '#' + key)
            history.pushState({tab: tab, nav: nav || null}, '', '#' + key);
        }

        // A screen the researcher picks wins over the launch screen, which
        // the server sends after the first flush and can arrive late.
        var studioPicked = false;
        function studioLaunchScreen(tab) {
          if (studioPicked) return;
          if (tab === 'preview') { studioShowScreen(null, tab); return; }
          var link = $('[data-tab=\"' + tab + '\"]');
          if (link.length === 0) return;
          studioShowScreen(link, tab);
        }

        $(document).on('click', '[data-tab]', function(e) {
          e.preventDefault();
          studioPicked = true;
          studioShowScreen($(this), $(this).data('tab'));
        });
        // The drawer on narrow screens: the Menu button opens it, a choice
        // or Escape closes it, and focus goes back to the button.
        function studioDrawer(open) {
          $('.studio-shell').toggleClass('drawer-open', open);
          $('#studio_menu_btn').attr('aria-expanded', open ? 'true' : 'false');
          if (open) $('#studio_sidebar a.active, #studio_sidebar a').first().focus();
        }
        $(document).on('click', '#studio_menu_btn', function() {
          studioDrawer(!$('.studio-shell').hasClass('drawer-open'));
        });
        $(document).on('click', '#studio_sidebar a', function() {
          if ($('.studio-shell').hasClass('drawer-open')) { studioDrawer(false); $('#studio_menu_btn').focus(); }
        });
        $(document).on('keydown', function(e) {
          if (e.key === 'Escape' && $('.studio-shell').hasClass('drawer-open') && !$('.modal.in, .modal.show').length) {
            studioDrawer(false); $('#studio_menu_btn').focus();
          }
        });
        function studioFromHash() {
          var key = location.hash.replace(/^#/, '');
          if (key === 'plan') return {tab: 'design', nav: 'plan'};
          if (key === 'preview') return {tab: 'preview', nav: null};
          return $('#screen-' + key).length ? {tab: key, nav: null} : null;
        }
        window.addEventListener('popstate', function(e) {
          var s = (e.state && e.state.tab) ? e.state : studioFromHash();
          if (s) studioShowScreen(null, s.tab, s.nav, true);
        });
        // A fragment in the address opens that screen, as a pick does.
        $(document).on('shiny:connected', function() {
          var s = studioFromHash();
          if (s) { studioPicked = true; studioShowScreen(null, s.tab, s.nav, true); }
        });
        $(document).on('click', '[data-nav=\"plan\"]', function(e) {
          e.preventDefault();
          studioPicked = true;
          studioShowScreen($(this), 'design', 'plan');
        });

        // The Report screen's local tabs: arrows move between them, as a
        // tablist does, and a pane is only hidden, so its choices stay.
        function studioReportTab(id) {
          $('.report-tab').each(function() {
            var on = $(this).data('rtab') === id;
            $(this).toggleClass('active', on).attr('aria-selected', on ? 'true' : 'false')
              .attr('tabindex', on ? '0' : '-1');
          });
          $('.report-pane').each(function() { $(this).toggleClass('active', this.id === 'rpane-' + id); });
          $(window).trigger('resize');
        }
        $(document).on('click', '[data-rtab]', function() { studioReportTab($(this).data('rtab')); });
        $(document).on('keydown', '.report-tab', function(e) {
          if (e.key !== 'ArrowRight' && e.key !== 'ArrowLeft') return;
          var tabs = $('.report-tab'), k = tabs.index(this) + (e.key === 'ArrowRight' ? 1 : -1);
          var next = tabs.eq((k + tabs.length) % tabs.length);
          studioReportTab(next.data('rtab')); next.focus(); e.preventDefault();
        });

        // A gate that names the next stage replaces the screen's body, so no
        // editor sits live under it. A gate that only warns, such as
        // Preview's validation list, leaves the body shown.
        function studioGate(el) {
          if (!el) return;
          var scr = $(el).addClass('screen-gate').closest('.screen');
          scr.toggleClass('screen-gated', $(el).find('.next-stage').length > 0);
        }
        $(document).on('shiny:value', function(e) {
          if (/_gate$/.test(e.name)) setTimeout(function() { studioGate(document.getElementById(e.name)); }, 0);
        });

        // The shared format toolbar and citation picker
        // on Studio's long text fields, shown on focus and hidden on blur. Each
        // field opts in with data-cite, its label. The
        // references are the open instrument's only, sent by the server, so a
        // report never cites a source the .sframe does not record.
        window.studioRefs = []; window.studioKnownKeys = []; window.studioPickers = {};
        Shiny.addCustomMessageHandler('studio-refs', function(m) {
          window.studioRefs = m.refs || []; window.studioKnownKeys = m.known || [];
          window.studioBuiltinRefs = m.builtin || [];
          if (window.SurveyframeCitationPicker) SurveyframeCitationPicker.updateReferences(window.studioRefs);
        });
        function studioAttachPickers(root) {
          var P = window.SurveyframeCitationPicker;
          if (!P || !root) return;
          $(root).find('textarea[data-cite]').each(function() {
            var old = window.studioPickers[this.id];
            if (old) { if (old.element === this) return; old.destroy(); }
            window.studioPickers[this.id] = P.attach(this, function() { return window.studioRefs; }, {
              label: $(this).attr('data-cite'),
              alwaysPreview: this.hasAttribute('data-preview-label'),
              previewLabel: $(this).attr('data-preview-label'),
              previewRefs: function() { return window.studioBuiltinRefs || []; },
              knownKeys: function() { return window.studioKnownKeys; },
              onManage: function() { $('.studio-nav-item [data-tab=\"references\"]').first().click(); }
            });
          });
        }
        $(document).on('shiny:value', function(e) {
          setTimeout(function() { studioAttachPickers(document.getElementById(e.name)); }, 0);
        });
        $(function() { studioAttachPickers(document.body); });
        // A box the server empties or fills (Clear saved interpretations)
        // fires jQuery's change, where the preview listened for typing only,
        // so How it reads in the report kept the cleared text.
        $(document).on('change', 'textarea[data-cite]', function() {
          var h = window.studioPickers[this.id];
          if (h && h.check) h.check();
        });
        // A dialog is not an output, so its fields attach when it opens.
        $(document).on('shown.bs.modal', function(e) { studioAttachPickers(e.target); });

        // A report section with nothing to show: its switch is off and
        // disabled, with the reason under it. m maps an input id to a reason,
        // or to null when the section can be shown.
        Shiny.addCustomMessageHandler('studio-rpt-sections', function(m) {
          Object.keys(m).forEach(function(id) {
            var box = document.getElementById(id);
            if (!box) return;
            var wrap = $(box).closest('.checkbox');
            wrap.find('.rpt-why').remove();
            var why = m[id];
            box.disabled = !!why;
            wrap.toggleClass('rpt-off', !!why);
            if (why) wrap.append($('<span class=\"hint rpt-why\"></span>').text(why));
          });
        });
        // The main pane's width, for charts drawn to fit it. A change under
        // 120 px is ignored: a scrollbar appearing when a research question
        // opens narrows the pane by about 15 px, and redrawing the charts
        // then rebuilt the list and closed the question again.
        $(function() {
          var main = document.querySelector('.studio-main');
          if (!main || !window.ResizeObserver) return;
          var last = 0;
          new ResizeObserver(function() {
            var px = main.clientWidth;
            if (px && Math.abs(px - last) >= 120 && window.Shiny && Shiny.setInputValue) {
              last = px;
              Shiny.setInputValue('sf_main_px', Math.round(px / 80) * 80);
            }
          }).observe(main);
        });
        // A research question left open stays open when its list is
        // rebuilt, as when results are recomputed.
        window.studioOpenRQ = {};
        document.addEventListener('toggle', function(e) {
          var d = e.target;
          if (d && d.matches && d.matches('details[data-rq]')) studioOpenRQ[d.getAttribute('data-rq')] = d.open;
        }, true);
        $(document).on('shiny:value', function(e) {
          if (e.name !== 'export_interpretations_ui') return;
          // A redraw keeps what is in each box, and the cursor, so text typed
          // since the server last heard it is never lost.
          var kept = {}, focus = null, act = document.activeElement;
          document.querySelectorAll('#export_interpretations_ui textarea[id]').forEach(function(t) {
            kept[t.id] = t.value;
            if (t === act) focus = {id: t.id, start: t.selectionStart, end: t.selectionEnd};
          });
          setTimeout(function() {
            document.querySelectorAll('#export_interpretations_ui details[data-rq]').forEach(function(d) {
              if (studioOpenRQ[d.getAttribute('data-rq')]) d.open = true;
            });
            Object.keys(kept).forEach(function(id) {
              var t = document.getElementById(id);
              if (!t || t.value === kept[id]) return;
              t.value = kept[id];
              t.dispatchEvent(new Event('input', {bubbles: true}));
            });
            if (focus) {
              var t = document.getElementById(focus.id);
              if (t) { t.focus(); try { t.setSelectionRange(focus.start, focus.end); } catch (err) {} }
            }
          }, 0);
        });
        // The Interpret card's status follows the text as it is typed.
        function studioInterpStatus(card) {
          var ta = card.querySelector('textarea');
          var st = card.querySelector('.sf-interp-status');
          if (!ta || !st) return;
          var text = ta.value.trim();
          var n = (text.match(/[.!?](\\s|$)/g) || []).length;
          if (text && n < 1) n = 1;
          st.setAttribute('data-written', text ? 'true' : 'false');
          st.textContent = text ? ('Written \\u00b7 ' + n + (n === 1 ? ' sentence' : ' sentences')) : 'Not written yet';
        }
        $(document).on('input change', '#export_interpretations_ui .sf-interp-card textarea', function() {
          studioInterpStatus(this.closest('.sf-interp-card'));
        });
        Shiny.addCustomMessageHandler('surveyframe-launch-tab', studioLaunchScreen);

        // The Design screen holds the SurveyBuilder in an iframe on this
        // origin. Each side takes a message only from the other window, on
        // the same origin. Studio keeps the open instrument's text, for the
        // builder to ask for once it has loaded.
        var studioDesignText = null;
        // The builder mode Design should show, sent again once the builder
        // has loaded, since a click can come first.
        var studioDesignMode = 'build';
        function studioDesignSetMode(mode) {
          studioDesignMode = mode;
          // The head's title names the mode, as the sidebar entry does.
          $('#design_title').text(mode === 'analyse' ? 'Plan' : 'Design');
          studioDesignPost({type: 'mode', mode: mode});
        }
        $(document).on('click', '#design_undo, #design_redo, #design_save', function() {
          studioDesignPost({type: 'command', command: this.id.replace('design_', '')});
        });
        function studioDesignPost(msg) {
          var f = document.getElementById('design_frame');
          if (f && f.contentWindow) f.contentWindow.postMessage(msg, location.origin);
        }
        window.addEventListener('message', function(e) {
          var f = document.getElementById('design_frame');
          if (!f || e.source !== f.contentWindow || e.origin !== location.origin) return;
          var d = e.data || {};
          if (d.type === 'need-sframe') {
            if (studioDesignProblem) {
              studioDesignPost({type: 'sframe-blocked', message: studioDesignProblem});
            } else if (studioDesignText) {
              studioDesignPost({type: 'sframe', text: studioDesignText});
            }
            studioDesignPost({type: 'mode', mode: studioDesignMode});
            if (studioDesignTry) studioDesignPost({type: 'centre-mode', mode: 'try'});
          } else if (d.type === 'centre-mode') {
            studioDesignTry = d.mode === 'try';
          } else if (d.type === 'sample-size') {
            Shiny.setInputValue('builder_sample_size', d, {priority: 'event'});
          } else if (d.type === 'sframe' && typeof d.text === 'string') {
            Shiny.setInputValue('builder_sframe', d.text, {priority: 'event'});
          } else if (d.type === 'dirty') {
            $('#design_unsaved').toggle(d.dirty === true);
            $('#design_saved').toggle(d.dirty !== true);
          } else if (d.type === 'state') {
            $('#design_undo').prop('disabled', d.undo !== true);
            $('#design_redo').prop('disabled', d.redo !== true);
            $('#design_save').prop('disabled', d.saveDisabled === true);
            if (d.dirty !== true && typeof d.label === 'string' && d.label) $('#design_saved').text(d.label);
          } else if (d.type === 'goto' && (d.screen === 'collect' || d.screen === 'references')) {
            // The builder's Google Sheets and References tabs and the picker's
            // Manage references open Studio's own screen.
            studioPicked = true;
            studioShowScreen(null, d.screen);
          } else if (d.type === 'goto' && d.screen === 'plan') {
            // The builder's canvas offers Plan as the next step,
            // and the sidebar's Plan entry picks the mode.
            studioPicked = true;
            $('.studio-nav a[data-nav=\"plan\"]').click();
          }
        });
        // An instrument Studio cannot send leaves the builder unable to save,
        // so nothing it holds replaces that instrument and its history.
        var studioDesignProblem = null;
        Shiny.addCustomMessageHandler('surveyframe-design-sframe', function(m) {
          studioDesignText = m.text || null;
          studioDesignProblem = m.problem || null;
          if (studioDesignProblem) {
            studioDesignPost({type: 'sframe-blocked', message: studioDesignProblem});
          } else if (!m.from_builder && studioDesignText) {
            studioDesignPost({type: 'sframe', text: studioDesignText});
          }
        });
        Shiny.addCustomMessageHandler('surveyframe-sample-size', function(m) {
          m.type = 'sample-size-result'; studioDesignPost(m);
        });
        Shiny.addCustomMessageHandler('surveyframe-design-saved', function(m) {
          studioDesignPost({type: 'sframe-saved', ok: m.ok, message: m.message});
        });

        Shiny.addCustomMessageHandler('surveyframe-switch-tab', function(tab) {
          if (tab === 'preview') { studioShowScreen(null, tab); return; }
          var link = $('[data-tab=\"' + tab + '\"]');
          if (link.length === 0) return;
          studioShowScreen(link, tab);
        });

        // Copies a whole result-canvas block (title, badges, APA line,
        // table, chart, decision rule, and the interpretation as currently
        // typed) as one rich-text unit, so pasting into Word/LibreOffice/
        // Google Docs brings the table and chart image over instead of a
        // flat text dump. Built client-side from the live DOM (not from a
        // string baked in at render time) so the interpretation textarea's
        // current value is included even though it was typed after the
        // page loaded.
        window.studioCopyResultBlock = function(btn) {
          var block = btn.closest('.result-canvas-block');
          if (!block) return;
          var clone = block.cloneNode(true);
          var cloneBtn = clone.querySelector('.studio-copy-btn');
          if (cloneBtn) cloneBtn.remove();
          var ta = block.querySelector('textarea');
          var taClone = clone.querySelector('textarea');
          if (ta && taClone) {
            var div = document.createElement('div');
            div.style.whiteSpace = 'pre-wrap';
            div.textContent = ta.value || '';
            taClone.parentNode.replaceChild(div, taClone);
          }
          var html = '<div>' + clone.innerHTML + '</div>';
          var text = clone.textContent || '';
          var restore = function() {
            var t = btn.textContent;
            btn.textContent = 'Copied';
            setTimeout(function() { btn.textContent = t; }, 1400);
          };
          if (window.ClipboardItem && navigator.clipboard && navigator.clipboard.write) {
            var item = new ClipboardItem({
              'text/html': new Blob([html], {type: 'text/html'}),
              'text/plain': new Blob([text], {type: 'text/plain'})
            });
            navigator.clipboard.write([item]).then(restore, function() {
              navigator.clipboard.writeText(text).then(restore);
            });
          } else {
            navigator.clipboard.writeText(text).then(restore);
          }
        };
      ")),

      # Design (0.4.3): the SurveyBuilder, served from this origin, in an
      # iframe. A save in it becomes the open instrument.
      tags$div(id = "screen-design", class = screen_class("design"),
        tags$div(class = "screen-head",
          tags$h2(class = "screen-title", id = "design_title", "Design"),
          uiOutput("design_status", inline = TRUE),
          # The builder reports its save state, undo and redo,
          # and this row holds them, with Save to Studio at the far right.
          tags$span(id = "design_saved", class = "hint design-save-state", "Saved"),
          tags$span(id = "design_unsaved", class = "hint design-save-state", style = "display: none;",
                 "Unsaved changes"),
          tags$div(class = "design-actions",
            # Preview is Design's Try it now,
            # so the step to Collect it offered sits here, before undo, and
            # Save to Studio stays at the far right.
            tags$a(href = "#collect", `data-tab` = "collect", id = "design_share",
                   class = "btn sf-secondary", "Share this survey"),
            tags$button(type = "button", id = "design_undo", class = "btn sf-tertiary design-hist",
              title = "Undo (Ctrl+Z)", `aria-label` = "Undo", disabled = NA, HTML("&#8630;")),
            tags$button(type = "button", id = "design_redo", class = "btn sf-tertiary design-hist",
              title = "Redo (Ctrl+Y)", `aria-label` = "Redo", disabled = NA, HTML("&#8631;")),
            tags$button(type = "button", id = "design_save", class = "btn btn-primary sf-primary",
              title = "Make this survey the questionnaire Studio has open (Ctrl+S)", "Save to Studio"))),
        # The cue to the pre-analysis plan: the
        # plan is written here, and exported from the Report screen.
        tags$p(class = "hint design-plan-cue",
          "Plan complete? Save to Studio, then ",
          tags$a(href = "#export", `data-tab` = "export", "export it as a pre-analysis plan"),
          " for OSF, Zenodo or your ethics committee."),
        tags$iframe(id = "design_frame", title = "SurveyBuilder",
          src = studio_asset_src("survey_builder.html", "host=studio"),
          style = paste("width: 100%; height: calc(100vh - 150px); min-height: 600px;",
                        "border: 1px solid var(--sf-border); border-radius: 8px; background: var(--sf-surface);"))
      ),

      tags$div(id = "screen-open", class = screen_class("open"),
        tags$div(class = "screen-head", tags$h2(class = "screen-title", "Open Questionnaire")),
        tags$div(class = "card",
          tags$div(class = "card-title", "Load an existing .sframe"),
          studio_primary_file(fileInput("instr_file", NULL,
                    accept = ".sframe",
                    buttonLabel = "Browse .sframe file",
                    placeholder = "No file selected")),
          uiOutput("open_status")
        ),
        uiOutput("instrument_summary_card")
      ),

      tags$div(id = "screen-amendments", class = screen_class("amendments"),
        tags$div(class = "screen-head", tags$h2(class = "screen-title", "Amendments")),
        uiOutput("amend_gate"),
        tags$div(class = "card",
          tags$div(class = "card-title", "Change the questionnaire"),
          tags$p(class = "hint",
            "Studio keeps the open questionnaire as the version before. Edit it in Design and save, and Studio asks what changed and why before it records the amendment."),
          actionButton("amend_edit_design", "Edit in Design", class = "btn-primary sf-primary"),
          tags$details(class = "amend-import",
            tags$summary("Import an externally revised version"),
            tags$p(class = "hint",
              "A revised .sframe file made outside Studio. Studio shows what it changes, then asks for the amendment details."),
            fileInput("amend_revised_file", NULL,
                      accept = ".sframe",
                      buttonLabel = "Browse revised .sframe file",
                      placeholder = "No file selected")
          )
        ),
        tags$div(class = "card",
          tags$div(class = "card-title", "Amendment log"),
          uiOutput("amendment_version_line"),
          tags$p(class = "hint",
            "Every amendment to this questionnaire, oldest first. It is saved in the questionnaire file (.sframe) when you export it."),
          tags$p(class = "hint", id = "amend_put_back_note",
            "An item dropped under a result can be put back there while this session lasts. After the file is opened again, put the item back in Design, which records it as an amendment."),
          studio_scroll(shiny::tableOutput("amendment_log_table"), "Amendment log")
        )
      ),

      # References (0.4.3): the works the instrument cites, carried in the
      # .sframe file and listed once at the end of the report.
      tags$div(id = "screen-references", class = screen_class("references"),
        tags$div(class = "screen-head", tags$h2(class = "screen-title", "References")),
        uiOutput("refs_gate"),
        uiOutput("refs_table"),
        tags$div(class = "card",
          tags$div(class = "card-title", "Add references"),
          tags$p(class = "hint",
            "Paste BibTeX from Google Scholar (Cite, then BibTeX), Zotero, Mendeley or a journal page. Citing a source needs no amendment, and each change applies to the open questionnaire at once. Export it to keep the references in the .sframe file."),
          textAreaInput("refs_bibtex", "BibTeX", rows = 6, width = "100%",
            placeholder = "@article{key, author = {Family, Given}, title = {...}, journal = {...}, year = {...}}"),
          selectizeInput("refs_cited_by", "Where is this source used?", choices = NULL, multiple = TRUE,
            options = list(placeholder = "The questionnaire as a whole")),
          tags$p(class = "hint", "Stored as the reference's cited by list in the .sframe file."),
          actionButton("refs_add_btn", "Add to the questionnaire", class = "btn-primary sf-primary")
        ),
        # Only an added reference can be removed. The list searches key,
        # author and year as the researcher types, and says so when nothing has been added.
        tags$div(class = "card",
          tags$div(class = "card-title", "Remove a reference"),
          uiOutput("refs_remove_note"),
          selectizeInput("refs_remove_id", "Reference to remove", choices = NULL,
            options = list(placeholder = "Type a key, an author or a year")),
          actionButton("refs_remove_btn", "Remove reference")
        ),
        # The works cited automatically come last, so the long list does not
        # push the Add button out of view (item 12e).
        uiOutput("refs_auto")
      ),


      # Collect (0.4.3): the Google Sheets collector, the survey file to
      # deploy, and the way on to reading the responses.
      tags$div(id = "screen-collect", class = screen_class("collect"),
        tags$div(class = "screen-head", tags$h2(class = "screen-title", "Collect")),
        uiOutput("collect_gate"),
        tags$div(class = "card",
          tags$div(class = "card-title", "1. The Google Sheet and its collector"),
          tags$p(class = "hint",
            "Responses go to a Google Sheet you own, through an Apps Script collector bound to it. Keep the sheet private. The collector writes with your access, so the sheet needs no sharing."),
          tags$p(class = "hint", id = "collect-text-limit",
            "A Google Sheets cell holds at most 50,000 characters, so the survey caps each open answer at 50,000. A longer paste is cut in the form, where the respondent sees it, not later in the Sheet."),
          textInput("collect_sheet_url", "Google Sheet URL", width = "100%",
                    placeholder = "https://docs.google.com/spreadsheets/d/YOUR_SHEET_ID"),
          downloadButton("collect_gs_dl", "Download Apps Script (.gs)", class = "btn-outline sf-secondary"),
          tags$ol(
            tags$li("Create a Google Sheet, paste its URL above, and download the Apps Script."),
            tags$li("In the sheet, open Extensions, then Apps Script. Paste the whole file, replacing any code there."),
            tags$li("In the editor, open Services and add the Google Sheets API, with the identifier Sheets."),
            tags$li("Click Deploy, then New deployment, and pick Web app."),
            tags$li("Set Who has access to Anyone. This lets the survey submit to the web app. It gives no one access to the sheet."),
            tags$li("Copy the Web app URL into step 2.")
          )
        ),
        tags$div(class = "card",
          tags$div(class = "card-title", "2. The survey file"),
          tags$p(class = "hint",
            "One HTML file holds the whole survey. Put it on any web host, such as GitHub Pages or Netlify, or send the file itself. With a collector URL, each response goes to your sheet. Without one, the survey runs but stores nothing."),
          textInput("collect_endpoint", "Web app address that receives the responses", width = "100%",
                    placeholder = "https://script.google.com/macros/s/.../exec"),
          downloadButton("collect_survey_dl", "Download survey (.html)", class = "btn-primary sf-primary")
        ),
        tags$div(class = "card",
          tags$div(class = "card-title", "3. Read the responses"),
          tags$p(class = "hint",
            "As responses arrive, read them from the sheet on the Responses screen, which takes the sheet URL from step 1."),
          tags$a(href = "#", `data-tab` = "responses", class = "btn btn-outline sf-secondary",
                 "Read from Google Sheet")
        )
      ),

      tags$div(id = "screen-responses", class = screen_class("responses"),
        tags$div(class = "screen-head", tags$h2(class = "screen-title", "Responses")),
        uiOutput("responses_gate"),
        # The planned workflow first (item 12f): the Google Sheet the survey
        # submits to, then a CSV file, then help for files from other tools.
        tags$div(class = "card",
          tags$div(class = "card-title", "Read responses from a deployed Google Sheet"),
          tags$p(class = "hint",
            "If the survey was deployed with the surveyframe Google Sheets collector, read the live responses straight from the sheet. This needs the googlesheets4 package and access to the sheet."),
          uiOutput("sheet_pkg_note"),
          textInput("sheet_url", "Google Sheet ID or URL",
                    placeholder = "https://docs.google.com/spreadsheets/d/YOUR_SHEET_ID"),
          fluidRow(
            column(4, textInput("sheet_tab", "Sheet tab", value = "Responses")),
            column(4, textInput("sheet_id_col", "Column holding each response's ID", value = "respondent_id")),
            column(4, textInput("sheet_time_col", "Column holding the time of each response", value = "submitted_at"))
          ),
          actionButton("load_sheet_btn", "Read from Google Sheet", class = "btn-primary sf-primary")
        ),
        tags$div(class = "card",
          tags$div(class = "card-title", "Response data"),
          fileInput("resp_file", NULL,
                    accept = ".csv",
                    buttonLabel = "Browse CSV file",
                    placeholder = "No file selected"),
          fluidRow(
            column(4, textInput("resp_id_col", "Column holding each response's ID", placeholder = "e.g. id")),
            column(4, textInput("resp_time_col", "Column holding the time of each response", placeholder = "e.g. submitted_at")),
            column(4, checkboxInput("resp_strict", "Refuse a file with missing or unexpected columns (strict column check)", value = TRUE))
          ),
          actionButton("load_responses_btn", "Load responses", class = "btn-outline sf-secondary")
        ),
        tags$div(class = "card",
          tags$div(class = "card-title", "Loading responses collected elsewhere"),
          tags$p(class = "hint",
            "Responses can come from the exported surveyframe survey or from another tool (Microsoft Forms, Qualtrics, Google Forms, and similar). Export them to CSV, then:"),
          tags$ol(class = "hint", style = "margin: 0 0 12px; padding-left: 18px; line-height: 1.7",
            tags$li("Open the matching questionnaire on the Open Questionnaire screen. Its file carries the analysis plan, so it is still required."),
            tags$li("Make sure the CSV column names match the question IDs in that questionnaire. The blank CSV below has a header row with every column it expects."),
            tags$li("Browse the CSV above, set the respondent ID and time columns if present, then click Load responses.")
          ),
          downloadButton("download_sample_csv", "Download a blank CSV for this questionnaire", class = "btn-outline sf-secondary"),
          actionButton("load_sample_btn", "Or load the bundled demo", class = "btn-outline sf-secondary")
        ),
        uiOutput("responses_error"),
        uiOutput("responses_summary_card"),
        uiOutput("responses_amend_card")
      ),

      tags$div(id = "screen-quality", class = screen_class("quality"),
        tags$div(class = "screen-head", tags$h2(class = "screen-title", "Quality"),
          studio_next_primary("reliability", "Check reliability")),
        uiOutput("quality_gate"),
        # The chart first, then the tables it summarises.
        # Each chart takes its height only when it has something to draw
        # (see the renderPlot heights), where it left an empty 260 pixels.
        plotOutput("studio_quality_chart", height = "auto"),
        uiOutput("quality_output"),
        plotOutput("studio_missing_chart", height = "auto"),
        uiOutput("quality_amend_card")
      ),

      tags$div(id = "screen-reliability", class = screen_class("reliability"),
        tags$div(class = "screen-head", tags$h2(class = "screen-title", "Reliability and validity"),
          studio_next_primary("analysis", "Run the declared analyses")),
        uiOutput("reliability_gate"),
        uiOutput("reliability_output"),
        plotOutput("studio_reliability_chart", height = "300px")
      ),

      tags$div(id = "screen-analysis", class = screen_class("analysis"),
        tags$div(class = "screen-head", tags$h2(class = "screen-title", "Analyse"),
          studio_next_primary("export", "Interpret and report")),
        uiOutput("analysis_gate"),
        uiOutput("analysis_declared_plan"),
        uiOutput("analysis_results_row")
      ),

      tags$div(id = "screen-dashboard", class = screen_class("dashboard"),
        tags$div(class = "screen-head", tags$h2(class = "screen-title", "Explore")),
        uiOutput("dashboard_gate"),
        tags$div(class = "studio-tabs",
          radioButtons(
            "dashboard_view", NULL,
            choices = c("Overview", "Items", "Scales", "Data"),
            selected = "Overview",
            inline = TRUE
          )
        ),
        uiOutput("dash_filter_bar"),
        uiOutput("studio_dashboard_content")
      ),

      tags$div(id = "screen-export", class = screen_class("export"),
        # Report: 4 local tabs. Every pane stays in the page and is
        # only hidden, so a choice made in 1 survives a switch to another.
        # The .sframe download sits beside the title as "Download .sframe".
        tags$div(class = "screen-head",
          tags$h2(class = "screen-title", "Report"),
          tags$span(class = "screen-head-actions", uiOutput("export_sframe_ui", inline = TRUE),
            uiOutput("export_report_ui", inline = TRUE))),
        uiOutput("export_gate"),
        tags$div(class = "report-tabs", role = "tablist", `aria-label` = "Report",
          studio_report_tab("interpret", "Interpret", TRUE),
          studio_report_tab("configure", "Configure"),
          studio_report_tab("preview", "Report preview"),
          studio_report_tab("export", "Export report"),
          studio_report_tab("reproduce", "Reproduce and register")),
        studio_report_pane("interpret", TRUE,
          tags$div(class = "card",
            tags$div(class = "card-title", "Interpretations"),
            tags$p(class = "hint",
              "Read each result and write what it means; the right-hand column shows how the report reads it. Open Table and chart for the numbers behind it. The report prints your interpretation after the result. It goes into the report only, never into the questionnaire file."),
            tags$p(class = "hint sf-interp-saved",
              "Saved as you type, on this computer, and filled in again when this questionnaire opens. ",
              actionLink("interp_clear", "Clear saved interpretations")),
            uiOutput("export_interpretations_ui")
          )),
        # The options render_report() takes from a host.
        studio_report_pane("configure", FALSE,
          tags$div(class = "card",
            tags$div(class = "card-title", "Report options"),
            tags$div(class = "opt-row",
              textInput("rpt_title", "Title", placeholder = "Set the title in Survey settings"),
              textInput("rpt_authors", "Authors",
                        placeholder = "Set the authors in Survey settings")
            ),
            tags$div(class = "opt-row",
              shiny::radioButtons(
                "rpt_palette", "Chart theme",
                choices = c(
                  "Colour (on-screen reading)" = "web",
                  "Black and white (print and journal submission)" = "print"
                ),
                selected = "web"
              ),
              tags$div(tags$label(class = "control-label", "Code"),
                checkboxInput("rpt_show_code", "Show the R code for each result", value = TRUE))
            ),
            tags$p(class = "hint", id = "rpt_refs_note",
              "The report cites only the references the questionnaire records. Type @ in an interpretation to cite one. ",
              tags$a(href = "#", `data-tab` = "references", id = "rpt_manage_refs", "Manage references")),
            tags$div(class = "ref-style",
              selectInput("rpt_style", "Reference style",
                choices = sframe_studio_style_choices(sframe_studio_quarto_note()$ok), selected = "apa"),
              if (!sframe_studio_quarto_note()$ok)
                tags$p(class = "hint", id = "rpt_style_note", "Other reference styles need Quarto."),
              shiny::conditionalPanel("input.rpt_style == 'other'",
                fileInput("rpt_csl", "Style file (.csl)", accept = ".csl"),
                tags$a(href = "https://www.zotero.org/styles", target = "_blank",
                       rel = "noopener noreferrer", id = "rpt_style_find",
                       "Find a style at zotero.org/styles"))),
            # Standard is the report a student writes, Full every section, and
            # Custom any other mix; ticking a box moves the choice to Custom.
            radioButtons("rpt_preset", "Sections", inline = TRUE,
              choices = c("Standard" = "standard", "Full" = "full", "Custom" = "custom"),
              selected = "standard"),
            tags$p(class = "hint", id = "rpt_preset_hint",
              "Standard: the study and sample, descriptives, reliability, the results and the references. ",
              "Full adds the data checks, the codebook, the saved models and the appendices."),
            # In the report's order: the study, the data checks, the results
            # and References, then the appendices.
            tags$div(class = "opt-grid",
              checkboxInput("rpt_study", "Study: problem, sample, objectives and research questions", value = TRUE),
              checkboxInput("rpt_quality", "Quality report", value = FALSE),
              checkboxInput("rpt_missing", "Missing-data report", value = FALSE),
              checkboxInput("rpt_descriptives", "Descriptives", value = TRUE),
              checkboxInput("rpt_distributions", "Response distributions", value = FALSE),
              checkboxInput("rpt_reliability", "Reliability and validity", value = TRUE),
              checkboxInput("rpt_analysis", "Results of the declared analyses", value = TRUE),
              checkboxInput("rpt_references", "References", value = TRUE),
              checkboxInput("rpt_codebook", "Codebook", value = FALSE),
              checkboxInput("rpt_models", "Saved models and the R code that fits them", value = FALSE),
              checkboxInput("rpt_provenance", "Provenance: the hashes the report was built from", value = FALSE),
              checkboxInput("rpt_reproducibility", "Reproducibility: version, seed and amendments", value = FALSE)
            ),
            tags$details(class = "opt-more",
              tags$summary("More options: figures"),
              tags$div(class = "opt-row",
                numericInput("rpt_fig_width", "Figure width (inches)", value = NA, min = 1, step = 0.5),
                numericInput("rpt_fig_height", "Figure height (inches)", value = NA, min = 1, step = 0.5),
                numericInput("rpt_fig_dpi", "Resolution (dpi)", value = NA, min = 72, step = 50),
                selectInput("rpt_fig_format", "Figure format",
                  choices = c("Each engine's own" = "default", "PNG" = "png", "SVG" = "svg"))
              ),
              tags$p(class = "hint", "Empty fields keep each engine's own figure size and resolution.")
            )
          )),
        # The report as Configure sets it, built on request, since a render
        # takes up to a minute.
        studio_report_pane("preview", FALSE,
          tags$div(class = "card",
            tags$div(class = "card-title", "Report preview"),
            tags$p(class = "hint",
              "The report as HTML, with the options on Configure. Build it again after changing one."),
            tags$div(class = "preview-actions",
              actionButton("rpt_preview_btn", "Build preview", class = "btn-primary sf-primary"),
              uiOutput("rpt_preview_status", inline = TRUE)),
            uiOutput("rpt_preview_frame")
          )),
        studio_report_pane("export", FALSE,
          tags$div(class = "card",
            tags$div(class = "card-title", "Finished report"),
            uiOutput("export_engine_note"),
            shiny::radioButtons("rpt_format", "Format",
              choices = sframe_studio_report_formats(sframe_studio_quarto_note()$ok),
              # Word where Quarto can write it, since most readers edit it.
              selected = if (sframe_studio_quarto_note()$ok) "docx" else "html"),
            tags$p(class = "hint",
              "The survey file and the Google Sheets collector are on the Collect screen.")
          )),
        studio_report_pane("reproduce", FALSE,
          tags$div(class = "card",
            tags$div(class = "card-title", "Reproducible source"),
            tags$p(class = "hint",
              "A folder holding report.qmd, the .sframe file, the responses, the references and their style, the results record and a manifest, which lists every file with its checksum. Open report.qmd in RStudio or Positron and render it: it recomputes every number from the folder's files and checks them. Writing the folder needs no Quarto, and it uses the options on Configure."),
            uiOutput("export_source_ui")
          ),
          tags$div(class = "card",
            tags$div(class = "card-title", "Before you register"),
            uiOutput("plan_todo_ui")
          ),
          tags$div(class = "card",
            tags$div(class = "card-title", "Registration answers"),
            tags$p(class = "hint",
              "The study, the plan and the preregistration fields written as answers to a registry's questions, in its order, to paste into its form. Where the form offers options, choose the one that fits the answer, and write any answer that reads Not specified. The .sframe file is the same whichever registry you choose. Attach it and the pre-analysis plan when you register, so a reader can check the hash."),
            shiny::selectInput("reg_registry", "Registry",
              choices = c("OSF Preregistration" = "osf", "AsPredicted" = "aspredicted",
                          "Any other registry or an ethics application" = "generic"),
              selected = "osf"),
            uiOutput("export_registration_ui")
          ))
      )
    )
  )
)

# What a screen with nothing to show yet says, with a link to each next
# stage, so the researcher is never left on an empty screen.
studio_stage_labels <- c(design = "Design", open = "Open Questionnaire",
                         collect = "Collect", responses = "Responses")
# `primary` names the 1 recommended next step, filled, and the others stay
# secondary.
studio_next_stage <- function(message, tabs, primary = NULL) {
  tags$div(class = "card next-stage",
    tags$p(message),
    tags$p(class = "next-stage-links", tags$span(class = "hint", "Next:"),
      lapply(tabs, function(tab) {
        tags$a(href = "#", `data-tab` = tab,
               class = if (identical(tab, primary)) "btn btn-primary sf-primary"
                       else "btn btn-outline sf-secondary",
               studio_stage_labels[[tab]])
      })))
}
# Open Questionnaire first and filled, since a demo or a saved file is the
# quickest route, with Design beside it.
no_instrument_next <- function(what) {
  studio_next_stage(paste("No questionnaire is open. Open a file, or design",
                          "one, to", paste0(what, ".")), c("open", "design"),
                    primary = "open")
}
# Collect first and filled, since it is the next stage in order, with
# Responses beside it for a file collected elsewhere.
no_responses_next <- function(what) {
  studio_next_stage(paste("No responses are loaded. Collect them, or upload",
                          "a file of responses, to", paste0(what, ".")),
                    c("collect", "responses"), primary = "collect")
}

server <- function(input, output, session) {
  rv <- reactiveValues(
    builder = initial_builder,
    instrument = INITIAL_INSTRUMENT,
    responses = INITIAL_RESPONSES,
    active_screen = initial_tab,
    # Where the open instrument came from: "r", "file", "design", or the
    # message of a failed check.
    open_verification = if (is.null(INITIAL_INSTRUMENT)) NULL else "r",
    # The instruments from before and after each Drop from scale recorded
    # in this session, keyed by the amendment's new hash, for Put back.
    drops = list()
  )

  set_builder_state <- function(state) {
    rv$builder <- state
    invisible(state)
  }

  if (!is.null(INITIAL_RESPONSES) && !is.data.frame(INITIAL_RESPONSES) &&
      !is.null(rv$instrument)) {
    tryCatch({
      rv$responses <- read_responses(INITIAL_RESPONSES, rv$instrument)
    }, error = function(e) NULL)
  }

  switch_tab <- function(tab) {
    session$sendCustomMessage("surveyframe-switch-tab", tab)
  }

  observeEvent(input$current_tab, {
    rv$active_screen <- input$current_tab
  }, ignoreInit = TRUE)

  sync_builder_inputs <- function(state) {
    updateTextInput(session, "draft_title", value = state$meta$title %||% "Untitled Survey")
    updateTextInput(session, "draft_version", value = state$meta$version %||% "0.1.0")
    updateTextAreaInput(session, "draft_description", value = state$meta$description %||% "")
    updateTextInput(session, "draft_authors", value = format_value(state$meta$authors))
    updateTextInput(session, "draft_languages", value = format_value(state$meta$languages))
  }

  builder_meta <- reactive({
    # Design now happens in the SurveyBuilder; the studio Build screen was
    # removed. Meta comes from the loaded instrument (rv$builder$meta); the
    # draft_* inputs no longer exist, so each field falls back to it.
    m <- rv$builder$meta %||% list()
    languages <- parse_csv(input$draft_languages %||% "")
    list(
      title = trimws(input$draft_title %||% m$title %||% "Untitled Survey"),
      version = trimws(input$draft_version %||% m$version %||% "0.1.0"),
      description = trim_or_null(input$draft_description) %||% (m$description %||% NULL),
      authors = {
        values <- parse_csv(input$draft_authors %||% "")
        if (length(values) == 0) (m$authors %||% NULL) else values
      },
      languages = if (length(languages) == 0) (m$languages %||% "en") else languages,
      # Carried from the loaded file. Without it the draft is stamped with the
      # time of the edit and an untouched file no longer matches its hash.
      created_at = m$created_at
    )
  })

  draft_result <- reactive({
    builder_validate_draft(
      meta = builder_meta(),
      choices = rv$builder$choices,
      items = rv$builder$items,
      scales = rv$builder$scales,
      branching = rv$builder$branching,
      checks = rv$builder$checks,
      analysis_plan = rv$builder$analysis_plan %||% list(),
      models = rv$builder$models %||% list(),
      render = rv$builder$render %||% list(),
      amendments = rv$builder$amendments %||% list(),
      designs = rv$builder$designs %||% list(),
      references = rv$builder$references %||% list(),
      study = rv$builder$study,
      origin = rv$builder$origin
    )
  })

  observe({
    if (draft_result()$valid) {
      rv$instrument <- draft_result()$instrument
    }
  })

  observe({
    choice_ids <- vapply(rv$builder$choices, function(choice) choice$id, character(1))
    updateSelectInput(
      session,
      "item_choice_set",
      choices = optional_choices(choice_ids),
      selected = if ((input$item_choice_set %||% "") %in% c("", choice_ids)) input$item_choice_set else ""
    )
    updateSelectInput(session, "remove_choice_id", choices = optional_choices(choice_ids, "(Select one)"))
  })

  observe({
    item_ids <- vapply(rv$builder$items, function(item) item$id, character(1))
    updateSelectInput(session, "remove_item_id", choices = optional_choices(item_ids, "(Select one)"))
    updateCheckboxGroupInput(
      session,
      "scale_items",
      choices = stats::setNames(item_ids, item_ids),
      selected = intersect(input$scale_items %||% character(0), item_ids)
    )
    current_scale_items <- intersect(input$scale_items %||% character(0), item_ids)
    updateCheckboxGroupInput(
      session,
      "scale_reverse_items",
      choices = stats::setNames(current_scale_items, current_scale_items),
      selected = intersect(input$scale_reverse_items %||% character(0), current_scale_items)
    )
    updateSelectInput(session, "branch_item_id", choices = optional_choices(item_ids, "(Select one)"))
    updateSelectInput(session, "branch_depends_on", choices = optional_choices(item_ids, "(Select one)"))
    branch_labels <- if (length(rv$builder$branching) == 0) {
      character(0)
    } else {
      vapply(
        rv$builder$branching,
        function(rule) paste(rule$item_id, rule$action, "when", rule$depends_on, rule$operator, format_value(rule$value)),
        character(1)
      )
    }
    branch_keys <- if (length(rv$builder$branching) == 0) character(0) else seq_along(rv$builder$branching)
    updateSelectInput(session, "remove_branch_key",
                      choices = c(stats::setNames("", "(Select one)"), stats::setNames(as.character(branch_keys), branch_labels)))
    updateSelectInput(session, "check_item_id", choices = optional_choices(item_ids, "(Select one)"))
  })

  observe({
    scale_ids <- vapply(rv$builder$scales, function(scale) scale$id, character(1))
    updateSelectInput(session, "remove_scale_id", choices = optional_choices(scale_ids, "(Select one)"))
  })

  observe({
    check_ids <- vapply(rv$builder$checks, function(check) check$id, character(1))
    updateSelectInput(session, "remove_check_id", choices = optional_choices(check_ids, "(Select one)"))
  })

  session$onFlushed(function() {
    session$sendCustomMessage("surveyframe-launch-tab",
                              shiny::isolate(rv$active_screen %||% initial_tab))
  }, once = TRUE)

  observeEvent(input$new_survey_btn, {
    rv$builder <- builder_empty_state()
    rv$instrument <- NULL
    rv$responses <- NULL
    sync_builder_inputs(rv$builder)
    showNotification("Cleared the loaded questionnaire.", type = "message")
    switch_tab("open")
  })

  observeEvent(input$go_preview_btn, {
    switch_tab("preview")
  })

  observeEvent(input$add_choice_btn, {
    choice_id <- trim_or_null(input$choice_id)
    values <- parse_choice_values(input$choice_values)
    labels <- parse_lines(input$choice_labels)

    if (is.null(choice_id)) {
      showNotification("Answer option set ID is required.", type = "error")
      return()
    }
    if (length(values) == 0 || length(labels) == 0) {
      showNotification("Enter at least one value and label.", type = "error")
      return()
    }
    if (length(values) != length(labels)) {
      showNotification("Answer option values and labels must have the same length.", type = "error")
      return()
    }

    choice <- sframe_choice_set(
      id = choice_id,
      values = values,
      labels = labels,
      allow_other = isTRUE(input$choice_allow_other),
      randomise = isTRUE(input$choice_randomise)
    )
    existing <- choice_id %in% vapply(rv$builder$choices, function(x) x$id, character(1))
    state <- rv$builder
    state$choices <- upsert_component(state$choices, choice)
    set_builder_state(state)
    showNotification(
      if (existing) "Answer option set updated." else "Answer option set added.",
      type = "message"
    )
  })

  observeEvent(input$remove_choice_btn, {
    choice_id <- trim_or_null(input$remove_choice_id)
    if (is.null(choice_id)) {
      return()
    }
    in_use <- vapply(rv$builder$items, function(item) identical(item$choice_set, choice_id), logical(1))
    if (any(in_use)) {
      showNotification("That answer option set is still used by one or more questions.", type = "error")
      return()
    }
    state <- rv$builder
    state$choices <- remove_component(state$choices, choice_id)
    set_builder_state(state)
    showNotification("Answer option set deleted.", type = "message")
  })

  observeEvent(input$add_item_btn, {
    item_id <- trim_or_null(input$item_id)
    item_label <- trim_or_null(input$item_label)
    item_type <- input$item_type %||% "text"
    choice_set <- trim_or_null(input$item_choice_set)

    if (is.null(item_id) || is.null(item_label)) {
      showNotification("Question ID and question text are required.", type = "error")
      return()
    }
    if (item_type %in% c("single_choice", "multiple_choice", "likert") && is.null(choice_set)) {
      showNotification("Closed questions need an answer option set.", type = "error")
      return()
    }

    edits <- list(
      id = item_id,
      label = item_label,
      type = item_type,
      required = isTRUE(input$item_required),
      choice_set = if (item_type %in% c("single_choice", "multiple_choice", "likert")) choice_set else NULL,
      help = trim_or_null(input$item_help),
      placeholder = if (item_type %in% c("text", "textarea")) trim_or_null(input$item_placeholder) else NULL
    )

    ids <- vapply(rv$builder$items, function(x) x$id, character(1))
    existing <- item_id %in% ids
    # An edit applies the form's fields to the item already there, so reverse
    # coding, scale membership, the page and type settings survive it.
    item <- if (existing) {
      sframe_builder_update_item(rv$builder$items[[match(item_id, ids)]], edits)
    } else {
      sframe_builder_as_item(edits)
    }
    state <- rv$builder
    state$items <- upsert_component(state$items, item)
    set_builder_state(state)
    showNotification(if (existing) "Item updated." else "Item added.", type = "message")
  })

  observeEvent(input$remove_item_btn, {
    item_id <- trim_or_null(input$remove_item_id)
    if (is.null(item_id)) {
      return()
    }
    rv$builder <- drop_item_from_builder(rv$builder, item_id)
    showNotification("Item deleted. Related scale membership, branching, and checks were updated.", type = "message")
  })

  observeEvent(input$add_scale_btn, {
    scale_id <- trim_or_null(input$scale_id)
    scale_label <- trim_or_null(input$scale_label)
    scale_items <- input$scale_items %||% character(0)
    min_valid <- suppressWarnings(as.integer(input$scale_min_valid))

    if (is.null(scale_id) || is.null(scale_label)) {
      showNotification("Scale ID and label are required.", type = "error")
      return()
    }
    if (length(scale_items) == 0) {
      showNotification("Select at least one item for the scale.", type = "error")
      return()
    }
    if (is.na(min_valid) || min_valid < 1) {
      min_valid <- NULL
    }
    if (!is.null(min_valid) && min_valid > length(scale_items)) {
      showNotification("Minimum valid items must be less than or equal to the number of scale items.", type = "error")
      return()
    }

    scale <- sframe_scale(
      id = scale_id,
      label = scale_label,
      items = scale_items,
      method = input$scale_method %||% "mean",
      min_valid = min_valid,
      reverse_items = input$scale_reverse_items %||% NULL
    )
    existing <- scale_id %in% vapply(rv$builder$scales, function(x) x$id, character(1))
    state <- rv$builder
    state$scales <- upsert_component(state$scales, scale)
    set_builder_state(state)
    showNotification(if (existing) "Scale updated." else "Scale added.", type = "message")
  })

  observeEvent(input$remove_scale_btn, {
    scale_id <- trim_or_null(input$remove_scale_id)
    if (is.null(scale_id)) {
      return()
    }
    state <- rv$builder
    state$scales <- remove_component(state$scales, scale_id)
    set_builder_state(state)
    showNotification("Scale deleted.", type = "message")
  })

  observeEvent(input$add_branch_btn, {
    target <- trim_or_null(input$branch_item_id)
    depends_on <- trim_or_null(input$branch_depends_on)
    operator <- input$branch_operator %||% "=="
    value <- parse_branch_value(input$branch_value, operator)

    if (is.null(target) || is.null(depends_on)) {
      showNotification("Select both a target item and a controlling item.", type = "error")
      return()
    }
    if (identical(target, depends_on)) {
      showNotification("Choose a different controlling item for this branching rule.", type = "error")
      return()
    }
    if (is.null(value)) {
      showNotification("Enter a match value for the branching rule.", type = "error")
      return()
    }

    rule <- sframe_branch(
      item_id = target,
      depends_on = depends_on,
      operator = operator,
      value = value,
      action = input$branch_action %||% "show"
    )

    branch_key <- paste(target, depends_on, operator, input$branch_action %||% "show", sep = "|")
    existing_keys <- if (length(rv$builder$branching) == 0) {
      character(0)
    } else {
      vapply(rv$builder$branching, function(x) {
        paste(x$item_id, x$depends_on, x$operator, x$action, sep = "|")
      }, character(1))
    }

    if (branch_key %in% existing_keys) {
      idx <- match(branch_key, existing_keys)
      state <- rv$builder
      state$branching[[idx]] <- rule
      set_builder_state(state)
      showNotification("Branching rule updated.", type = "message")
    } else {
      state <- rv$builder
      state$branching <- c(state$branching, list(rule))
      set_builder_state(state)
      showNotification("Branching rule added.", type = "message")
    }
  })

  observeEvent(input$remove_branch_btn, {
    branch_key <- suppressWarnings(as.integer(input$remove_branch_key %||% NA))
    if (is.na(branch_key) || branch_key < 1 || branch_key > length(rv$builder$branching)) {
      return()
    }
    state <- rv$builder
    state$branching <- state$branching[-branch_key]
    set_builder_state(state)
    showNotification("Branching rule deleted.", type = "message")
  })

  observeEvent(input$add_check_btn, {
    check_id <- trim_or_null(input$check_id)
    item_id <- trim_or_null(input$check_item_id)
    check_type <- input$check_type %||% "attention"
    pass_values <- parse_check_values(input$check_pass_values)

    if (is.null(check_id) || is.null(item_id)) {
      showNotification("Check ID and the question it checks are required.", type = "error")
      return()
    }
    if (check_type %in% c("attention", "instructional") && is.null(pass_values)) {
      showNotification("Enter at least one pass value for this check.", type = "error")
      return()
    }

    check <- sframe_attention_check(
      id = check_id,
      item_id = item_id,
      type = check_type,
      pass_values = pass_values,
      fail_action = input$check_fail_action %||% "flag",
      label = trim_or_null(input$check_label),
      notes = trim_or_null(input$check_notes)
    )

    existing <- check_id %in% vapply(rv$builder$checks, function(x) x$id, character(1))
    state <- rv$builder
    state$checks <- upsert_component(state$checks, check)
    set_builder_state(state)
    showNotification(if (existing) "Check updated." else "Check added.", type = "message")
  })

  observeEvent(input$remove_check_btn, {
    check_id <- trim_or_null(input$remove_check_id)
    if (is.null(check_id)) {
      return()
    }
    state <- rv$builder
    state$checks <- remove_component(state$checks, check_id)
    set_builder_state(state)
    showNotification("Check deleted.", type = "message")
  })

  observeEvent(input$instr_file, {
    req(input$instr_file)
    tryCatch({
      path <- sframe_validate_upload(input$instr_file, "sframe")
      loaded <- read_sframe(path)
      rv$builder <- builder_state_from_instrument(loaded)
      rv$instrument <- loaded
      rv$responses <- NULL
      rv$open_verification <- "file"
      sync_builder_inputs(rv$builder)
      showNotification("Questionnaire loaded. Showing the survey in Design, to try as respondents will.", type = "message")
      switch_tab("preview")
    }, error = function(e) {
      msg <- studio_open_error_message(e, input$instr_file)
      rv$open_verification <- msg
      showNotification(msg, type = "error")
    })
  })

  # -- Design -----------------------------------------------------------------
  # The builder on the Design screen is sent the open instrument whenever it
  # changes. A change that is the builder's own save is not sent back.
  # An instrument Studio cannot write as it is is not sent, and the reason
  # shows above the builder.
  design_from_builder <- FALSE
  design_out <- reactive(sframe_studio_sframe_text(rv$instrument))
  observe({
    out <- design_out()
    from_builder <- design_from_builder
    design_from_builder <<- FALSE
    session$sendCustomMessage("surveyframe-design-sframe",
      list(text = out$text, problem = out$problem, from_builder = from_builder))
  })

  # A save in the builder is read and checked as a file would be, and
  # becomes the open instrument, as an opened file does. Loaded responses
  # stay while their item ids and choice codes still fit, and are cleared
  # with a message naming what changed when they do not.
  # The Plan dialog's How many respondents?, answered in R.
  observeEvent(input$builder_sample_size, {
    q <- input$builder_sample_size
    num <- function(x, d) { x <- suppressWarnings(as.numeric(x)); if (length(x) == 1 && is.finite(x)) x else d }
    res <- tryCatch(sframe_sample_size_for_method(
      as.character(q$method %||% ""), effect = num(q$effect, NULL), power = num(q$power, 0.8),
      alpha = num(q$alpha, 0.05), groups = as.integer(num(q$groups, 2)), predictors = as.integer(num(q$predictors, 1))),
      error = function(e) list(supported = FALSE, message = conditionMessage(e)))
    session$sendCustomMessage("surveyframe-sample-size", res)
  })

  observeEvent(input$builder_sframe, {
    if (!is.null(design_out()$problem)) {
      session$sendCustomMessage("surveyframe-design-saved",
        list(ok = FALSE, message = design_out()$problem))
      return()
    }
    tryCatch({
      # The builder carries the log it was sent, so changed content reads
      # with a log that does not end at it, until the dialog records it.
      loaded <- suppressWarnings(read_sframe(text = input$builder_sframe),
                                 classes = "sframe_amendment_warning")
      # An instrument with a history (read from a file, or amended) that
      # changed goes through the amendment dialog. Studio keeps the
      # open instrument as the version before.
      before <- rv$instrument
      tracked <- !is.null(before) &&
        (!is.null(attr(before, "sframe_origin")) || length(before$amendments) > 0)
      # A plan change once responses are loaded is a design amendment too,
      # with the blocks it changed in the deviation report.
      plan_report <- if (!is.null(before) && !is.null(rv$responses))
        sframe_studio_plan_change_report(before, loaded)
      tracked <- tracked || !is.null(plan_report)
      if (tracked && !identical(sframe_content_hash(loaded), sframe_content_hash(before))) {
        amend_dlg$open(before, loaded,
          start_label = if (is.null(plan_report)) "Saved from Design. The open questionnaire is the version before."
            else "The plan changed after the responses were loaded, so this is a design amendment.",
          defaults = if (is.null(plan_report)) list() else
            list(reason_code = "model_respecification", deviation_report = plan_report),
          allow_new = TRUE,
          on_apply = function(new, how) {
            # Sent back to the builder, so it holds the log and version.
            design_from_builder <<- FALSE
            msg <- studio_apply_amended(new, how)
            rv$open_verification <- "design"
            session$sendCustomMessage("surveyframe-design-saved",
              list(ok = TRUE, message = msg))
          },
          on_cancel = function() {
            session$sendCustomMessage("surveyframe-design-saved",
              list(ok = FALSE, message = "Nothing was saved. The changes are still in Design."))
          })
        return(invisible(NULL))
      }
      design_from_builder <<- TRUE
      rv$builder <- builder_state_from_instrument(loaded)
      cleared <- if (!is.null(rv$responses) && !is.null(rv$instrument))
        sframe_studio_response_change(rv$instrument, loaded)
      rv$instrument <- loaded
      if (!is.null(cleared)) {
        rv$responses <- NULL
        showNotification(cleared, type = "warning", duration = 12)
      }
      rv$open_verification <- "design"
      sync_builder_inputs(rv$builder)
      session$sendCustomMessage("surveyframe-design-saved",
        list(ok = TRUE, message = "Saved to Studio as the open questionnaire."))
    }, error = function(e) {
      design_from_builder <<- FALSE
      session$sendCustomMessage("surveyframe-design-saved",
        list(ok = FALSE, message = paste("Studio could not open it:", conditionMessage(e))))
    })
  })

  output$design_status <- renderUI({
    ins <- rv$instrument
    problem <- design_out()$problem
    if (!is.null(problem)) {
      tags$div(class = "plan-msg", problem)
    } else if (is.null(ins)) {
      # Short, so the head stays 1 row with Save to Studio at 1280 px.
      tags$p(class = "hint", "No questionnaire open. Build one here or open a file.")
    } else {
      warn <- tryCatch(sframe_ahp_limit_notes(ins), error = function(e) character(0))
      tagList(
        tags$p(class = "hint", paste0(
          "Editing: ", ins$meta$title %||% "Untitled", " (",
          ins$meta$version %||% "", ")")),
        if (length(warn)) tags$div(class = "plan-msg", id = "design_ahp_warning", warn[1]))
    }
  })

  # -- Collect ----------------------------------------------------------------
  output$collect_gate <- renderUI({
    if (is.null(rv$instrument)) {
      no_instrument_next("collect responses for it")
    }
  })

  # The collector URL an instrument already carries fills step 2.
  observeEvent(rv$instrument, {
    updateTextInput(session, "collect_endpoint",
                    value = rv$instrument$render$google_sheets_endpoint %||% "")
  })

  # The sheet given in step 1 is the one the Responses screen reads.
  observeEvent(input$collect_sheet_url, {
    if (nzchar(trimws(input$collect_sheet_url))) {
      updateTextInput(session, "sheet_url", value = trimws(input$collect_sheet_url))
    }
  }, ignoreInit = TRUE)

  collect_file_stem <- function() {
    gsub("[^a-zA-Z0-9]", "_", rv$instrument$meta$title %||% "survey")
  }

  output$collect_survey_dl <- downloadHandler(
    filename = function() paste0(collect_file_stem(), ".html"),
    content = function(file) {
      req(rv$instrument)
      endpoint <- trimws(input$collect_endpoint %||% "")
      tmp <- tempfile(fileext = ".html")
      export_survey(rv$instrument, output_path = tmp, open = FALSE,
                    endpoint_url = if (nzchar(endpoint)) endpoint else NULL,
                    overwrite = TRUE)
      file.copy(tmp, file, overwrite = TRUE)
    }
  )

  output$collect_gs_dl <- downloadHandler(
    filename = function() paste0(collect_file_stem(), "_collector.gs"),
    content = function(file) {
      req(rv$instrument)
      dir <- tempfile("collector")
      dir.create(dir)
      path <- export_google_sheet(rv$instrument, trimws(input$collect_sheet_url %||% ""),
                                  output_dir = dir)
      file.copy(path, file, overwrite = TRUE)
    }
  )

  # -- References -------------------------------------------------------------
  # Edits rv$builder$references, which the draft sync composes into the open
  # instrument, so a reference added here is in everything exported.
  # The open instrument's references, for the citation picker in the page.
  observe({
    ins <- rv$instrument
    refs <- if (is.null(ins)) list() else unname(ins$references %||% list())
    known <- unname(vapply(.sframe_citations, function(c) c$key, character(1)))
    own <- vapply(refs, function(r) as.character(r$id %||% "")[1], character(1))
    # The works the report cites by itself, so the Interpret tab's reading
    # shows [@r_core] as the report does; the picker still lists only the
    # questionnaire's own.
    builtin <- Filter(Negate(is.null), lapply(setdiff(known, own), sframe_builtin_reference))
    session$sendCustomMessage("studio-refs", list(
      refs = lapply(refs, unclass),
      known = known,
      builtin = lapply(builtin, unclass)))
  })

  refs_targets <- reactive({
    ins <- rv$instrument
    if (is.null(ins)) return(character(0))
    ids <- function(x) vapply(x %||% list(), function(c) as.character(c$id)[1], character(1))
    items <- Filter(function(i) !(i$type %in% c("section_break", "text_block")), ins$items %||% list())
    # A block's hypotheses and the study are targets only once they are
    # written, as validate_sframe() requires.
    hyp <- ids(Filter(function(b) any(c("Null hypothesis (H0)", "Alternative hypothesis (H1)") %in%
      names(sframe_plan_declaration(b))), ins$analysis_plan %||% list()))
    c("The questionnaire as a whole" = "instrument",
      stats::setNames(paste0("item:", ids(items)), paste("Item:", ids(items))),
      stats::setNames(paste0("scale:", ids(ins$scales)), paste("Scale:", ids(ins$scales))),
      stats::setNames(paste0("plan:", ids(ins$analysis_plan)), paste("Plan:", ids(ins$analysis_plan))),
      stats::setNames(paste0("model:", ids(ins$models)), paste("Model:", ids(ins$models))),
      stats::setNames(paste0("hypothesis:", hyp), paste("Hypotheses:", hyp)),
      if (!is.null(ins$study)) c("The study (problem, objectives, sampling)" = "study"))
  })

  observe({
    updateSelectizeInput(session, "refs_cited_by", choices = refs_targets(), server = FALSE)
    refs <- rv$builder$references %||% list()
    keys <- vapply(refs, function(r) r$id, character(1))
    shown <- vapply(refs, function(r) paste0(r$id, ": ", studio_ref_short(r)), character(1))
    updateSelectizeInput(session, "refs_remove_id", choices = stats::setNames(keys, shown),
                         selected = character(0), server = FALSE)
  })

  output$refs_remove_note <- renderUI({
    if (length(rv$builder$references %||% list())) return(NULL)
    tags$p(class = "hint", paste(
      "Nothing to remove: no reference has been added to this questionnaire.",
      "The works cited automatically follow from the software and the planned",
      "methods, so they stay."))
  })

  # The Add button names where the reference goes, from "Where is this
  # source used?": "Add to the
  # questionnaire", "Add to Hypotheses: RQ3" or "Add to 3 places".
  observe({
    picked <- input$refs_cited_by %||% character(0)
    targets <- refs_targets()
    label <- if (!length(picked)) "Add to the questionnaire" else if (length(picked) == 1) {
      shown <- names(targets)[match(picked, targets)]
      if (is.na(shown) || identical(picked, "instrument")) "Add to the questionnaire" else paste("Add to", shown)
    } else paste("Add to", length(picked), "places")
    updateActionButton(session, "refs_add_btn", label = label)
  })

  output$refs_gate <- renderUI({
    if (is.null(rv$instrument)) {
      no_instrument_next("manage its references")
    }
  })

  output$refs_table <- renderUI({
    refs <- rv$builder$references %||% list()
    rows <- lapply(refs, function(r) {
      tags$tr(
        tags$td(tags$code(paste0("[@", r$id, "]"))),
        tags$td(paste0(studio_ref_short(r), ". ", r$title %||% "")),
        tags$td(paste(r$cited_by %||% "instrument", collapse = ", "))
      )
    })
    tagList(
      table_card("References in this questionnaire", c("Cite as", "Reference", "Cited by"), rows,
                 "None added yet. Add one below to cite it in an interpretation, the study or a research question.",
                 wide = TRUE),
      tags$p(class = "hint", paste(
        "To cite a work in an interpretation, the study or a research question,",
        "write its key in square brackets, as in the Cite as column, such as",
        "[@field_2018]. The report turns it into (Field, 2018) and lists the work.")))
  })

  output$refs_auto <- renderUI({
    # The works the report cites without being added: surveyframe, R and
    # each planned method's reference, so this screen shows every work the
    # report will list.
    auto <- tryCatch(sframe_auto_references(rv$instrument), error = function(e) NULL)
    auto_rows <- if (is.data.frame(auto)) lapply(seq_len(nrow(auto)), function(i) {
      tags$tr(
        tags$td(tags$code(paste0("[@", auto$key[i], "]"))),
        tags$td(HTML(gsub("\\*([^*]+)\\*", "<em>\\1</em>", htmltools::htmlEscape(auto$apa[i])))),
        tags$td(auto$cited_for[i]))
    }) else list()
    table_card("Cited automatically", c("Cite as", "Reference", "Cited for"), auto_rows,
               "Open a questionnaire to see the works its report cites.", wide = TRUE)
  })

  observeEvent(input$refs_add_btn, {
    req(rv$instrument)
    text <- input$refs_bibtex %||% ""
    if (!nzchar(trimws(text))) {
      showNotification("Paste a BibTeX entry first.", type = "error")
      return()
    }
    cited <- input$refs_cited_by
    if (!length(cited)) cited <- "instrument"
    tryCatch({
      found <- read_bibtex(text = text, cited_by = cited)
      if (!length(found)) stop("No BibTeX entry was found in that text.")
      current <- rv$builder$references %||% list()
      clash <- intersect(names(found), vapply(current, function(r) r$id, character(1)))
      if (length(clash)) stop("A reference with key ", paste(clash, collapse = ", "), " is already here.")
      state <- rv$builder
      state$references <- c(current, unname(found))
      set_builder_state(state)
      updateTextAreaInput(session, "refs_bibtex", value = "")
      showNotification(sprintf("%d reference%s added.", length(found),
                               if (length(found) == 1) "" else "s"), type = "message")
    }, error = function(e) showNotification(conditionMessage(e), type = "error"))
  })

  observeEvent(input$refs_remove_btn, {
    key <- input$refs_remove_id %||% ""
    if (!nzchar(key)) {
      showNotification(if (length(rv$builder$references %||% list()))
        "Choose the reference to remove first." else
        "No reference has been added, so there is nothing to remove.", type = "warning")
      return()
    }
    state <- rv$builder
    state$references <- Filter(function(r) !identical(r$id, key), state$references %||% list())
    set_builder_state(state)
    showNotification(paste("Removed", key), type = "message")
  })

  output$amend_gate <- renderUI({
    if (is.null(rv$instrument)) {
      studio_next_stage(paste(
        "Open the questionnaire to amend first. It becomes the version",
        "before the amendment."), c("open", "design"), primary = "open")
    }
  })

  # The 1 amendment dialog. Every start opens it, and it
  # hands back the instrument to make the open one.
  amend_dlg <- sframe_studio_amend_server("amend_dlg")

  # The amended or new instrument becomes the open one, as a save does.
  # Responses stay while their columns still fit.
  studio_apply_amended <- function(new, how, notify_builder = TRUE) {
    cleared <- if (!is.null(rv$responses) && !is.null(rv$instrument))
      sframe_studio_response_change(rv$instrument, new)
    rv$builder <- builder_state_from_instrument(new)
    rv$instrument <- new
    if (!is.null(cleared)) {
      rv$responses <- NULL
      showNotification(cleared, type = "warning", duration = 12)
    }
    sync_builder_inputs(rv$builder)
    msg <- if (identical(how, "amendment")) {
      n <- length(new$amendments)
      sprintf("Amendment %d recorded. Version %s. Export the .sframe to keep it on disk.",
              n, new$meta$version %||% "")
    } else {
      sprintf("Saved as a new questionnaire, version %s, with no amendment log.",
              new$meta$version %||% "")
    }
    showNotification(msg, type = "message", duration = 8)
    msg
  }

  # Quality and Responses: a bot removal or a data correction changes the
  # responses, not the instrument, and is recorded as a pipeline amendment
  # through the same dialog, so the log says what was done to the data.
  studio_data_amend_card <- function(button, lead) {
    if (is.null(rv$instrument) || is.null(rv$responses)) return(NULL)
    tags$div(class = "card",
      tags$div(class = "card-title", "Record a change to the data"),
      tags$p(class = "hint", lead),
      actionButton(button, "Record as amendment", class = "btn-outline sf-secondary"))
  }
  output$quality_amend_card <- renderUI(studio_data_amend_card("quality_amend_btn",
    "Removed bot or fraudulent responses after this check? Record what was removed and why, so the report discloses it."))
  output$responses_amend_card <- renderUI(studio_data_amend_card("responses_amend_btn",
    "Corrected or removed responses before loading them? Record what changed and why, so the report discloses it."))
  studio_open_data_amend <- function(code, label) {
    req(rv$instrument)
    amend_dlg$open(rv$instrument, rv$instrument, start_label = label,
      defaults = list(reason_code = code),
      on_apply = function(new, how) studio_apply_amended(new, how))
  }
  observeEvent(input$quality_amend_btn, studio_open_data_amend("bot_removal",
    "The responses change and the questionnaire does not. Say which responses were removed and why."))
  observeEvent(input$responses_amend_btn, studio_open_data_amend("data_correction",
    "The responses change and the questionnaire does not. Say which responses were corrected or removed and why."))

  observeEvent(input$amend_edit_design, {
    session$sendCustomMessage("surveyframe-switch-tab", "design")
  })

  observeEvent(input$amend_revised_file, {
    req(input$amend_revised_file, rv$instrument)
    tryCatch({
      path <- sframe_validate_upload(input$amend_revised_file, "sframe")
      rev <- suppressWarnings(read_sframe(path), classes = "sframe_amendment_warning")
      amend_dlg$open(rv$instrument, rev,
        start_label = paste0("Imported from ", input$amend_revised_file$name,
                             ". The open questionnaire is the version before."),
        on_apply = function(new, how) studio_apply_amended(new, how))
    }, error = function(e) {
      showNotification(paste("Error:", conditionMessage(e)), type = "error")
    })
  })

  output$amendment_version_line <- renderUI({
    req(rv$instrument)
    tags$p(class = "amend-version", id = "amend_version_line",
           paste0("Version ", sframe_studio_version_label(rv$instrument), "."))
  })

  output$amendment_log_table <- shiny::renderTable({
    req(rv$instrument)
    sframe_studio_amendment_history(rv$instrument) %||%
      data.frame(Status = "No amendments recorded yet.")
  })

  observeEvent(input$load_responses_btn, {
    req(input$resp_file, rv$instrument)
    id_col <- trim_or_null(input$resp_id_col)
    time_col <- trim_or_null(input$resp_time_col)
    tryCatch({
      path <- sframe_validate_upload(input$resp_file, "csv")
      rv$responses <- read_responses(
        x = path,
        instrument = rv$instrument,
        respondent_id = id_col,
        submitted_at = time_col,
        strict = isTRUE(input$resp_strict)
      )
      rv$responses_error <- NULL
      showNotification(paste(nrow(rv$responses), "responses loaded."), type = "message")
      switch_tab("quality")
    }, error = function(e) {
      # The reason stays on the panel until the next load: a notification
      # alone was gone in seconds, before a long column list could be read.
      rv$responses_error <- conditionMessage(e)
      showNotification(paste("Error:", conditionMessage(e)), type = "error")
    })
  })

  observeEvent(input$load_sheet_btn, {
    req(rv$instrument)
    sheet <- trim_or_null(input$sheet_url)
    if (is.null(sheet)) {
      showNotification("Enter the Google Sheet ID or URL first.", type = "warning")
      return(invisible(NULL))
    }
    if (!requireNamespace("googlesheets4", quietly = TRUE)) {
      showNotification(
        "Reading from Google Sheets needs the googlesheets4 package. Install it, then try again.",
        type = "error", duration = NULL)
      return(invisible(NULL))
    }
    tryCatch({
      rv$responses <- read_sheet_responses(
        sheet_id      = sheet,
        instrument    = rv$instrument,
        sheet_name    = trim_or_null(input$sheet_tab) %||% "Responses",
        respondent_id = trim_or_null(input$sheet_id_col),
        submitted_at  = trim_or_null(input$sheet_time_col)
      )
      rv$responses_error <- NULL
      showNotification(paste(nrow(rv$responses), "responses read from the Google Sheet."),
                       type = "message")
      switch_tab("quality")
    }, error = function(e) {
      rv$responses_error <- paste("Google Sheet error:", conditionMessage(e))
      showNotification(paste("Google Sheet error:", conditionMessage(e)), type = "error")
    })
  })

  observeEvent(input$load_sample_btn, {
    tryCatch({
      demo <- sframe_demo("input_types", preview = FALSE)
      rv$builder <- builder_state_from_instrument(demo$instrument)
      rv$instrument <- demo$instrument
      rv$responses <- demo$responses
      sync_builder_inputs(rv$builder)
      showNotification(
        paste0("Sample loaded: ", nrow(demo$responses),
               " responses. Open Quality, Explore, Reliability and Analyse."),
        type = "message"
      )
      switch_tab("dashboard")
    }, error = function(e) {
      showNotification(paste("Could not load sample:", conditionMessage(e)), type = "error")
    })
  })

  # The blank response file for the open instrument: its header row holds
  # the columns read_responses() expects, from the same column contract the
  # Google Sheets collector writes. With no instrument open, the
  # bundled input_types demo's instrument stands in.
  sample_csv_instrument <- function() {
    rv$instrument %||% sframe_demo("input_types", preview = FALSE)$instrument
  }
  output$download_sample_csv <- downloadHandler(
    filename = function() {
      inst <- sample_csv_instrument()
      stem <- tolower(gsub("[^A-Za-z0-9]+", "_", inst$meta$title %||% "survey"))
      stem <- gsub("^_+|_+$", "", stem)
      paste0(if (nzchar(stem)) stem else "survey", "_responses_template.csv")
    },
    content = function(file) {
      sframe_write_response_template(sample_csv_instrument(), file)
    }
  )

  output$sidebar_status <- renderUI({
    draft <- draft_result()
    # Nothing open and nothing written in Design: no instrument, not a draft
    # needing fixes.
    empty <- is.null(rv$instrument) && length(draft$instrument$items) == 0
    tagList(
      # An open instrument that passes validation is "Valid"; "Draft"
      # is for what is being written in Design and not yet opened.
      if (!empty) tags$div(id = "status_validity",
        if (draft$valid) (if (!is.null(rv$instrument)) "Valid" else "Draft valid")
        else if (!is.null(rv$instrument)) "Needs fixes" else "Draft needs fixes"),
      tags$div(id = "status_instrument", if (!is.null(rv$instrument))
        paste0("Questionnaire ", sframe_studio_version_label(rv$instrument))
        else if (empty) "No questionnaire open"
        else "No valid questionnaire"),
      tags$div(if (!is.null(rv$responses)) "Responses loaded" else "No responses")
    )
  })

  output$builder_summary_card <- renderUI({
    draft <- draft_result()
    tags$div(class = "card",
      tags$div(class = "card-title", draft$instrument$meta$title %||% "Survey draft"),
      tags$div(class = "stat-row",
        tags$div(class = "stat-box",
          tags$div(class = "stat-val", length(rv$builder$choices)),
          tags$div(class = "stat-lbl", "Answer option sets")),
        tags$div(class = "stat-box",
          tags$div(class = "stat-val", length(rv$builder$items)),
          tags$div(class = "stat-lbl", "Items")),
        tags$div(class = "stat-box",
          tags$div(class = "stat-val", length(rv$builder$scales)),
          tags$div(class = "stat-lbl", "Scales")),
        tags$div(class = "stat-box",
          tags$div(class = "stat-val", length(rv$builder$analysis_plan %||% list())),
          tags$div(class = "stat-lbl", "Research questions")),
        tags$div(class = "stat-box",
          tags$div(class = "stat-val", length(rv$builder$models %||% list())),
          tags$div(class = "stat-lbl", "Models")),
        tags$div(class = "stat-box",
          tags$div(class = "stat-val", if (draft$valid) "Ready" else "Fix"),
          tags$div(class = "stat-lbl", "Status"))
      )
    )
  })

  output$builder_validation_card <- renderUI({
    draft <- draft_result()
    tags$div(class = "card",
      tags$div(class = "card-title", "Draft validation"),
      if (draft$valid) {
        tagList(
          tags$p(status_badge(TRUE, "Validated", "Needs fixes")),
          tags$p(class = "hint",
            "This draft can be previewed, saved as a .sframe, and used for downstream analysis.")
        )
      } else {
        tagList(
          tags$p(status_badge(FALSE, "Validated", "Needs fixes")),
          tags$ul(class = "problem-list",
            do.call(tagList, lapply(draft$problems, tags$li))
          )
        )
      }
    )
  })

  output$choices_table <- renderUI({
    rows <- lapply(rv$builder$choices, function(choice) {
      tags$tr(
        tags$td(choice$id),
        tags$td(length(choice$values)),
        tags$td(format_value(choice$labels)),
        tags$td(if (isTRUE(choice$allow_other)) "Yes" else "No"),
        tags$td(if (isTRUE(choice$randomise)) "Yes" else "No")
      )
    })
    table_card("Current answer option sets",
      headers = c("ID", "Options", "Labels", "Other", "Randomise"),
      rows = rows,
      empty_label = "No answer option sets yet.")
  })

  output$items_table <- renderUI({
    rows <- lapply(rv$builder$items, function(item) {
      tags$tr(
        tags$td(item$id),
        tags$td(item$type),
        tags$td(item$choice_set %||% ""),
        tags$td(if (isTRUE(item$required)) "Yes" else "No"),
        tags$td(item$label)
      )
    })
    table_card("Current items",
      headers = c("ID", "Type", "Answer options", "Required", "Label"),
      rows = rows,
      empty_label = "No items yet.")
  })

  output$scales_table <- renderUI({
    rows <- lapply(rv$builder$scales, function(scale) {
      tags$tr(
        tags$td(scale$id),
        tags$td(scale$label),
        tags$td(format_value(scale$items)),
        tags$td(scale$method),
        tags$td(scale$min_valid %||% ""),
        tags$td(format_value(scale$reverse_items))
      )
    })
    table_card("Current scales",
      headers = c("ID", "Label", "Items", "Method", "Min valid", "Reverse"),
      rows = rows,
      empty_label = "No scales yet.")
  })

  output$branching_table <- renderUI({
    rows <- lapply(rv$builder$branching, function(rule) {
      tags$tr(
        tags$td(rule$item_id),
        tags$td(rule$depends_on),
        tags$td(rule$operator),
        tags$td(format_value(rule$value)),
        tags$td(rule$action)
      )
    })
    table_card("Current branching rules",
      headers = c("Target", "Depends on", "Operator", "Value", "Action"),
      rows = rows,
      empty_label = "No branching rules yet.")
  })

  output$checks_table <- renderUI({
    rows <- lapply(rv$builder$checks, function(check) {
      tags$tr(
        tags$td(check$id),
        tags$td(check$item_id),
        tags$td(check$type),
        tags$td(format_value(check$pass_values)),
        tags$td(check$fail_action)
      )
    })
    table_card("Current checks",
      headers = c("ID", "Item", "Type", "Pass values", "Fail action"),
      rows = rows,
      empty_label = "No checks yet.")
  })

  output$open_status <- renderUI({
    tagList(studio_open_badge(),
      if (!is.null(rv$instrument)) tags$a(class = "open-version", href = "#", `data-tab` = "amendments",
        id = "open_status_version", sframe_studio_version_label(rv$instrument)))
  })

  # The integrity badge, with the version and count beside it.
  studio_open_badge <- function() {
    message <- rv$open_verification
    if (is.null(message)) {
      status_badge(FALSE, "Integrity verified", "No file checked")
    } else if (identical(message, "file")) {
      tags$span(class = "badge badge-ok", "File checked: hash verified")
    } else if (identical(message, "design")) {
      # A Design save is read and its hash checked as an opened file is.
      tags$span(class = "badge badge-ok", "Saved from Design: hash verified")
    } else if (identical(message, "r")) {
      tags$span(class = "badge badge-wait", "Loaded from R")
    } else {
      tags$div(
        tags$span(class = "badge badge-warn", "Not verified"),
        tags$p(class = "hint", message),
        tags$p(class = "hint", id = "open_verify_remedy",
               "Record the change on Amendments, or open the file again.")
      )
    }
  }

  output$instrument_summary_card <- renderUI({
    req(rv$instrument)
    instr <- rv$instrument
    status <- studio_schema_status(instr)
    tags$div(class = "card",
      tags$div(class = "card-title", instr$meta$title),
      tags$div(class = "stat-row",
        tags$div(class = "stat-box",
          tags$div(class = "stat-val", length(instr$items)),
          tags$div(class = "stat-lbl", "Items")),
        tags$div(class = "stat-box",
          tags$div(class = "stat-val", length(instr$scales)),
          tags$div(class = "stat-lbl", "Scales")),
        tags$div(class = "stat-box",
          tags$div(class = "stat-val", length(instr$analysis_plan %||% list())),
          tags$div(class = "stat-lbl", "Research questions")),
        tags$div(class = "stat-box",
          tags$div(class = "stat-val", length(instr$models %||% list())),
          tags$div(class = "stat-lbl", "Models")),
        tags$div(class = "stat-box",
          tags$div(class = studio_stat_class(sframe_studio_version_label(instr)), id = "open_version", sframe_studio_version_label(instr)),
          tags$div(class = "stat-lbl", "Version")),
        tags$div(class = "stat-box",
          tags$div(class = "stat-val stat-val-long", id = "open_schema_status", status$label),
          if (status$valid) tags$div(class = "stat-lbl", "Status")
          else tags$a(class = "stat-lbl", href = "#", `data-tab` = "design", id = "open_status_link", "Open Design"))
      ),
      if (!status$valid) tags$p(class = "hint", id = "open_status_problem", status$detail),
      if (length(status$warnings)) tags$p(class = "plan-msg", id = "open_status_warning", status$warnings[1])
    )
  })

  # Reading a sheet needs googlesheets4, so without it the card says so.
  output$sheet_pkg_note <- renderUI({
    if (requireNamespace("googlesheets4", quietly = TRUE)) return(NULL)
    tags$p(class = "plan-msg", id = "sheet_pkg_missing",
      "The googlesheets4 package is not installed, so Studio cannot read a sheet yet. Install it with install.packages(\"googlesheets4\"), or download the sheet as a CSV file and load it below.")
  })

  output$responses_gate <- renderUI({
    if (is.null(rv$instrument)) {
      no_instrument_next("upload responses for it")
    }
  })

  output$responses_error <- renderUI({
    msg <- rv$responses_error
    if (is.null(msg)) return(NULL)
    tags$div(class = "card sf-error-card", id = "responses_error_card", role = "alert",
      tags$div(class = "card-title", "The responses were not loaded"),
      lapply(strsplit(msg, "\n", fixed = TRUE)[[1]], function(line) tags$p(line)))
  })

  output$responses_summary_card <- renderUI({
    req(rv$responses)
    tags$div(class = "card",
      tags$div(class = "card-title", "Loaded response data"),
      tags$div(class = "stat-row",
        tags$div(class = "stat-box",
          tags$div(class = "stat-val", nrow(rv$responses)),
          tags$div(class = "stat-lbl", "Respondents")),
        tags$div(class = "stat-box",
          tags$div(class = "stat-val", ncol(rv$responses)),
          tags$div(class = "stat-lbl", "Columns"))
      )
    )
  })

  output$quality_gate <- renderUI({
    if (is.null(rv$instrument)) {
      no_instrument_next("run quality checks")
    } else if (is.null(rv$responses)) {
      no_responses_next("run quality checks")
    }
  })

  quality_result <- reactive({
    req(rv$instrument, rv$responses)
    id_col <- trim_or_null(input$resp_id_col)
    # The collectors write respondent_id, so use it when no column was named.
    # Without an id the duplicate check cannot run.
    if (is.null(id_col) && "respondent_id" %in% names(rv$responses)) {
      id_col <- "respondent_id"
    }
    # The plan's data quality question sets the cut-offs and the exclusions,
    # so this screen, Analyse and Report agree. The standard collected
    # timestamp columns are found without naming them.
    sframe_plan_quality(rv$responses, rv$instrument, respondent_id = id_col)
  })

  # Whether Analyse and Report leave out the respondents the plan excludes.
  # On unless switched off here, for this session only.
  studio_excl <- function(code) {
    sframe_with_exclusions(!isFALSE(input$apply_exclusions), code)
  }

  output$quality_output <- renderUI({
    req(rv$instrument, rv$responses)
    qr <- quality_result()
    # A share as "12.5%", or "not computed" where it is missing, which printed
    # as "NA%".
    pct <- function(x) {
      x <- suppressWarnings(as.numeric(x %||% NA_real_))[1]
      if (length(x) == 0 || is.na(x)) "not computed" else sprintf("%.1f%%", x * 100)
    }
    n <- qr$summary$n_respondents
    n_flag <- qr$summary$n_flagged %||% 0L
    stat_box <- function(v, l) tags$div(class = "stat-box",
      tags$div(class = studio_stat_class(v), v), tags$div(class = "stat-lbl", l))

    tagList(
      tags$div(class = "card",
        tags$div(class = "card-title", "Summary"),
        tags$div(class = "stat-row",
          stat_box(n, "Respondents"),
          stat_box(qr$summary$n_items, "Items"),
          stat_box(n - n_flag, "Clean"),
          stat_box(sprintf("%d (%s)", n_flag, pct(qr$summary$flag_rate)), "Flagged")
        ),
        tags$p(class = "hint",
          "A respondent is flagged if caught by any check below: a failed attention check, straight-lining a scale, completing too fast, missing more than the threshold, or a duplicate submission.")
      ),

      studio_exclusion_card(qr, rv$instrument, input$apply_exclusions),

      if (length(qr$attention) > 0) {
        rows <- lapply(qr$attention, function(chk) {
          tags$tr(
            tags$td(chk$label %||% chk$check_id),
            tags$td(chk$type),
            tags$td(chk$n_pass %||% NA),
            tags$td(chk$n_fail),
            tags$td(pct(chk$pass_rate))
          )
        })
        table_card("Attention checks",
          headers = c("Check", "Type", "n pass", "n fail", "Pass rate"),
          rows = rows,
          empty_label = "No checks.")
      },

      if (length(qr$straightline %||% list()) > 0) {
        scale_labels <- sframe_label_lookup(rv$instrument)
        rows <- lapply(qr$straightline, function(s) {
          # A scale shorter than straightline_min_items is not checked, and
          # says so as the report does, where it read 0 flagged at 0.0%.
          unchecked <- isFALSE(s$checked)
          tags$tr(
            tags$td(if (!is.na(scale_labels[s$scale_id])) unname(scale_labels[s$scale_id]) else s$scale_id),
            tags$td(s$n_items),
            if (unchecked) {
              tags$td(colspan = 2, sprintf("Not checked: %d items, %d needed",
                                           as.integer(s$n_items), as.integer(s$min_items %||% 4L)))
            } else tagList(
              tags$td(length(s$flagged_rows %||% integer(0))),
              # A scale's rate over the respondents who answered it, or over
              # every respondent when the report gives none.
              tags$td(pct(if (is.null(s$flag_rate) || is.na(s$flag_rate[1])) {
                if (isTRUE(n > 0)) length(s$flagged_rows %||% integer(0)) / n else NA
              } else s$flag_rate)))
          )
        })
        table_card("Straight-lining by scale",
          headers = c("Scale", "Items", "Flagged", "Rate"),
          rows = rows,
          empty_label = "No multi-item scales.")
      },

      tags$div(class = "card",
        tags$div(class = "card-title", "Completion time"),
        if (isTRUE(qr$timing$available) && is.null(qr$timing$threshold_seconds)) {
          tags$p(sprintf(
            "Median completion %.0f seconds. No cut-off is set, so no one is flagged as too fast. Set one on the plan's data quality question.",
            qr$timing$median_sec %||% NA_real_))
        } else if (isTRUE(qr$timing$available)) {
          tags$p(sprintf(
            "Median completion %.0f seconds. %s (%s) flagged as faster than %.0f seconds.",
            qr$timing$median_sec %||% NA_real_,
            sframe_count_noun(qr$timing$n_flagged %||% 0L, "respondent"),
            pct(qr$timing$flag_rate %||% 0),
            qr$timing$threshold_seconds))
        } else {
          tags$p(class = "hint",
            qr$timing$reason %||% "Timing analysis needs started_at and submitted_at columns.")
        }
      ),

      tags$div(class = "card",
        tags$div(class = "card-title", "Duplicates and missingness"),
        if (isTRUE(qr$duplicates$checked)) {
          n_dup <- qr$duplicates$n_duplicates %||% 0L
          tags$p(if (isTRUE(n_dup == 0)) "No duplicate response rows."
                 else paste0(sframe_count_noun(n_dup, "duplicate response row"), " detected."))
        } else {
          tags$p(class = "hint",
            "Repeated respondent IDs were not checked. Name the respondent ID column to check them.")
        },
        if (isTRUE(qr$duplicates$answers_checked)) {
          n_ans <- length(qr$duplicates$answer_rows %||% integer(0))
          tags$p(if (n_ans == 0) "No submission repeats an earlier one's answers."
                 else sprintf("%s the answers of an earlier one, started within %s minutes of it.",
                              if (n_ans == 1) "1 submission repeats" else paste(n_ans, "submissions repeat"),
                              format(qr$duplicates$window_minutes)))
        },
        if (isTRUE(qr$range$checked)) {
          n_out <- nrow(qr$range$values)
          tags$p(if (n_out == 0) sprintf("Every answer to the %s with accepted limits lies within them.",
                                         sframe_count_noun(length(qr$range$items), "question"))
                 else sprintf("%s outside the accepted range of %s. Each is listed under Who was flagged, and why.",
                              if (n_out == 1) "1 answer lies" else paste(n_out, "answers lie"),
                              sframe_count_noun(length(unique(qr$range$values$item)), "question")))
        },
        tags$p(sprintf(
          "%s of respondents exceed the %.0f%% missing threshold.",
          pct(mean(qr$missing$respondent_miss > qr$missing$flagged_threshold, na.rm = TRUE)),
          qr$missing$flagged_threshold * 100
        ))
      ),

      # Every value the codebook does not accept, as read_responses() found
      # it (sframe_response_problems()). Each is missing in every analysis.
      tags$div(class = "card", id = "check-problems",
        tags$div(class = "card-title", "Values the instrument does not accept"),
        {
          pr <- qr$problems
          if (!is.data.frame(pr) || nrow(pr) == 0) {
            tags$p("Every coded answer is one the instrument declares.")
          } else {
            tagList(
              tags$p(paste(
                "Spaces around a code were trimmed when the responses were read.",
                "Every other value below is treated as missing in every analysis.")),
              tags$table(class = "table table-sm",
                tags$thead(tags$tr(tags$th("Column"), tags$th("Value"), tags$th("Problem"),
                                   tags$th("n"), tags$th("Rows"))),
                tags$tbody(lapply(seq_len(min(nrow(pr), 50)), function(k) tags$tr(
                  tags$td(pr$column[k]), tags$td(pr$value[k]), tags$td(pr$description[k]),
                  tags$td(pr$count[k]), tags$td(pr$rows[k]))))),
              if (nrow(pr) > 50) tags$p(class = "hint", sprintf("And %d more.", nrow(pr) - 50))
            )
          }
        },
        # A scale whose choices include "Don't know" or the like (score_scales()
        # help lists the labels): scored as a value when its code lies in the
        # run of scores.
        {
          ns <- sframe_nonsubstantive_sentences(qr$nonsubstantive)
          if (length(ns)) tags$div(id = "check-nonsubstantive",
            lapply(ns, function(s) tags$p(class = "hint", s)))
        },
        # Each AHP block's number of criteria and the limit of 10, with the
        # reason, so it is known before the data are read as well as after.
        {
          # A block past 10 by its own options is warned about first.
          ahp <- c(tryCatch(sframe_ahp_limit_notes(rv$instrument), error = function(e) character(0)),
                   sframe_ahp_check_sentences(rv$instrument))
          if (length(ahp)) tags$div(id = "check-ahp-limit",
            lapply(ahp, function(s) tags$p(class = "hint", s)))
        }
      )
    )
  })

  output$reliability_gate <- renderUI({
    if (is.null(rv$instrument)) {
      no_instrument_next("compute reliability")
    } else if (is.null(rv$responses)) {
      no_responses_next("compute reliability")
    }
  })

  reliability_result <- reactive({
    req(rv$instrument, rv$responses)
    tryCatch(
      sframe_reliability_results(rv$responses, rv$instrument),
      error = function(e) NULL
    )
  })

  # plot() dispatches to plot.sframe_quality_report()/plot.sframe_reliability_report()
  # (ggplot2, guarded); returns NULL and draws nothing when ggplot2 is absent
  # or the report has no plottable rows, so these panels degrade quietly
  # rather than erroring.
  # The 2 Quality charts, or NULL where there is nothing to draw (no scale
  # long enough to check for straight-lining). A chart with nothing to draw
  # is 1 pixel high, where it left an empty 260 pixels above the tables.
  quality_plot <- reactive({
    req(rv$instrument, rv$responses)
    tryCatch(graphics::plot(quality_result()), error = function(e) NULL)
  })
  missing_plot <- reactive({
    req(rv$instrument, rv$responses)
    mr <- tryCatch(
      sframe_missing_data_results(rv$responses, rv$instrument),
      error = function(e) NULL
    )
    if (is.null(mr)) return(NULL)
    tryCatch(graphics::plot(mr), error = function(e) NULL)
  })
  output$studio_quality_chart <- shiny::renderPlot({
    gg <- quality_plot()
    if (!is.null(gg)) print(gg)
  }, bg = dash_surface, height = function() if (is.null(quality_plot())) 1 else 260)

  output$studio_missing_chart <- shiny::renderPlot({
    gg <- missing_plot()
    if (!is.null(gg)) print(gg)
  }, bg = dash_surface, height = function() if (is.null(missing_plot())) 1 else 260)

  # Scale-score correlation heatmap for the Dashboard tab's Scales view.
  # Scores are local row means per scale, on the filtered rows.
  output$studio_scale_cor_chart <- shiny::renderPlot({
    req(rv$instrument, rv$responses)
    resp <- dash_filtered_responses()
    if (!nrow(resp)) { plot.new(); text(.5, .5, "No responses match the filters.", col = dash_muted); return() }
    scs <- Filter(function(s) length(intersect(s$items, names(resp))) > 0,
                  rv$instrument$scales %||% list())
    if (length(scs) < 2) {
      plot.new(); text(.5, .5, "Define at least two scales to see correlations.", col = dash_muted)
      return()
    }
    scored <- as.data.frame(lapply(scs, function(sc) {
      nums <- lapply(resp[intersect(sc$items, names(resp))],
                     function(x) suppressWarnings(as.numeric(x)))
      rowMeans(do.call(cbind, nums), na.rm = TRUE)
    }))
    names(scored) <- vapply(scs, `[[`, character(1), "id")
    gg <- tryCatch(
      sframe_plot_correlation_matrix(scored, names(scored)),
      error = function(e) NULL
    )
    if (!is.null(gg)) { print(gg); return() }
    plot.new(); text(.5, .5, "Install ggplot2 to see the correlation heatmap.", col = dash_muted)
  }, bg = dash_surface)

  output$studio_reliability_chart <- shiny::renderPlot({
    req(rv$instrument, rv$responses)
    rr <- reliability_result()
    if (is.null(rr) || length(rr) == 0) return()
    gg <- tryCatch(graphics::plot(rr), error = function(e) NULL)
    if (!is.null(gg)) print(gg)
  }, bg = dash_surface)

  output$reliability_output <- renderUI({
    req(rv$instrument, rv$responses)
    rr <- reliability_result()
    if (is.null(rr) || length(rr) == 0) {
      return(tags$div(class = "card",
        "No scales with two or more items found in response data."))
    }

    # 1 table, a row per scale, as the report prints it, in place of a card
    # of 4 rows per scale.
    apa2 <- function(x) if (is.null(x) || !is.finite(x)) "\u2014" else sub("^(-?)0\\.", "\\1.", sprintf("%.2f", x))
    rel_tbl <- data.frame(
      Scale = vapply(rr, function(sc) as.character(sc$label %||% sc$scale_id), character(1)),
      Items = vapply(rr, function(sc) as.integer(sc$n_items %||% NA), integer(1)),
      N = vapply(rr, function(sc) as.integer(sc$n %||% NA), integer(1)),
      `Cronbach's alpha` = vapply(rr, function(sc) apa2(sc$alpha), character(1)),
      `McDonald's omega` = vapply(rr, function(sc) apa2(sc$omega_t), character(1)),
      check.names = FALSE, stringsAsFactors = FALSE)
    cards <- list(tags$div(class = "card",
      tags$div(class = "card-title", "Reliability"),
      studio_result_table_tag(rel_tbl, "Reliability of each scale")))

    # CR, AVE and HTMT beside alpha and omega, as the report prints them.
    v <- tryCatch(sframe_scale_validity(rv$responses, rv$instrument), error = function(e) NULL)
    if (!is.null(v)) {
      # The note's citations resolve to text that is already escaped, so it
      # goes in as HTML; escaping it again printed "Fornell &amp; Larcker".
      note <- sframe_resolve_citations(v$note, sframe_reference_index(rv$instrument))
      cards <- c(cards, list(tags$div(class = "card", id = "validity_card",
        tags$div(class = "card-title", "Validity"),
        if (is.data.frame(v$table)) studio_result_table_tag(v$table,
          "Composite reliability and average variance extracted"),
        if (is.data.frame(v$htmt)) studio_result_table_tag(v$htmt, "HTMT between scales"),
        tags$p(class = "hint", HTML(note)),
        if (length(v$flags)) tags$div(class = "flag-list",
          tags$p(tags$strong("To check:")),
          tags$ul(lapply(v$flags, tags$li)))
        else tags$p(class = "hint", "No loading, AVE or HTMT crosses its cut-off.")
      )))
    }
    do.call(tagList, cards)
  })

  output$analysis_gate <- renderUI({
    if (is.null(rv$instrument)) {
      return(no_instrument_next("plan analyses"))
    }
    NULL
  })

  # Analyse shows the declared plan read-only and runs it. The
  # builder's Plan is the only plan editor, and "Change plan" opens it.
  output$analysis_declared_plan <- renderUI({
    req(rv$instrument)
    labels <- vapply(analysis_registry, function(r) as.character(r$label %||% "")[1], character(1))
    tbl <- sframe_studio_declared_plan(rv$instrument, labels)
    tags$div(class = "card", id = "declared_plan_card",
      tags$div(class = "card-title", "Declared plan"),
      tags$p(class = "hint", if (is.null(rv$responses))
        "The analyses declared in Plan. Load responses and Analyse runs them as declared."
        else "The analyses declared in Plan, run as declared against the loaded responses. A change to the plan now is recorded as a design amendment."),
      if (is.null(tbl)) tags$p(class = "hint", "No analyses are declared yet.")
      else studio_scroll(shiny::HTML(shiny::renderTable(tbl, rownames = FALSE)()),
                         "Declared plan"),
      tags$a(href = "#", id = "analysis_change_plan", `data-nav` = "plan", class = "btn btn-outline sf-secondary", "Change plan"))
  })

  # One shared execution of the analysis plan (with charts when ggplot2 is
  # installed), reused by the Run result cards and the Report screen's
  # Interpretations card, so the plan does not run once per consumer.
  # Depends on input$rpt_palette so switching the Report screen's Chart
  # theme radio re-renders the preview charts in the chosen palette instead
  # of leaving them fixed at whatever palette was active on first run.
  analysis_results_r <- reactive({
    req(rv$instrument)
    if (is.null(rv$responses)) {
      return(NULL)
    }
    tryCatch(
      studio_excl(run_analysis_plan(
        rv$responses, rv$instrument,
        plots = requireNamespace("ggplot2", quietly = TRUE),
        plot_palette = input$rpt_palette %||% "web"
      )),
      error = function(e) e
    )
  })

  # Rendering a chart to an embeddable base64 PNG (studio_ggplot_img()) is
  # the expensive part of a results canvas with 30+ blocks, so it happens
  # once per result here and both the Run stage cards and the Export
  # screen's Interpretations canvas reuse the same tags instead of each
  # re-encoding every chart.
  # The width of the main pane, sent by the page as it changes, in steps
  # of 80 px, and the charts' width from it in inches at 96 px each.
  studio_chart_width <- shiny::debounce(reactive({
    px <- suppressWarnings(as.numeric(input$sf_main_px))
    if (!length(px) || is.na(px)) return(7.2)
    # Narrower on a small screen, never wider than a page's 7.2 inches.
    min(7.2, max(4, (px - 80) / 96))
  }), 400)
  analysis_result_plot_tags_r <- reactive({
    results <- analysis_results_r()
    if (is.null(results) || inherits(results, "error")) {
      return(list())
    }
    w <- studio_chart_width()
    lapply(results, studio_result_plot_tags, width = w)
  })

  output$analysis_results_row <- renderUI({
    fluidRow(column(12, uiOutput("analysis_results_output")))
  })

  # Drop from scale and Put back under a result. Each button sends 1
  # event input, as the amendment dialog's buttons do.
  studio_event_button <- function(input_id, label, value, cls = "btn-default sf-secondary") {
    tags$button(type = "button", class = paste("btn", cls),
      onclick = sprintf("Shiny.setInputValue('%s', %s, {priority: 'event'})",
        input_id, jsonlite::toJSON(c(value, at = "now"), auto_unbox = TRUE)),
      label)
  }
  studio_flag_section <- function(result) {
    flags <- sframe_studio_result_flags(result)
    block <- as.character(result$block_id %||% "")[1]
    hashes <- vapply(rv$instrument$amendments %||% list(),
                     function(a) as.character(a$new_hash %||% "")[1], character(1))
    dropped <- Filter(function(d) identical(d$block, block) && d$hash %in% hashes, rv$drops)
    if (!nrow(flags) && !length(dropped)) return(NULL)
    tags$div(class = "flag-list", `data-block` = block,
      if (nrow(flags)) tagList(
        tags$div(class = "flag-head", "Items past the usual cut-offs"),
        lapply(seq_len(nrow(flags)), function(k) tags$div(class = "flag-row",
          tags$span(flags$reason[k]),
          if (length(sframe_studio_drop_targets(rv$instrument, flags[k, ])))
            studio_event_button("flag_drop", "Drop from scale",
              list(block = block, item = flags$item[k]))))),
      lapply(dropped, function(d) tags$div(class = "flag-row",
        tags$span(sprintf("%s was dropped from %s in this session.", d$item,
                          paste(d$from, collapse = ", "))),
        studio_event_button("flag_put_back", "Put back", list(hash = d$hash)))))
  }

  observeEvent(input$flag_drop, {
    req(rv$instrument)
    results <- analysis_results_r()
    req(!is.null(results), !inherits(results, "error"))
    hit <- Filter(function(r) identical(as.character(r$block_id %||% "")[1],
                                        input$flag_drop$block), results)
    req(length(hit) > 0)
    flags <- sframe_studio_result_flags(hit[[1]])
    flag <- flags[flags$item == input$flag_drop$item, , drop = FALSE]
    req(nrow(flag) == 1)
    p <- tryCatch(sframe_studio_drop_proposal(rv$instrument, flag),
                  error = function(e) e)
    if (inherits(p, "error") || is.null(p)) {
      showNotification(if (inherits(p, "error")) conditionMessage(p) else
        paste(flag$item, "is in no scale or model, so there is nothing to drop."),
        type = "error", duration = 10)
      return()
    }
    before <- rv$instrument
    amend_dlg$open(before, p$after, start_label = p$start_label,
      defaults = p$defaults,
      on_apply = function(new, how) {
        h <- new$amendments[[length(new$amendments)]]$new_hash
        rv$drops[[h]] <- list(hash = h, item = p$item, from = p$from,
                              block = p$block, before = before, after = new)
        studio_apply_amended(new, how)
      })
  })

  observeEvent(input$flag_put_back, {
    req(rv$instrument)
    d <- rv$drops[[input$flag_put_back$hash]]
    req(!is.null(d))
    restored <- tryCatch(sframe_studio_put_back(rv$instrument, d),
                         error = function(e) e)
    if (inherits(restored, "error")) {
      showNotification(conditionMessage(restored), type = "error", duration = 10)
      return()
    }
    amend_dlg$open(rv$instrument, restored,
      start_label = sprintf("Put %s back in %s, as it was before the drop.",
                            d$item, paste(d$from, collapse = ", ")),
      defaults = list(reason_code = "model_respecification",
        reason_text = sprintf("Put %s back in %s.", d$item, paste(d$from, collapse = ", ")),
        deviation_report = sprintf("%s returned to %s, undoing the drop recorded earlier.",
                                   d$item, paste(d$from, collapse = ", "))),
      on_apply = function(new, how) {
        rv$drops[[d$hash]] <- NULL
        studio_apply_amended(new, how)
      })
  })

  output$analysis_results_output <- renderUI({
    req(rv$instrument)
    if (length(rv$instrument$analysis_plan %||% list()) == 0) {
      return(NULL)
    }
    if (is.null(rv$responses)) {
      return(tags$div(class = "card",
        tags$div(class = "card-title", "Run results"),
        tags$p(class = "hint", "Upload response data to run saved analysis plans.")))
    }

    results <- analysis_results_r()
    if (inherits(results, "error")) {
      return(tags$div(class = "card",
        tags$div(class = "card-title", "Run results"),
        tags$p(conditionMessage(results))))
    }

    all_plot_tags <- analysis_result_plot_tags_r()
    cards <- lapply(seq_along(results), function(i) {
      result <- results[[i]]
      # The chart sits inside its result card, directly under the APA
      # string, matching the report's table-plus-plot pairing. Regression
      # adds its four diagnostic panels beneath the main chart.
      plot_tags <- all_plot_tags[[i]] %||% list()
      tags$div(class = "card",
        tags$div(class = "card-title",
          studio_rq_heading(i, result$block_id)),
        tags$p(result$research_question %||% ""),
        tags$div(
          tags$span(class = "vbadge", sframe_method_words(result$test %||% result$method %||% "")),
          if (!is.null(result$effect_label)) {
            tags$span(class = "vbadge", paste(result$effect_label, "effect"))
          }
        ),
        if (!is.null(result$error)) {
          tags$p(class = "hint", paste("Error:", result$error))
        } else {
          tagList(
            # The APA line set as the HTML report sets it: italic symbols,
            # d and r with their subscripts, where the card printed d_z.
            tags$p(tags$strong("Result: "),
                   if (nzchar(result$apa %||% "")) HTML(sframe_apa_html(result$apa))
                   else "See the matching section of the report."),
            studio_result_tables(result,
                                    paste(studio_rq_heading(i, result$block_id), "result table")),
            # A CFA/SEM/PLS-SEM syntax block has no table or chart: its
            # whole output is the generated syntax text.
            if (!is.null(result$syntax)) tags$pre(class = "sf-code", result$syntax),
            studio_flag_section(result)
          )
        },
        if (length(plot_tags) > 0) do.call(tagList, plot_tags)
      )
    })
    do.call(tagList, cards)
  })

  output$dashboard_gate <- renderUI({
    if (is.null(rv$instrument)) {
      return(no_instrument_next("open the dashboard"))
    }
    if (is.null(rv$responses)) {
      return(no_responses_next("open the dashboard"))
    }
    NULL
  })

  # Inline response dashboard, ported from launch_dashboard() and wired to the
  # studio's reactive instrument and responses (base-R charts, no new imports).
  dash_q_items <- reactive({
    Filter(function(i) !(i$type %in% c("section_break", "text_block")),
           rv$instrument$items %||% list())
  })
  dash_find <- function(components, id) {
    for (cp in components %||% list()) if (identical(cp$id, id)) return(cp)
    NULL
  }

  # The filter bar names each filter by its question and offers the choice
  # labels. Filters apply to the 4 dashboard views and the CSV download. The
  # Quality screen stays on every response.
  dash_date_col <- reactive(dashboard_date_column(rv$responses))
  dash_filter_cols <- reactive(dashboard_categorical_columns(rv$responses, rv$instrument))

  output$dash_filter_bar <- renderUI({
    req(rv$instrument)
    responses <- rv$responses
    instr <- rv$instrument
    date_col <- dash_date_col()
    cat_cols <- dash_filter_cols()
    if (is.null(responses) || nrow(responses) == 0) return(NULL)
    # Explore's 1 primary action (item 12e), on all 4 views. The CSV holds
    # the responses the filters keep.
    csv_btn <- tags$div(class = "dash-actions",
      downloadButton("dash_dl_csv", "Download CSV", class = "btn-primary sf-primary"),
      tags$span(class = "hint", "The CSV holds the responses the filters keep."))
    if (!length(cat_cols) && is.null(date_col)) return(csv_btn)
    labels <- sframe_label_lookup(instr)
    cats <- lapply(cat_cols, function(nm) {
      vals <- sort(unique(as.character(responses[[nm]][!is.na(responses[[nm]])])))
      if (!length(vals)) return(NULL)
      value_labels <- sframe_item_value_labels(instr, nm)
      shown <- ifelse(vals %in% names(value_labels), unname(value_labels[vals]), vals)
      tags$div(
        selectInput(
          paste0("dash_filter_", nm),
          dashboard_filter_label(if (nm %in% names(labels)) unname(labels[[nm]]) else nm),
          choices = stats::setNames(vals, shown),
          selected = character(0),
          multiple = TRUE,
          width = "100%"
        )
      )
    })
    cats <- Filter(Negate(is.null), cats)

    date_ui <- NULL
    if (!is.null(date_col)) {
      d <- dashboard_parse_date(responses[[date_col]])
      d <- d[!is.na(d)]
      if (length(d)) {
        date_ui <- tags$div(
          tags$label(dashboard_date_label(date_col)),
          shiny::dateRangeInput("dash_filter_date_range", NULL, start = min(d),
                                end = max(d), min = min(d), max = max(d),
                                width = "100%")
        )
      }
    }

    tags$div(
      class = "filter-bar",
      tags$div(class = "filter-head", tags$div(class = "card-title", "Filters"), csv_btn),
      tags$div(class = "filter-grid", c(cats, list(date_ui))),
      tags$div(class = "filter-note", paste(
        "Every question with a few fixed answers is a filter, with the submission date.",
        "Leave a filter blank to include all responses."))
    )
  })

  # Drawn while Explore is hidden, so its 1 primary action is there the
  # moment the screen opens.
  shiny::outputOptions(output, "dash_filter_bar", suspendWhenHidden = FALSE)

  dash_filtered_responses <- reactive({
    out <- rv$responses
    if (is.null(out)) return(NULL)
    for (nm in dash_filter_cols()) {
      selected <- input[[paste0("dash_filter_", nm)]]
      if (length(selected)) {
        out <- out[as.character(out[[nm]]) %in% selected, , drop = FALSE]
      }
    }
    date_col <- dash_date_col()
    if (!is.null(date_col) && !is.null(input$dash_filter_date_range)) {
      d <- dashboard_parse_date(out[[date_col]])
      rng <- dashboard_parse_date(input$dash_filter_date_range)
      keep <- is.na(d) | (d >= rng[1] & d <= rng[2])
      out <- out[keep, , drop = FALSE]
    }
    out
  })

  output$studio_dashboard_content <- renderUI({
    req(rv$instrument)
    if (is.null(rv$responses)) return(NULL)
    view <- input$dashboard_view %||% "Overview"
    resp <- dash_filtered_responses()
    instr <- rv$instrument

    if (identical(view, "Overview")) {
      date_range <- "Not available"
      if ("submitted_at" %in% names(resp)) {
        dts <- suppressWarnings(as.Date(substr(as.character(resp$submitted_at), 1, 10)))
        dts <- dts[!is.na(dts)]
        if (length(dts) > 1) {
          date_range <- paste0(format(min(dts), "%d %b"), " to ",
                               format(max(dts), "%d %b %Y"))
        }
      }
      kpi <- function(v, l) tags$div(class = "stat-box",
        tags$div(class = studio_stat_class(v), v), tags$div(class = "stat-lbl", l))
      return(tagList(
        tags$div(class = "stat-row",
          kpi(nrow(rv$responses), "Responses"),
          tags$div(class = "stat-box", id = "dash_filtered_tile",
            tags$div(class = "stat-val", nrow(resp)),
            tags$div(class = "stat-lbl", "Filtered responses")),
          kpi(length(dash_q_items()), "Items"),
          kpi(length(instr$scales %||% list()), "Scales"),
          kpi(length(instr$checks %||% list()), "Checks"),
          kpi(date_range, "Date range")
        ),
        tags$div(class = "card",
          tags$div(class = "card-title", "Questionnaire summary"),
          tags$p(class = "hint", paste0(
            "Title: ", instr$meta$title %||% "Untitled",
            "  |  Version: ", instr$meta$version %||% "Not available",
            "  |  Layout: ", if (identical(instr$render$mode, "conversational"))
              "one question at a time" else "pages of questions"))
        )
      ))
    }

    if (identical(view, "Items")) {
      qi <- dash_q_items()
      if (!length(qi)) return(tags$div(class = "card", "No question items."))
      ch <- stats::setNames(
        vapply(qi, `[[`, character(1), "id"),
        vapply(qi, function(i) paste0(i$id, ": ", substr(i$label %||% "", 1, 40)),
               character(1)))
      return(tagList(
        selectInput("dash_item_sel", "Select item", choices = ch, width = "420px"),
        tags$div(class = "card",
          tags$div(class = "card-title", "Response distribution"),
          shiny::plotOutput("studio_item_chart", height = "300px")),
        uiOutput("studio_item_table")
      ))
    }

    if (identical(view, "Scales")) {
      scs <- instr$scales %||% list()
      if (!length(scs)) return(tags$div(class = "card", "No scales defined."))
      ch <- stats::setNames(
        vapply(scs, `[[`, character(1), "id"),
        vapply(scs, function(s) paste0(s$id, ": ", s$label), character(1)))
      def_rows <- lapply(scs, function(s) {
        tags$tr(
          tags$td(s$id),
          tags$td(s$label %||% ""),
          tags$td(s$method %||% s$scoring %||% "mean"),
          tags$td(paste(s$items, collapse = ", ")),
          tags$td(paste(s$reverse %||% character(0), collapse = ", "))
        )
      })
      return(tagList(
        selectInput("dash_scale_sel", "Select scale", choices = ch, width = "380px"),
        tags$div(class = "card",
          tags$div(class = "card-title", "Scale score distribution"),
          shiny::plotOutput("studio_scale_chart", height = "280px")),
        if (length(scs) >= 2) {
          tags$div(class = "card",
            tags$div(class = "card-title", "Scale score correlations"),
            shiny::plotOutput("studio_scale_cor_chart", height = "320px"))
        },
        table_card("Scale definitions",
          headers = c("ID", "Label", "Method", "Items", "Reverse items"),
          rows = def_rows, empty_label = "No scales defined.")
      ))
    }

    tags$div(class = "card",
      tags$div(class = "card-title", "Raw responses"),
      tags$p(class = "hint", paste0("Showing the first 200 of ", nrow(resp), " rows.")),
      studio_scroll(shiny::tableOutput("studio_raw_table"), "Raw responses")
    )
  })

  output$studio_item_chart <- shiny::renderPlot({
    req(rv$instrument, rv$responses, input$dash_item_sel)
    resp <- dash_filtered_responses()
    if (!nrow(resp)) { plot.new(); text(.5, .5, "No responses match the filters.", col = dash_muted); return() }
    item <- dash_find(rv$instrument$items, input$dash_item_sel)
    if (is.null(item) || !input$dash_item_sel %in% names(resp)) {
      plot.new(); text(.5, .5, "No data for this item.", col = dash_muted); return()
    }
    col_data <- resp[[input$dash_item_sel]]
    t <- item$type
    cs <- dash_find(rv$instrument$choices, item$choice_set %||% "")
    gg <- tryCatch(sframe_plot_item_chart(item, col_data, cs), error = function(e) NULL)
    if (!is.null(gg)) { print(gg); return() }
    op <- par(mar = c(4, 9, 2, 1), bg = dash_surface); on.exit(par(op))
    if (t %in% c("likert", "single_choice", "multiple_choice")) {
      if (!is.null(cs)) {
        freq <- table(factor(col_data, levels = as.character(cs$values)))
        names(freq) <- cs$labels
      } else {
        freq <- table(col_data)
      }
      barplot(freq, horiz = TRUE, las = 1, col = dash_theme, border = NA,
              xlab = "Frequency", cex.names = .8, cex.axis = .8)
    } else if (t %in% c("numeric", "slider", "rating")) {
      num <- suppressWarnings(as.numeric(col_data)); num <- num[!is.na(num)]
      if (!length(num)) { plot.new(); text(.5, .5, "No numeric data."); return() }
      hist(num, col = dash_theme, border = dash_surface, main = NULL,
           xlab = item$label, ylab = "Count", las = 1, cex.axis = .8)
    } else {
      plot.new()
      text(.5, .5, paste0("Chart unavailable for type '", t, "'."), col = dash_muted)
    }
  }, bg = dash_surface)
  shiny::outputOptions(output, "studio_item_chart", suspendWhenHidden = FALSE)

  output$studio_item_table <- renderUI({
    req(rv$instrument, rv$responses, input$dash_item_sel)
    resp <- dash_filtered_responses()
    if (!nrow(resp)) return(tags$p(class = "hint", "No responses match the filters."))
    item <- dash_find(rv$instrument$items, input$dash_item_sel)
    if (is.null(item) || !input$dash_item_sel %in% names(resp)) return(NULL)
    col_data <- resp[[input$dash_item_sel]]
    if (item$type %in% c("likert", "single_choice", "multiple_choice")) {
      cs <- dash_find(rv$instrument$choices, item$choice_set %||% "")
      if (!is.null(cs)) {
        freq <- table(factor(col_data, levels = as.character(cs$values)))
        labs <- cs$labels
        vals <- as.character(cs$values)
      } else {
        freq <- table(col_data); labs <- names(freq); vals <- names(freq)
      }
      tot <- sum(freq)
      rows <- lapply(seq_along(freq), function(i) tags$tr(
        tags$td(vals[i]), tags$td(labs[i]), tags$td(as.integer(freq[i])),
        tags$td(if (tot > 0) sprintf("%.1f%%", 100 * freq[i] / tot) else "0%")
      ))
      table_card("Frequency counts",
        headers = c("Value", "Label", "Count", "Percent"),
        rows = rows, empty_label = "No responses.")
    } else if (item$type %in% c("numeric", "slider", "rating")) {
      num <- suppressWarnings(as.numeric(col_data)); num <- num[!is.na(num)]
      if (!length(num)) return(NULL)
      rows <- list(tags$tr(
        tags$td(length(num)), tags$td(round(mean(num), 2)), tags$td(round(stats::sd(num), 2)),
        tags$td(round(min(num), 2)), tags$td(round(stats::median(num), 2)), tags$td(round(max(num), 2))
      ))
      rng <- sframe_item_range_text(item)
      tagList(
        table_card("Summary statistics",
          headers = c("N", "Mean", "SD", "Min", "Median", "Max"),
          rows = rows, empty_label = "No numeric data."),
        if (nzchar(rng)) tags$p(class = "hint sf-accepted-range",
                                paste0("Accepted values ", rng, ".")))
    } else {
      NULL
    }
  })
  shiny::outputOptions(output, "studio_item_table", suspendWhenHidden = FALSE)

  output$studio_scale_chart <- shiny::renderPlot({
    req(rv$instrument, rv$responses, input$dash_scale_sel)
    resp <- dash_filtered_responses()
    if (!nrow(resp)) { plot.new(); text(.5, .5, "No responses match the filters.", col = dash_muted); return() }
    sc <- dash_find(rv$instrument$scales, input$dash_scale_sel)
    if (is.null(sc)) return()
    cols <- intersect(sc$items, names(resp))
    if (!length(cols)) {
      plot.new(); text(.5, .5, "Scale items not in responses.", col = dash_muted); return()
    }
    nums <- lapply(resp[cols], function(x) suppressWarnings(as.numeric(x)))
    scores <- rowMeans(do.call(cbind, nums), na.rm = TRUE); scores <- scores[!is.na(scores)]
    if (!length(scores)) {
      plot.new(); text(.5, .5, "No valid scale scores.", col = dash_muted); return()
    }
    gg <- tryCatch(sframe_plot_scale_chart(scores, sc$label), error = function(e) NULL)
    if (!is.null(gg)) { print(gg); return() }
    op <- par(mar = c(4, 4, 2, 1), bg = dash_surface); on.exit(par(op))
    hist(scores, col = dash_theme, border = dash_surface, main = NULL,
         xlab = paste0(sc$label, " score"), ylab = "Count", las = 1, cex.axis = .8)
    abline(v = mean(scores), col = dash_danger, lwd = 2, lty = 2)
  }, bg = dash_surface)
  shiny::outputOptions(output, "studio_scale_chart", suspendWhenHidden = FALSE)

  output$studio_raw_table <- shiny::renderTable({
    req(rv$responses)
    head(dash_filtered_responses(), 200)
  }, striped = TRUE, hover = TRUE, bordered = FALSE, width = "100%", na = "")

  output$dash_dl_csv <- downloadHandler(
    filename = function() {
      paste0(gsub("[^a-zA-Z0-9]", "_", rv$instrument$meta$title %||% "survey"),
             "_responses.csv")
    },
    content = function(file) {
      utils::write.csv(dash_filtered_responses(), file, row.names = FALSE, na = "")
    }
  )

  output$export_gate <- renderUI({
    if (is.null(rv$instrument)) {
      no_instrument_next("export files")
    }
  })

  # A non-clickable placeholder shown when an export is not yet possible, so the
  # user cannot trigger a download that would error.
  export_disabled_btn <- function(label, hint, primary = FALSE) {
    tagList(
      tags$button(type = "button", class = if (primary) "btn btn-primary sf-primary" else "btn btn-outline sf-secondary", disabled = NA,
        shiny::icon("download"), " ", label),
      tags$p(class = "hint", hint)
    )
  }

  output$export_sframe_ui <- renderUI({
    if (isTRUE(draft_result()$valid) && !is.null(draft_result()$revision_problem)) {
      # An edited file needs its change disclosed on the Amendments screen, or
      # an explicit decision to save it as a new instrument.
      tagList(
        tags$p(class = "hint", draft_result()$revision_problem),
        checkboxInput("export_as_new",
          "Save as a new questionnaire, without the previous amendment log", value = FALSE),
        downloadButton("download_sframe_btn", "Download .sframe", class = "btn-outline sf-secondary")
      )
    } else if (isTRUE(draft_result()$valid)) {
      downloadButton("download_sframe_btn", "Download .sframe", class = "btn-outline sf-secondary")
    } else {
      export_disabled_btn(
        "Download .sframe",
        "Open or build a valid questionnaire before downloading the .sframe file.")
    }
  })

  output$export_report_ui <- renderUI({
    if (!is.null(rv$instrument) && is.null(rv$responses)) {
      # With no responses, render_report() writes the pre-analysis plan, the
      # document a student submits to OSF, Zenodo or an ethics committee, so
      # the button says so.
      tagList(
        downloadButton("download_report_btn", "Export pre-analysis plan", class = "btn-primary sf-primary"),
        tags$p(class = "hint",
          "No responses are loaded, so this writes your pre-analysis plan, ready to submit to OSF, Zenodo or an ethics committee."))
    } else if (!is.null(rv$instrument)) {
      # The plan stays 1 click away once responses are loaded: a study that
      # has collected data may still need it, for a registration or an
      # ethics committee.
      tagList(
        downloadButton("download_report_btn", "Export report", class = "btn-primary sf-primary"),
        downloadButton("download_plan_btn", "Export pre-analysis plan", class = "btn-outline sf-secondary"))
    } else {
      export_disabled_btn(
        "Export report",
        "Open or build a valid questionnaire before generating the report.", primary = TRUE)
    }
  })

  output$download_sframe_btn <- downloadHandler(
    filename = function() {
      title <- draft_result()$instrument$meta$title %||% "survey"
      paste0(gsub("[^a-zA-Z0-9]", "_", title), ".sframe")
    },
    content = function(file) {
      draft <- draft_result()
      if (!draft$valid) {
        stop("Draft validation must pass before exporting a .sframe file.")
      }
      tmp <- tempfile(fileext = ".sframe")
      instrument <- draft$instrument
      as_new <- !is.null(draft$revision_problem) && isTRUE(input$export_as_new)
      if (!is.null(draft$revision_problem) && !as_new) {
        stop(draft$revision_problem)
      }
      if (as_new) {
        instrument$amendments <- list()
        attr(instrument, "sframe_origin") <- NULL
      }
      write_sframe(instrument, tmp, overwrite = TRUE, new_instrument = as_new)
      file.copy(tmp, file, overwrite = TRUE)
    }
  )

  output$export_source_ui <- renderUI({
    if (!is.null(rv$instrument)) {
      downloadButton("download_source_btn", "Download source (.zip)", class = "btn-outline sf-secondary")
    } else {
      export_disabled_btn("Download source (.zip)",
        "Open or build a valid questionnaire before writing the source.")
    }
  })

  output$export_registration_ui <- renderUI({
    if (!is.null(rv$instrument)) {
      downloadButton("download_registration_btn", "Download answers", class = "btn-outline sf-secondary")
    } else {
      export_disabled_btn("Download answers",
        "Open or build a valid questionnaire before writing the registration answers.")
    }
  })

  # Word when Quarto is found, else a web page, which needs nothing.
  registration_format <- function() if (isTRUE(sframe_studio_quarto_note()$ok)) "docx" else "html"
  output$download_registration_btn <- downloadHandler(
    filename = function() paste0(
      gsub("[^a-zA-Z0-9]", "_", (rv$instrument$meta$title %||% "survey")), "_",
      input$reg_registry %||% "osf", "_registration.", registration_format()),
    content = function(file) {
      tryCatch({
        tmp <- tempfile(fileext = paste0(".", registration_format()))
        sframe_registration_answers(rv$instrument, input$reg_registry %||% "osf",
                                    output_file = tmp, format = registration_format())
        file.copy(tmp, file, overwrite = TRUE)
      }, error = function(e) {
        showNotification(paste("Registration answers error:", conditionMessage(e)), type = "error")
      })
    }
  )

  # The .qmd folder from render_report(format = "qmd"), zipped with the
  # folder at its root, so it unpacks as 1 folder for RStudio or Positron.
  output$download_source_btn <- downloadHandler(
    filename = function() paste0(
      gsub("[^a-zA-Z0-9]", "_", (rv$instrument$meta$title %||% "survey")), "_report_source.zip"),
    content = function(file) {
      # The finished report is rendered too, which can take a minute.
      showNotification("Building the source folder and the finished report. This can take a minute.",
                       id = "src_busy", duration = NULL, type = "message")
      on.exit(removeNotification("src_busy"), add = TRUE)
      tryCatch({
        dir <- file.path(tempfile("src-"), "report_source")
        dir.create(dirname(dir))
        studio_excl(do.call(render_report, c(studio_report_args(), list(format = "qmd", output_file = dir))))
        # The finished report beside the folder, in the format chosen on
        # Export report, so the zip holds what the source renders to.
        fmt <- input$rpt_format %||% "html"
        finished <- paste0(if (is.null(rv$responses)) "pre_analysis_plan." else "report.", fmt)
        made <- tryCatch({
          studio_excl(do.call(render_report, c(studio_report_args(),
                                   list(format = fmt, output_file = file.path(dirname(dir), finished)))))
          file.exists(file.path(dirname(dir), finished))
        }, error = function(e) FALSE)
        old <- setwd(dirname(dir))
        on.exit(setwd(old), add = TRUE)
        utils::zip(file, c(basename(dir), if (isTRUE(made)) finished), flags = "-r9Xq")
      }, error = function(e) {
        showNotification(paste("Source error:", conditionMessage(e)), type = "error")
      })
    }
  )

  # The Interpretations card is a JASP/JAMOVI-style output canvas: every
  # research question is one self-contained block in reading order (badges,
  # the APA line, the numbers table, the chart), the planned decision rule
  # sits directly above the box where you write the interpretation that
  # answers it, and a "Copy result" button gets one output out without
  # generating a whole report. This is the single place to read a result and
  # write about it, rather than switching between the Run stage (which has
  # the chart but no writing box) and a text-only interpretation list.
  # "Not written yet", or "Written · 2 sentences", as the Interpret card
  # shows it; the page's script keeps it current as the user types.
  studio_interp_status <- function(text) {
    text <- trimws(text %||% "")
    if (!nzchar(text)) return("Not written yet")
    ends <- gregexpr("[.!?](\\s|$)", text)[[1]]
    n <- max(1L, sum(ends > 0))
    paste0("Written \u00b7 ", n, if (n == 1) " sentence" else " sentences")
  }
  output$export_interpretations_ui <- renderUI({
    req(rv$instrument)
    plan <- rv$instrument$analysis_plan %||% list()
    if (length(plan) == 0) {
      return(tags$p(class = "hint",
        "Declare the analyses in Plan to add interpretations."))
    }
    results <- NULL
    all_plot_tags <- list()
    if (!is.null(rv$responses)) {
      results <- analysis_results_r()
      if (inherits(results, "error")) {
        results <- NULL
      } else {
        all_plot_tags <- analysis_result_plot_tags_r()
      }
    }
    result_block_ids <- if (!is.null(results)) {
      vapply(results, function(r) r$block_id %||% "", character(1))
    } else {
      character(0)
    }
    # The interpretations kept on this computer fill the boxes not typed in
    # yet this session.
    saved <- interp_saved_r()
    key <- interp_key_r()
    fields <- lapply(seq_along(plan), function(i) {
      block <- plan[[i]]
      block_id <- block$id %||% ""
      fld <- studio_interp_input_id(i, block_id, key)
      result <- NULL
      plot_tags <- list()
      hit_idx <- match(block_id, result_block_ids)
      if (!is.na(hit_idx)) {
        result <- results[[hit_idx]]
        plot_tags <- all_plot_tags[[hit_idx]] %||% list()
      }
      # Each research question shows its result and, side by side, the
      # interpretation box and how the report reads it. The result's table and chart fold under the box's
      # heading, so 36 research questions still read as a list.
      typed <- shiny::isolate(input[[fld]])
      written <- typed %||% saved[[block_id]] %||% ""
      tags$div(class = "card sf-interp-card", `data-rq` = block_id,
        tags$div(class = "sf-interp-head",
          tags$span(class = "sf-interp-q",
            tags$span(class = "card-title", studio_rq_heading(i, block_id)),
            tags$span(class = "sf-interp-text", block$research_question %||% "")),
          if (is.null(result)) {
            tags$p(class = "hint", "Upload response data to see the result while you write.")
          } else if (!is.null(result$error)) {
            tags$p(class = "hint", paste("Error:", result$error))
          } else if (nzchar(result$apa %||% "")) {
            tags$p(class = "sf-interp-result", tags$strong("Result: "), HTML(sframe_apa_html(result$apa)))
          },
          if (nzchar(block$decision_rule %||% "")) {
            tags$p(class = "hint", paste("Planned decision rule:", block$decision_rule))
          }),
        if (!is.null(result) && is.null(result$error)) {
          tags$details(class = "result-canvas-block sf-interp-more", `data-rq` = block_id,
            tags$summary("Table and chart"),
            tags$div(
              tags$span(class = "vbadge", sframe_method_words(block$method %||% block$test %||% "")),
              if (!is.null(result$effect_label)) {
                tags$span(class = "vbadge", paste(result$effect_label, "effect"))
              }
            ),
            studio_result_tables(result, paste(studio_rq_heading(i, block_id), "result table")),
            if (!is.null(result$syntax)) tags$pre(class = "sf-code", result$syntax),
            do.call(tagList, plot_tags),
            studio_copy_result_btn())
        },
        tags$div(class = "sf-interp-foot",
          tags$label(class = "vmeta-lbl", `for` = fld, "Interpretation"),
          tags$span(class = "sf-interp-status", `data-written` = tolower(nzchar(trimws(written))),
                    studio_interp_status(written))),
        # The text on the left and how the report prints it on the right,
        # stacked on a narrow screen.
        tags$div(class = "sf-interp-write",
          htmltools::tagQuery(sframe_studio_cite_field(textAreaInput(fld, NULL,
            value = written,
            rows = 6, width = "100%",
            placeholder = "State what this result means for the research question."), sprintf("Interpretation of %s", block_id)))$
            find("textarea")$addAttrs(`data-preview-label` = "How it reads in the report")$allTags())
      )
    })
    do.call(tagList, fields)
  })

  # Collect the non-empty Export-screen interpretation fields as the named
  # list render_report() expects, keyed by plan block id.
  studio_collect_interpretations <- function() {
    out <- studio_interp_current()
    if (length(out) > 0) out else NULL
  }

  # Each research question's interpretation: the box's text, or the saved
  # text for a box not shown yet (the Interpret tab never opened).
  interp_saved_r <- reactive(sframe_interp_store_read(rv$instrument))
  interp_key_r <- reactive(substr(sframe_interp_store_key(rv$instrument), 1L, 8L))
  studio_interp_current <- function() {
    plan <- rv$instrument$analysis_plan %||% list()
    saved <- interp_saved_r()
    out <- list()
    for (i in seq_along(plan)) {
      block_id <- plan[[i]]$id %||% ""
      if (!nzchar(block_id)) next
      typed <- input[[studio_interp_input_id(i, block_id, interp_key_r())]]
      text <- trim_or_null(if (is.null(typed)) saved[[block_id]] else typed)
      if (!is.null(text)) out[[block_id]] <- text
    }
    out
  }
  # Saved as the user types, once the boxes are on the page for this
  # questionnaire.
  interp_to_save <- debounce(reactive({
    plan <- rv$instrument$analysis_plan %||% list()
    shown <- any(vapply(seq_along(plan), function(i)
      !is.null(input[[studio_interp_input_id(i, plan[[i]]$id %||% "", interp_key_r())]]), logical(1)))
    list(shown = shown, interp = studio_interp_current())
  }), 800)
  observe({
    x <- interp_to_save()
    if (!isTRUE(x$shown) || is.null(shiny::isolate(rv$instrument))) return()
    shiny::isolate(sframe_interp_store_write(rv$instrument, x$interp))
  })
  observeEvent(input$interp_clear, {
    showModal(modalDialog(
      title = "Clear the saved interpretations?",
      "This empties every interpretation of this questionnaire, here and on this computer. It cannot be undone.",
      footer = tagList(modalButton("Keep them"),
                       actionButton("interp_clear_ok", "Clear interpretations", class = "btn-danger"))))
  })
  observeEvent(input$interp_clear_ok, {
    removeModal()
    plan <- rv$instrument$analysis_plan %||% list()
    for (i in seq_along(plan))
      updateTextAreaInput(session, studio_interp_input_id(i, plan[[i]]$id %||% "", interp_key_r()), value = "")
    sframe_interp_store_write(rv$instrument, list())
    showNotification("The saved interpretations are cleared.", type = "message")
  })

  # Configure shows the instrument's own title and authors, set in Survey
  # settings, so the user sees what the report will print. Changing a field
  # overrides it for the report only; left as filled, the instrument's own
  # are used, which keeps each author's ORCID iD and affiliation and lets
  # the plan keep its "Pre-analysis plan:" title.
  studio_meta_title <- function() as.character(rv$instrument$meta$title %||% "")[1]
  studio_meta_authors <- function() {
    paste(vapply(sframe_author_list(rv$instrument$meta$authors),
                 function(a) as.character(a$name %||% "")[1], character(1)), collapse = ", ")
  }
  rpt_meta_shown <- reactiveValues(title = NULL, authors = NULL)
  observeEvent(rv$instrument, {
    t <- studio_meta_title(); a <- studio_meta_authors()
    # A field the user has not changed follows the instrument.
    if (is.null(rpt_meta_shown$title) || identical(input$rpt_title %||% "", rpt_meta_shown$title %||% "") ||
        !nzchar(input$rpt_title %||% "")) updateTextInput(session, "rpt_title", value = t)
    if (is.null(rpt_meta_shown$authors) || identical(input$rpt_authors %||% "", rpt_meta_shown$authors %||% "") ||
        !nzchar(input$rpt_authors %||% "")) updateTextInput(session, "rpt_authors", value = a)
    rpt_meta_shown$title <- t
    rpt_meta_shown$authors <- a
  }, ignoreNULL = TRUE)

  studio_report_title <- function() {
    t <- trim_or_null(input$rpt_title)
    if (is.null(t) || identical(t, studio_meta_title())) NULL else t
  }

  studio_report_authors <- function() {
    if (identical(trimws(input$rpt_authors %||% ""), studio_meta_authors())) return(NULL)
    a <- trimws(strsplit(input$rpt_authors %||% "", ",", fixed = TRUE)[[1]])
    a <- a[nzchar(a)]
    if (length(a) > 0) a else NULL
  }

  # Only the figure settings given, so an empty field keeps the engine's own.
  studio_report_figures <- function() {
    f <- list(width = input$rpt_fig_width, height = input$rpt_fig_height,
              dpi = input$rpt_fig_dpi)
    f <- Filter(function(v) is.numeric(v) && length(v) == 1 && !is.na(v) && v > 0, f)
    if ((input$rpt_fig_format %||% "default") %in% c("png", "svg")) f$format <- input$rpt_fig_format
    if (length(f) > 0) f else NULL
  }

  # Which engine will write the report, and what the built-in one cannot do.
  output$export_engine_note <- renderUI({
    note <- sframe_studio_quarto_note()
    tags$p(id = "quarto_status", class = paste("plan-msg", if (note$ok) "ok"), note$text)
  })

  # The Export report pane is hidden until it is opened, and its link must
  # be ready before, as a hidden output is otherwise not drawn.
  for (o in c("export_report_ui", "export_engine_note", "export_source_ui", "export_registration_ui"))
    outputOptions(output, o, suspendWhenHidden = FALSE)
  # Which sections have nothing to show, and why, so their switches say so.
  observe({
    session$sendCustomMessage("studio-rpt-sections",
      as.list(sframe_studio_report_section_reasons(rv$instrument, rv$responses)))
  })
  # Preview: an HTML render into a folder Shiny serves, shown in a frame.
  # The options it was built with are kept, so the pane says when one has
  # changed since.
  preview_dir <- tempfile("sf-preview-")
  dir.create(preview_dir)
  shiny::addResourcePath("sf-preview", preview_dir)
  preview_state <- reactiveValues(file = NULL, key = NULL, error = NULL)
  studio_preview_key <- function() {
    a <- studio_report_args()
    a$instrument <- if (is.null(a$instrument)) "" else sframe_hash_value(a$instrument)
    a$data <- if (is.null(a$data)) "" else sframe_sha256_text(paste(utils::capture.output(utils::write.csv(a$data)), collapse = "\n"))
    paste(deparse(a), collapse = "\n")
  }
  observeEvent(input$rpt_preview_btn, {
    req(rv$instrument)
    name <- sprintf("preview-%s.html", format(Sys.time(), "%H%M%OS3"))
    out <- file.path(preview_dir, gsub("[^A-Za-z0-9.-]", "", name))
    key <- studio_preview_key()
    res <- shiny::withProgress(message = "Building the preview", value = 0.3, tryCatch({
      studio_excl(do.call(render_report, c(studio_report_args(), list(format = "html", output_file = out))))
      NULL
    }, error = function(e) conditionMessage(e)))
    if (is.null(res) && file.exists(out)) {
      old <- preview_state$file
      if (!is.null(old)) unlink(file.path(preview_dir, old))
      preview_state$file <- basename(out)
      preview_state$key <- key
      preview_state$error <- NULL
    } else {
      preview_state$error <- res %||% "The preview could not be built."
    }
  })
  output$rpt_preview_status <- renderUI({
    if (!is.null(preview_state$error)) {
      return(tags$span(class = "plan-msg", paste("The preview could not be built:", preview_state$error)))
    }
    if (is.null(preview_state$file)) return(tags$span(class = "hint", "No preview yet."))
    if (!identical(preview_state$key, studio_preview_key())) {
      return(tags$span(class = "plan-msg", id = "rpt_preview_stale",
                       "An option or the data has changed since this preview. Build it again to see the change."))
    }
    tags$span(class = "plan-msg ok", "Up to date with the options on Configure.")
  })
  output$rpt_preview_frame <- renderUI({
    req(preview_state$file)
    tags$iframe(id = "rpt_preview_iframe", src = paste0("sf-preview/", preview_state$file),
                title = "Report preview", class = "rpt-preview")
  })
  # The Sections choice. Standard and Full tick their boxes; a box ticked by
  # hand moves the choice to whichever preset it now matches, else Custom.
  studio_section_boxes <- c(study = "rpt_study", quality = "rpt_quality", missing = "rpt_missing",
                            descriptives = "rpt_descriptives", distributions = "rpt_distributions",
                            reliability = "rpt_reliability", analysis = "rpt_analysis",
                            references = "rpt_references", codebook = "rpt_codebook",
                            models = "rpt_models", provenance = "rpt_provenance",
                            reproducibility = "rpt_reproducibility")
  observeEvent(input$rpt_preset, {
    if (identical(input$rpt_preset, "custom")) return()
    preset <- sframe_report_section_defaults(input$rpt_preset)
    for (k in names(studio_section_boxes))
      updateCheckboxInput(session, studio_section_boxes[[k]], value = preset[[k]])
  }, ignoreInit = TRUE)
  observe({
    ticked <- vapply(studio_section_boxes, function(id) isTRUE(input[[id]]), logical(1))
    matches <- function(p) identical(unname(ticked), unname(sframe_report_section_defaults(p)[names(studio_section_boxes)]))
    now <- if (matches("standard")) "standard" else if (matches("full")) "full" else "custom"
    if (!identical(isolate(input$rpt_preset), now))
      updateRadioButtons(session, "rpt_preset", selected = now)
  })
  # The options on Configure, shared by the finished report and the source.
  studio_report_args <- function() list(
    instrument = rv$instrument,
    data = rv$responses,
    open = FALSE,
    include_codebook = isTRUE(input$rpt_codebook),
    include_quality = isTRUE(input$rpt_quality),
    include_missing = isTRUE(input$rpt_missing),
    include_descriptives = isTRUE(input$rpt_descriptives),
    include_reliability = isTRUE(input$rpt_reliability),
    include_analysis = isTRUE(input$rpt_analysis),
    include_models = isTRUE(input$rpt_models),
    include_study = !isFALSE(input$rpt_study),
    include_distributions = isTRUE(input$rpt_distributions),
    include_references = !isFALSE(input$rpt_references),
    include_provenance = isTRUE(input$rpt_provenance),
    include_reproducibility = isTRUE(input$rpt_reproducibility),
    # Full prints the whole Descriptives table; Standard and Custom leave out
    # what a research question in Results reports.
    sections = if (identical(input$rpt_preset, "full")) "full" else "standard",
    plot_palette = input$rpt_palette %||% "web",
    interpretations = studio_collect_interpretations(),
    show_code = !isFALSE(input$rpt_show_code),
    title = studio_report_title(),
    authors = studio_report_authors(),
    csl = sframe_studio_csl(input$rpt_style, input$rpt_csl),
    figures = studio_report_figures() %||% getOption("surveyframe.figures")
  )

  output$download_report_btn <- downloadHandler(
    filename = function() {
      paste0(
        gsub("[^a-zA-Z0-9]", "_", (rv$instrument$meta$title %||% "survey")),
        if (is.null(rv$responses)) "_pre_analysis_plan." else "_report.",
        input$rpt_format %||% "html"
      )
    },
    content = function(file) {
      tryCatch({
        studio_excl(do.call(render_report, c(studio_report_args(), list(format = input$rpt_format %||% "html", output_file = file))))
      }, error = function(e) {
        showNotification(paste("Report error:", conditionMessage(e)), type = "error")
      })
    }
  )
  # The pre-analysis plan with responses loaded: the same render without them.
  # What a preregistration asks for that the plan does not state yet. The
  # plan document prints only what was planned, so the list lives here.
  output$plan_todo_ui <- renderUI({
    req(rv$instrument)
    todo <- sframe_plan_todo(rv$instrument)
    if (!length(todo)) {
      return(tags$p(class = "hint", "The plan states everything a preregistration asks for."))
    }
    tagList(
      tags$p(class = "hint", paste0(
        "A preregistration also asks for ", length(todo), " thing", if (length(todo) > 1) "s",
        " the plan does not state yet. Add them on Design, in Survey settings under Study, ",
        "and a decision rule in each research question's Plan dialog.")),
      tags$ul(class = "plan-todo", lapply(todo, tags$li)))
  })

  output$download_plan_btn <- downloadHandler(
    filename = function() paste0(gsub("[^a-zA-Z0-9]", "_", (rv$instrument$meta$title %||% "survey")),
                                 "_pre_analysis_plan.", input$rpt_format %||% "html"),
    content = function(file) {
      tryCatch({
        args <- studio_report_args()
        args$data <- NULL
        studio_excl(do.call(render_report, c(args, list(format = input$rpt_format %||% "html", output_file = file))))
      }, error = function(e) {
        showNotification(paste("Plan error:", conditionMessage(e)), type = "error")
      })
    }
  )
  outputOptions(output, "download_report_btn", suspendWhenHidden = FALSE)
  outputOptions(output, "download_plan_btn", suspendWhenHidden = FALSE)
  outputOptions(output, "download_source_btn", suspendWhenHidden = FALSE)
  outputOptions(output, "download_registration_btn", suspendWhenHidden = FALSE)
}

shinyApp(ui = ui, server = server)
