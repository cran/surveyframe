# statistics_reports.R
# Core survey statistics and structured reporting helpers.

# The 1 cleaning every analysis runner, the descriptives and the missing data
# report start from: a blank answer
# (sframe_is_blank(): empty, or only white space) is missing in a text or
# factor column, and a factor keeps only the levels that have answers.
# read_responses() already made blanks missing, but data built by hand or
# passed from a host reached the runners with "" as an answer: valid in the
# missing data report, a category in Fisher's test, ANOVA, Kruskal-Wallis,
# McNemar and two-way ANOVA, a third group that stopped the t test, and a
# numeric column held as text with blanks had no descriptives. An unused
# factor level gave the chi-square test an empty row and a raw R error.
sframe_analysis_frame <- function(data) {
  if (!is.data.frame(data)) return(data)
  for (col in names(data)) {
    x <- data[[col]]
    if (is.factor(x)) {
      blank <- sframe_is_blank(x)
      if (any(blank)) x[blank] <- NA
      x <- droplevels(x)
      if (!identical(x, data[[col]])) data[[col]] <- x
    } else if (is.character(x)) {
      blank <- sframe_is_blank(x)
      if (any(blank)) {
        x[blank] <- NA_character_
        data[[col]] <- x
      }
    }
  }
  data
}

# A column as numbers. A factor is read through its labels: as.numeric() on a
# factor gives level positions, so a factor holding 10 and 20 became 1 and 2.
# A factor whose labels are not numbers is an error. Character values that are
# not numbers become NA, as before.
sframe_num <- function(x) {
  if (is.factor(x)) return(sframe_as_measure(x, "a factor column"))
  suppressWarnings(as.numeric(x))
}

# TRUE where a column is numeric or logical, or text or a factor whose values all read
# as numbers ("1", "2.5"), the rule regression predictors follow. Category
# codes such as "online" do not.
sframe_reads_as_numbers <- function(x) {
  if (is.numeric(x) || is.logical(x)) return(TRUE)
  labels <- as.character(x)
  as_num <- suppressWarnings(as.numeric(labels))
  all(is.na(labels) | !is.na(as_num))
}

# Regression predictors: a single_choice or multiple_choice item enters as a
# category, whatever its codes look like, since a nominal code has no size
# (region coded 1, 2, 3 entered as 1 slope, as if East were 3 times North).
# Other numeric columns, and text or factor columns whose values all read as
# numbers, enter as numbers. Any other text or factor column enters as a
# category. A category's levels follow sframe_category_levels(), so its
# reference is the first declared code with answers, in every locale.
sframe_predictor_frame <- function(data, predictors,
                                   instrument = .sframe_text_label_env$instrument) {
  out <- lapply(predictors, function(col) {
    x <- data[[col]]
    if (identical(sframe_choice_column_kind(instrument, col), "single")) {
      return(sframe_category_factor(x, col, instrument = instrument))
    }
    if (is.numeric(x)) return(x)
    labels <- as.character(x)
    as_num <- suppressWarnings(as.numeric(labels))
    if (all(is.na(labels) | !is.na(as_num))) return(as_num)
    sframe_category_factor(x, col, instrument = instrument)
  })
  stats::setNames(as.data.frame(out, stringsAsFactors = FALSE), predictors)
}

# The levels of each categorical predictor in a model frame, after unused
# levels are dropped, as list(column = levels). The first level is the
# reference the other levels' terms are compared with.
sframe_predictor_coding <- function(df, predictors) {
  cats <- predictors[vapply(predictors, function(p) is.factor(df[[p]]), logical(1))]
  stats::setNames(lapply(cats, function(p) levels(df[[p]])), cats)
}

# 1 sentence per categorical predictor naming its reference category, for a
# model's result text. Empty when no predictor is categorical.
sframe_coding_sentence <- function(coding) {
  if (!length(coding)) return("")
  parts <- vapply(names(coding), function(p) {
    lev <- coding[[p]]
    k <- length(lev) - 1L
    sprintf("%s enters as %s against the reference category %s.",
            sframe_text_var(p), sframe_count_noun(k, "indicator term"),
            sframe_text_value(p, lev[1]))
  }, character(1))
  paste(parts, collapse = " ")
}

# A sentence and the coding note after it, with 1 space between.
sframe_with_coding <- function(text, coding) {
  note <- sframe_coding_sentence(coding)
  if (!nzchar(note)) return(text)
  text <- sub("\\s+$", "", text)
  if (!grepl("[.!?]$", text)) text <- paste0(text, ".")
  paste(text, note)
}

# The scales a psychometric block selects: scale ids named in its roles, and
# scales holding any item it names. NULL, meaning every scale, when it names
# neither.
sframe_block_scales <- function(roles, instrument) {
  named <- unique(as.character(unlist(
    roles[intersect(names(roles), c("scales", "scale", "items", "variables"))])))
  if (length(named) == 0) return(NULL)
  ids <- vapply(instrument$scales, function(s) s$id, character(1))
  holding <- vapply(instrument$scales, function(s) any(s$items %in% named),
                    logical(1))
  selected <- unique(c(intersect(named, ids), ids[holding]))
  if (length(selected) == 0) NULL else selected
}

# The quality block, with its configuration. The respondent id and timestamp
# columns come from the block, or the standard collected column names when
# present, so the duplicate and timing checks run on collected data.
sframe_run_quality <- function(data, instrument, roles, options) {
  pick <- function(role, default) {
    given <- sframe_role_values(roles, role)
    given <- as.character(options[[role]] %||% given)
    if (length(given) > 0 && nzchar(given[1])) return(given[1])
    if (default %in% colnames(data)) default else NULL
  }
  args <- list(
    data = data, instrument = instrument,
    respondent_id = pick("respondent_id", "respondent_id"),
    submitted_at = pick("submitted_at", "submitted_at"),
    started_at = pick("started_at", "started_at")
  )
  for (key in c("time_min", "missing_threshold", "straightline_min_items",
                "speed_ratio", "duplicate_window", "exclude")) {
    if (!is.null(options[[key]])) args[[key]] <- options[[key]]
  }
  do.call(sframe_quality_results, args)
}

#' The quality screen the plan declares
#'
#' Runs [sframe_quality_results()] with the settings of the plan's data
#' quality question: its speed cut-off, missing threshold, duplicate window
#' and the flags that exclude. Without such a question it runs the defaults.
#' The respondent id and timestamp columns are found by their standard names.
#' SurveyStudio's Quality screen, the report and [run_analysis_plan()] read
#' the same screen, so they agree on who is excluded.
#'
#' @param data A data frame of responses.
#' @param instrument An `sframe` instrument.
#' @param respondent_id Character or NULL. A respondent id column to use when
#'   the plan names none. The column `respondent_id` is used when present.
#'
#' @return An `sframe_quality_report`. Its `flags` element lists who was
#'   flagged and why, and `exclusions` the respondents the plan excludes.
#' @export
#' @seealso [sframe_quality_results()], [run_analysis_plan()]
#' @examples
#' d <- sframe_demo("first_survey")
#' qr <- sframe_plan_quality(d$responses, d$instrument)
#' qr$exclusions
#' @family Responses functions
sframe_plan_quality <- function(data, instrument, respondent_id = NULL) {
  sframe_check_instrument(instrument)
  stopifnot(is.data.frame(data))
  blocks <- Filter(function(b) identical(tryCatch(sframe_analysis_method(b),
                                                  error = function(e) ""), "quality"),
                   instrument$analysis_plan %||% list())
  b <- if (length(blocks)) blocks[[1]] else list()
  opts <- b$options %||% list()
  # A respondent id column named on SurveyStudio's Check screen, unless the
  # plan names one.
  if (!is.null(respondent_id) && is.null(opts$respondent_id) &&
      !length(sframe_role_values(b$roles %||% list(), "respondent_id"))) {
    opts$respondent_id <- respondent_id
  }
  sframe_run_quality(data, instrument, b$roles %||% list(), opts)
}

# The rows the plan excludes, or none when its quality question excludes no
# one. A failed check excludes only through its fail_action or `exclude`.
sframe_plan_exclusions <- function(data, instrument) {
  qr <- tryCatch(sframe_plan_quality(data, instrument), error = function(e) NULL)
  if (is.null(qr) || is.null(qr$exclusions)) return(NULL)
  qr$exclusions
}

# The responses without the respondents the plan excludes, for the parts of
# a report that describe the data the analyses used. The full responses and
# the exclusions ride along as attributes, so the quality section and
# run_analysis_plan() still see everyone, and screening twice changes
# nothing. SurveyStudio can switch exclusions off (sframe_with_exclusions()).
sframe_screen_data <- function(data, instrument) {
  if (is.null(data) || !is.data.frame(data) ||
      !is.null(attr(data, "sframe_full_data")) ||
      isTRUE(attr(data, "sframe_no_exclusions"))) return(data)
  # Switched off: marked, so a report knitted in another process keeps it off.
  if (isFALSE(.sframe_text_label_env$exclusions)) {
    attr(data, "sframe_no_exclusions") <- TRUE
    return(data)
  }
  ex <- sframe_plan_exclusions(data, instrument)
  if (is.null(ex) || nrow(ex) == 0) return(data)
  out <- data[-ex$row, , drop = FALSE]
  rownames(out) <- NULL
  attr(out, "sframe_full_data") <- data
  attr(out, "sframe_exclusions") <- ex
  out
}

sframe_unscreened <- function(data) {
  if (is.null(data)) return(NULL)
  attr(data, "sframe_full_data") %||% data
}

# The quality report a report shows: the plan's own screen, over everyone.
sframe_report_quality <- function(data, instrument) {
  sframe_plan_quality(sframe_unscreened(data), instrument)
}

# Whether exclusions apply in this session (SurveyStudio can switch them off).
sframe_exclusions_on <- function(data = NULL) {
  !isFALSE(.sframe_text_label_env$exclusions) &&
    !isTRUE(attr(data, "sframe_no_exclusions"))
}

# Option keys each method reads. A key outside its method's list, and outside
# the keys every block may carry, is reported as ignored, so a setting that
# changed nothing does not look as if it applied. Methods absent from this map
# are not checked.
sframe_method_option_keys <- list(
  frequency = character(0), descriptives = "conf_level",
  missing_data = character(0),
  quality = c("respondent_id", "submitted_at", "started_at", "time_min",
              "missing_threshold", "straightline_min_items", "speed_ratio",
              "duplicate_window", "exclude"),
  reliability_alpha = character(0), reliability_omega = character(0),
  item_diagnostics = character(0), efa_readiness = "nfactors",
  efa_solution = "nfactors", cfa_lavaan_syntax = "ordered",
  crosstab = c("simulate_p_value", "percent"), chi_square = c("simulate_p_value", "percent"),
  fisher_exact = "simulate_p_value", mcnemar = "correct",
  cochran_q = character(0), mann_whitney = "alternative",
  t_test_ind = c("var_equal", "alternative"), t_test_pair = "alternative",
  kruskal_wallis = character(0), anova_one = "welch",
  anova_two = character(0), ancova = character(0),
  repeated_anova = "sphericity_correction", friedman = character(0),
  wilcoxon_pair = "alternative", correlation_pearson = "alternative",
  correlation_spearman = "alternative", correlation_kendall = "alternative",
  partial_correlation = "method", regression_linear = character(0),
  regression_logistic_binary = "event",
  regression_logistic_ordinal = character(0),
  regression_logistic_multinomial = character(0),
  firth_logistic = c("conf.level", "conf_level", "event"), moderation = character(0),
  mediation = "bootstrap"
)

sframe_ignored_options <- function(method, options) {
  known <- sframe_method_option_keys[[method]]
  if (is.null(known) || length(options) == 0) return(NULL)
  ignored <- setdiff(names(options), c(known, "alpha", "weights", "seed"))
  if (length(ignored) == 0) NULL else ignored
}

sframe_nonmissing <- function(x) {
  x[!is.na(x)]
}

sframe_skewness <- function(x) {
  x <- sframe_nonmissing(sframe_num(x))
  if (length(x) < 3) return(NA_real_)
  s <- stats::sd(x)
  if (is.na(s) || s == 0) return(NA_real_)
  mean((x - mean(x))^3) / s^3
}

sframe_kurtosis <- function(x) {
  x <- sframe_nonmissing(sframe_num(x))
  if (length(x) < 4) return(NA_real_)
  s <- stats::sd(x)
  if (is.na(s) || s == 0) return(NA_real_)
  mean((x - mean(x))^4) / s^4 - 3
}

sframe_ci_mean <- function(x, conf_level = 0.95) {
  x <- sframe_nonmissing(sframe_num(x))
  n <- length(x)
  if (n < 2) return(c(NA_real_, NA_real_))
  se <- stats::sd(x) / sqrt(n)
  crit <- stats::qt((1 + conf_level) / 2, df = n - 1)
  mean(x) + c(-1, 1) * crit * se
}

sframe_weighted_mean <- function(x, w) {
  x <- sframe_num(x)
  w <- sframe_num(w)
  ok <- !is.na(x) & !is.na(w) & w >= 0
  if (!any(ok) || sum(w[ok]) == 0) return(NA_real_)
  sum(x[ok] * w[ok]) / sum(w[ok])
}

sframe_role_values <- function(roles, names, default = character(0)) {
  if (is.null(roles) || !is.list(roles)) return(default)
  hits <- roles[intersect(names(roles), names)]
  vals <- unlist(hits, recursive = TRUE, use.names = FALSE)
  vals <- as.character(vals[!is.na(vals)])
  if (length(vals) == 0) default else vals
}

sframe_analysis_method <- function(block) {
  as.character(block$method %||% block$test %||% "")
}

sframe_analysis_roles <- function(block) {
  roles <- block$roles %||% list()
  vars <- as.character(block$variables %||% character(0))
  method <- sframe_analysis_method(block)
  if (length(roles) > 0) {
    return(roles)
  }
  switch(
    method,
    frequency = list(variable = vars),
    descriptives = list(variables = vars),
    missing_data = list(variables = vars),
    quality = list(variables = vars),
    scale_descriptives = list(variables = vars),
    reliability_alpha = list(items = vars),
    reliability_omega = list(items = vars),
    item_diagnostics = list(items = vars),
    efa_readiness = list(items = vars),
    efa_solution = list(items = vars),
    cfa_lavaan_syntax = list(model = vars[1]),
    sem_lavaan_syntax = list(model = vars[1]),
    seminr_syntax = list(model = vars[1]),
    chi_square = list(row = vars[1], column = vars[2]),
    fisher_exact = list(row = vars[1], column = vars[2]),
    crosstab = list(row = vars[1], column = vars[2]),
    mcnemar = list(before = vars[1], after = vars[2]),
    cochran_q = list(measures = vars),
    t_test_ind = list(group = vars[1], outcome = vars[2]),
    t_test_pair = list(before = vars[1], after = vars[2]),
    mann_whitney = list(group = vars[1], outcome = vars[2]),
    wilcoxon_pair = list(before = vars[1], after = vars[2]),
    anova_one = list(group = vars[1], outcome = vars[2]),
    anova_two = list(factor1 = vars[1], factor2 = vars[2], outcome = vars[3]),
    ancova = list(group = vars[1], covariates = vars[2], outcome = vars[3]),
    repeated_anova = list(measures = vars),
    kruskal_wallis = list(group = vars[1], outcome = vars[2]),
    friedman = list(measures = vars),
    correlation_pearson = list(x = vars[1], y = vars[2]),
    correlation_spearman = list(x = vars[1], y = vars[2]),
    correlation_kendall = list(x = vars[1], y = vars[2]),
    partial_correlation = list(x = vars[1], y = vars[2], controls = vars[-c(1, 2)]),
    regression_linear = list(predictors = utils::head(vars, -1), dependent = utils::tail(vars, 1)),
    regression_logistic_binary = list(predictors = utils::head(vars, -1), dependent = utils::tail(vars, 1)),
    regression_logistic_ordinal = list(predictors = utils::head(vars, -1), dependent = utils::tail(vars, 1)),
    regression_logistic_multinomial = list(predictors = utils::head(vars, -1), dependent = utils::tail(vars, 1)),
    firth_logistic = list(predictors = utils::head(vars, -1), dependent = utils::tail(vars, 1)),
    moderation = list(predictor = vars[1], moderator = vars[2], outcome = vars[3]),
    mediation = list(predictor = vars[1], mediator = vars[2], outcome = vars[3]),
    # Decision family. A block declared with plain `variables` names the
    # matrix items that carry the rated performance matrix; weights then have
    # to come from options, since nothing in a bare variable list says which
    # item holds them.
    topsis = list(performance_items = vars),
    vikor = list(performance_items = vars),
    moora = list(performance_items = vars),
    smart = list(performance_items = vars),
    waspas = list(performance_items = vars),
    promethee = list(performance_items = vars),
    electre = list(performance_items = vars),
    ahp = list(pairwise = vars[1]),
    anp = list(pairwise = vars[1]),
    dematel = list(pairwise = vars[1]),
    # Text family. `group` is optional so a bare
    # 2-element variable list still resolves without one.
    term_freq = list(item = vars[1], group = vars[2]),
    co_occurrence = list(item = vars[1]),
    topic_model_lda = list(item = vars[1]),
    stm_topics = list(item = vars[1]),
    ngram_freq = list(item = vars[1]),
    term_context = list(item = vars[1]),
    co_occurrence_network = list(item = vars[1]),
    tidy_sentiment = list(item = vars[1], group = vars[2]),
    quanteda_dfm = list(item = vars[1]),
    list(variables = vars)
  )
}

sframe_analysis_vars <- function(block) {
  unique(as.character(unlist(sframe_analysis_roles(block), recursive = TRUE, use.names = FALSE)))
}

sframe_inferential_methods <- c(
  "chi_square", "fisher_exact", "mcnemar", "cochran_q",
  "t_test_ind", "t_test_pair", "mann_whitney", "wilcoxon_pair",
  "anova_one", "anova_two", "ancova", "repeated_anova", "kruskal_wallis",
  "friedman", "correlation_pearson", "correlation_spearman",
  "correlation_kendall", "partial_correlation", "regression_linear",
  "regression_logistic_binary", "regression_logistic_ordinal",
  "regression_logistic_multinomial", "firth_logistic", "moderation", "mediation",
  "sem_lavaan_syntax"
)

sframe_method_uses_alpha <- function(method) {
  method %in% sframe_inferential_methods
}

sframe_require_columns <- function(data, cols, method) {
  cols <- as.character(cols)
  cols <- cols[!is.na(cols) & nzchar(cols)]
  missing <- setdiff(cols, colnames(data))
  if (length(missing) > 0) {
    return(paste0(method, " requires missing ", sframe_plural(length(missing), "column"), ": ",
                  paste(missing, collapse = ", "), "."))
  }
  NULL
}

#' Descriptive statistics report
#'
#' Computes survey descriptives for numeric, Likert and scale-score columns,
#' including missingness, mean, standard deviation, median, IQR, range,
#' skewness, kurtosis, standard error and confidence intervals.
#'
#' @param data A data.frame of responses. A blank answer (an empty string, or
#'   only spaces) counts as missing, and a factor's unused levels are dropped.
#' @param variables Character vector of variables. When `NULL`, numeric-like
#'   columns are used.
#' @param split_by Optional grouping variable.
#' @param conf_level Confidence level for the mean interval. Defaults to
#'   0.95.
#' @param weights Optional case-weight column, such as a design weight the
#'   researcher set. A named column missing from `data` is an error.
#'
#' @section Estimators:
#' `skewness` is \eqn{b_1 = m_3 / s^3} and `kurtosis` is
#' \eqn{b_2 - 3 = m_4 / s^4 - 3}, where \eqn{m_k} is the \eqn{k}th central
#' moment and \eqn{s} the sample standard deviation (divisor \eqn{n - 1}).
#' These are type 3 in `e1071::skewness()` and `e1071::kurtosis()`, and give 0
#' for a normal distribution. SPSS and jamovi print the bias-adjusted
#' \eqn{G_1} and \eqn{G_2} instead, which lie a little further from 0 in a
#' small sample. On 53 answers to a 5-point item, skewness was -0.71 here
#' against \eqn{G_1 = -0.75}, and kurtosis -0.25 against \eqn{G_2 = -0.03}.
#' Skewness needs 3
#' answers and kurtosis 4, or the cell is `NA`. `se` is \eqn{s / \sqrt{n}} and
#' the interval is the \eqn{t} interval for the mean on \eqn{n - 1} degrees
#' of freedom.
#'
#' @return An object of class `sframe_descriptives_report`. Its `table` has
#'   1 row per variable and group. `valid_n` and `missing_n` count the
#'   responses as given. A variable whose responses are not all numbers, such
#'   as a choice item's category codes, keeps those counts and has `NA` in
#'   every numeric column, since a mean or standard deviation does not apply.
#' @export
#' @examples
#' demo <- sframe_demo("two_group")
#' dr <- sframe_descriptives_results(demo$responses, variables = "sessions_attended",
#'                                   split_by = "format")
#' dr$table
#' @family Analyse functions
sframe_descriptives_results <- function(
    data,
    variables = NULL,
    split_by = NULL,
    conf_level = 0.95,
    weights = NULL
) {
  data <- sframe_analysis_frame(data)
  stopifnot(is.data.frame(data))
  if (is.null(variables)) {
    variables <- names(data)[vapply(data, function(x) any(!is.na(sframe_num(x))), logical(1))]
  }
  variables <- intersect(as.character(variables), colnames(data))
  if (length(variables) == 0) {
    rlang::abort("No descriptive variables were available.",
                 class = c("sframe_validation_error", "sframe_error"))
  }
  groups <- if (!is.null(split_by) && split_by %in% colnames(data)) {
    as.character(data[[split_by]])
  } else {
    rep("All", nrow(data))
  }
  group_levels <- unique(groups)
  if (length(group_levels) == 0) group_levels <- "All"
  if (!is.null(weights) && !weights %in% colnames(data)) {
    rlang::abort(sprintf("The weight column '%s' is not in the data.", weights),
                 class = c("sframe_validation_error", "sframe_error"))
  }
  w <- if (!is.null(weights)) data[[weights]] else NULL
  if (!is.null(w)) {
    chk <- sframe_check_weights(w, weights)
    if (!is.null(chk$error)) {
      rlang::abort(chk$error, class = c("sframe_validation_error", "sframe_error"))
    }
  }

  rows <- list()
  for (group in group_levels) {
    idx <- which(groups == group | (is.na(groups) & is.na(group)))
    if (length(idx) == 0) next
    for (var in variables) {
      # Missingness is counted on the responses as given, as the missing-data
      # table counts it. Category codes such as "online" are answers, and
      # turning them into numbers first made every one missing.
      raw <- data[[var]][idx]
      valid_raw <- !is.na(raw)
      x <- if (sframe_reads_as_numbers(raw)) sframe_num(raw) else rep(NA_real_, length(raw))
      valid <- !is.na(x)
      ci <- sframe_ci_mean(x, conf_level)
      rows[[length(rows) + 1L]] <- data.frame(
        variable = var,
        group = group,
        n = length(x),
        valid_n = sum(valid_raw),
        missing_n = sum(!valid_raw),
        mean = if (any(valid)) mean(x, na.rm = TRUE) else NA_real_,
        sd = if (sum(valid) > 1) stats::sd(x, na.rm = TRUE) else NA_real_,
        median = if (any(valid)) stats::median(x, na.rm = TRUE) else NA_real_,
        iqr = if (any(valid)) stats::IQR(x, na.rm = TRUE) else NA_real_,
        min = if (any(valid)) min(x, na.rm = TRUE) else NA_real_,
        max = if (any(valid)) max(x, na.rm = TRUE) else NA_real_,
        skewness = sframe_skewness(x),
        kurtosis = sframe_kurtosis(x),
        se = if (sum(valid) > 1) stats::sd(x, na.rm = TRUE) / sqrt(sum(valid)) else NA_real_,
        ci_low = ci[[1]],
        ci_high = ci[[2]],
        weighted_mean = if (!is.null(w)) sframe_weighted_mean(x, w[idx]) else NA_real_,
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
    }
  }
  table <- do.call(rbind, rows)
  structure(
    list(
      method = "descriptives",
      variables = variables,
      split_by = split_by,
      weights = weights,
      table = table,
      apa = sframe_descriptives_sentence(table, variables, split_by, weights),
      prompt = "Report central tendency, variability, missingness, and any skewed distributions before inferential tests."
    ),
    class = "sframe_descriptives_report"
  )
}

#' Missing-data report
#'
#' Reports item-wise missingness, respondent-wise missingness, missing-data
#' patterns, listwise and pairwise deletion counts, and scale scoring missing
#' rules. No imputation is performed.
#'
#' @param data A data.frame of responses. A blank answer (an empty string, or
#'   only spaces) counts as missing, and a factor's unused levels are dropped.
#' @param instrument Optional `sframe` object.
#' @param variables Optional response columns. Defaults to instrument item IDs
#'   when an instrument is supplied, otherwise all columns.
#'
#' @return An object of class `sframe_missing_data_report`. Its
#'   `item_missing` and `respondent_missing` tables give `missing_prop`, a
#'   proportion between 0 and 1, and `missing_pct`, the same share as a
#'   percentage from 0 to 100, as its name says. The
#'   `patterns` table gives each pattern's `n`, its `percent` from 0 to 100
#'   and its `prop` between 0 and 1.
#' @export
#' @examples
#' demo <- sframe_demo("first_survey")
#' mr <- sframe_missing_data_results(demo$responses, demo$instrument)
#' mr$item_missing
#' @family Responses functions
sframe_missing_data_results <- function(data, instrument = NULL, variables = NULL) {
  data <- sframe_analysis_frame(data)
  stopifnot(is.data.frame(data))
  if (is.null(variables)) {
    variables <- if (!is.null(instrument) && inherits(instrument, "sframe")) {
      # An item stored under its own id is read there. One that posts only
      # expansion columns (a pairwise comparison, a criteria weight, a matrix)
      # is read from those, since its id is no column and it was left out:
      # an instrument of such items alone stopped with "replacement has 0
      # rows".
      unlist(lapply(instrument$items, function(i) {
        if (i$id %in% colnames(data)) i$id
        else intersect(sframe_item_response_columns(instrument, i), colnames(data))
      }), use.names = FALSE) %||% character(0)
    } else {
      colnames(data)
    }
  }
  variables <- intersect(variables, colnames(data))
  item_data <- data[, variables, drop = FALSE]
  n <- nrow(item_data)
  # A question skip logic did not show a respondent is not missing for them:
  # it leaves the count and the base, and the table says how many were not
  # asked. Without branching nothing changes.
  hidden <- sframe_hidden_cells(data, instrument, variables)
  miss <- is.na(as.matrix(item_data)) & !hidden
  if (length(variables) == 0) miss <- matrix(FALSE, n, 0)
  asked <- colSums(!hidden)
  item_table <- data.frame(
    variable = variables,
    missing_n = as.integer(colSums(miss)),
    missing_prop = ifelse(asked > 0, colSums(miss) / pmax(asked, 1), 0),
    valid_n = vapply(item_data, function(x) sum(!is.na(x)), integer(1)),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  if (any(hidden)) item_table$not_shown_n <- as.integer(colSums(hidden))
  row_asked <- length(variables) - rowSums(hidden)
  respondent_table <- data.frame(
    row = seq_len(n),
    missing_n = as.integer(rowSums(miss)),
    missing_prop = if (length(variables) == 0) 0 else ifelse(row_asked > 0, rowSums(miss) / pmax(row_asked, 1), 0),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  # missing_pct holds what its name says, a percentage. Tables show
  # missing_prop alone (sframe_drop_old_share_cols()), so nothing scales it
  # a second time.
  item_table$missing_pct <- 100 * item_table$missing_prop
  respondent_table$missing_pct <- 100 * respondent_table$missing_prop
  pattern_key <- if (length(variables) == 0) {
    rep("", n)
  } else {
    apply(miss, 1, function(row) paste(ifelse(row, "1", "0"), collapse = ""))
  }
  pattern_table <- as.data.frame(table(pattern = pattern_key), stringsAsFactors = FALSE)
  # percent is 0 to 100, as its "Percent" heading says, and prop is the
  # same share as a proportion (percent held a proportion).
  pattern_table$prop <- if (n == 0) numeric(0) else pattern_table$Freq / n
  pattern_table$percent <- pattern_table$prop * 100
  names(pattern_table)[names(pattern_table) == "Freq"] <- "n"
  # The bit string itself ("000000000000000") is meaningless to read, so
  # decode each pattern into which variables are missing, in reader
  # language: "Complete case" for no missing items, otherwise the missing
  # variables' labels (falling back to their id when no instrument is
  # available), capped so one respondent missing everything does not turn
  # into an unreadable wall of text.
  if (nrow(pattern_table) > 0 && length(variables) > 0) {
    lookup <- sframe_label_lookup(instrument)
    label_for <- function(id) if (id %in% names(lookup)) lookup[[id]] else id
    pattern_table$description <- vapply(pattern_table$pattern, function(p) {
      missing_idx <- which(strsplit(p, "")[[1]] == "1")
      if (length(missing_idx) == 0) return("Complete case (no missing items)")
      labels <- vapply(variables[missing_idx], label_for, character(1))
      if (length(labels) > 5) {
        labels <- c(labels[1:5], sprintf("and %d more", length(labels) - 5))
      }
      paste0("Missing: ", paste(labels, collapse = ", "))
    }, character(1))
  } else {
    pattern_table$description <- rep("No items to check", nrow(pattern_table))
  }

  pairwise <- if (length(variables) > 0) {
    stats::setNames(
      lapply(variables, function(x) {
        stats::setNames(
          vapply(variables, function(y) sum(!is.na(data[[x]]) & !is.na(data[[y]])), integer(1)),
          variables
        )
      }),
      variables
    )
  } else {
    list()
  }

  scale_rules <- data.frame(
    scale_id = character(0),
    n_items = integer(0),
    min_valid = integer(0),
    missing_rule = character(0),
    stringsAsFactors = FALSE
  )
  if (!is.null(instrument) && inherits(instrument, "sframe") && length(instrument$scales) > 0) {
    scale_rules <- do.call(rbind, lapply(instrument$scales, function(scale) {
      min_valid <- scale$min_valid %||% length(scale$items)
      data.frame(
        scale_id = scale$id,
        n_items = length(scale$items),
        min_valid = min_valid,
        missing_rule = paste0("Score when at least ", sframe_count_noun(min_valid, "item"),
                              sframe_plural(min_valid, " is", " are"), " valid."),
        stringsAsFactors = FALSE
      )
    }))
  }

  structure(
    list(
      method = "missing_data",
      item_missing = item_table,
      respondent_missing = respondent_table,
      patterns = pattern_table,
      deletion = list(
        listwise_n = sum(stats::complete.cases(item_data)),
        pairwise_n = pairwise
      ),
      scale_missing_rules = scale_rules,
      mcar = sframe_mcar_test(item_data),
      apa = sprintf("Missing-data diagnostics were computed for %s.",
                    sframe_count_noun(length(variables), "variable")),
      prompt = "Report item and respondent missingness, the missing-data pattern, and the deletion rule used for each analysis."
    ),
    class = "sframe_missing_data_report"
  )
}

#' Flag univariate and multivariate outliers
#'
#' Uses transparent screening rules for numeric survey response variables. The
#' report supports data review before modelling, and what to remove stays
#' the researcher's decision.
#'
#' @param data A data.frame.
#' @param variables Character vector of numeric variables to screen. When
#'   `NULL`, all numeric columns are used.
#' @param method Outlier rule. `"zscore"` flags absolute z scores above
#'   `z_cut`, `"iqr"` flags values outside Tukey fences and `"mahalanobis"`
#'   flags rows above the chi-square cutoff for the selected variables.
#' @param z_cut Numeric cutoff for `"zscore"`. Defaults to `3`.
#' @param iqr_multiplier Numeric multiplier for `"iqr"` fences. Defaults to
#'   `1.5`.
#' @param p_cut Probability cutoff for `"mahalanobis"`. Defaults to `0.975`.
#'
#' @return An object of class `sframe_outlier_report` with the method, screened
#'   variables, a result table, flagged row numbers and a reporting prompt.
#' @export
#'
#' @examples
#' demo <- sframe_demo("correlation_regression")
#' outliers <- sframe_outlier_results(
#'   demo$responses,
#'   variables = c("sessions_attended", "networking_minutes", "overall_value"),
#'   method = "zscore"
#' )
#' outliers$flagged_rows
#' @family Responses functions
sframe_outlier_results <- function(
    data,
    variables = NULL,
    method = c("zscore", "iqr", "mahalanobis"),
    z_cut = 3,
    iqr_multiplier = 1.5,
    p_cut = 0.975
) {
  stopifnot(is.data.frame(data))
  method <- rlang::arg_match(method)
  variables <- variables %||% names(data)[vapply(data, is.numeric, logical(1))]
  variables <- intersect(variables, names(data))
  if (length(variables) == 0L) {
    rlang::abort(
      "`variables` must include at least one column in `data`.",
      class = c("sframe_validation_error", "sframe_error")
    )
  }

  numeric_data <- as.data.frame(lapply(data[variables], function(x) {
    suppressWarnings(as.numeric(x))
  }))

  if (method == "zscore") {
    rows <- do.call(rbind, lapply(names(numeric_data), function(var) {
      x <- numeric_data[[var]]
      sx <- stats::sd(x, na.rm = TRUE)
      z <- if (is.finite(sx) && sx > 0) {
        (x - mean(x, na.rm = TRUE)) / sx
      } else {
        rep(NA_real_, length(x))
      }
      data.frame(
        row = seq_along(x),
        variable = var,
        value = x,
        statistic = z,
        threshold = z_cut,
        flagged = abs(z) > z_cut,
        stringsAsFactors = FALSE
      )
    }))
  } else if (method == "iqr") {
    rows <- do.call(rbind, lapply(names(numeric_data), function(var) {
      x <- numeric_data[[var]]
      qs <- stats::quantile(x, c(0.25, 0.75), na.rm = TRUE, names = FALSE)
      iqr <- qs[[2]] - qs[[1]]
      low <- qs[[1]] - iqr_multiplier * iqr
      high <- qs[[2]] + iqr_multiplier * iqr
      data.frame(
        row = seq_along(x),
        variable = var,
        value = x,
        statistic = x,
        threshold = paste0("[", signif(low, 4), ", ", signif(high, 4), "]"),
        flagged = x < low | x > high,
        stringsAsFactors = FALSE
      )
    }))
  } else {
    complete <- stats::complete.cases(numeric_data)
    x <- numeric_data[complete, , drop = FALSE]
    if (nrow(x) <= ncol(x)) {
      rlang::abort(
        "Mahalanobis screening needs more complete rows than variables.",
        class = c("sframe_validation_error", "sframe_error")
      )
    }
    cov_mat <- stats::cov(x)
    inv <- tryCatch(solve(cov_mat), error = function(e) NULL)
    if (is.null(inv)) {
      rlang::abort(
        "Mahalanobis screening needs a non-singular covariance matrix.",
        class = c("sframe_validation_error", "sframe_error")
      )
    }
    distances <- rep(NA_real_, nrow(data))
    distances[complete] <- stats::mahalanobis(x, colMeans(x), cov_mat)
    cutoff <- stats::qchisq(p_cut, df = ncol(x))
    rows <- data.frame(
      row = seq_len(nrow(data)),
      variable = paste(variables, collapse = ", "),
      value = NA_real_,
      statistic = distances,
      threshold = cutoff,
      flagged = distances > cutoff,
      stringsAsFactors = FALSE
    )
  }

  flagged_rows <- sort(unique(rows$row[rows$flagged %in% TRUE]))
  structure(
    list(
      method = method,
      variables = variables,
      table = rows,
      flagged_rows = flagged_rows,
      prompt = "Review flagged observations before modelling and document any exclusion rule."
    ),
    class = "sframe_outlier_report"
  )
}

#' Small-sample advisory text
#'
#' Builds a short advisory note when a sample falls below the conventional
#' n = 30 threshold at which asymptotic approximations become unreliable.
#'
#' @param n Integer. The sample size.
#' @param test Character. A short description of the analysis the advisory
#'   applies to, inserted into the message.
#'
#' @return A single character string, or NULL when `n` is 30 or more.
#' @keywords internal
sframe_small_sample_advisory <- function(n, test) {
  if (length(n) != 1 || is.na(n)) return(NULL)
  if (n < 30) {
    sprintf(
      paste0(
        "Small sample detected (n = %d). For %s, consider non-parametric ",
        "alternatives. Asymptotic p-values may be unreliable. ",
        "Bootstrap or exact confidence intervals are provided where available."
      ),
      as.integer(n), test
    )
  } else {
    NULL
  }
}

#' Assumption-check report
#'
#' Performs common assumption checks for survey analyses using base R where
#' possible: Shapiro-Wilk tests, skewness/kurtosis screening, Levene and
#' Brown-Forsythe tests, regression residual checks, VIF, Cook's distance,
#' expected-count checks and sparse-cell warnings.
#'
#' @param data A data.frame.
#' @param variables Numeric variables for normality screening.
#' @param group Optional grouping variable for Levene/Brown-Forsythe tests.
#' @param outcome Optional regression outcome.
#' @param predictors Optional regression predictors.
#' @param table_vars Optional 2 categorical variables for expected-count
#'   checks.
#'
#' @return An object of class `sframe_assumption_report`. Its `apa` names the
#'   checks that ran, or says that none ran and which arguments each check
#'   needs.
#' @export
#' @examples
#' demo <- sframe_demo("two_group")
#' ar <- sframe_assumption_results(demo$responses, variables = "sessions_attended",
#'                                 group = "format")
#' print(ar)
#' @family Analyse functions
sframe_assumption_results <- function(
    data,
    variables = NULL,
    group = NULL,
    outcome = NULL,
    predictors = NULL,
    table_vars = NULL
) {
  stopifnot(is.data.frame(data))
  variables <- variables %||% character(0)
  variables <- intersect(variables, colnames(data))
  normality <- lapply(variables, function(var) {
    x <- sframe_nonmissing(sframe_num(data[[var]]))
    sh <- if (length(x) >= 3 && length(x) <= 5000) {
      tryCatch(stats::shapiro.test(x), error = function(e) NULL)
    } else {
      NULL
    }
    data.frame(
      variable = var,
      n = length(x),
      shapiro_w = if (!is.null(sh)) unname(sh$statistic) else NA_real_,
      shapiro_p = if (!is.null(sh)) sh$p.value else NA_real_,
      skewness = sframe_skewness(x),
      kurtosis = sframe_kurtosis(x),
      stringsAsFactors = FALSE
    )
  })
  normality <- if (length(normality)) do.call(rbind, normality) else data.frame()

  homogeneity <- data.frame()
  if (!is.null(group) && group %in% colnames(data) && length(variables) > 0) {
    homogeneity <- do.call(rbind, lapply(variables, function(var) {
      x <- sframe_num(data[[var]])
      g <- as.factor(data[[group]])
      ok <- !is.na(x) & !is.na(g)
      if (sum(ok) < 3 || nlevels(droplevels(g[ok])) < 2) {
        return(data.frame(variable = var, test = c("Levene", "Brown-Forsythe"),
                          F = NA_real_, p = NA_real_, stringsAsFactors = FALSE))
      }
      centred_mean <- abs(x[ok] - stats::ave(x[ok], g[ok], FUN = mean))
      centred_median <- abs(x[ok] - stats::ave(x[ok], g[ok], FUN = stats::median))
      lev <- summary(stats::aov(centred_mean ~ g[ok]))[[1]]
      bf <- summary(stats::aov(centred_median ~ g[ok]))[[1]]
      data.frame(
        variable = var,
        test = c("Levene", "Brown-Forsythe"),
        F = c(lev[["F value"]][1], bf[["F value"]][1]),
        p = c(lev[["Pr(>F)"]][1], bf[["Pr(>F)"]][1]),
        stringsAsFactors = FALSE
      )
    }))
  }

  regression <- NULL
  if (!is.null(outcome) && outcome %in% colnames(data) &&
      length(predictors %||% character(0)) > 0) {
    predictors <- intersect(predictors, colnames(data))
    reg_data <- data[, c(outcome, predictors), drop = FALSE]
    reg_data[[outcome]] <- sframe_num(reg_data[[outcome]])
    for (p in predictors) reg_data[[p]] <- sframe_num(reg_data[[p]])
    reg_data <- reg_data[stats::complete.cases(reg_data), , drop = FALSE]
    if (nrow(reg_data) > length(predictors) + 2) {
      fit <- tryCatch(
        stats::lm(stats::as.formula(paste(outcome, "~", paste(predictors, collapse = " + "))),
                  data = reg_data),
        error = function(e) NULL
      )
      if (!is.null(fit)) {
        residuals <- stats::residuals(fit)
        sh <- if (length(residuals) >= 3 && length(residuals) <= 5000) {
          tryCatch(stats::shapiro.test(residuals), error = function(e) NULL)
        } else NULL
        vif <- stats::setNames(rep(NA_real_, length(predictors)), predictors)
        for (p in predictors) {
          others <- setdiff(predictors, p)
          if (length(others) > 0) {
            vfit <- tryCatch(
              stats::lm(stats::as.formula(paste(p, "~", paste(others, collapse = " + "))),
                        data = reg_data),
              error = function(e) NULL
            )
            if (!is.null(vfit)) {
              r2 <- summary(vfit)$r.squared
              vif[[p]] <- if (r2 < 1) 1 / (1 - r2) else Inf
            }
          } else {
            vif[[p]] <- 1
          }
        }
        regression <- list(
          n = nrow(reg_data),
          residual_shapiro_w = if (!is.null(sh)) unname(sh$statistic) else NA_real_,
          residual_shapiro_p = if (!is.null(sh)) sh$p.value else NA_real_,
          vif = vif,
          cooks_distance = stats::cooks.distance(fit),
          standardised_residuals = stats::rstandard(fit)
        )
      }
    }
  }

  expected_counts <- NULL
  if (length(table_vars %||% character(0)) >= 2 &&
      all(table_vars[1:2] %in% colnames(data))) {
    tbl <- table(data[[table_vars[1]]], data[[table_vars[2]]])
    ct <- suppressWarnings(tryCatch(stats::chisq.test(tbl), error = function(e) NULL))
    expected_counts <- list(
      table = tbl,
      expected = if (!is.null(ct)) ct$expected else NULL,
      sparse_warning = if (!is.null(ct)) any(ct$expected < 5) else TRUE
    )
  }

  advisory_n <- if (!is.null(regression)) {
    regression$n
  } else if (nrow(normality) > 0) {
    max(normality$n, na.rm = TRUE)
  } else {
    nrow(data)
  }
  advisory <- c(
    sframe_small_sample_advisory(advisory_n, "these assumption checks"),
    sframe_assumption_violation_advisory(normality, homogeneity, regression,
                                         group, expected_counts))
  advisory <- if (length(advisory)) paste(advisory, collapse = " ") else NULL
  apa <- sframe_assumption_sentence(normality, homogeneity, regression, expected_counts,
                                    group, outcome, predictors)

  structure(
    list(
      method = "assumptions",
      normality = normality,
      homogeneity = homogeneity,
      regression = regression,
      expected_counts = expected_counts,
      advisory = advisory,
      apa = apa,
      prompt = "Report assumption checks before interpreting inferential models, especially sparse cells, non-normal residuals, and high VIF values."
    ),
    class = "sframe_assumption_report"
  )
}

# What to do when a check clearly fails, naming the alternative test.
# Normality clearly fails at Shapiro-Wilk p < .001, or at p < .05 with an
# absolute skewness of 1 or more: with a large sample a trivial departure
# reaches p < .05 alone, and that is not worth an alternative. NULL when
# nothing clearly fails.
sframe_assumption_violation_advisory <- function(normality, homogeneity, regression,
                                                 group, expected_counts) {
  out <- character(0)
  if (nrow(normality) > 0) {
    p <- normality$shapiro_p
    sk <- abs(normality$skewness)
    bad <- !is.na(p) & (p < .001 | (p < .05 & !is.na(sk) & sk >= 1))
    if (any(bad)) {
      vars <- sframe_text_var(normality$variable[bad])
      alt <- if (!is.null(group)) {
        paste0("compare groups with a rank-based test (Mann-Whitney U for 2 ",
               "groups, Kruskal-Wallis for more) or with Welch's t test and a ",
               "bootstrap confidence interval")
      } else {
        paste0("use a rank-based method (Spearman's rho, the Wilcoxon ",
               "signed-rank test) or a bootstrap confidence interval")
      }
      out <- c(out, paste0(
        "Normality clearly fails for ", paste(vars, collapse = ", "),
        " (Shapiro-Wilk p ", sframe_p_string(min(p[bad])), "), so ", alt, "."))
    }
  }
  if (nrow(homogeneity) > 0) {
    lev <- homogeneity[homogeneity$test == "Levene" & !is.na(homogeneity$p), ]
    if (nrow(lev) > 0 && any(lev$p < .05)) {
      out <- c(out, paste0(
        "Variances differ across ", sframe_text_var(group), " (Levene p ",
        sframe_p_string(min(lev$p)), "), so use Welch's t test or Welch's ANOVA, ",
        "which do not assume equal variances."))
    }
  }
  if (!is.null(regression) && !is.na(regression$residual_shapiro_p) &&
      regression$residual_shapiro_p < .001) {
    out <- c(out, paste0(
      "The regression residuals are not normal (Shapiro-Wilk p ",
      sframe_p_string(regression$residual_shapiro_p), "), so report ",
      "heteroscedasticity-robust standard errors or bootstrap confidence intervals."))
  }
  if (!is.null(regression) && any(regression$vif > 10, na.rm = TRUE)) {
    out <- c(out, paste0(
      "A VIF above 10 (", paste(names(regression$vif)[regression$vif > 10 &
                                                       !is.na(regression$vif)],
                               collapse = ", "),
      ") points to collinear predictors: drop or combine them."))
  }
  if (isTRUE(expected_counts$sparse_warning)) {
    out <- c(out, paste0(
      "Some expected cell counts are under 5, so use Fisher's exact test or a ",
      "simulated p value in place of the chi-square approximation."))
  }
  if (length(out)) out else NULL
}

# The sentence of an assumption report: the checks that ran, or that none ran
# and what each needs. It said "Assumption checks were computed." with empty
# tables when, for example, an outcome and a group were given and no
# variables.
sframe_assumption_sentence <- function(normality, homogeneity, regression,
                                       expected_counts, group, outcome, predictors) {
  ran <- character(0)
  if (nrow(normality) > 0) {
    ran <- c(ran, sprintf("normality (Shapiro-Wilk, skewness and kurtosis) for %s",
                          sframe_count_noun(nrow(normality), "variable")))
  }
  if (nrow(homogeneity) > 0) {
    ran <- c(ran, sprintf("homogeneity of variance (Levene and Brown-Forsythe) across %s",
                          sframe_text_var(group)))
  }
  if (!is.null(regression)) {
    ran <- c(ran, sprintf("regression residuals, VIF and Cook's distance for %s",
                          sframe_text_var(outcome)))
  }
  if (!is.null(expected_counts)) ran <- c(ran, "expected cell counts")
  if (length(ran) > 0) {
    return(paste0("Assumption checks: ", paste(ran, collapse = ", "), "."))
  }
  paste0(
    "No assumption checks ran. Normality needs `variables`, homogeneity of ",
    "variance needs `variables` and `group`, the regression checks need ",
    "`outcome` and `predictors`, and expected counts need 2 `table_vars`",
    if (!is.null(outcome) && length(predictors %||% character(0)) == 0)
      ". `outcome` was given without `predictors`" else "",
    if (!is.null(group) && nrow(normality) == 0) ". `group` was given without `variables`" else "",
    ".")
}

#' @exportS3Method print sframe_assumption_report
print.sframe_assumption_report <- function(x, ...) {
  cat("Assumption Report\n")
  if (nrow(x$normality) > 0) {
    cat("\nNormality:\n")
    print(x$normality, row.names = FALSE)
  }
  if (nrow(x$homogeneity) > 0) {
    cat("\nHomogeneity of variance:\n")
    print(x$homogeneity, row.names = FALSE)
  }
  if (!is.null(x$regression)) {
    cat(sprintf("\nRegression residuals: n = %d, Shapiro-Wilk p = %.3f\n",
                x$regression$n, x$regression$residual_shapiro_p))
  }
  if (isTRUE(x$expected_counts$sparse_warning)) {
    cat("\nWarning: sparse expected cell counts detected.\n")
  }
  if (!is.null(x$advisory)) cat(sprintf("\nNote: %s\n", x$advisory))
  invisible(x)
}

#' Post-hoc and pairwise comparison report
#'
#' Follows a significant omnibus test with pairwise comparisons: group pairs
#' after ANOVA or Kruskal-Wallis, cell residuals and proportion tests after
#' chi-square, and McNemar tests after Cochran's Q.
#'
#' @param data A data.frame.
#' @param method Comparison family. Supports `"anova"`, `"kruskal_wallis"`,
#'   `"chi_square"` and `"cochran_q"`.
#' @param outcome Outcome variable for group comparisons.
#' @param group Grouping variable for group comparisons.
#' @param table_vars Two categorical variables for chi-square residuals and
#'   pairwise proportion tests.
#' @param measures Repeated binary measures for pairwise McNemar tests.
#' @param correction Multiple-comparison correction: `"holm"` (the default),
#'   `"bonferroni"` or `"BH"`.
#'
#' @return An object of class `sframe_posthoc_report`.
#' @export
#' @examples
#' demo <- sframe_demo("multi_group")
#' pr <- sframe_posthoc_results(demo$responses, method = "kruskal_wallis",
#'                       outcome = "sessions_attended", group = "attendee_role")
#' pr$tables$pairwise_wilcox
#' @family Analyse functions
sframe_posthoc_results <- function(
    data,
    method = c("anova", "kruskal_wallis", "chi_square", "cochran_q"),
    outcome = NULL,
    group = NULL,
    table_vars = NULL,
    measures = NULL,
    correction = c("holm", "bonferroni", "BH")
) {
  stopifnot(is.data.frame(data))
  method <- rlang::arg_match(method)
  correction <- rlang::arg_match(correction)
  tables <- list()
  warnings <- character(0)

  if (method == "anova" && !is.null(outcome) && !is.null(group)) {
    x <- sframe_num(data[[outcome]])
    g <- as.factor(data[[group]])
    ok <- !is.na(x) & !is.na(g)
    fit <- tryCatch(stats::aov(x[ok] ~ g[ok]), error = function(e) NULL)
    if (!is.null(fit)) {
      tables$tukey <- tryCatch(as.data.frame(stats::TukeyHSD(fit)[[1]]),
                               error = function(e) NULL)
      tables$pairwise_t <- stats::pairwise.t.test(x[ok], g[ok],
                                                  p.adjust.method = correction)
    }
  }
  if (method == "kruskal_wallis" && !is.null(outcome) && !is.null(group)) {
    x <- sframe_num(data[[outcome]])
    g <- as.factor(data[[group]])
    ok <- !is.na(x) & !is.na(g)
    tables$pairwise_wilcox <- stats::pairwise.wilcox.test(x[ok], g[ok],
                                                          p.adjust.method = correction)
    warnings <- c(warnings,
      "Dunn post-hoc tests require an optional package; surveyframe skips them by default.")
  }
  if (method == "chi_square" && length(table_vars %||% character(0)) >= 2) {
    tbl <- table(data[[table_vars[1]]], data[[table_vars[2]]])
    ct <- suppressWarnings(stats::chisq.test(tbl, correct = FALSE))
    expected <- ct$expected
    row_prop <- rowSums(tbl) / sum(tbl)
    col_prop <- colSums(tbl) / sum(tbl)
    adjusted <- (tbl - expected) / sqrt(expected * (1 - row_prop) %o% (1 - col_prop))
    tables$adjusted_residuals <- as.data.frame.matrix(adjusted)
    tables$pairwise_proportions <- tryCatch(
      # no continuity correction, as in the chi-squared tests themselves
      stats::pairwise.prop.test(tbl[, 1], rowSums(tbl), p.adjust.method = correction, correct = FALSE),
      error = function(e) NULL
    )
  }
  if (method == "cochran_q" && length(measures %||% character(0)) >= 2) {
    pairs <- utils::combn(measures, 2, simplify = FALSE)
    tables$pairwise_mcnemar <- do.call(rbind, lapply(pairs, function(pair) {
      tbl <- table(data[[pair[1]]], data[[pair[2]]])
      mt <- tryCatch(stats::mcnemar.test(tbl), error = function(e) NULL)
      data.frame(
        measure_1 = pair[1],
        measure_2 = pair[2],
        statistic = if (!is.null(mt)) unname(mt$statistic) else NA_real_,
        p = if (!is.null(mt)) mt$p.value else NA_real_,
        stringsAsFactors = FALSE
      )
    }))
    tables$pairwise_mcnemar$p_adjusted <- stats::p.adjust(
      tables$pairwise_mcnemar$p,
      method = correction
    )
  }

  structure(
    list(
      method = paste0("posthoc_", method),
      correction = correction,
      tables = tables,
      warnings = warnings,
      apa = sprintf("Post-hoc comparisons used %s correction where applicable.", correction),
      prompt = "Report post-hoc tests only after the omnibus test and include the multiple-comparison correction."
    ),
    class = "sframe_posthoc_report"
  )
}

# Reads 1/0, TRUE/FALSE and yes/no, in any case, as 1 and 0, keeping missing
# values missing. Anything else is reported. Testing membership of a list of
# positive codes turned NA into 0 before complete-case filtering, so a missing
# response counted as an observed failure, and so did a code such as 2.
sframe_binary_columns <- function(df) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  out <- list()
  for (col in names(df)) {
    raw <- trimws(tolower(as.character(df[[col]])))
    raw[!is.na(raw) & raw == ""] <- NA
    vals <- rep(NA_integer_, length(raw))
    vals[raw %in% c("1", "true", "yes")] <- 1L
    vals[raw %in% c("0", "false", "no")] <- 0L
    bad <- unique(as.character(df[[col]])[!is.na(raw) & is.na(vals)])
    if (length(bad) > 0) {
      return(list(error = paste0(
        "Cochran's Q needs binary responses coded 1/0, TRUE/FALSE or yes/no. ",
        "Column '", col, "' holds ", paste(utils::head(bad, 5), collapse = ", "),
        ".")))
    }
    out[[col]] <- vals
  }
  list(matrix = do.call(cbind, out))
}

sframe_cochran_q <- function(mat) {
  coded <- sframe_binary_columns(mat)
  if (!is.null(coded$error)) return(list(error = coded$error))
  mat <- coded$matrix
  mat <- mat[stats::complete.cases(mat), , drop = FALSE]
  n <- nrow(mat)
  k <- ncol(mat)
  if (n < 2 || k < 2) {
    return(list(error = "Cochran's Q requires at least two complete rows and two measures."))
  }
  col_sum <- colSums(mat)
  row_sum <- rowSums(mat)
  numerator <- (k - 1) * (k * sum(col_sum^2) - sum(col_sum)^2)
  denominator <- k * sum(row_sum) - sum(row_sum^2)
  if (denominator == 0) {
    return(list(error = paste0(
      "Cochran's Q is undefined for these data: every complete respondent ",
      "gave the same answer to all measures, so there is no within-respondent ",
      "variation to test.")))
  }
  q <- numerator / denominator
  p <- stats::pchisq(q, df = k - 1, lower.tail = FALSE)
  list(statistic = q, df = k - 1, p = p, n = n)
}

sframe_cramers_v <- function(tbl, chi_sq = NULL) {
  if (is.null(chi_sq)) {
    chi_sq <- suppressWarnings(stats::chisq.test(tbl, correct = FALSE)$statistic)
  }
  n <- sum(tbl)
  denom <- n * min(nrow(tbl) - 1, ncol(tbl) - 1)
  if (denom <= 0) return(NA_real_)
  sqrt(unname(chi_sq) / denom)
}

sframe_phi <- function(tbl, chi_sq = NULL) {
  if (!all(dim(tbl) == c(2, 2))) return(NA_real_)
  if (is.null(chi_sq)) {
    chi_sq <- suppressWarnings(stats::chisq.test(tbl, correct = FALSE)$statistic)
  }
  sqrt(unname(chi_sq) / sum(tbl))
}

# A single_choice or multiple_choice item holds category codes, and the mean of
# a code is meaningless (a mean gender of 1.59). With an instrument, those
# columns are counted instead: one row per choice for a single_choice item,
# and one row per option, counting who selected it, for a multiple_choice
# item's expansion columns. Every other column keeps its usual statistics.
# "1 variable", "3 variables": a count that agrees with its noun. Report
# sentences read "1 variable(s)".
sframe_count_noun <- function(n, noun, plural = paste0(noun, "s")) {
  paste(n, sframe_plural(n, noun, plural))
}

# The noun alone, singular for 1, as a list of ids in a message needs it:
# "unknown item: q1", "unknown items: q1, q2".
sframe_plural <- function(n, noun, plural = paste0(noun, "s")) {
  if (identical(as.integer(n), 1L)) noun else plural
}

# descriptive_stats()'s table with headings a reader expects, as the other
# plan tables have them. The group column goes when there
# is no split, and the weighted mean when there are no weights.
sframe_descriptives_display_table <- function(table, conf_level = 0.95) {
  if (!is.data.frame(table) || nrow(table) == 0) return(table)
  if ("group" %in% names(table) && all(table$group == "All")) table$group <- NULL
  if ("weighted_mean" %in% names(table) && all(is.na(table$weighted_mean))) {
    table$weighted_mean <- NULL
  }
  ci <- paste0(round(100 * conf_level), "% CI")
  headings <- c(variable = "Variable", group = "Group", n = "N",
                valid_n = "Valid N", missing_n = "Missing", mean = "Mean",
                sd = "SD", median = "Median", iqr = "IQR", min = "Min",
                max = "Max", skewness = "Skewness", kurtosis = "Kurtosis",
                se = "SE", ci_low = paste(ci, "lower"), ci_high = paste(ci, "upper"),
                weighted_mean = "Weighted mean")
  hit <- names(table) %in% names(headings)
  names(table)[hit] <- unname(headings[names(table)[hit]])
  table
}

sframe_run_descriptives_result <- function(data, roles, options = list(),
                                           instrument = NULL) {
  vars <- sframe_role_values(roles, c("variables", "items", "scales"))
  split_by <- sframe_role_values(roles, c("split_by", "group"), NULL)[1]
  weights <- sframe_role_values(roles, c("weights", "weight"), NULL)[1]
  if (length(vars) == 0 && inherits(instrument, "sframe")) {
    vars <- names(data)[vapply(data, function(x) any(!is.na(sframe_num(x))),
                               logical(1))]
    vars <- setdiff(vars, c(split_by, weights))
  }
  # One weight check for every weighted method. Rows with a missing
  # weight leave the choice counts only: the numeric table keeps its own
  # handling of them.
  usable <- sframe_apply_weights(data, weights)
  if (!is.null(usable$error)) return(list(test = "descriptives", error = usable$error))
  if (!is.null(split_by) && !split_by %in% colnames(data)) split_by <- NULL
  kinds <- vapply(vars, function(v) sframe_choice_column_kind(instrument, v),
                  character(1))
  categorical <- vars[kinds != "other" & vars %in% colnames(data)]
  numeric_vars <- setdiff(vars, categorical)
  cat_tbl <- sframe_choice_counts_table(
    usable$data, categorical, kinds[categorical], instrument,
    split_by = split_by,
    weights = if (!is.null(weights) && weights %in% colnames(data)) weights
  )
  note <- NULL
  if (length(categorical) > 0) {
    shown <- unique(vapply(categorical, function(v) {
      if (kinds[[v]] == "option") sub("__.*$", "", v) else v
    }, character(1)))
    note <- if (length(shown) == 1) {
      sprintf("%s is a choice item, so it is reported as counts and percentages.",
              sframe_text_var(shown))
    } else {
      sprintf("%s are choice items, so they are reported as counts and percentages.",
              paste(sframe_text_var(shown), collapse = ", "))
    }
    if (!is.null(split_by)) {
      note <- paste(note, sprintf("The counts are given for each group of %s.", sframe_text_var(split_by)))
    }
    if (!is.null(cat_tbl) && !is.null(weights) && weights %in% colnames(data)) {
      note <- paste(note, sprintf("The counts are weighted by %s.", sframe_text_var(weights)))
    }
  }
  if (!is.null(usable$note) && (length(categorical) > 0 || !is.null(weights))) {
    note <- paste(c(note, usable$note), collapse = " ")
  }
  if (length(numeric_vars) == 0 && length(categorical) > 0) {
    return(list(
      test = "descriptives",
      method = "descriptives",
      variable = shown,
      variables = vars,
      split_by = split_by,
      weights = weights,
      weights_dropped = usable$dropped,
      table = cat_tbl,
      categorical = cat_tbl,
      note = note,
      apa = paste(sprintf("Counts and percentages were computed for %s.",
                          sframe_count_noun(length(categorical), "choice column")), note),
      prompt = "Report the count and percentage for each category, and note any dominant category."
    ))
  }
  out <- sframe_descriptives_results(
    data,
    variables = if (length(numeric_vars)) numeric_vars else NULL,
    split_by = split_by,
    conf_level = options$conf_level %||% 0.95,
    weights = weights
  )
  # The runtime report keeps the classed object for sframe_plot_for_result() to
  # dispatch plot() on, same pattern as sframe_result_from_report() elsewhere:
  # the unclassed, merged result list is not safe to treat as report-shaped.
  res <- sframe_set_runtime(c(unclass(out), list(test = "descriptives")), "report", out)
  # The plan table reads like the other plan tables. descriptive_stats()
  # keeps its own column names, and the runtime report keeps the full table.
  res$table <- sframe_descriptives_display_table(res[["table"]],
                                                 options$conf_level %||% 0.95)
  res$weights_dropped <- usable$dropped
  # The estimators behind the shape and interval columns, in the table note.
  res$table_note <- sframe_shape_note
  # The result line gives the numbers, as APA reports a descriptive result:
  # the mean, SD and n of each numeric variable when there are 1 to 3 and no
  # split, and otherwise says how many the table covers.
  res$apa <- sframe_descriptives_sentence(out$table, numeric_vars, split_by, weights)
  if (!is.null(cat_tbl) || !is.null(usable$note)) {
    if (!is.null(cat_tbl)) res$categorical <- cat_tbl
    res$note <- note
    res$apa <- paste(res$apa, note)
  }
  res
}

sframe_descriptives_sentence <- function(table, variables, split_by = NULL, weights = NULL) {
  generic <- sprintf("Descriptive statistics were computed for %s.",
                     sframe_count_noun(length(variables), "variable"))
  # A weighted table leads with its weighted mean, so the unweighted M and SD
  # are not the numbers to report: the sentence stays general.
  if (!is.null(split_by) || !is.null(weights) || !length(variables) || length(variables) > 3 ||
      !is.data.frame(table) || !all(c("variable", "mean", "sd", "valid_n") %in% names(table))) {
    return(if (length(variables) > 3)
      paste(generic, "The table gives each one's mean and standard deviation.") else generic)
  }
  parts <- vapply(variables, function(v) {
    row <- table[table$variable == v, , drop = FALSE]
    if (nrow(row) != 1 || !is.finite(row$mean) || !is.finite(row$sd)) return(NA_character_)
    sprintf("%s, M = %s, SD = %s, n = %d", sframe_text_var(v),
            sframe_apa_number(row$mean, 2, count = FALSE),
            sframe_apa_number(row$sd, 2, count = FALSE), as.integer(row$valid_n))
  }, character(1))
  if (anyNA(parts)) return(generic)
  paste0("For ", paste(parts, collapse = "; for "), ".")
}

# "single" for a single_choice item, "option" for a multiple_choice item's
# expansion column (item__option), "other" for anything else.
sframe_choice_column_kind <- function(instrument, column) {
  if (!inherits(instrument, "sframe")) return("other")
  items <- instrument$items %||% list()
  ids <- vapply(items, function(i) as.character(i$id %||% "")[1], character(1))
  hit <- match(column, ids)
  if (!is.na(hit)) {
    type <- items[[hit]]$type %||% ""
    if (identical(type, "single_choice")) return("single")
    if (identical(type, "multiple_choice")) return("single")
    return("other")
  }
  if (grepl("__", column, fixed = TRUE)) {
    base <- sub("__.*$", "", column)
    hit <- match(base, ids)
    if (!is.na(hit) && identical(items[[hit]]$type, "multiple_choice") &&
        !column %in% sframe_other_text_columns(instrument, items[hit])) {
      return("option")
    }
  }
  "other"
}

# One table of counts for the choice columns a descriptives block names:
# Variable, Value (the choice label), Code, Frequency and Percent of the
# answered rows.
sframe_choice_counts_table <- function(data, columns, kinds, instrument,
                                       split_by = NULL, weights = NULL) {
  if (length(columns) == 0) return(NULL)
  lookup <- sframe_label_lookup(instrument)
  label_of <- function(id) {
    lab <- lookup[id]
    if (is.na(lab)) id else unname(lab)
  }
  w_all <- if (!is.null(weights)) sframe_num(data[[weights]]) else NULL
  one_group <- function(d, w) {
    d_w <- if (!is.null(w)) {
      d[[".sframe_w"]] <- w
      ".sframe_w"
    }
    rows <- lapply(seq_along(columns), function(k) {
      col <- columns[[k]]
      if (identical(kinds[[k]], "option")) {
        base <- sub("__.*$", "", col)
        option <- substring(col, nchar(base) + 3L)
        labels <- sframe_item_value_labels(instrument, base)
        x <- sframe_num(d[[col]])
        wt <- if (is.null(w)) rep(1, length(x)) else w
        valid <- sum(wt[!is.na(x)])
        picked <- sum(wt[!is.na(x) & x == 1])
        return(data.frame(
          Variable = label_of(base),
          Value = if (option %in% names(labels)) unname(labels[option]) else option,
          Code = col,
          Frequency = if (is.null(w)) as.integer(picked) else picked,
          Percent = if (valid > 0) round(picked / valid * 100, 1) else NA_real_,
          stringsAsFactors = FALSE))
      }
      fr <- sframe_frequency_one(d, col, d_w, instrument)
      one <- fr$table
      one <- one[!is.na(one$Code), , drop = FALSE]
      # The counts table has the columns of a multiple-choice option's row,
      # which has no running total, and the percent below is recomputed
      # after weighting, so the frequency table's cumulative percent goes.
      one[["Cumulative percent"]] <- NULL
      if (!is.null(w)) {
        wt <- fr$weighted_table
        key <- if ("Code" %in% names(wt)) wt$Code else wt$Value
        one$Frequency <- vapply(one$Code, function(cd) {
          sum(wt$Weighted_Frequency[key == cd])
        }, numeric(1))
      }
      valid <- sum(one$Frequency)
      one$Percent <- if (valid > 0) round(one$Frequency / valid * 100, 1) else NA_real_
      cbind(data.frame(Variable = rep(label_of(col), nrow(one)), stringsAsFactors = FALSE), one)
    })
    out <- do.call(rbind, rows)
    rownames(out) <- NULL
    out
  }
  if (is.null(split_by) || !split_by %in% colnames(data)) {
    return(one_group(data, w_all))
  }
  grp <- data[[split_by]]
  levels_in_order <- sframe_group_order(grp, instrument, split_by)
  labels <- sframe_item_value_labels(instrument, split_by)
  parts <- lapply(levels_in_order, function(g) {
    hit <- !is.na(grp) & as.character(grp) == as.character(g)
    tb <- one_group(data[hit, , drop = FALSE], if (!is.null(w_all)) w_all[hit])
    shown <- if (as.character(g) %in% names(labels)) unname(labels[as.character(g)]) else as.character(g)
    cbind(data.frame(Group = rep(shown, nrow(tb)), stringsAsFactors = FALSE), tb)
  })
  out <- do.call(rbind, parts)
  rownames(out) <- NULL
  out
}


sframe_run_missing_result <- function(data, instrument, roles) {
  vars <- sframe_role_values(roles, c("variables", "items"))
  out <- sframe_missing_data_results(data, instrument = instrument, variables = if (length(vars)) vars else NULL)
  # The runtime report keeps the original classed object so sframe_plot_for_result()
  # can dispatch plot.sframe_missing_data_report() on it, the same pattern
  # sframe_result_from_report() uses for quality/reliability/EFA.
  sframe_set_runtime(c(unclass(out), list(test = "missing_data", table = out$item_missing)),
                     "report", out)
}

sframe_run_fisher <- function(data, roles, options = list()) {
  data <- sframe_analysis_frame(data)
  vars <- sframe_role_values(roles, c("row", "column", "variables"))
  err <- sframe_require_columns(data, vars[1:2], "Fisher's exact test")
  if (!is.null(err)) return(list(test = "fisher_exact", error = err))
  # The same table as crosstab and chi-square (sframe_category_table()).
  tbl <- sframe_category_table(data, vars)
  attr(tbl, "complete") <- NULL
  attr(tbl, "factors") <- NULL
  # conf.int = TRUE errors when combined with simulate.p.value = TRUE in base
  # R, so the exact odds-ratio CI is only requested when simulation is off.
  # ft$conf.int is NULL for tables larger than 2x2 regardless of want_ci,
  # since Fisher's exact CI is only defined for a 2x2 table; this degrades
  # gracefully to odds_ratio_conf_int = NULL with no extra handling needed.
  want_ci <- !isTRUE(options$simulate_p_value)
  ft <- tryCatch(
    stats::fisher.test(tbl, simulate.p.value = isTRUE(options$simulate_p_value),
                        conf.int = want_ci),
    error = function(e) e
  )
  if (inherits(ft, "error")) {
    return(list(test = "fisher_exact", error = sframe_runner_failure(
      sprintf("'%s' by '%s' makes a %d x %d table after removing missing values.",
              vars[1], vars[2], nrow(tbl), ncol(tbl)),
      "Check that both variables are categorical with at least two categories each.", ft)))
  }
  effect <- if (all(dim(tbl) == c(2, 2))) sframe_phi(tbl) else sframe_cramers_v(tbl)
  effect_name <- if (all(dim(tbl) == c(2, 2))) "phi" else "Cramer's V"
  list(
    test = "fisher_exact",
    vars = vars[1:2],
    column_categories = sframe_declared_category_names(vars[2]),
    n = sum(tbl),
    table = as.data.frame.matrix(tbl),
    p = ft$p.value,
    odds_ratio = unname(ft$estimate %||% NA_real_),
    odds_ratio_conf_int = if (want_ci) as.numeric(ft$conf.int) else NULL,
    effect = effect,
    effect_name = effect_name,
    apa = sprintf("Fisher's exact test, p %s, %s = %.2f",
                  sframe_p_string(ft$p.value),
                  if (identical(effect_name, "phi")) "\u03c6" else "Cram\u00e9r's V", effect),
    prompt = "Use Fisher's exact test when expected counts are sparse, especially for 2 x 2 tables."
  )
}

# The codes of the choice set an item names, in the order the instrument
# declares them, read from the instrument the plan runner set around the
# block. character(0) when there is no instrument, no such item, or the item
# has no choice set.
sframe_declared_codes <- function(column, instrument = .sframe_text_label_env$instrument) {
  names(sframe_item_value_labels(instrument, column))
}

# The categories of a column in 1 order no session locale changes: the codes
# its choice set declares, in that order, then factor levels, then any other
# value (numbers, also as text, in numeric order, other text in radix order). Only categories
# present in `x` are returned. As text, for factor().
sframe_category_levels <- function(x, column = NULL,
                                   instrument = .sframe_text_label_env$instrument) {
  as.character(sframe_group_order(x, instrument, column))
}

# A categorical column as a factor on sframe_category_levels(), ordered or
# not, with no unused level.
sframe_category_factor <- function(x, column = NULL, ordered = FALSE,
                                   instrument = .sframe_text_label_env$instrument) {
  factor(as.character(x), levels = sframe_category_levels(x, column, instrument),
         ordered = ordered)
}

# A binary outcome as 0 and 1, with the event (the level coded 1, whose odds
# the model gives) named. The 2 levels are those with answers, in the order of
# sframe_category_levels(): the event is the last, which is the last declared
# code of a choice set, 1 of 0 and 1, and never a level that depends on the
# session locale. `event` names another. as.factor() then
# as.integer() - 1 modelled the level that sorts last in the locale, so "no"
# against "Yes" flipped with LC_COLLATE, and a factor with an unused level
# gave codes 0 and 2.
sframe_binary_outcome <- function(x, column, event = NULL) {
  lev <- sframe_category_levels(x, column)
  if (length(lev) != 2L) {
    return(list(error = sprintf("'%s' must have exactly two non-missing levels, and has %d%s.",
                                column, length(lev),
                                if (length(lev)) paste0(" (", paste(lev, collapse = ", "), ")") else "")))
  }
  if (!is.null(event)) {
    event <- as.character(event)[1]
    if (!event %in% lev) {
      return(list(error = sprintf("options$event is '%s', and '%s' holds %s. Name 1 of them.",
                                  event, column, paste(lev, collapse = " and "))))
    }
    lev <- c(setdiff(lev, event), event)
  }
  y <- as.character(x)
  list(y = ifelse(is.na(y), NA_integer_, as.integer(y == lev[2])), levels = lev,
       event = lev[2], reference = lev[1])
}

# The sentence naming the level a binary model gives the odds of.
sframe_event_sentence <- function(column, outcome) {
  sprintf("The odds are of %s being %s, against %s.", sframe_text_var(column),
          sframe_text_value(column, outcome$event), sframe_text_value(column, outcome$reference))
}

# McNemar's test compares 1 question asked twice, so the 2 items must share
# their categories and the table must pair each category with itself. The
# table is laid out on 1 order for both items: the declared choice set, then
# any other value in radix order. table() of the 2 columns as
# they came paired the first row level with the first column level, whatever
# those were, so 2 factors with the same labels in a different level order,
# or 2 items whose observed categories differed, gave a test of the wrong
# cells.
sframe_run_mcnemar <- function(data, roles, options = list()) {
  data <- sframe_analysis_frame(data)
  vars <- sframe_role_values(roles, c("before", "after", "variables"))
  err <- sframe_require_columns(data, vars[1:2], "McNemar test")
  if (!is.null(err)) return(list(test = "mcnemar", error = err))
  set_1 <- sframe_declared_codes(vars[1])
  set_2 <- sframe_declared_codes(vars[2])
  if (length(set_1) && length(set_2) && !identical(sort(set_1, method = "radix"),
                                                   sort(set_2, method = "radix"))) {
    return(list(test = "mcnemar", error = sprintf(
      "McNemar's test compares 1 question asked twice, and %s and %s have different response options (%s against %s). Give both items the same choice set.",
      sframe_text_var(vars[1]), sframe_text_var(vars[2]),
      paste(set_1, collapse = ", "), paste(set_2, collapse = ", "))))
  }
  before <- as.character(data[[vars[1]]])
  after <- as.character(data[[vars[2]]])
  keep <- !is.na(before) & !is.na(after)
  before <- before[keep]
  after <- after[keep]
  declared <- if (length(set_1)) set_1 else set_2
  seen <- unique(c(before, after))
  lev <- c(declared[declared %in% seen],
           sort(setdiff(seen, declared), method = "radix"))
  tbl <- table(factor(before, levels = lev), factor(after, levels = lev))
  names(dimnames(tbl)) <- NULL
  # 1 convention for both chi-squared tests: no continuity correction, and an
  # exact test where the sample is small. McNemar used Edwards' correction
  # while the chi-squared test of association used none. A plan can declare
  # options[["correct"]] = TRUE to keep Edwards' correction.
  correct <- isTRUE(options[["correct"]])
  mt <- tryCatch(stats::mcnemar.test(tbl, correct = correct),
                 error = function(e) e)
  if (!inherits(mt, "error") && !is.finite(unname(mt$statistic))) {
    mt <- simpleError("a pair of categories has no change in either direction")
  }
  if (inherits(mt, "error")) {
    return(list(test = "mcnemar", error = sframe_runner_failure(
      sprintf("'%s' by '%s' makes a %d x %d table after removing missing values, and McNemar needs at least two categories and a change between every pair of them.",
              vars[1], vars[2], nrow(tbl), ncol(tbl)),
      "Check that both variables are paired items with the same response options, or combine categories that nobody moved between.", mt)))
  }
  # A 2 x 2 table with fewer than 25 discordant pairs takes the exact
  # binomial test on those pairs, as SPSS does, in place of the chi-square
  # approximation.
  discordant <- if (all(dim(tbl) == 2)) c(tbl[1, 2], tbl[2, 1]) else NULL
  exact <- !is.null(discordant) && sum(discordant) < 25 && sum(discordant) > 0 && !correct
  p <- if (exact) stats::binom.test(discordant[1], sum(discordant))$p.value else mt$p.value
  p_method <- if (exact) "exact binomial" else if (correct) "chi-square with continuity correction" else "chi-square"
  # The paired odds ratio, the discordant pairs' ratio b / c, with the exact
  # interval from the binomial interval for b of b + c (as
  # exact2x2::mcnemar.exact() gives it). When every discordant pair changed
  # the same way, the ratio and the interval's upper limit are infinite, as
  # exact2x2 reports them, and the lower limit still says how large it is.
  or_mc <- if (!is.null(discordant) && sum(discordant) > 0) {
    bci <- stats::binom.test(discordant[1], sum(discordant))$conf.int
    c(estimate = discordant[1] / discordant[2], lower = bci[1] / (1 - bci[1]), upper = bci[2] / (1 - bci[2]))
  } else NULL
  list(
    test = "mcnemar",
    vars = vars[1:2],
    category_levels = lev,
    table = as.data.frame.matrix(tbl),
    statistic = unname(mt$statistic),
    df = unname(mt$parameter),
    p = p,
    p_method = p_method,
    p_note = if (exact) sprintf("With %d discordant pairs (fewer than 25), p is the exact binomial test on them.", as.integer(sum(discordant)))
             else if (correct) "Edwards' continuity correction is applied, as the plan declares.",
    odds_ratio = or_mc,
    apa = sprintf("McNemar's \u03c7\u00b2(%d) = %.2f, p %s%s%s",
                  unname(mt$parameter), unname(mt$statistic), sframe_p_string(p),
                  if (exact) " (exact)" else "",
                  if (length(or_mc) && !anyNA(or_mc))
                    sprintf(", OR = %s, 95%% CI [%s, %s]", sframe_or_text(or_mc[["estimate"]]),
                            sframe_or_text(or_mc[["lower"]]), sframe_or_text(or_mc[["upper"]]))
                  else ""),
    prompt = "Interpret McNemar's test as a related-samples change in paired categorical responses."
  )
}

# An odds ratio in a result line: 2 decimals, or the infinity sign.
sframe_or_text <- function(x) if (is.infinite(x)) "\u221e" else sprintf("%.2f", x)

sframe_run_cochran_q <- function(data, roles) {
  data <- sframe_analysis_frame(data)
  vars <- sframe_role_values(roles, c("measures", "variables"))
  err <- sframe_require_columns(data, vars, "Cochran's Q")
  if (!is.null(err)) return(list(test = "cochran_q", error = err))
  cq <- sframe_cochran_q(data[, vars, drop = FALSE])
  if (!is.null(cq$error)) return(c(list(test = "cochran_q"), cq))
  list(
    test = "cochran_q",
    vars = vars,
    n = cq$n,
    Q = cq$statistic,
    df = cq$df,
    p = cq$p,
    apa = sprintf("Cochran's Q(%d, N = %d) = %.2f, p %s",
                  cq$df, cq$n, cq$statistic, sframe_p_string(cq$p)),
    prompt = "If Cochran's Q is significant, report pairwise McNemar comparisons with correction."
  )
}

# Each measure's n, mean, SD, SE, median and IQR over the complete cases a
# repeated-measures test used, so the table holds what the chart plots.
sframe_condition_descriptives <- function(mat) {
  mat <- as.data.frame(mat)
  data.frame(
    variable = names(mat),
    n = vapply(mat, function(x) sum(!is.na(x)), integer(1)),
    mean = vapply(mat, function(x) mean(x, na.rm = TRUE), numeric(1)),
    sd = vapply(mat, function(x) stats::sd(x, na.rm = TRUE), numeric(1)),
    se = vapply(mat, function(x) stats::sd(x, na.rm = TRUE) / sqrt(sum(!is.na(x))), numeric(1)),
    median = vapply(mat, function(x) stats::median(x, na.rm = TRUE), numeric(1)),
    iqr = vapply(mat, function(x) stats::IQR(x, na.rm = TRUE), numeric(1)),
    stringsAsFactors = FALSE, row.names = NULL
  )
}

sframe_run_friedman <- function(data, roles) {
  data <- sframe_analysis_frame(data)
  vars <- sframe_role_values(roles, c("measures", "variables"))
  err <- sframe_require_columns(data, vars, "Friedman test")
  if (!is.null(err)) return(list(test = "friedman", error = err))
  mat <- as.matrix(as.data.frame(lapply(data[, vars, drop = FALSE], sframe_num)))
  mat <- mat[stats::complete.cases(mat), , drop = FALSE]
  ft <- tryCatch(stats::friedman.test(mat), error = function(e) e)
  if (inherits(ft, "error")) {
    return(list(test = "friedman", error = sframe_runner_failure(
      sprintf("The test could not be computed from %d complete row%s across %s after removing missing values.",
              nrow(mat), if (nrow(mat) == 1) "" else "s", paste0("'", vars, "'", collapse = ", ")),
      "Check that the measures are numeric, answered by the same respondents, and that at least two rows and two measures remain.", ft)))
  }
  # Kendall's W = chi-square / (n (k - 1)), the effect size reported with
  # Friedman's test (Tomczak & Tomczak, 2014).
  W <- unname(ft$statistic) / (nrow(mat) * (ncol(mat) - 1))
  list(
    test = "friedman",
    vars = vars,
    n = nrow(mat),
    statistic = unname(ft$statistic),
    df = unname(ft$parameter),
    p = ft$p.value,
    W = W,
    descriptives = sframe_condition_descriptives(mat),
    apa = sprintf("Friedman \u03c7\u00b2(%d, N = %d) = %.2f, p %s, Kendall's W = %s",
                  unname(ft$parameter), nrow(mat), unname(ft$statistic),
                  sframe_p_string(ft$p.value), sframe_apa_bounded_number(W)),
    prompt = "Interpret Friedman as a related-samples rank test across repeated survey measures."
  )
}

# Sphericity for a repeated-measures ANOVA on the complete cases `m` (1
# column per condition): Mauchly's W and its p (as stats::mauchly.test()
# gives them), and the Greenhouse-Geisser and Huynh-Feldt epsilons (as
# anova.mlm(test = "Spherical") and jamovi give them). With 2 conditions
# sphericity holds by definition. aov() with Error() assumes sphericity and
# never tested it, so a violated design reported a p that was too small.
sframe_sphericity <- function(m) {
  m <- as.matrix(m)
  k <- ncol(m); n <- nrow(m); d <- k - 1
  if (k < 3) {
    return(list(k = k, W = NA_real_, p = NA_real_, gg = 1, hf = 1))
  }
  C <- stats::contr.poly(k)
  Sc <- t(C) %*% stats::cov(m) %*% C
  gg <- sum(diag(Sc))^2 / (d * sum(Sc * Sc))
  rdf <- n - 1
  hf <- min(1, ((rdf + 1) * d * gg - 2) / (d * (rdf - d * gg)))
  fit <- stats::lm(m ~ 1)
  mt <- tryCatch(stats::mauchly.test(fit, X = ~1, idata = data.frame(condition = factor(seq_len(k)))),
                 error = function(e) NULL)
  list(k = k, W = if (is.null(mt)) NA_real_ else unname(mt$statistic),
       p = if (is.null(mt)) NA_real_ else unname(mt$p.value), gg = gg, hf = hf)
}

sframe_run_repeated_anova <- function(data, roles, options = list()) {
  vars <- sframe_role_values(roles, c("measures", "variables"))
  err <- sframe_require_columns(data, vars, "Repeated-measures ANOVA")
  if (!is.null(err)) return(list(test = "repeated_anova", error = err))
  mat <- as.data.frame(lapply(data[, vars, drop = FALSE], sframe_num))
  complete_subject <- stats::complete.cases(mat[, vars, drop = FALSE])
  n_excluded_incomplete <- sum(!complete_subject)
  mat <- mat[complete_subject, , drop = FALSE]
  if (nrow(mat) < 2L) {
    return(list(
      test = "repeated_anova",
      error = paste0("Repeated-measures ANOVA needs at least 2 respondents ",
                     "with complete measurements."),
      vars = vars, n = nrow(mat),
      n_excluded_incomplete = n_excluded_incomplete
    ))
  }
  # .subject must be a factor. Left as an integer, aov() treats it as a
  # continuous covariate, the Error(.subject / condition) stratification
  # collapses to a single residual df, and the condition effect is tested
  # against the wrong error term (F came out around 1.45 where
  # jmv::anovaRM() gives 86.93 on the same data).
  mat$.subject <- factor(seq_len(nrow(mat)))
  long <- stats::reshape(
    mat,
    varying = vars,
    v.names = "value",
    timevar = "condition",
    times = vars,
    direction = "long"
  )
  long <- long[!is.na(long$value), , drop = FALSE]
  fit <- tryCatch(stats::aov(value ~ condition + Error(.subject / condition), data = long),
                  error = function(e) e)
  if (inherits(fit, "error")) {
    return(list(test = "repeated_anova", error = sframe_test_failure(fit, data, vars)))
  }
  fit_summary <- utils::capture.output(summary(fit))
  # Error(.subject / condition) always expands to exactly 2 strata, in this
  # fixed order: "Error: .subject" (a between-subjects leftover, degenerate
  # for a purely within-subject design) and "Error: .subject:condition" (the
  # real within-subject test). Both strata carry a row literally named
  # "condition" with a non-NA F, so taking the *first* match, as an earlier
  # version of this function did, silently returns the wrong one: on the
  # bundled demo data it reported F(1, 118) = 0.01, p = 0.916 (not
  # significant) from the ".subject" stratum, where the correct
  # ".subject:condition" stratum gives F(2, 234) = 30.66, p < .001 (highly
  # significant). Do not `break` on the first match; keep searching so the
  # last (innermost) stratum wins, which is always the within-subject one
  # for this fixed model structure.
  smry <- summary(fit)
  stat_row <- NULL
  within   <- NULL
  for (stratum in smry) {
    tab <- stratum[[1]]
    if (is.null(tab) || !"F value" %in% colnames(tab)) next
    cond_row <- which(trimws(rownames(tab)) == "condition")
    if (length(cond_row) && !is.na(tab[cond_row, "F value"])) {
      within   <- tab
      stat_row <- tab[cond_row, , drop = FALSE]
    }
  }
  if (is.null(stat_row)) {
    return(list(
      test = "repeated_anova", vars = vars, n = length(unique(long$.subject)),
      n_excluded_incomplete = n_excluded_incomplete,
      fit_summary = fit_summary,
      apa = "Repeated-measures ANOVA was estimated; inspect `fit_summary` for the within-subject effect.",
      prompt = "Report the within-subject effect, degrees of freedom, p value, effect size where available, and sphericity limitations."
    ))
  }
  ss_condition <- stat_row[["Sum Sq"]]
  ss_resid <- within[["Sum Sq"]][nrow(within)]
  df1 <- stat_row[["Df"]]
  df2 <- within[["Df"]][nrow(within)]
  F_stat <- stat_row[["F value"]]
  p_assumed <- stat_row[["Pr(>F)"]]
  partial_eta2 <- ss_condition / (ss_condition + ss_resid)
  # Sphericity is tested, and a violated design is corrected: when Mauchly's
  # p is under .05, Greenhouse-Geisser when its epsilon is under .75,
  # otherwise Huynh-Feldt (Girden, 1992). A plan can declare the correction
  # before the data, in options$sphericity_correction: "auto" (this rule),
  # "greenhouse_geisser", "huynh_feldt" or "none".
  sph <- sframe_sphericity(mat[, vars, drop = FALSE])
  rule <- options[["sphericity_correction"]] %||% "auto"
  violated <- isTRUE(sph$p < 0.05)
  correction <- switch(rule,
    auto = if (sph$k >= 3 && violated) { if (sph$gg < 0.75) "greenhouse_geisser" else "huynh_feldt" } else "none",
    greenhouse_geisser = if (sph$k >= 3) "greenhouse_geisser" else "none",
    huynh_feldt = if (sph$k >= 3) "huynh_feldt" else "none",
    none = "none",
    "none")
  eps <- switch(correction, greenhouse_geisser = sph$gg, huynh_feldt = sph$hf, 1)
  df1_used <- df1 * eps; df2_used <- df2 * eps
  p <- if (correction == "none") p_assumed else stats::pf(F_stat, df1_used, df2_used, lower.tail = FALSE)
  corr_label <- c(greenhouse_geisser = "Greenhouse-Geisser", huynh_feldt = "Huynh-Feldt")[correction]
  df_text <- function(x) if (correction == "none") sprintf("%d", as.integer(round(x))) else sprintf("%.2f", x)
  sph_text <- if (sph$k < 3) {
    "With 2 conditions, sphericity holds by definition."
  } else {
    sprintf("Mauchly's W = %.3f, p %s; Greenhouse-Geisser \u03B5 = %.3f, Huynh-Feldt \u03B5 = %.3f.",
            sph$W, sframe_p_string(sph$p), sph$gg, sph$hf)
  }
  decision <- if (correction != "none") {
    sprintf("%s corrected degrees of freedom and p are reported%s.", corr_label,
            if (rule == "auto") " because Mauchly's test shows sphericity is violated" else ", as the plan declares")
  } else if (sph$k >= 3 && violated) {
    "Sphericity is violated, but the plan declares no correction."
  } else if (sph$k >= 3) {
    "Sphericity is not rejected, so the uncorrected test is reported."
  } else ""
  # Numbers, not text, under the statistic's own symbol: the APA layer
  # prints p as .032 or <.001 and partial eta squared without its leading
  # zero, the same in every engine.
  table <- data.frame(
    Statistic = "F", Correction = if (correction == "none") "None (sphericity assumed)" else unname(corr_label),
    df1 = round(df1_used, 2), df2 = round(df2_used, 2),
    F = F_stat, p = p, partial_eta2 = partial_eta2,
    check.names = FALSE, stringsAsFactors = FALSE
  )
  if (correction != "none") {
    table <- rbind(data.frame(
      Statistic = "F", Correction = "None (sphericity assumed)",
      df1 = df1, df2 = df2, F = F_stat, p = p_assumed, partial_eta2 = partial_eta2,
      check.names = FALSE, stringsAsFactors = FALSE), table)
  }
  list(
    test = "repeated_anova",
    vars = vars,
    n = length(unique(long$.subject)),
    n_excluded_incomplete = n_excluded_incomplete,
    df1 = df1_used, df2 = df2_used, F_stat = F_stat, p = p, eta2 = partial_eta2,
    p_uncorrected = p_assumed, df1_uncorrected = df1, df2_uncorrected = df2,
    sphericity = list(mauchly_W = sph$W, mauchly_p = sph$p,
                      epsilon_gg = sph$gg, epsilon_hf = sph$hf,
                      rule = rule, correction = correction),
    table = table,
    descriptives = sframe_condition_descriptives(mat[, vars, drop = FALSE]),
    fit_summary = fit_summary,
    apa = paste0(
      sprintf("F(%s, %s) = %.2f, p %s, partial \u03B7\u00B2 = %.3f",
              df_text(df1_used), df_text(df2_used), F_stat, sframe_p_string(p), partial_eta2),
      if (correction != "none") sprintf(", %s corrected (\u03B5 = %.2f)", corr_label, eps) else ""),
    # How p was found; the dispatcher adds it to the result's advisory.
    p_note = trimws(paste(sph_text, decision)),
    prompt = "Report the within-subject F with its degrees of freedom (corrected when sphericity is violated), the p value, partial eta-squared, and Mauchly's test."
  )
}

sframe_run_kendall <- function(data, roles, options = list()) {
  vars <- sframe_role_values(roles, c("x", "y", "variables"))
  sframe_run_correlation(data, vars[1:2], "kendall", options)
}

sframe_run_partial_correlation <- function(data, roles, options = list()) {
  x <- sframe_role_values(roles, c("x", "predictor"))[1]
  y <- sframe_role_values(roles, c("y", "outcome", "dependent"))[1]
  controls <- sframe_role_values(roles, c("controls", "covariates", "control"))
  method <- options$method %||% "pearson"
  if (!method %in% c("pearson", "spearman")) {
    return(list(test = "partial_correlation",
                error = paste0("Partial correlation supports method 'pearson' or ",
                               "'spearman', not '", method, "'.")))
  }
  # Without x and y there is nothing to correlate. A block naming its 2
  # variables under `variables`, as a correlation block may, failed with
  # "undefined columns selected".
  if (is.na(x) || is.na(y) || !nzchar(x) || !nzchar(y)) {
    named <- setdiff(names(roles %||% list()), c("controls", "covariates", "control"))
    return(list(test = "partial_correlation", error = paste0(
      "A partial correlation reads the roles x and y (or predictor and ",
      "outcome), with the variables to hold constant under controls",
      if (length(named)) paste0(". The block names ", paste(named, collapse = ", ")) else "",
      ". Name the 2 variables to correlate as x and y.")))
  }
  vars <- c(x, y, controls)
  err <- sframe_require_columns(data, vars, "Partial correlation")
  if (!is.null(err)) return(list(test = "partial_correlation", error = err))
  df <- as.data.frame(lapply(data[, vars, drop = FALSE], sframe_num))
  df <- df[stats::complete.cases(df), , drop = FALSE]
  if (nrow(df) < length(controls) + 4) {
    return(list(test = "partial_correlation",
                error = "Partial correlation requires more complete rows."))
  }
  # Spearman ranks every variable first, then partials the ranks. Ranking the
  # residuals, as before, is a different statistic.
  if (method == "spearman") df <- as.data.frame(lapply(df, rank))
  if (length(controls) > 0) {
    z <- as.matrix(df[controls])
    if (qr(cbind(1, z))$rank < ncol(z) + 1) {
      return(list(test = "partial_correlation",
                  error = "The control variables are collinear, so they cannot all be partialled out."))
    }
    rx <- stats::residuals(stats::lm(df[[x]] ~ z))
    ry <- stats::residuals(stats::lm(df[[y]] ~ z))
  } else {
    rx <- df[[x]]
    ry <- df[[y]]
  }
  r <- stats::cor(rx, ry)
  if (!is.finite(r)) return(list(test = "partial_correlation", error = sprintf("The partial correlation of '%s' and '%s' is not a finite number from %d complete rows, because one of them does not vary once the controls are removed. Check that both variables are numeric and not constant.", x, y, nrow(df))))
  # Inference on n - 2 - k degrees of freedom, k being the number of controls.
  # The p value was taken from an ordinary correlation test on n - 2 while the
  # printed degrees of freedom said n - 2 - k.
  df_resid <- nrow(df) - 2L - length(controls)
  t_stat <- r * sqrt(df_resid / (1 - r^2))
  p_val <- 2 * stats::pt(-abs(t_stat), df_resid)
  # 95% CI by Fisher's z, with the standard error 1 / sqrt(n - 3 - k) for
  # k controls (Cohen, Cohen, West & Aiken, 2003), as psych::corr.p()
  # gives it with n - k.
  se_z <- 1 / sqrt(nrow(df) - 3 - length(controls))
  ci <- if (is.finite(se_z) && abs(r) < 1) tanh(atanh(r) + c(-1, 1) * stats::qnorm(0.975) * se_z) else c(NA_real_, NA_real_)
  list(
    test = "partial_correlation",
    vars = vars,
    method = method,
    n = nrow(df),
    r = r,
    df = df_resid,
    t = t_stat,
    p = p_val,
    ci = c(estimate = r, lower = ci[1], upper = ci[2]),
    controls = controls,
    apa = sprintf("partial r(%d) = %.2f, 95%% CI [%.2f, %.2f], p %s",
                  df_resid, r, ci[1], ci[2], sframe_p_string(p_val)),
    prompt = "Interpret the partial correlation after accounting for the specified control variables."
  )
}

sframe_run_correlation_matrix <- function(data, vars, method = "pearson", use = "pairwise.complete.obs") {
  err <- sframe_require_columns(data, vars, "Correlation matrix")
  if (!is.null(err)) return(list(test = paste0("correlation_", method), error = err))
  mat <- as.data.frame(lapply(data[, vars, drop = FALSE], sframe_num))
  r <- stats::cor(mat, method = method, use = use)
  p <- matrix(NA_real_, nrow = length(vars), ncol = length(vars), dimnames = list(vars, vars))
  for (i in seq_along(vars)) {
    for (j in seq_along(vars)) {
      if (i < j) {
        ct <- tryCatch(stats::cor.test(mat[[i]], mat[[j]], method = method),
                       error = function(e) NULL)
        if (!is.null(ct)) p[i, j] <- p[j, i] <- ct$p.value
      }
    }
  }
  list(
    test = paste0("correlation_", method),
    vars = vars,
    method = method,
    correlation_matrix = r,
    p_matrix = p,
    apa = sprintf("%s correlation matrix computed for %d variables.", method, length(vars)),
    prompt = "Report the correlation matrix with pairwise/listwise missing-data handling clearly stated."
  )
}

# A model term by its labels: "Role", or "Role \u00d7 Format" for an
# interaction.
sframe_anova_effect_text <- function(term) {
  parts <- strsplit(term, ":", fixed = TRUE)[[1]]
  paste(vapply(parts, sframe_text_var, character(1)), collapse = " \u00d7 ")
}

# The mean of the outcome in each cell of a two-factor design, with its n,
# SD and 95% confidence interval (t on n - 1 df), in declared level order.
# A cell with 1 answer has a mean and no interval. Shared by the two-way
# ANOVA result and its interaction chart, so the chart plots the stored values.
sframe_cell_means <- function(df, f1, f2, outcome) {
  a <- if (is.factor(df[[f1]])) df[[f1]] else sframe_category_factor(df[[f1]], f1)
  b <- if (is.factor(df[[f2]])) df[[f2]] else sframe_category_factor(df[[f2]], f2)
  y <- sframe_num(df[[outcome]])
  ok <- !is.na(a) & !is.na(b) & !is.na(y)
  a <- droplevels(a[ok]); b <- droplevels(b[ok]); y <- y[ok]
  grid <- expand.grid(f1 = levels(a), f2 = levels(b), stringsAsFactors = FALSE)
  rows <- lapply(seq_len(nrow(grid)), function(k) {
    v <- y[as.character(a) == grid$f1[k] & as.character(b) == grid$f2[k]]
    n <- length(v)
    m <- if (n) mean(v) else NA_real_
    s <- if (n > 1) stats::sd(v) else NA_real_
    half <- if (n > 1) stats::qt(0.975, n - 1) * s / sqrt(n) else NA_real_
    data.frame(f1 = grid$f1[k], f2 = grid$f2[k], n = n, mean = m, sd = s,
               ci_low = m - half, ci_high = m + half, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  names(out)[1:2] <- c(f1, f2)
  out
}

sframe_run_anova_two <- function(data, roles) {
  data <- sframe_analysis_frame(data)
  f1 <- sframe_role_values(roles, c("factor1", "factor_a"))[1]
  f2 <- sframe_role_values(roles, c("factor2", "factor_b"))[1]
  outcome <- sframe_role_values(roles, c("outcome", "dependent"))[1]
  vars <- c(f1, f2, outcome)
  err <- sframe_require_columns(data, vars, "Two-way ANOVA")
  if (!is.null(err)) return(list(test = "anova_two", error = err))
  df <- data[, vars, drop = FALSE]
  df[[outcome]] <- sframe_num(df[[outcome]])
  # Levels in declared order, so the cell means and the chart read in the
  # questionnaire's order, which as.factor() left to the session locale.
  df[[f1]] <- sframe_category_factor(df[[f1]], f1)
  df[[f2]] <- sframe_category_factor(df[[f2]], f2)
  df <- droplevels(df[stats::complete.cases(df), , drop = FALSE])
  # Type III sums of squares with sum-to-zero contrasts, as car::Anova(type
  # = 3), SPSS, jamovi and this package's ANCOVA give: each term is tested
  # after every other term, so in an unbalanced design neither factor is
  # tested first. A sequential aov() table tested the first factor alone.
  contrasts <- stats::setNames(list("contr.sum", "contr.sum"), c(f1, f2))
  fit <- tryCatch(stats::lm(stats::as.formula(paste(outcome, "~", f1, "*", f2)), data = df,
                            contrasts = contrasts),
                  error = function(e) e)
  if (inherits(fit, "error")) {
    return(list(test = "anova_two", error = sframe_test_failure(fit, data, outcome)))
  }
  adj <- tryCatch(stats::drop1(fit, . ~ ., test = "F"), error = function(e) e)
  if (inherits(adj, "error")) {
    return(list(test = "anova_two", error = sframe_test_failure(adj, data, outcome)))
  }
  terms <- trimws(rownames(adj))[-1]
  res_df <- stats::df.residual(fit)
  res_ss <- sum(stats::residuals(fit)^2)
  ss <- adj[["Sum of Sq"]][-1]
  term_df <- adj[["Df"]][-1]
  partial_eta <- ss / (ss + res_ss)
  table <- data.frame(
    effect = c(terms, "Residuals"),
    df = c(term_df, res_df),
    sum_sq = c(ss, res_ss),
    mean_sq = c(ss / term_df, res_ss / res_df),
    F = c(adj[["F value"]][-1], NA_real_),
    p = c(adj[["Pr(>F)"]][-1], NA_real_),
    # The residual row is not a tested effect.
    partial_eta_sq = c(partial_eta, NA_real_),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  list(
    test = "anova_two",
    vars = vars,
    n = nrow(df),
    table = table,
    cell_means = sframe_cell_means(df, f1, f2, outcome),
    ss_type = "Type III",
    apa = paste0(
      paste(vapply(seq_along(terms), function(i) {
        sprintf("%s, F(%d, %d) = %.2f, p %s, partial \u03b7\u00b2 = %s",
                sframe_anova_effect_text(terms[i]), as.integer(term_df[i]),
                as.integer(res_df), table$F[i],
                sframe_p_string(table$p[i]), sframe_apa_bounded_number(partial_eta[i]))
      }, character(1)), collapse = "; "),
      ". Sums of squares are Type III, with sum-to-zero contrasts, so each effect is tested after the others."),
    prompt = "Report both main effects and the interaction before interpreting simple effects."
  )
}

sframe_run_ancova <- function(data, roles) {
  data <- sframe_analysis_frame(data)
  group <- sframe_role_values(roles, c("group", "factor"))[1]
  outcome <- sframe_role_values(roles, c("outcome", "dependent"))[1]
  covariates <- sframe_role_values(roles, c("covariates", "covariate"))
  vars <- c(group, outcome, covariates)
  err <- sframe_require_columns(data, vars, "ANCOVA")
  if (!is.null(err)) return(list(test = "ancova", error = err))
  if (length(covariates) == 0) {
    return(list(test = "ancova", error = "ANCOVA requires at least one covariate."))
  }
  df <- data[, vars, drop = FALSE]
  df[[outcome]] <- sframe_num(df[[outcome]])
  df[[group]] <- sframe_category_factor(df[[group]], group)
  df[covariates] <- sframe_predictor_frame(df, covariates)
  df <- droplevels(df[stats::complete.cases(df), , drop = FALSE])
  coding <- sframe_predictor_coding(df, covariates)
  formula <- stats::as.formula(paste(outcome, "~", group, "+", paste(covariates, collapse = " + ")))
  fit <- tryCatch(stats::lm(formula, data = df), error = function(e) e)
  if (inherits(fit, "error")) {
    return(list(test = "ancova", error = sframe_runner_failure(
      sprintf("The model for '%s' by '%s' with %d complete rows could not be fitted.",
              outcome, group, nrow(df)),
      "Check that the outcome is numeric and that the group has at least two levels with answers.", fit)))
  }
  # Each term is tested after every other term, by comparing the full model
  # with the model dropping that term. A sequential aov() table with group
  # first tested the group difference before the covariates, which is an
  # unadjusted test labelled as adjusted.
  adj <- tryCatch(stats::drop1(fit, test = "F"), error = function(e) e)
  if (inherits(adj, "error")) {
    return(list(test = "ancova", error = sframe_runner_failure(
      sprintf("The adjusted test for '%s' could not be computed from %d complete rows.",
              group, nrow(df)),
      "Check that the covariates vary and are not copies of the outcome or the group.", adj)))
  }
  terms <- trimws(rownames(adj))[-1]
  res_df <- stats::df.residual(fit)
  res_ss <- sum(stats::residuals(fit)^2)
  # Partial eta squared for each adjusted term: its sum of squares over
  # itself plus the residual sum of squares, as car::Anova(type = 3) and jmv
  # give it for a model with no interaction.
  table <- data.frame(
    effect  = c(terms, "Residuals"),
    df      = c(adj$Df[-1], res_df),
    sum_sq  = c(adj$`Sum of Sq`[-1], res_ss),
    mean_sq = c(adj$`Sum of Sq`[-1] / adj$Df[-1], res_ss / res_df),
    F       = c(adj$`F value`[-1], NA_real_),
    p       = c(adj$`Pr(>F)`[-1], NA_real_),
    partial_eta_sq = c(adj$`Sum of Sq`[-1] / (adj$`Sum of Sq`[-1] + res_ss), NA_real_),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  slope_warning <- character(0)
  slope_fit <- tryCatch(
    stats::aov(stats::as.formula(paste0(outcome, " ~ ", group, " * (",
                                        paste(covariates, collapse = " + "), ")")),
               data = df),
    error = function(e) NULL
  )
  if (!is.null(slope_fit)) {
    slope_warning <- "Check homogeneity of regression slopes using the interaction model stored in `slope_model_summary`."
  }
  g <- table[table$effect == group, ]
  list(
    test = "ancova",
    vars = vars,
    n = nrow(df),
    table = table,
    ss_type = "adjusted (each term tested after all others)",
    slope_warning = slope_warning,
    slope_model_summary = if (!is.null(slope_fit)) utils::capture.output(summary(slope_fit)) else NULL,
    predictor_coding = coding,
    apa = sframe_with_coding(sprintf("Adjusted for %s, the group effect was F(%d, %d) = %.2f, p %s, partial \u03b7\u00b2 = %s.",
                  paste(sframe_text_var(covariates), collapse = " and "), as.integer(g$df), as.integer(res_df),
                  g$F, sframe_p_string(g$p), sframe_apa_bounded_number(g$partial_eta_sq)), coding),
    prompt = "Report adjusted group effects and state whether homogeneity of regression slopes was checked."
  )
}

sframe_logistic_fit_table <- function(fit) {
  co <- as.data.frame(summary(fit)$coefficients)
  ci <- tryCatch(stats::confint(fit), error = function(e) NULL)
  co$odds_ratio <- exp(co[[1]])
  if (!is.null(ci) && nrow(ci) == nrow(co)) {
    co$or_ci_low <- exp(ci[, 1])
    co$or_ci_high <- exp(ci[, 2])
  }
  co
}

sframe_run_ordinal_logistic <- function(data, roles, options = list()) {
  data <- sframe_analysis_frame(data)
  outcome <- sframe_role_values(roles, c("dependent", "outcome"))[1]
  predictors <- sframe_role_values(roles, c("predictors", "covariates"))
  vars <- c(outcome, predictors)
  err <- sframe_require_columns(data, vars, "Ordinal logistic regression")
  if (!is.null(err)) return(list(test = "regression_logistic_ordinal", error = err))
  if (length(predictors) == 0) {
    return(list(test = "regression_logistic_ordinal",
                error = "Ordinal logistic regression requires at least one predictor."))
  }
  sframe_require_MASS("to fit ordinal logistic regression with MASS::polr()")
  df <- data[, vars, drop = FALSE]
  df[predictors] <- sframe_predictor_frame(df, predictors)
  df <- df[stats::complete.cases(df), , drop = FALSE]
  # The outcome's order is the one its choice set declares, never the
  # alphabet: ordered() of low, medium, high gave high < low < medium and
  # reversed the slope's sign.
  df[[outcome]] <- sframe_category_factor(df[[outcome]], outcome, ordered = TRUE)
  df <- droplevels(df)
  coding <- sframe_predictor_coding(df, predictors)
  if (nlevels(df[[outcome]]) < 3) {
    return(list(test = "regression_logistic_ordinal",
                error = "Ordinal logistic regression requires an ordered outcome with at least three levels."))
  }
  fit <- tryCatch(MASS::polr(stats::as.formula(paste(outcome, "~", paste(predictors, collapse = " + "))),
                             data = df, Hess = TRUE),
                  error = function(e) e)
  if (inherits(fit, "error")) {
    return(list(test = "regression_logistic_ordinal", error = sframe_runner_failure(
      sprintf("The model for '%s' with %d complete rows could not be fitted.", outcome, nrow(df)),
      "Check that every outcome level has answers and that the predictors are not constant or perfectly collinear.", fit)))
  }
  co <- as.data.frame(summary(fit)$coefficients)
  # p from the Wald z, and an odds ratio with its interval for the slopes
  # only: the rows after them are thresholds (cut points between outcome
  # levels), which have no odds ratio. The table printed an "odds ratio" of
  # 3.10 for low|medium and no p or interval at all.
  threshold <- !rownames(co) %in% names(stats::coef(fit))
  co$p <- 2 * stats::pnorm(-abs(co[[1]] / co[["Std. Error"]]))
  co$odds_ratio <- ifelse(threshold, NA_real_, exp(co[[1]]))
  # The 95% Wald interval with the exact normal quantile, as confint.default().
  z <- stats::qnorm(0.975)
  co$or_ci_low <- ifelse(threshold, NA_real_, exp(co[[1]] - z * co[["Std. Error"]]))
  co$or_ci_high <- ifelse(threshold, NA_real_, exp(co[[1]] + z * co[["Std. Error"]]))
  co$threshold <- threshold
  null_fit <- tryCatch(MASS::polr(stats::as.formula(paste(outcome, "~ 1")),
                                  data = df, Hess = FALSE),
                       error = function(e) NULL)
  pseudo_r2 <- if (!is.null(null_fit)) {
    1 - as.numeric(stats::logLik(fit)) / as.numeric(stats::logLik(null_fit))
  } else {
    NA_real_
  }
  # The model against the thresholds-only model: the likelihood-ratio
  # chi-square JARS asks for, on as many df as there are slopes.
  lr <- if (!is.null(null_fit)) 2 * (as.numeric(stats::logLik(fit)) - as.numeric(stats::logLik(null_fit))) else NA_real_
  lr_df <- length(stats::coef(fit))
  lr_p <- stats::pchisq(lr, lr_df, lower.tail = FALSE)
  list(
    test = "regression_logistic_ordinal",
    vars = vars,
    n = nrow(df),
    coefficients = co,
    AIC = stats::AIC(fit),
    pseudo_r2 = pseudo_r2,
    likelihood_ratio = lr, lr_df = lr_df, lr_p = lr_p,
    outcome_levels = levels(df[[outcome]]),
    predictor_coding = coding,
    apa = sframe_with_coding(paste0(
      sprintf("Ordinal logistic regression of %s, ordered %s, was estimated with %d complete cases",
              sframe_text_var(outcome),
              paste(sframe_text_value(outcome, levels(df[[outcome]])), collapse = " < "),
              nrow(df)),
      if (is.finite(lr)) sprintf(": \u03c7\u00b2(%d, N = %d) = %.2f, p %s, McFadden R\u00b2 = %s.",
                                 as.integer(lr_df), nrow(df), lr, sframe_p_string(lr_p),
                                 sframe_apa_bounded_number(pseudo_r2)) else "."), coding),
    prompt = "Report odds ratios, confidence intervals where available, model fit, and the reference ordering of the outcome."
  )
}

# Firth-penalised binary logistic regression. Penalised maximum likelihood
# removes the small-sample bias of ordinary logistic regression and returns
# finite estimates under complete or quasi-complete separation, both of which
# are common in the small samples surveyframe targets from v0.4 onwards.
sframe_run_firth_logistic <- function(data, roles, options = list()) {
  data <- sframe_analysis_frame(data)
  outcome <- sframe_role_values(roles, c("dependent", "outcome"))[1]
  predictors <- sframe_role_values(roles, c("predictors", "covariates"))
  vars <- c(outcome, predictors)
  err <- sframe_require_columns(data, vars, "Firth logistic regression")
  if (!is.null(err)) return(list(test = "firth_logistic", error = err))
  if (length(predictors) == 0) {
    return(list(test = "firth_logistic",
                error = "Firth logistic regression requires at least one predictor."))
  }
  if (!sframe_has_package("logistf")) {
    return(list(
      test = "firth_logistic",
      error = "Package 'logistf' needed. Install with: install.packages('logistf')"
    ))
  }

  df <- data[, vars, drop = FALSE]
  coded <- sframe_binary_outcome(df[[outcome]], outcome, options$event)
  if (!is.null(coded$error)) return(list(test = "firth_logistic", error = coded$error))
  df[[outcome]] <- coded$y
  df[predictors] <- sframe_predictor_frame(df, predictors)
  df <- droplevels(df[stats::complete.cases(df), , drop = FALSE])
  coding <- sframe_predictor_coding(df, predictors)
  if (nrow(df) < 3) {
    return(list(test = "firth_logistic",
                error = "Fewer than 3 complete observations available."))
  }

  # Both spellings the option registry accepts. conf_level was accepted and
  # never read, so it gave a 95% interval with nothing ignored.
  conf_level <- options$conf_level %||% options$conf.level %||% 0.95
  form <- stats::as.formula(
    paste(outcome, "~", paste(predictors, collapse = " + "))
  )
  fit <- tryCatch(
    logistf::logistf(form, data = df, alpha = 1 - conf_level),
    error = function(e) e
  )
  if (inherits(fit, "error")) {
    return(list(test = "firth_logistic", error = sframe_runner_failure(
      sprintf("The model for '%s' with %d complete rows could not be fitted.", outcome, nrow(df)),
      "Check that the outcome has two levels and that the predictors are not constant or perfectly collinear.", fit)))
  }

  est <- as.numeric(fit$coefficients)
  terms <- names(fit$coefficients)
  coefficients <- data.frame(
    Estimate = est,
    ci_low = as.numeric(fit$ci.lower),
    ci_high = as.numeric(fit$ci.upper),
    p = as.numeric(fit$prob),
    odds_ratio = exp(est),
    or_ci_low = exp(as.numeric(fit$ci.lower)),
    or_ci_high = exp(as.numeric(fit$ci.upper)),
    row.names = terms,
    stringsAsFactors = FALSE
  )
  # The likelihood-ratio statistic is twice the log-likelihood gain of the
  # full model over the null model, read by name from $loglik. The difference
  # alone was half the statistic.
  loglik <- fit$loglik
  lr <- if (all(c("full", "null") %in% names(loglik))) {
    unname(2 * (loglik[["full"]] - loglik[["null"]]))
  } else {
    NA_real_
  }

  # The likelihood-ratio test of the model against the null on the model's
  # df, as logistf's summary reports it. The sentence gave the statistic
  # alone, "likelihood ratio = 0.00", with no df or p.
  lr_df <- as.numeric(fit$df %||% length(predictors))
  lr_p <- if (is.finite(lr)) stats::pchisq(lr, lr_df, lower.tail = FALSE) else NA_real_
  list(
    test = "firth_logistic",
    vars = vars,
    n = nrow(df),
    likelihood_ratio_df = lr_df,
    likelihood_ratio_p = lr_p,
    conf_level = conf_level,
    coefficients = coefficients,
    conf_int = cbind(lower = as.numeric(fit$ci.lower),
                     upper = as.numeric(fit$ci.upper)),
    p_values = stats::setNames(as.numeric(fit$prob), terms),
    likelihood_ratio = lr,
    event = coded$event,
    reference_level = coded$reference,
    predictor_coding = coding,
    apa = sframe_with_coding(paste0(sprintf(
      "Firth logistic regression, likelihood-ratio \u03c7\u00b2(%d, N = %d) = %.2f, p %s. ",
      as.integer(lr_df), nrow(df), lr, sframe_p_string(lr_p)
    ), sframe_event_sentence(outcome, coded)), coding),
    prompt = "Report penalised odds ratios with their profile-likelihood confidence intervals, and state that Firth penalisation was used because of the small sample or separation."
  )
}

sframe_run_multinomial_logistic <- function(data, roles, options = list()) {
  data <- sframe_analysis_frame(data)
  outcome <- sframe_role_values(roles, c("dependent", "outcome"))[1]
  predictors <- sframe_role_values(roles, c("predictors", "covariates"))
  vars <- c(outcome, predictors)
  err <- sframe_require_columns(data, vars, "Multinomial logistic regression")
  if (!is.null(err)) return(list(test = "regression_logistic_multinomial", error = err))
  if (length(predictors) == 0) {
    return(list(test = "regression_logistic_multinomial",
                error = "Multinomial logistic regression requires at least one predictor."))
  }
  sframe_require_nnet("to fit multinomial logistic regression with nnet::multinom()")
  df <- data[, vars, drop = FALSE]
  # The reference is the first declared category, or the first in radix
  # order with no choice set, never the locale's first.
  df[[outcome]] <- sframe_category_factor(df[[outcome]], outcome)
  df[predictors] <- sframe_predictor_frame(df, predictors)
  df <- droplevels(df[stats::complete.cases(df), , drop = FALSE])
  coding <- sframe_predictor_coding(df, predictors)
  if (nlevels(df[[outcome]]) < 3) {
    return(list(test = "regression_logistic_multinomial",
                error = "Multinomial logistic regression requires an outcome with at least three categories."))
  }
  fit <- tryCatch(nnet::multinom(stats::as.formula(paste(outcome, "~", paste(predictors, collapse = " + "))),
                                 data = df, trace = FALSE),
                  error = function(e) e)
  if (inherits(fit, "error")) {
    return(list(test = "regression_logistic_multinomial", error = sframe_runner_failure(
      sprintf("The model for '%s' with %d complete rows could not be fitted.", outcome, nrow(df)),
      "Check that every outcome category has answers and that the predictors are not constant or perfectly collinear.", fit)))
  }
  pred <- stats::predict(fit, type = "class")
  class_table <- table(observed = df[[outcome]], predicted = pred)
  null_fit <- tryCatch(nnet::multinom(stats::as.formula(paste(outcome, "~ 1")),
                                      data = df, trace = FALSE),
                       error = function(e) NULL)
  pseudo_r2 <- if (!is.null(null_fit)) {
    1 - as.numeric(stats::logLik(fit)) / as.numeric(stats::logLik(null_fit))
  } else {
    NA_real_
  }
  # The model against the intercepts-only model, on (categories - 1) x
  # predictors' parameters.
  lr <- if (!is.null(null_fit)) 2 * (as.numeric(stats::logLik(fit)) - as.numeric(stats::logLik(null_fit))) else NA_real_
  lr_df <- attr(stats::logLik(fit), "df") - if (!is.null(null_fit)) attr(stats::logLik(null_fit), "df") else 0
  lr_p <- stats::pchisq(lr, lr_df, lower.tail = FALSE)
  sm <- summary(fit)
  co <- sm$coefficients
  if (is.null(dim(co))) {
    co <- matrix(co, nrow = 1, dimnames = list(fit$lev[2], names(sm$coefficients)))
    se <- matrix(sm$standard.errors, nrow = 1, dimnames = dimnames(co))
  } else {
    se <- sm$standard.errors
  }
  zval <- co / se
  pval <- 2 * stats::pnorm(-abs(zval))
  reference <- levels(df[[outcome]])[1]
  # Separation: a predictor that (almost) perfectly predicts a category sends
  # its coefficient off towards infinity, giving odds ratios in the millions
  # with huge standard errors. nnet stops where it is, so it is caught
  # here, on the size of the coefficient (|b| > 10, an odds ratio beyond
  # 22,000) or of its standard error.
  # The intercepts are left out: a large intercept comes from an uncentred
  # predictor, not from separation.
  slope <- matrix(colnames(co) != "(Intercept)", nrow(co), ncol(co), byrow = TRUE)
  sep_cells <- which(slope & (abs(co) > 10 | (!is.na(se) & se > 10) | !is.finite(se)),
                     arr.ind = TRUE)
  separation <- if (length(sep_cells)) {
    terms <- unique(colnames(co)[sep_cells[, 2]])
    cats <- unique(rownames(co)[sep_cells[, 1]])
    paste0(
      "Possible separation: ", paste(terms, collapse = ", "),
      " (almost) perfectly predicts ",
      paste(vapply(cats, function(k) sframe_text_value(outcome, k), character(1)),
            collapse = ", "),
      ", so those estimates are unbounded and their odds ratios mean nothing. ",
      "Merge sparse outcome categories, drop or recode the predictor, or use ",
      "a penalised model.")
  } else NULL
  if (!is.null(separation)) {
    rlang::warn(separation, class = c("sframe_separation_warning", "sframe_warning"))
  }
  list(
    test = "regression_logistic_multinomial",
    vars = vars,
    n = nrow(df),
    reference = reference,
    outcome_levels = levels(df[[outcome]]),
    predictor_coding = coding,
    coefficients = co,
    std_errors = se,
    z_values = zval,
    p_values = pval,
    odds_ratios = exp(co),
    conf_level = 0.95,
    AIC = stats::AIC(fit),
    pseudo_r2 = pseudo_r2,
    classification_table = as.data.frame.matrix(class_table),
    separation = separation,
    warnings = separation,
    likelihood_ratio = lr, lr_df = lr_df, lr_p = lr_p,
    apa = sframe_with_coding(paste0(
      sprintf("Multinomial logistic regression was estimated with %d complete cases, against the reference category %s",
              nrow(df), sframe_text_value(outcome, reference)),
      if (is.finite(lr)) sprintf(": \u03c7\u00b2(%d, N = %d) = %.2f, p %s, McFadden R\u00b2 = %s.",
                                 as.integer(lr_df), nrow(df), lr, sframe_p_string(lr_p),
                                 sframe_apa_bounded_number(pseudo_r2)) else ".",
      if (!is.null(separation)) paste0(" ", separation) else ""), coding),
    prompt = "Report the reference category, odds ratios, model fit, and classification table where meaningful."
  )
}

sframe_run_moderation <- function(data, roles) {
  predictor <- sframe_role_values(roles, "predictor")[1]
  moderator <- sframe_role_values(roles, "moderator")[1]
  outcome <- sframe_role_values(roles, c("outcome", "dependent"))[1]
  vars <- c(outcome, predictor, moderator)
  err <- sframe_require_columns(data, vars, "Moderation")
  if (!is.null(err)) return(list(test = "moderation", error = err))
  df <- as.data.frame(lapply(data[, vars, drop = FALSE], sframe_num))
  df <- df[stats::complete.cases(df), , drop = FALSE]
  formula <- stats::as.formula(paste(outcome, "~", predictor, "*", moderator))
  fit <- tryCatch(stats::lm(formula, data = df), error = function(e) e)
  if (inherits(fit, "error")) {
    return(list(test = "moderation", error = sframe_runner_failure(
      sprintf("The model for '%s' with %d complete rows could not be fitted.", outcome, nrow(df)),
      "Check that the outcome, predictor and moderator are numeric and that none is constant.", fit)))
  }
  mod_mean <- mean(df[[moderator]], na.rm = TRUE)
  mod_sd <- stats::sd(df[[moderator]], na.rm = TRUE)
  grid <- data.frame(
    moderator_level = c("low", "mean", "high"),
    moderator_value = c(mod_mean - mod_sd, mod_mean, mod_mean + mod_sd),
    stringsAsFactors = FALSE
  )
  co <- stats::coef(fit)
  int_name <- paste0(predictor, ":", moderator)
  if (!int_name %in% names(co)) int_name <- paste0(moderator, ":", predictor)
  interaction <- if (int_name %in% names(co)) co[[int_name]] else NA_real_
  grid$simple_slope <- co[[predictor]] + interaction * grid$moderator_value
  # Each simple slope's SE from the coefficients' covariance, b1 + b3 w with
  # variance V11 + w^2 V33 + 2 w V13 (Aiken & West, 1991), and its t, p
  # and 95% CI on the model's residual df.
  rdf <- stats::df.residual(fit)
  V <- stats::vcov(fit)
  crit <- stats::qt(0.975, rdf)
  if (int_name %in% names(co)) {
    grid$se <- sqrt(V[predictor, predictor] + grid$moderator_value^2 * V[int_name, int_name] +
                      2 * grid$moderator_value * V[predictor, int_name])
  } else grid$se <- NA_real_
  grid$t <- grid$simple_slope / grid$se
  grid$p <- 2 * stats::pt(-abs(grid$t), rdf)
  grid$ci_low <- grid$simple_slope - crit * grid$se
  grid$ci_high <- grid$simple_slope + crit * grid$se
  coefs <- as.data.frame(summary(fit)$coefficients)
  ci <- stats::confint(fit)
  coefs$ci_low <- ci[, 1]
  coefs$ci_high <- ci[, 2]
  ir <- coefs[int_name, , drop = FALSE]
  list(
    test = "moderation",
    vars = vars,
    n = nrow(df),
    df_residual = rdf,
    coefficients = coefs,
    conditional_effects = grid,
    interaction_plot_data = grid,
    apa = if (nrow(ir) == 1 && !is.na(ir[[1]])) {
      sprintf("The interaction of %s and %s on %s was b = %.2f, 95%% CI [%.2f, %.2f], t(%d) = %.2f, p %s.",
              sframe_text_var(predictor), sframe_text_var(moderator), sframe_text_var(outcome),
              ir[[1]], ir$ci_low, ir$ci_high, as.integer(rdf), ir[[3]], sframe_p_string(ir[[4]]))
    } else "Moderation was tested with a linear interaction model; the interaction could not be estimated.",
    prompt = "Report the interaction coefficient and conditional effects at low, mean, and high moderator values."
  )
}

sframe_boot_indirect <- function(df, predictor, mediator, outcome, nboot = 5000L,
                                 observed = NA_real_) {
  n <- nrow(df)
  reps <- numeric(nboot)
  for (i in seq_len(nboot)) {
    idx <- sample.int(n, n, replace = TRUE)
    bdf <- df[idx, , drop = FALSE]
    reps[[i]] <- tryCatch({
      a <- stats::coef(stats::lm(stats::as.formula(paste(mediator, "~", predictor)), data = bdf))[[predictor]]
      b <- stats::coef(stats::lm(stats::as.formula(paste(outcome, "~", predictor, "+", mediator)), data = bdf))[[mediator]]
      a * b
    }, error = function(e) NA_real_)
  }
  ci <- sframe_percentile_ci(reps, observed, 0.95)
  structure(c(lower = ci[["lower"]], upper = ci[["upper"]]),
            resamples = attr(ci, "resamples"),
            valid_resamples = attr(ci, "valid_resamples"),
            reason = attr(ci, "reason"))
}

sframe_run_mediation <- function(data, roles, options = list()) {
  predictor <- sframe_role_values(roles, c("predictor", "x"))[1]
  mediator <- sframe_role_values(roles, "mediator")[1]
  outcome <- sframe_role_values(roles, c("outcome", "dependent", "y"))[1]
  vars <- c(outcome, predictor, mediator)
  err <- sframe_require_columns(data, vars, "Mediation")
  if (!is.null(err)) return(list(test = "mediation", error = err))
  df <- as.data.frame(lapply(data[, vars, drop = FALSE], sframe_num))
  df <- df[stats::complete.cases(df), , drop = FALSE]
  if (nrow(df) < 5) return(list(test = "mediation", error = "Mediation requires at least five complete rows."))
  a_fit <- stats::lm(stats::as.formula(paste(mediator, "~", predictor)), data = df)
  b_fit <- stats::lm(stats::as.formula(paste(outcome, "~", predictor, "+", mediator)), data = df)
  total_fit <- stats::lm(stats::as.formula(paste(outcome, "~", predictor)), data = df)
  a <- stats::coef(a_fit)[[predictor]]
  b <- stats::coef(b_fit)[[mediator]]
  c_prime <- stats::coef(b_fit)[[predictor]]
  total <- stats::coef(total_fit)[[predictor]]
  indirect <- a * b
  nboot <- as.integer(options[["bootstrap"]] %||% 5000L)
  ci <- sframe_boot_indirect(df, predictor, mediator, outcome, nboot = nboot,
                             observed = indirect)
  list(
    test = "mediation",
    vars = vars,
    n = nrow(df),
    direct = c_prime,
    indirect = indirect,
    total = total,
    a_path = a,
    b_path = b,
    indirect_ci = ci,
    bootstrap = nboot,
    apa = if (is.null(attr(ci, "reason"))) {
      sprintf("Indirect effect = %.3f, 95%% bootstrap CI [%.3f, %.3f], from %d of %d resamples.",
              indirect, ci[["lower"]], ci[["upper"]],
              attr(ci, "valid_resamples"), attr(ci, "resamples"))
    } else {
      sprintf("Indirect effect = %.3f, with no bootstrap interval: %s.",
              indirect, attr(ci, "reason"))
    },
    prompt = "Report direct, indirect, and total effects with bootstrap confidence intervals."
  )
}

#' Validity report for construct models
#'
#' Reports composite reliability and average variance extracted from
#' standardised loadings, with the Fornell-Larcker criterion and HTMT when
#' construct scores or item responses are given.
#'
#' @param loadings A data.frame with columns `construct`, `item` and
#'   `loading`, or a named list of loading vectors by construct.
#' @param construct_scores Optional data.frame of construct scores for
#'   Fornell-Larcker and inter-construct correlations.
#' @param items_by_construct Optional named list, one element per construct,
#'   each a data.frame of that construct's item-level responses. When
#'   supplied, `htmt` is the Henseler heterotrait-monotrait ratio: the mean
#'   absolute heterotrait-heteromethod correlation over the geometric mean
#'   of the 2 constructs' mean absolute monotrait-heteromethod
#'   correlations (Henseler, Ringle & Sarstedt, 2015). The correlations
#'   are pairwise, each from the respondents who answered both items. This
#'   is the original, arithmetic HTMT, which `semTools::htmt()` gives with
#'   `htmt2 = FALSE`. Its default, HTMT2 (Roemer, Schuberth & Henseler,
#'   2021), takes geometric means and gives lower values. Constructs with
#'   a single item have no monotrait correlations, so their HTMT entries
#'   are `NA`. Without this argument,
#'   `htmt` falls back to the absolute inter-construct correlation matrix
#'   from `construct_scores` (the pre-0.3.4 behaviour). The `htmt_method`
#'   element records which was computed.
#'
#' @return An object of class `sframe_validity_report`.
#' @export
#' @examples
#' loadings <- list(
#'   sq  = c(sq_1 = 0.80, sq_2 = 0.75, sq_3 = 0.78),
#'   sat = c(sat_1 = 0.85, sat_2 = 0.82)
#' )
#' vr <- sframe_validity_results(loadings)
#' vr$reliability
#' @family Analyse functions
sframe_validity_results <- function(loadings, construct_scores = NULL,
                            items_by_construct = NULL) {
  if (is.list(loadings) && !is.data.frame(loadings)) {
    loadings <- do.call(rbind, lapply(names(loadings), function(con) {
      data.frame(
        construct = con,
        item = names(loadings[[con]]) %||% paste0(con, seq_along(loadings[[con]])),
        loading = as.numeric(loadings[[con]]),
        stringsAsFactors = FALSE
      )
    }))
  }
  stopifnot(is.data.frame(loadings))
  required <- c("construct", "loading")
  if (!all(required %in% colnames(loadings))) {
    rlang::abort("`loadings` must contain `construct` and `loading` columns.",
                 class = c("sframe_validation_error", "sframe_error"))
  }
  reliability <- do.call(rbind, lapply(split(loadings, loadings$construct), function(df) {
    lam <- sframe_num(df$loading)
    err <- 1 - lam^2
    cr <- sum(lam)^2 / (sum(lam)^2 + sum(err, na.rm = TRUE))
    ave <- mean(lam^2, na.rm = TRUE)
    data.frame(
      construct = df$construct[[1]],
      composite_reliability = cr,
      AVE = ave,
      n_items = length(lam),
      stringsAsFactors = FALSE
    )
  }))
  cor_mat <- if (!is.null(construct_scores)) {
    stats::cor(as.data.frame(lapply(construct_scores, sframe_num)),
               use = "pairwise.complete.obs")
  } else {
    NULL
  }
  fornell <- NULL
  if (!is.null(cor_mat)) {
    fornell <- cor_mat
    ave_lookup <- stats::setNames(sqrt(reliability$AVE), reliability$construct)
    for (nm in intersect(rownames(fornell), names(ave_lookup))) {
      fornell[nm, nm] <- ave_lookup[[nm]]
    }
  }
  htmt <- NULL
  htmt_method <- "none"
  if (!is.null(items_by_construct)) {
    htmt <- sframe_henseler_htmt(items_by_construct)
    htmt_method <- "henseler"
  } else if (!is.null(cor_mat)) {
    # Documented fallback: the absolute inter-construct correlation matrix,
    # the pre-0.3.4 behaviour when only construct scores are available.
    htmt <- abs(cor_mat)
    htmt_method <- "correlation_fallback"
  }
  structure(
    list(
      method = "validity",
      loading_summary = loadings,
      reliability = reliability,
      fornell_larcker = fornell,
      htmt = htmt,
      htmt_method = htmt_method,
      inter_construct_correlations = cor_mat,
      apa = "Construct validity summaries were computed from supplied loadings.",
      prompt = "Report composite reliability, AVE, Fornell-Larcker, HTMT, and the inter-construct correlation matrix."
    ),
    class = "sframe_validity_report"
  )
}

# Little's MCAR test when naniar is installed; the pre-0.3.4
# available = FALSE result verbatim when it is not, so behaviour without
# the optional package is unchanged. The test needs numeric columns with
# some missingness and can fail on degenerate patterns, so any error also
# falls back to the unavailable result.
sframe_mcar_test <- function(item_data) {
  unavailable <- list(
    available = FALSE,
    warning = "Little's MCAR test requires an optional package and was not run."
  )
  if (!requireNamespace("naniar", quietly = TRUE)) {
    return(unavailable)
  }
  num <- as.data.frame(lapply(item_data, function(x) {
    suppressWarnings(as.numeric(x))
  }))
  num <- num[, vapply(num, function(x) any(is.finite(x)), logical(1)),
             drop = FALSE]
  if (ncol(num) < 2 || !anyNA(num)) {
    return(unavailable)
  }
  mt <- tryCatch(naniar::mcar_test(num), error = function(e) NULL)
  if (is.null(mt)) {
    return(unavailable)
  }
  list(
    available = TRUE,
    statistic = mt$statistic,
    df = mt$df,
    p_value = mt$p.value,
    interpretation = if (mt$p.value < .05) {
      "Data are unlikely to be missing completely at random."
    } else {
      "No evidence against missing completely at random."
    }
  )
}

# Henseler heterotrait-monotrait ratio from item-level data. Takes a named
# list of per-construct item data.frames; returns a symmetric matrix with 1
# on the diagonal. Single-item constructs have no monotrait correlations,
# so their off-diagonal entries are NA.
sframe_henseler_htmt <- function(items_by_construct) {
  stopifnot(is.list(items_by_construct), !is.null(names(items_by_construct)))
  cons <- names(items_by_construct)
  mats <- lapply(items_by_construct, function(df) {
    as.data.frame(lapply(as.data.frame(df), sframe_num))
  })
  mono <- vapply(mats, function(df) {
    if (ncol(df) < 2) return(NA_real_)
    m <- abs(stats::cor(df, use = "pairwise.complete.obs"))
    mean(m[lower.tri(m)], na.rm = TRUE)
  }, numeric(1))
  k <- length(cons)
  htmt <- matrix(NA_real_, k, k, dimnames = list(cons, cons))
  diag(htmt) <- 1
  if (k < 2) return(htmt)
  for (i in seq_len(k - 1)) {
    for (j in seq((i + 1), k)) {
      if (is.na(mono[[i]]) || is.na(mono[[j]]) ||
          mono[[i]] <= 0 || mono[[j]] <= 0) next
      hetero <- abs(stats::cor(mats[[i]], mats[[j]],
                               use = "pairwise.complete.obs"))
      ratio <- mean(hetero, na.rm = TRUE) / sqrt(mono[[i]] * mono[[j]])
      htmt[i, j] <- ratio
      htmt[j, i] <- ratio
    }
  }
  htmt
}

#' Plan the sample size for an analysis
#'
#' Estimates a total sample size for a planned analysis. The targets use 3
#' different methods, and the result says which one applied.
#'
#' # Power calculations
#'
#' `"t_test"`, `"anova"` and `"correlation"` are power calculations, so
#' `alpha`, `power` and the expected effect size all change the result. The
#' t test uses [stats::power.t.test()] for 2 independent groups with Cohen's
#' `d`. ANOVA uses [stats::power.anova.test()] with Cohen's `f`. Correlation
#' uses the Fisher z approximation with `r`. `"regression"` is a power
#' calculation when `f2` is supplied, from the noncentral F distribution for
#' the overall test of all the predictors (their number set by `predictors`).
#'
#' When the effect size is left `NULL`, a conventional medium effect is
#' assumed (`d` 0.5, `f` 0.25, `r` 0.30) and a warning names it. An
#' assumed effect is a placeholder. Supply the effect you expect from prior
#' studies or a pilot.
#'
#' # Precision targets and rules of thumb
#'
#' `"proportion"` and `"mean"` size a confidence interval to a margin of
#' error, and use `alpha` for its confidence level. `power` has no bearing on
#' them. `"regression"` without `f2` returns the larger of 2 published rules
#' of thumb, `50 + 8k` and `104 + k`, which ignore `alpha` and `power`.
#' `"sem"` returns no estimate. Both say so in the returned warnings.
#'
#' @param type Planning target: `"proportion"`, `"mean"`, `"correlation"`,
#'   `"t_test"`, `"anova"`, `"regression"` or `"sem"`.
#' @param margin_error Margin of error for mean/proportion planning.
#' @param sd Standard deviation for mean planning.
#' @param p Expected proportion. Defaults to 0.5.
#' @param r Expected correlation. Defaults to 0.30 with a warning.
#' @param alpha Significance level. Defaults to 0.05.
#' @param power Desired power, for the power calculations. Defaults to 0.8.
#' @param groups Number of groups for ANOVA planning. Defaults to 2, the
#'   number a t test has.
#' @param predictors Number of predictors for regression planning.
#' @param d Expected Cohen's d for a t test. Defaults to 0.5 with a warning.
#' @param f Expected Cohen's f for ANOVA. Defaults to 0.25 with a warning.
#' @param f2 Expected Cohen's f squared for regression. When `NULL`, a rule of
#'   thumb is returned in place of a power calculation.
#'
#' @return An `sframe_sample_size_plan` list holding `type`, `estimated_n`
#'   (total sample size), `method` (`"power"`, `"precision"`,
#'   `"rule_of_thumb"` or `"none"`), `alpha`, `power`, `effect_size`,
#'   `warnings`, `advisory` and `prompt`.
#' @usage
#' sframe_sample_size_plan(
#'   type = c("proportion", "mean", "correlation", "t_test", "anova",
#'     "regression", "sem"),
#'   margin_error = NULL,
#'   sd = NULL,
#'   p = 0.5,
#'   r = NULL,
#'   alpha = 0.05,
#'   power = 0.8,
#'   groups = 2L,
#'   predictors = NULL,
#'   d = NULL,
#'   f = NULL,
#'   f2 = NULL
#' )
#' @export
#' @examples
#' plan <- sframe_sample_size_plan("t_test", d = 0.5, power = 0.80)
#' plan$estimated_n
#' plan$method
#' @family Plan functions
sframe_sample_size_plan <- function(
    type = c("proportion", "mean", "correlation", "t_test", "anova", "regression", "sem"),
    margin_error = NULL,
    sd = NULL,
    p = 0.5,
    r = NULL,
    alpha = 0.05,
    power = 0.80,
    groups = 2L,
    predictors = NULL,
    d = NULL,
    f = NULL,
    f2 = NULL
) {
  type <- rlang::arg_match(type)
  z <- stats::qnorm(1 - alpha / 2)
  assumed <- character(0)
  if (type == "t_test" && is.null(d)) {
    d <- 0.5
    assumed <- "Assumed a medium effect, d = 0.5. Supply d for the effect you expect."
  }
  if (type == "anova" && is.null(f)) {
    f <- 0.25
    assumed <- "Assumed a medium effect, f = 0.25. Supply f for the effect you expect."
  }
  if (type == "correlation" && is.null(r)) {
    assumed <- "Assumed a medium correlation, r = 0.30. Supply r for the effect you expect."
  }
  estimate <- switch(
    type,
    proportion = {
      me <- margin_error %||% 0.05
      ceiling(z^2 * p * (1 - p) / me^2)
    },
    mean = {
      me <- margin_error %||% 0.05
      s <- sd %||% 1
      ceiling((z * s / me)^2)
    },
    correlation = {
      rr <- abs(r %||% 0.30)
      ceiling(((stats::qnorm(1 - alpha / 2) + stats::qnorm(power)) /
                 (0.5 * log((1 + rr) / (1 - rr))))^2 + 3)
    },
    # These returned 64 and 50 per group whatever alpha, power and effect were
    # requested, while the result printed the requested alpha and power.
    t_test = 2 * ceiling(stats::power.t.test(delta = abs(d), sd = 1,
                                             sig.level = alpha,
                                             power = power)$n),
    anova = {
      k <- as.integer(groups)
      k * ceiling(stats::power.anova.test(groups = k,
                                          between.var = f^2 * k / (k - 1),
                                          within.var = 1, sig.level = alpha,
                                          power = power)$n)
    },
    regression = {
      pnum <- predictors %||% 5L
      if (is.null(f2)) {
        max(50 + 8 * pnum, 104 + pnum)
      } else {
        achieved <- function(n) {
          v <- n - pnum - 1
          1 - stats::pf(stats::qf(1 - alpha, pnum, v), pnum, v, ncp = f2 * n)
        }
        n <- pnum + 3
        while (achieved(n) < power && n < 1e6) n <- n + 1
        n
      }
    },
    sem = NA_integer_
  )
  method <- switch(type,
    proportion = "precision", mean = "precision",
    regression = if (is.null(f2)) "rule_of_thumb" else "power",
    sem = "none",
    "power")
  effect_size <- switch(type,
    t_test = c(d = d), anova = c(f = f), correlation = c(r = r %||% 0.30),
    regression = if (is.null(f2)) NULL else c(f2 = f2),
    NULL)
  warnings <- switch(
    type,
    regression = if (is.null(f2)) "Regression rule of thumb only, which ignores alpha and power. Supply f2 for a power calculation." else character(0),
    sem = "SEM sample-size planning is design-dependent; use at least 200 cases or 10-20 cases per free parameter as a preliminary warning only.",
    character(0)
  )
  advisory <- sframe_small_sample_advisory(
    estimate,
    sprintf("a planned %s analysis", gsub("_", " ", type, fixed = TRUE))
  )
  structure(
    list(
      type = type,
      estimated_n = estimate,
      method = method,
      alpha = alpha,
      power = power,
      effect_size = effect_size,
      warnings = c(assumed, warnings),
      advisory = advisory,
      prompt = "Document assumptions, expected effect size, attrition allowance, and the final sample-size decision."
    ),
    class = "sframe_sample_size_plan"
  )
}

#' @exportS3Method print sframe_sample_size_plan
print.sframe_sample_size_plan <- function(x, ...) {
  cat("Sample-Size Plan\n")
  cat(sprintf("  Target:      %s\n", x$type))
  cat(sprintf("  Estimated n: %s\n",
              if (is.na(x$estimated_n)) "not available" else format(x$estimated_n)))
  cat(sprintf("  Method:      %s\n", gsub("_", " ", x$method %||% "power", fixed = TRUE)))
  if (identical(x$method, "power")) {
    cat(sprintf("  Alpha:       %.3f   Power: %.2f\n", x$alpha, x$power))
  } else if (identical(x$method, "precision")) {
    cat(sprintf("  Confidence:  %.0f%%\n", 100 * (1 - x$alpha)))
  }
  if (length(x$effect_size)) {
    cat(sprintf("  Effect size: %s = %s\n", names(x$effect_size), format(x$effect_size)))
  }
  for (w in x$warnings) cat(sprintf("\nWarning: %s\n", w))
  if (!is.null(x$advisory)) cat(sprintf("\nNote: %s\n", x$advisory))
  invisible(x)
}
