# analysis_syntax.R
#
# The R code behind a result, so a report can show the statistical call that
# produced each number instead of only the wrapper that dispatched it.
#
# The package already generates syntax for the model blocks (sframe_syntax_cfa(),
# sframe_syntax_sem(), sframe_syntax_pls(), sframe_syntax_efa()), and the report renders
# whatever a result carries in $syntax. This extends that to the ordinary
# analysis blocks.
#
# The code is built from the SAME resolved specification the runner executed:
# result$vars in the order the runner resolved them, and result$options after
# defaults were applied. A separate hand-written approximation would drift from
# what the package actually computes, which is the one failure mode that would
# make this feature worse than no feature at all.
# tests/testthat/test-analysis-syntax.R holds one execution case per method in
# sframe_syntax_methods, asserted equal to that roster, and each case names the
# number it compares against the package's own result. So a method cannot join
# the generator without an executed comparison, and drift breaks a test. Before
# the pre-publication review this comment claimed that coverage while 7 of the
# 18 methods were never executed.

# A quoted string, or a bare number for a numeric option.
sframe_code_value <- function(x) {
  if (is.null(x)) return("NULL")
  if (is.logical(x)) return(if (isTRUE(x)) "TRUE" else "FALSE")
  if (is.numeric(x)) return(format(x, trim = TRUE))
  if (length(x) > 1) {
    return(paste0("c(", paste(vapply(x, sframe_code_value, character(1)),
                              collapse = ", "), ")"))
  }
  paste0("\"", x, "\"")
}

# A column reference that survives any name, including one with a space.
sframe_code_col <- function(frame, name) {
  sprintf("%s[[\"%s\"]]", frame, name)
}

# The numeric reading the runners use. sframe_num() is internal, and reads a
# factor's labels rather than its codes, so the generated code does the same
# through as.character() and needs no ::: to run.
sframe_code_num <- function(frame, name) {
  sprintf("as.numeric(as.character(%s))", sframe_code_col(frame, name))
}

# The predictor coding every regression runner applies through
# sframe_predictor_frame(), written out so the generated code needs no :::.
# A text or factor column whose values all read as numbers enters as a number,
# any other as a category. Without it R fitted "1" to "5" stored as text as a
# factor, so the code estimated a different model from the result.
sframe_code_predictor_fn <- c(
  "# Predictors as surveyframe codes them: a number when every value reads as",
  "# a number, a category otherwise.",
  "as_predictor <- function(x) {",
  "  if (is.numeric(x)) return(x)",
  "  labels <- as.character(x)",
  "  as_num <- suppressWarnings(as.numeric(labels))",
  "  if (all(is.na(labels) | !is.na(as_num))) as_num else factor(labels)",
  "}"
)

# A copy of `frame` as model_data with the predictors coded, for the
# generators that fit from a data frame. `coding` is the runner's
# predictor_coding: each categorical predictor with its levels, the first the
# reference, so a choice item coded 1, 2, 3 enters as a category, as in the
# runner, and the reference is the same in every locale.
sframe_code_predictors <- function(frame, predictors, coding = list()) {
  numeric <- setdiff(predictors, names(coding))
  c(sframe_code_predictor_fn,
    sprintf("model_data <- %s", frame),
    if (length(numeric)) {
      sprintf("for (p in c(%s)) model_data[[p]] <- as_predictor(model_data[[p]])",
              paste(sprintf("\"%s\"", numeric), collapse = ", "))
    },
    if (length(coding)) "# Categories, the first level the reference.",
    vapply(names(coding), function(p) {
      sframe_code_factor("model_data", p, coding[[p]])
    }, character(1), USE.NAMES = FALSE))
}

# model_data[[col]] as a factor on the levels the runner used.
sframe_code_factor <- function(frame, col, levels, ordered = FALSE) {
  sprintf("%s[[\"%s\"]] <- factor(as.character(%s[[\"%s\"]]), levels = %s%s)",
          frame, col, frame, col, sframe_code_levels(levels),
          if (ordered) ", ordered = TRUE" else "")
}

# A character vector literal, always as c(...), even for 1 level.
sframe_code_levels <- function(levels) {
  paste0("c(", paste(encodeString(as.character(levels), quote = "\""), collapse = ", "), ")")
}

# The model formula with backticked names.
sframe_code_formula <- function(outcome, predictors) {
  sprintf("`%s` ~ %s", outcome,
          paste(sprintf("`%s`", predictors), collapse = " + "))
}

# The 2 group vectors the independent t test and Mann-Whitney runners build.
# They take the groups in the declared order the runner recorded (the choice
# set's order, then factor levels, then sorted values) and drop missing values
# within each, which can differ from the formula interface's sorted levels,
# and gives a different p from a formula call on a tied sample.
sframe_code_two_groups <- function(group_expr, outcome_expr, groups) {
  c(sprintf("group   <- as.character(%s)", group_expr),
    sprintf("outcome <- %s", outcome_expr),
    sprintf("levels_seen <- %s", sframe_code_value(as.character(groups))),
    "g1 <- outcome[group == levels_seen[1]]; g1 <- g1[!is.na(g1)]",
    "g2 <- outcome[group == levels_seen[2]]; g2 <- g2[!is.na(g2)]")
}

# Every method this generator covers. A method outside it returns NULL, and the
# report says the call sits inside the package rather than showing a guess.
sframe_syntax_methods <- c(
  "t_test_ind", "t_test_pair", "mann_whitney", "wilcoxon_pair",
  "kruskal_wallis", "anova_one", "anova_two", "ancova", "friedman", "repeated_anova",
  "correlation_pearson", "correlation_spearman", "correlation_kendall",
  "regression_linear", "regression_logistic_binary",
  "regression_logistic_ordinal", "regression_logistic_multinomial",
  # A chi-square block dispatches to the crosstab runner, and the result says
  # "crosstab", so that is the name to switch on.
  "crosstab", "fisher_exact", "mcnemar", "descriptives"
)

# The statistical call for one result, as lines of R. `frame` names the data
# frame the lines read from.
sframe_syntax_call <- function(result, frame = "scored") {
  test <- as.character(result$test %||% "")[1]
  # Most runners record the resolved variables as `vars`. The descriptives
  # runner records them as `variables`, so reading `vars` alone generated
  # `vars <- c()` and code that summarised nothing. The roster test compares the
  # generated number against the package's, which is how that surfaced.
  vars <- as.character(result$vars %||% result$variables %||% character(0))
  opts <- result$options %||% list()
  num <- function(i) sframe_code_num(frame, vars[i])
  col <- function(i) sframe_code_col(frame, vars[i])

  switch(test,
    t_test_ind = {
      var_equal <- isTRUE(opts$var_equal)
      c(sframe_code_two_groups(col(1), num(2), result$groups),
        sprintf("t.test(g1, g2, var.equal = %s)",
                sframe_code_value(var_equal)))
    },
    t_test_pair = c(
      sprintf("x <- %s", num(1)),
      sprintf("y <- %s", num(2)),
      "complete <- !is.na(x) & !is.na(y)",
      "x <- x[complete]; y <- y[complete]",
      "t.test(x, y, paired = TRUE)"
    ),
    mann_whitney = c(
      sframe_code_two_groups(col(1), num(2), result$groups),
      "# R's rule, as surveyframe reports: an exact p when each",
      "# group has fewer than 50 cases, otherwise the normal",
      "# approximation with continuity correction",
      "wilcox.test(g1, g2, conf.int = TRUE)"
    ),
    wilcoxon_pair = c(
      sprintf("x <- %s", num(1)),
      sprintf("y <- %s", num(2)),
      "complete <- !is.na(x) & !is.na(y)",
      "x <- x[complete]; y <- y[complete]",
      "# R's rule, as surveyframe reports: an exact p below 50",
      "# pairs, otherwise the normal approximation with",
      "# continuity correction",
      "wilcox.test(x, y, paired = TRUE, conf.int = TRUE)"
    ),
    kruskal_wallis = c(
      sprintf("group   <- as.character(%s)", col(1)),
      sprintf("outcome <- %s", num(2)),
      "complete <- !is.na(outcome) & !is.na(group)",
      "kruskal.test(outcome[complete] ~ as.factor(group[complete]))"
    ),
    anova_one = c(
      sprintf("group   <- factor(as.character(%s))", col(1)),
      sprintf("outcome <- %s", num(2)),
      "complete <- !is.na(outcome) & !is.na(group)",
      if (isTRUE(result$welch)) c(
        "# Welch's F: the variances differ, or the plan declares it",
        "# (oneway.test() fails once logistf is loaded: run it in a fresh R session)",
        "oneway.test(outcome[complete] ~ droplevels(group[complete]), var.equal = FALSE)"
      ) else "summary(aov(outcome[complete] ~ droplevels(group[complete])))"
    ),
    anova_two = c(
      sprintf("factor_a <- factor(as.character(%s))", col(1)),
      sprintf("factor_b <- factor(as.character(%s))", col(2)),
      sprintf("outcome  <- %s", num(3)),
      "# Type III sums of squares with sum-to-zero contrasts, as car::Anova(type = 3) gives.",
      "fit <- lm(outcome ~ factor_a * factor_b,",
      "          contrasts = list(factor_a = \"contr.sum\", factor_b = \"contr.sum\"))",
      "drop1(fit, . ~ ., test = \"F\")"
    ),
    ancova = c(
      sframe_code_predictor_fn,
      sprintf("group    <- factor(as.character(%s))", col(1)),
      sprintf("outcome  <- %s", num(2)),
      vapply(seq_along(vars)[-(1:2)], function(i) {
        lev <- result$predictor_coding[[vars[i]]]
        if (is.null(lev)) {
          sprintf("covariate_%d <- as_predictor(%s)", i, col(i))
        } else {
          sprintf("covariate_%d <- factor(as.character(%s), levels = %s)", i, col(i),
                  sframe_code_levels(lev))
        }
      }, character(1)),
      sprintf("fit <- aov(outcome ~ %s + group)",
              paste(sprintf("covariate_%d", seq_along(vars)[-(1:2)]),
                    collapse = " + ")),
      "# drop1() tests each term after the others, which is the adjusted",
      "# group effect an ANCOVA reports.",
      "drop1(fit, test = \"F\")"
    ),
    friedman = {
      measures <- paste(vapply(seq_along(vars), function(i) num(i),
                              character(1)), collapse = ",\n  ")
      c(sprintf("measures <- cbind(\n  %s\n)", measures),
        "measures <- measures[stats::complete.cases(measures), , drop = FALSE]",
        "friedman.test(measures)")
    },
    repeated_anova = {
      measures <- paste(vapply(seq_along(vars), function(i) num(i),
                              character(1)), collapse = ",\n  ")
      c(sprintf("measures <- cbind(\n  %s\n)", measures),
        "measures <- measures[stats::complete.cases(measures), , drop = FALSE]",
        "fit <- lm(measures ~ 1)",
        "idata <- data.frame(condition = factor(seq_len(ncol(measures))))",
        "# Mauchly's test of sphericity",
        "mauchly.test(fit, X = ~1, idata = idata)",
        "# F with the Greenhouse-Geisser (G-G) and Huynh-Feldt (H-F) corrected p",
        "anova(fit, X = ~1, idata = idata, test = \"Spherical\")")
    },
    correlation_pearson = ,
    correlation_spearman = ,
    correlation_kendall = {
      method <- sub("^correlation_", "", test)
      c(sprintf("x <- %s", num(1)),
        sprintf("y <- %s", num(2)),
        "complete <- !is.na(x) & !is.na(y)",
        sprintf("cor.test(x[complete], y[complete], method = %s)",
                sframe_code_value(method)))
    },
    regression_linear = {
      # sframe_vars_for_method() resolves the predictors first and the outcome
      # last, so reading vars[1] as the outcome fits a different model.
      outcome <- vars[length(vars)]
      predictors <- vars[-length(vars)]
      c(sframe_code_predictors(frame, predictors, result$predictor_coding %||% list()),
        sprintf("model_data[[\"%s\"]] <- %s", outcome,
                sframe_code_num("model_data", outcome)),
        sprintf("fit <- lm(%s, data = model_data)",
                sframe_code_formula(outcome, predictors)),
        "confint(fit)",
        # beta: the same model on the complete cases, with the outcome and
        # the numeric predictors after scale(). A categorical predictor
        # keeps its indicator codes.
        sprintf("z <- stats::na.omit(model_data[c(%s)])",
                paste(sprintf("\"%s\"", c(predictors, outcome)), collapse = ", ")),
        sprintf("for (v in c(%s)) z[[v]] <- as.numeric(scale(z[[v]]))",
                paste(sprintf("\"%s\"", c(outcome, setdiff(predictors,
                  names(result$predictor_coding %||% list())))), collapse = ", ")),
        sprintf("coef(lm(%s, data = z))", sframe_code_formula(outcome, predictors)),
        # Last, so the code's value is the model summary.
        "summary(fit)")
    },
    regression_logistic_binary = {
      outcome <- vars[length(vars)]
      predictors <- vars[-length(vars)]
      # The runner models its named event as 1 and the other level as 0
      # in every locale.
      c(sframe_code_predictors(frame, predictors, result$predictor_coding %||% list()),
        sprintf("# The event: \"%s\" is 1, \"%s\" is 0.", result$event, result$reference_level),
        sprintf("model_data[[\"%s\"]] <- as.integer(as.character(model_data[[\"%s\"]]) == \"%s\")",
                outcome, outcome, result$event),
        sprintf("fit <- glm(%s, data = model_data, family = binomial())",
                sframe_code_formula(outcome, predictors)),
        "summary(fit)",
        "exp(cbind(`odds ratio` = coef(fit), confint.default(fit)))")
    },
    # These 2 runners record the outcome first and the predictors after it.
    regression_logistic_ordinal = {
      outcome <- vars[1]
      predictors <- vars[-1]
      c(sframe_code_predictors(frame, predictors, result$predictor_coding %||% list()),
        "# The outcome in the order its choice set declares.",
        sframe_code_factor("model_data", outcome, result$outcome_levels, ordered = TRUE),
        sprintf("fit <- MASS::polr(%s, data = model_data, Hess = TRUE)",
                sframe_code_formula(outcome, predictors)),
        "summary(fit)")
    },
    regression_logistic_multinomial = {
      outcome <- vars[1]
      predictors <- vars[-1]
      c(sframe_code_predictors(frame, predictors, result$predictor_coding %||% list()),
        "# The first level is the reference category.",
        sframe_code_factor("model_data", outcome, result$outcome_levels),
        sprintf("fit <- nnet::multinom(%s, data = model_data, trace = FALSE)",
                sframe_code_formula(outcome, predictors)),
        "summary(fit)")
    },
    crosstab = {
      # correct = FALSE, as the runner does: Yates' correction on a balanced
      # 2-by-2 can take the statistic to 0 where the uncorrected one is not.
      simulate <- isTRUE(opts$simulate_p_value)
      c(sprintf("tab <- table(%s, %s)", col(1), col(2)),
        if (simulate) {
          "chisq.test(tab, correct = FALSE, simulate.p.value = TRUE)"
        } else {
          "chisq.test(tab, correct = FALSE)"
        })
    },
    fisher_exact = c(
      sprintf("tab <- table(%s, %s)", col(1), col(2)),
      "fisher.test(tab)"
    ),
    mcnemar = c(
      "# Both items on 1 category order, so each category is paired with itself.",
      sprintf("lev <- %s", sframe_code_levels(result$category_levels)),
      sprintf("tab <- table(factor(as.character(%s), lev), factor(as.character(%s), lev))",
              col(1), col(2)),
      if (identical(result$p_method, "exact binomial")) c(
        "mcnemar.test(tab, correct = FALSE)",
        "# p: the exact binomial test on the discordant pairs (fewer than 25)",
        "binom.test(tab[1, 2], tab[1, 2] + tab[2, 1])"
      ) else if (identical(result$p_method, "chi-square with continuity correction")) "mcnemar.test(tab, correct = TRUE)"
      else "mcnemar.test(tab, correct = FALSE)"
    ),
    descriptives = {
      # Every column of the table, by its definition, so a reader can match
      # each number.
      cols <- paste(vapply(vars, function(v) sprintf("\"%s\"", v),
                           character(1)), collapse = ", ")
      conf <- result$conf_level %||% 0.95
      c(sprintf("vars <- c(%s)", cols),
        sprintf("t(sapply(%s[vars], function(v) {", frame),
        "  x <- as.numeric(as.character(v[!is.na(v)]))",
        "  m <- mean(x); s <- sd(x); se <- s / sqrt(length(x))",
        sprintf("  tq <- qt(1 - (1 - %s) / 2, length(x) - 1)", format(conf)),
        "  c(N = length(v), valid_n = length(x), missing = sum(is.na(v)),",
        "    M = m, SD = s, Mdn = median(x), IQR = IQR(x), Min = min(x), Max = max(x),",
        "    skewness = mean((x - m)^3) / s^3, kurtosis = mean((x - m)^4) / s^4 - 3,",
        "    SE = se, CI_lower = m - tq * se, CI_upper = m + tq * se)",
        "}))")
    },
    NULL
  )
}

#' The R code behind an analysis result
#'
#' Returns the statistical call that produced a result, as R code a reader can
#' copy and run. This is what lets a report show `t.test()` or `cor.test()` with
#' the variables and options filled in, the call that [run_analysis_plan()]
#' made on the reader's behalf.
#'
#' The code is built from the same resolved specification the runner executed:
#' the variables in the order it resolved them, and the options after defaults
#' were applied. Running it reproduces the statistic, degrees of freedom and p
#' value the package reports, which the package's own tests check by running
#' the generated code and comparing.
#'
#' # What it covers
#'
#' The 2-group, paired, k-group, correlation, regression and categorical
#' families, and descriptives. A method outside these returns `NULL`: the model families carry their own syntax
#' already, through [sframe_syntax_cfa()] and its neighbours, and for the rest the
#' computation has no single base-R equivalent to show honestly.
#'
#' @param x An `sframe_analysis_results` object from [run_analysis_plan()], or
#'   one research question's result from it.
#' @param which Character or NULL. One research question id, when `x` holds more than 1 research question.
#' @param data_expr Character. The expression the code should read its data
#'   from. Defaults to `"scored"`, the scored frame the header sets up.
#' @param header Logical. Whether to include the lines that load the
#'   instrument, read the responses and score the scales. `TRUE` gives a script
#'   that runs on its own. Defaults to `FALSE`.
#'
#' @return A character vector of R code lines, or `NULL` for a method this does
#'   not cover. For more than 1 research question, a named list of such vectors.
#' @export
#' @seealso [run_analysis_plan()], [sframe_syntax_cfa()], [render_report()]
#'
#' @examples
#' instr <- sframe_instrument("Syntax demo", components = list(
#'   sframe_item("score", "Score", type = "numeric"),
#'   sframe_item("arm", "Arm", type = "text")
#' ))
#' sframe_plan(instr) <- list(list(
#'   id = "RQ1", research_question = "Do the arms differ?",
#'   family = "inferential", method = "t_test_ind",
#'   roles = list(group = "arm", outcome = "score")
#' ))
#'
#' set.seed(1)
#' responses <- data.frame(
#'   arm   = rep(c("control", "treatment"), each = 15),
#'   score = c(rnorm(15, 10), rnorm(15, 12))
#' )
#' results <- run_analysis_plan(responses, instr)
#'
#' # the call behind the number, with the variables and options resolved
#' cat(sframe_syntax_result(results, which = "RQ1"), sep = "\n")
#' @family Models and syntax functions
sframe_syntax_result <- function(x, which = NULL, data_expr = "scored",
                            header = FALSE) {
  if (inherits(x, "sframe_analysis_results")) {
    if (!is.null(which)) {
      if (!which %in% names(x)) {
        rlang::abort(
          paste0("No research question with the id '", which, "'. This result holds: ",
                 paste(names(x), collapse = ", "), "."),
          class = "sframe_error")
      }
      return(sframe_syntax_result(x[[which]], data_expr = data_expr,
                             header = header))
    }
    out <- lapply(x, function(r) {
      sframe_syntax_result(r, data_expr = data_expr, header = header)
    })
    names(out) <- names(x)
    return(out)
  }

  if (!is.list(x) || is.null(x$test)) {
    rlang::abort(
      "`x` must be an analysis result from run_analysis_plan().",
      class = "sframe_error")
  }

  body <- sframe_syntax_call(x, frame = data_expr)
  if (is.null(body)) return(NULL)
  # A 1-sided result's call carries the direction its plan declared.
  if (isTRUE(x$alternative %in% c("greater", "less"))) {
    at <- grep("^(t|wilcox|cor)\\.test\\(.*\\)$", body)
    body[at] <- sub("\\)$", sprintf(", alternative = \"%s\")", x$alternative), body[at])
  }

  question <- as.character(x$research_question %||% "")[1]
  # Comments wrap at 72 characters: a code block does not wrap in a PDF, so
  # a long research question ran past the page edge.
  lines <- c(
    if (nzchar(question)) strwrap(question, width = 72, prefix = "# "),
    strwrap(sframe_syntax_note(x), width = 72, prefix = "# "),
    body
  )
  if (isTRUE(header)) lines <- c(sframe_syntax_header(data_expr), "", lines)
  lines
}

# What a reader needs to know about the run beside the call itself.
sframe_syntax_note <- function(result) {
  parts <- sprintf("method: %s", result$test %||% "unknown")
  # Not every result carries a single n: a 2-group test carries n1 and n2.
  n_text <- if (!is.null(result$n)) {
    format(result$n, trim = TRUE)
  } else if (!is.null(result$n1) && !is.null(result$n2)) {
    sprintf("%s + %s", format(result$n1, trim = TRUE),
            format(result$n2, trim = TRUE))
  } else NULL
  if (!is.null(n_text)) parts <- c(parts, sprintf("n = %s", n_text))
  opts <- result$options %||% list()
  keep <- names(opts)[!vapply(opts, is.null, logical(1))]
  if (length(keep)) {
    parts <- c(parts, paste(vapply(keep, function(k) {
      sprintf("%s = %s", k, sframe_code_value(opts[[k]]))
    }, character(1)), collapse = ", "))
  }
  paste(parts, collapse = " | ")
}

# The lines that make the generated call runnable on its own: the instrument,
# the responses, and the scored frame every block reads from. run_analysis_plan()
# scores with keep_items and keep_meta, so this matches what the blocks saw.
sframe_syntax_header <- function(data_expr = "scored") {
  c(
    "library(surveyframe)",
    "",
    "instrument <- read_sframe(\"instrument.sframe\")",
    "responses  <- read_responses(\"responses.csv\", instrument)",
    sprintf("%s <- score_scales(responses, instrument, keep_items = TRUE, keep_meta = TRUE)",
            data_expr)
  )
}
