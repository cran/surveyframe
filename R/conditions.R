# conditions.R
# Custom condition classes for surveyframe.
# All validators and exported functions must use these classes.
# Use typed helpers for exported-code errors.

# Friendly sframe type check used by every exported function that takes
# an instrument argument.  Replaces bare stopifnot(inherits(...)) calls
# so new users see an actionable message instead of a raw condition string.
sframe_check_instrument <- function(instrument, arg = "instrument") {
  # Since 0.4.0 validate_sframe() returns a diagnostic rather than the
  # instrument. Catching that here turns the one plausible migration mistake
  # into a directed error instead of a confusing one further down.
  if (inherits(instrument, "sframe_validation")) {
    rlang::abort(
      paste0(
        "The `", arg, "` argument was given the result of `validate_sframe()`, ",
        "which is a validation diagnostic rather than an instrument. ",
        "Wrap the call in `as_sframe()` to get the instrument back, ",
        "or pass the instrument directly."
      ),
      class = "sframe_error"
    )
  }
  if (!inherits(instrument, "sframe")) {
    rlang::abort(
      paste0(
        "The `", arg, "` argument must be an `sframe` object. ",
        "Build one with `sframe_instrument()` and its component constructors, ",
        "or load a saved instrument from disk with `read_sframe()`."
      ),
      class = "sframe_error"
    )
  }
}

sframe_require_shiny <- function(reason) {
  sframe_stop_in_webr(reason)
  rlang::check_installed("shiny", reason = reason)
}

# webR runs R in a browser tab, where no Shiny server or local browser can
# start. Asked to install shiny there, a user installs it and still gets
# nothing, so the reason is said once, in plain words, with no install
# prompt. The option is for tests.
sframe_in_webr <- function() {
  isTRUE(getOption("surveyframe.webr", identical(R.version$os, "emscripten")))
}
sframe_stop_in_webr <- function(reason) {
  if (!sframe_in_webr()) return(invisible(FALSE))
  rlang::abort(c(
    paste0("surveyframe needs R running on your computer ", reason,
           ", and this R runs in a web browser (webR), which cannot start it."),
    i = paste("Open R, RStudio or Positron on a computer, install surveyframe with",
              "install.packages(\"surveyframe\"), and run the same call there."),
    i = paste("In this browser you can still read and check a .sframe file, score",
              "responses and run an analysis plan.")),
    class = c("sframe_webr", "sframe_error"))
}

sframe_require_psych <- function(reason) {
  rlang::check_installed("psych", reason = reason)
}

sframe_require_MASS <- function(reason) {
  rlang::check_installed("MASS", reason = reason)
}

sframe_require_nnet <- function(reason) {
  rlang::check_installed("nnet", reason = reason)
}

sframe_require_tidytext <- function(reason) {
  rlang::check_installed("tidytext", reason = reason)
}

sframe_require_topicmodels <- function(reason) {
  rlang::check_installed("topicmodels", reason = reason)
}

sframe_require_stm <- function(reason) {
  rlang::check_installed("stm", reason = reason)
}

sframe_require_quanteda <- function(reason) {
  rlang::check_installed("quanteda", reason = reason)
}

sframe_require_igraph <- function(reason) {
  rlang::check_installed("igraph", reason = reason)
}

sframe_require_logistf <- function(reason) {
  rlang::check_installed("logistf", reason = reason)
}

#' Abort with a validation error
#'
#' Stops with an error of class `sframe_validation_error`, the class every
#' instrument check raises, so a caller can catch it apart from other errors.
#'
#' @param message Character. The error message.
#' @param instrument_title Character or NULL. Title of the instrument being
#'   validated, included in the condition metadata when supplied.
#' @param ... Additional named fields passed to `rlang::abort()`.
#' @return This function does not return. It signals an error of class
#'   `sframe_validation_error`.
#' @keywords internal
sframe_abort_validation <- function(message, instrument_title = NULL, ...) {
  rlang::abort(
    message  = message,
    class    = c("sframe_validation_error", "sframe_error"),
    instrument_title = instrument_title,
    ...
  )
}

#' Abort with an import error
#'
#' Stops with an error of class `sframe_import_error` when a file cannot be
#' read as an instrument, and records the file's path.
#'
#' @param message Character. The error message.
#' @param path Character or NULL. The file path that failed to import.
#' @param ... Additional named fields passed to `rlang::abort()`.
#' @return This function does not return. It signals an error of class
#'   `sframe_import_error`.
#' @keywords internal
sframe_abort_import <- function(message, path = NULL, ...) {
  rlang::abort(
    message = message,
    class   = c("sframe_import_error", "sframe_error"),
    path    = path,
    ...
  )
}

#' Abort with a branching error
#'
#' Stops with an error of class `sframe_branching_error` when a skip rule is
#' broken, and records the item it belongs to.
#'
#' @param message Character. The error message.
#' @param item_id Character or NULL. The item ID involved in the broken rule.
#' @param ... Additional named fields passed to `rlang::abort()`.
#' @return This function does not return. It signals an error of class
#'   `sframe_branching_error`.
#' @keywords internal
sframe_abort_branching <- function(message, item_id = NULL, ...) {
  rlang::abort(
    message = message,
    class   = c("sframe_branching_error", "sframe_error"),
    item_id = item_id,
    ...
  )
}

#' Warn about a data quality issue
#'
#' Signals a warning of class `sframe_quality_warning` and records the
#' respondents it concerns.
#'
#' @param message Character. The warning message.
#' @param respondent_ids Character vector or NULL. IDs of affected respondents.
#' @param class Character or NULL. A more specific condition class, placed before
#'   `sframe_quality_warning`.
#' @param ... Additional named fields passed to `rlang::warn()`.
#' @return `NULL`, invisibly, after signalling a warning of class
#'   `sframe_quality_warning`.
#' @keywords internal
sframe_warn_quality <- function(message, respondent_ids = NULL, class = NULL, ...) {
  rlang::warn(
    message        = message,
    class          = c(class, "sframe_quality_warning", "sframe_warning"),
    respondent_ids = respondent_ids,
    ...
  )
}

#' Warn about missing data
#'
#' Signals a warning of class `sframe_missing_data_warning` and records the
#' item and its missing rate.
#'
#' @param message Character. The warning message.
#' @param item_id Character or NULL. The item ID with missing data.
#' @param rate Numeric or NULL. The observed missing rate.
#' @param ... Additional named fields passed to `rlang::warn()`.
#' @return `NULL`, invisibly, after signalling a warning of class
#'   `sframe_missing_data_warning`.
#' @keywords internal
sframe_warn_missing <- function(message, item_id = NULL, rate = NULL, ...) {
  rlang::warn(
    message = message,
    class   = c("sframe_missing_data_warning", "sframe_warning"),
    item_id = item_id,
    rate    = rate,
    ...
  )
}

#' Warn about an instrument design issue
#'
#' Advisory only. Used where a declaration is legal but likely to cost the
#' researcher data quality, such as a pairwise comparison item large enough to
#' fatigue respondents.
#'
#' @param message Character. The warning message.
#' @param item_id Character or NULL. The item ID affected.
#' @param ... Additional named fields passed to `rlang::warn()`.
#' @return `NULL`, invisibly, after signalling a warning of class
#'   `sframe_design_warning`.
#' @keywords internal
sframe_warn_design <- function(message, item_id = NULL, ...) {
  rlang::warn(
    message = message,
    class   = c("sframe_design_warning", "sframe_warning"),
    item_id = item_id,
    ...
  )
}

#' Warn about a scoring issue
#'
#' Signals a warning of class `sframe_scoring_warning` and records the scale
#' it concerns.
#'
#' @param message Character. The warning message.
#' @param scale_id Character or NULL. The scale ID affected.
#' @param ... Additional named fields passed to `rlang::warn()`.
#' @return `NULL`, invisibly, after signalling a warning of class
#'   `sframe_scoring_warning`.
#' @keywords internal
sframe_warn_scoring <- function(message, scale_id = NULL, ...) {
  rlang::warn(
    message  = message,
    class    = c("sframe_scoring_warning", "sframe_warning"),
    scale_id = scale_id,
    ...
  )
}
