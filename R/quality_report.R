# quality_report.R

sframe_detect_started_at <- function(data, started_at = NULL) {
  if (!is.null(started_at)) {
    if (started_at %in% colnames(data)) {
      return(started_at)
    }
    return(NULL)
  }

  candidates <- c("started_at", "start_time", "started", ".started_at")
  matches <- candidates[candidates %in% colnames(data)]
  if (length(matches) == 0) {
    return(NULL)
  }

  matches[[1]]
}

sframe_parse_time <- function(x) {
  if (inherits(x, "POSIXt")) {
    return(as.POSIXct(x, tz = "UTC"))
  }

  if (inherits(x, "Date")) {
    return(as.POSIXct(x, tz = "UTC"))
  }

  parsed <- lapply(as.character(x), function(value) {
    if (is.na(value) || !nzchar(trimws(value))) {
      return(as.POSIXct(NA_real_, origin = "1970-01-01", tz = "UTC"))
    }

    attempt <- try(
      suppressWarnings(as.POSIXct(
        value,
        tz = "UTC",
        tryFormats = c(
          "%Y-%m-%dT%H:%M:%OSZ",
          "%Y-%m-%d %H:%M:%OS",
          "%Y-%m-%d %H:%M",
          "%Y-%m-%d"
        )
      )),
      silent = TRUE
    )

    if (inherits(attempt, "try-error")) {
      return(as.POSIXct(NA_real_, origin = "1970-01-01", tz = "UTC"))
    }

    attempt
  })

  as.POSIXct(do.call(c, parsed), origin = "1970-01-01", tz = "UTC")
}

sframe_timing_report <- function(
    data,
    submitted_at = NULL,
    started_at = NULL,
    time_min = NULL,
    speed_ratio = NULL
) {
  n <- nrow(data)

  empty_report <- function(reason) {
    list(
      available = FALSE,
      reason = reason,
      start_col = NULL,
      submitted_col = submitted_at,
      durations_sec = rep(NA_real_, n),
      median_sec = NA_real_,
      threshold_seconds = time_min,
      flagged_rows = integer(0),
      n_flagged = 0L,
      # Always 0 here: this is the "timing unavailable" branch, so no rows
      # were ever flagged. Written as a plain 0 rather than the misleading
      # if (n == 0) 0 else 0 (both branches returned the same value).
      flag_rate = 0,
      parse_fail_rows = integer(0),
      negative_rows = integer(0)
    )
  }

  if (is.null(submitted_at) || !submitted_at %in% colnames(data)) {
    return(empty_report("No submitted_at column available for timing analysis."))
  }

  started_col <- sframe_detect_started_at(data, started_at)
  if (is.null(started_col)) {
    return(empty_report("No start-time column available for timing analysis."))
  }

  started_raw <- data[[started_col]]
  submitted_raw <- data[[submitted_at]]
  started_time <- sframe_parse_time(started_raw)
  submitted_time <- sframe_parse_time(submitted_raw)

  started_present <- !is.na(started_raw) & nzchar(trimws(as.character(started_raw)))
  submitted_present <- !is.na(submitted_raw) & nzchar(trimws(as.character(submitted_raw)))
  attempted_rows <- which(started_present & submitted_present)

  parse_fail_rows <- attempted_rows[
    is.na(started_time[attempted_rows]) | is.na(submitted_time[attempted_rows])
  ]

  durations_sec <- as.numeric(difftime(submitted_time, started_time, units = "secs"))
  negative_rows <- which(!is.na(durations_sec) & durations_sec < 0)

  if (length(parse_fail_rows) > 0) {
    sframe_warn_quality(
      paste0(
        "Timing analysis could not parse timestamps for ",
        sframe_count_noun(length(parse_fail_rows), "row"),
        "."
      )
    )
  }

  if (length(negative_rows) > 0) {
    sframe_warn_quality(
      paste0(
        "Timing analysis found ",
        sframe_count_noun(length(negative_rows), "row"),
        " with negative completion times."
      )
    )
  }

  durations_sec[negative_rows] <- NA_real_
  # A cut-off in seconds, a share of the median time, or the larger of the 2
  # when both are given.
  median_sec <- if (all(is.na(durations_sec))) NA_real_ else
    stats::median(durations_sec, na.rm = TRUE)
  if (!is.null(speed_ratio) && !is.na(median_sec)) {
    time_min <- max(c(time_min, speed_ratio * median_sec))
  }
  flagged_rows <- if (is.null(time_min)) integer(0) else {
    which(!is.na(durations_sec) & durations_sec < time_min)
  }

  list(
    available = TRUE,
    reason = NULL,
    start_col = started_col,
    submitted_col = submitted_at,
    durations_sec = durations_sec,
    median_sec = median_sec,
    threshold_seconds = time_min,
    speed_ratio = speed_ratio,
    flagged_rows = flagged_rows,
    n_flagged = length(flagged_rows),
    flag_rate = if (n == 0) 0 else length(flagged_rows) / n,
    parse_fail_rows = parse_fail_rows,
    negative_rows = negative_rows
  )
}

#' Generate a data quality report for survey responses
#'
#' Evaluates collected response data against the instrument specification and
#' produces a structured quality report. The report covers attention check
#' performance, completion time, straight-lining within scales,
#' item-level missingness, respondent-level missingness and duplicate
#' respondent IDs where supplied.
#'
#' Timing analysis is available when the data contain a submission timestamp
#' column and either an explicit `started_at` column or one of the recognised
#' defaults: `started_at`, `start_time`, `started` or `.started_at`.
#'
#' @param data A `tibble` or `data.frame` of responses, typically produced by
#'   [read_responses()].
#' @param instrument An `sframe` object created by [sframe_instrument()].
#' @param respondent_id Character or NULL. The column name holding unique
#'   respondent identifiers. Used for duplicate detection. Defaults to
#'   `"respondent_id"`, the column [read_responses()] and surveyframe's
#'   collectors write, and is skipped when the data have no such column.
#' @param submitted_at Character or NULL. The column name holding submission
#'   timestamps. Used for completion time analysis. Defaults to
#'   `"submitted_at"`, skipped when absent.
#' @param started_at Character or NULL. The column name holding survey start
#'   timestamps. When `NULL`, `sframe_quality_results()` looks for a recognised
#'   start-time column automatically.
#' @param time_min Numeric or NULL. Minimum acceptable completion time in
#'   seconds. Respondents with a submission time below this threshold are
#'   flagged as speeders when timing data are available.
#' @param speed_ratio Numeric or NULL. A cut-off as a share of the median
#'   completion time: `1/3` flags anyone who took less than a third of the
#'   median, a common rule for speeders. With `time_min` as well, the larger
#'   cut-off applies. Without either, no one is flagged as too fast.
#' @param straightline_scales Logical. Whether to check for straight-lining
#'   within each defined scale. Defaults to `TRUE`.
#' @param straightline_min_items Integer. The minimum number of items a scale
#'   must have before it is checked for straight-lining. Defaults to `4`. A
#'   respondent who gives the identical response to every item in a 2-item
#'   scale has done exactly what a genuinely consistent respondent does, so
#'   this is not evidence of inattention on its own. Checking scales that
#'   short flags a large share of honest respondents (see the worked
#'   example in `vignette("surveyframe")`, where 3 scales of 2 items alone
#'   drove a 91 percent flag rate before this threshold existed). Set to
#'   `2` to restore the previous, more permissive behaviour.
#'   Many published scales have 3 items, and the default leaves them
#'   unchecked. Set `3` to check them, and read a flag on a 3-item scale as a
#'   prompt to look at the respondent, since identical answers to 3 items are
#'   common among attentive respondents. The printed report names each scale
#'   it skipped and the setting that would check it. In an analysis plan, pass
#'   it on the quality check's research question as `options = list(straightline_min_items = 3)`.
#' @param missing_threshold Numeric. The proportion of missing item responses
#'   above which a respondent is flagged. Defaults to `0.2`.
#' @param duplicate_window Numeric. Minutes. A respondent whose answers to
#'   every question match an earlier respondent's, and who started within
#'   this many minutes of them, is flagged as a duplicate submission, such as
#'   a form sent twice under a new id. It needs a start-time column and at
#'   least 3 answers. Defaults to `60`. Set `0` to turn the check off.
#' @param exclude Character or NULL. Which flags exclude a respondent from
#'   the analysis: any of `"speed"`, `"straightline"`, `"missing"`,
#'   `"duplicate"` and `"range"`. A failed attention check excludes when its `fail_action`
#'   is `"exclude"`, whatever this says. A duplicate excludes the later
#'   copy and keeps the first. The excluded rows are in `$exclusions`, and
#'   [run_analysis_plan()] leaves them out of every research question but
#'   the quality check when the plan's quality question sets this.
#'
#' @return An object of class `sframe_quality_report`, a named list with
#'   elements: `summary`, `attention`, `timing`, `straightline`, `missing`,
#'   `duplicates`, `range` (answers to a numeric or slider question outside
#'   its `slider_min` and `slider_max`), `problems` (every value the codebook
#'   does not accept, as [sframe_response_problems()] lists them, taken from
#'   `attr(data, "sframe_problems")` when [read_responses()] read the data),
#'   `nonsubstantive` (each scale choice labelled as a non-substantive answer,
#'   such as "Don't know", with whether [score_scales()] scores its code; see
#'   that function's help for the labels),
#'   `flags` (1 row per respondent and reason, with the
#'   respondent, the check, the reason and whether it excludes) and
#'   `exclusions` (the rows excluded, with their reasons). Use `print()` for
#'   a formatted summary.
#' @export
#' @seealso [sframe_attention_check()], [read_responses()], [score_scales()]
#'
#' @examples
#' instr <- read_sframe(
#'   system.file("extdata", "demos", "first_survey.sframe",
#'               package = "surveyframe")
#' )
#' # The demo holds an age of 330 on purpose: the read keeps it, names it
#' # with a warning, and every analysis treats it as missing.
#' responses <- read_responses(
#'   system.file("extdata", "demos", "first_survey_responses.csv",
#'               package = "surveyframe"),
#'   instr,
#'   meta_cols = "data_status"
#' )
#' qr <- sframe_quality_results(responses, instr)
#' print(qr)
#' qr$problems
#' @family Responses functions
sframe_quality_results <- function(
    data,
    instrument,
    respondent_id           = "respondent_id",
    submitted_at            = "submitted_at",
    started_at              = NULL,
    time_min                = NULL,
    straightline_scales     = TRUE,
    straightline_min_items  = 4L,
    missing_threshold       = 0.2,
    speed_ratio             = NULL,
    duplicate_window        = 60,
    exclude                 = NULL
) {
  sframe_check_instrument(instrument)
  stopifnot(is.data.frame(data))
  exclude_kinds <- c("speed", "straightline", "missing", "duplicate", "range")
  exclude <- as.character(unlist(exclude %||% character(0)))
  bad <- setdiff(exclude, exclude_kinds)
  if (length(bad) > 0) {
    rlang::abort(paste0("`exclude` takes ", paste0("\"", exclude_kinds, "\"", collapse = ", "),
                        ", not ", paste0("\"", bad, "\"", collapse = ", "), "."),
                 class = "sframe_error")
  }

  item_ids <- vapply(instrument$items, function(i) i$id, character(1))
  n        <- nrow(data)

  # --- Attention checks ---
  # Each check is shown by its label, else its item's wording, else its id,
  # where tables showed the id alone, such as attn_1.
  attn_results <- list()
  item_labels <- sframe_label_lookup(instrument)
  for (chk in instrument$checks) {
    col <- chk$item_id
    if (!col %in% colnames(data)) next
    responses  <- data[[col]]
    pass       <- responses %in% chk$pass_values
    shown      <- as.character(chk$label %||% "")[1]
    if (is.na(shown) || !nzchar(trimws(shown))) shown <- unname(item_labels[col])
    if (length(shown) != 1 || is.na(shown) || !nzchar(trimws(shown))) shown <- chk$id
    attn_results[[chk$id]] <- list(
      check_id    = chk$id,
      label       = shown,
      item_id     = col,
      type        = chk$type,
      fail_action = chk$fail_action,
      n_pass      = sum(pass, na.rm = TRUE),
      n_fail      = sum(!pass, na.rm = TRUE),
      pass_rate   = mean(pass, na.rm = TRUE),
      failed_rows = which(!pass)
    )
  }

  # --- Timing ---
  timing_result <- sframe_timing_report(
    data = data,
    submitted_at = submitted_at,
    started_at = started_at,
    time_min = time_min,
    speed_ratio = speed_ratio
  )

  # --- Missingness ---
  # Multi-column items post under their expansion names (item__sub,
  # item__option, item__a__vs__b, item__crit) and never under the bare item
  # id, so matching on item ids alone made them invisible here. A respondent
  # who skipped an entire pairwise battery was reported at 0 percent missing,
  # because none of its columns were counted at all. Expansion columns now
  # count as item data, which also brings matrix, ranking, and multi-select
  # items into the missingness figures for the first time.
  # What each item is expected to post. An item that expands posts its
  # expansion columns and never its bare id, so counting the bare id as a
  # dropped column would inflate the denominator for every respondent.
  expected_cols <- unique(unlist(lapply(instrument$items, function(it) {
    if (is.null(it$id)) return("")
    sframe_item_response_columns(instrument, it)
  }), use.names = FALSE))
  expected_cols <- expected_cols[nzchar(expected_cols)]
  # The text of an "Other, please specify" is empty unless Other was chosen,
  # so it is not an answer the respondent could have skipped.
  expected_cols <- setdiff(expected_cols, sframe_other_text_columns(instrument))
  # A display-only item collects nothing, so it belongs in neither total.
  display_only <- vapply(instrument$items, function(it) {
    as.character(it$type %||% "")[1] %in% c("section_break", "text_block")
  }, logical(1))
  if (any(display_only)) {
    expected_cols <- setdiff(expected_cols, item_ids[display_only])
  }
  item_cols     <- intersect(expected_cols, colnames(data))
  # A column the export left out entirely used to leave the numerator and the
  # denominator together, so an export carrying 3 of 4 declared items read as
  # 0 percent missing. An absent column counts as missing for every respondent,
  # which is what it is, and is listed separately so the cause is clear.
  absent_cols   <- setdiff(expected_cols, colnames(data))

  item_data <- data[, item_cols, drop = FALSE]
  # A question skip logic did not show a respondent is not a missing answer,
  # so it leaves both the count and the base. Its rate is the share of the
  # respondents it was shown to, 0 when it was shown to nobody.
  hidden    <- sframe_hidden_cells(data, instrument, item_cols)
  missing_cells <- is.na(as.matrix(item_data)) & !hidden
  shown_n   <- colSums(!hidden)
  observed  <- stats::setNames(ifelse(shown_n > 0, colSums(missing_cells) / pmax(shown_n, 1), 0),
                               item_cols)
  item_miss <- c(observed, stats::setNames(rep(1, length(absent_cols)),
                                           absent_cols))
  item_miss <- item_miss[expected_cols[expected_cols %in% names(item_miss)]]

  n_expected <- length(expected_cols)
  asked_n <- n_expected - rowSums(hidden)
  resp_miss <- if (n_expected == 0) {
    rep(0, nrow(data))
  } else {
    ifelse(asked_n > 0, (rowSums(missing_cells) + length(absent_cols)) / pmax(asked_n, 1), 0)
  }
  flagged_resp  <- which(resp_miss > missing_threshold)

  missing_result <- list(
    item_miss_rate    = item_miss,
    respondent_miss   = resp_miss,
    flagged_threshold = missing_threshold,
    flagged_rows      = flagged_resp,
    expected_columns  = expected_cols,
    missing_columns   = absent_cols,
    not_shown         = colSums(hidden)
  )

  # --- Straight-lining ---
  # A scale shorter than straightline_min_items is recorded, not silently
  # skipped: checked = FALSE and flagged_rows left empty, so a caller can
  # tell "too short to check" apart from "checked and nobody straight-lined
  # it" instead of the two looking identical. Below the threshold, a
  # respondent giving the same answer to every item is what a genuinely
  # consistent respondent does on a short scale, not evidence of
  # inattention, so checking it produces mostly false positives rather than
  # signal. See the straightline_min_items argument above.
  sl_results <- list()
  # A grid (a matrix question) is where straight-lining is most common, so
  # each grid is checked as a scale of its rows, unless a declared scale
  # already holds those rows.
  scale_items <- unlist(lapply(instrument$scales, function(sc) sc$items), use.names = FALSE)
  grids <- Filter(function(it) identical(as.character(it$type %||% "")[1], "matrix") &&
                    !any(sframe_item_response_columns(instrument, it) %in% scale_items),
                  instrument$items)
  grid_scales <- lapply(grids, function(it) list(
    id = it$id, items = sframe_item_response_columns(instrument, it)))
  if (straightline_scales && length(c(instrument$scales, grid_scales)) > 0) {
    for (scale in c(instrument$scales, grid_scales)) {
      scale_cols <- intersect(scale$items, colnames(data))
      if (length(scale_cols) < 2) next
      if (length(scale_cols) < straightline_min_items) {
        sl_results[[scale$id]] <- list(
          scale_id      = scale$id,
          n_items       = length(scale_cols),
          checked       = FALSE,
          min_items     = as.integer(straightline_min_items),
          flagged_rows  = integer(0),
          flag_rate     = NA_real_
        )
        next
      }
      scale_data <- data[, scale_cols, drop = FALSE]
      # straightline_min_items is the evidence the flag rests on, so it governs
      # how many answers a respondent has to have given as well as how many
      # items the scale has. Requiring 2 answers whatever the setting said let
      # c(3, 3, NA, NA) be called inattentive in a 4-item scale.
      min_answers <- max(2, straightline_min_items)
      row_vars <- apply(scale_data, 1, function(row) {
        vals <- suppressWarnings(as.numeric(row))
        if (sum(!is.na(vals)) < min_answers) return(NA)
        stats::var(vals, na.rm = TRUE)
      })
      eligible <- !is.na(row_vars)
      flagged  <- which(eligible & row_vars == 0)
      sl_results[[scale$id]] <- list(
        scale_id      = scale$id,
        n_items       = length(scale_cols),
        checked       = TRUE,
        n_eligible    = sum(eligible),
        min_answers   = min_answers,
        flagged_rows  = flagged,
        # the rate is out of the rows that could be judged, so rows with too
        # few answers no longer dilute it
        flag_rate     = if (any(eligible)) {
          length(flagged) / sum(eligible)
        } else {
          NA_real_
        }
      )
    }
  }

  # --- Duplicates ---
  # checked = FALSE when there is no respondent id column, so a check that
  # never ran is never reported as 0 duplicates.
  dup_result <- list(flagged_rows = integer(0), n_duplicates = NA_integer_,
                     checked = FALSE)
  ids <- NULL
  if (!is.null(respondent_id) && respondent_id %in% colnames(data)) {
    ids <- data[[respondent_id]]
    dup_result <- list(
      flagged_rows = which(duplicated(ids) | duplicated(ids, fromLast = TRUE)),
      n_duplicates = sum(duplicated(ids)),
      checked = TRUE
    )
  }
  # A form sent twice usually arrives under a new id, so the answers are
  # compared as well: every answer the same as an earlier respondent's, and
  # a start within duplicate_window minutes of theirs. The later copy is the
  # duplicate. Identical answers far apart in time are left alone, since
  # short questionnaires give the same answers by chance.
  answer_dup <- sframe_answer_duplicates(data, item_data, timing_result,
                                         duplicate_window)
  dup_result$answer_rows      <- answer_dup$rows
  dup_result$answer_of        <- answer_dup$of
  dup_result$answer_minutes   <- answer_dup$minutes
  dup_result$answers_checked  <- answer_dup$checked
  dup_result$window_minutes   <- duplicate_window
  dup_result$n_answer_duplicates <- length(answer_dup$rows)
  dup_result$flagged_rows <- sort(unique(c(dup_result$flagged_rows, answer_dup$rows)))

  # --- Accepted range ---
  # A numeric or slider question may declare its lowest and highest accepted
  # value. The respondent page refuses anything outside, but responses
  # collected elsewhere or edited later can still hold one, so it is flagged.
  range_result <- sframe_range_check(data, instrument)

  # --- Summary ---
  total_flags <- length(unique(c(
    range_result$flagged_rows,
    unlist(lapply(attn_results, function(x) x$failed_rows)),
    timing_result$flagged_rows,
    missing_result$flagged_rows,
    unlist(lapply(sl_results, function(x) x$flagged_rows)),
    dup_result$flagged_rows
  )))

  flags <- sframe_quality_flag_table(
    n = n, ids = ids, attention = attn_results, timing = timing_result,
    straightline = sl_results, missing = missing_result, duplicates = dup_result,
    range = range_result,
    scale_labels = c(
      vapply(instrument$scales, function(sc)
        as.character(sc$label %||% sc$id)[1], character(1)) |>
        stats::setNames(vapply(instrument$scales, function(sc) sc$id, character(1))),
      vapply(grids, function(it) paste0("the grid \u201c", as.character(it$label %||% it$id)[1],
                                        "\u201d"), character(1)) |>
        stats::setNames(vapply(grids, function(it) it$id, character(1)))),
    exclude = exclude)
  ex_rows <- sort(unique(flags$row[flags$excluded]))
  exclusions <- data.frame(
    row = ex_rows,
    respondent = if (length(ex_rows)) flags$respondent[match(ex_rows, flags$row)] else character(0),
    reasons = vapply(ex_rows, function(i)
      paste(flags$reason[flags$row == i & flags$excluded], collapse = "; "), character(1)),
    stringsAsFactors = FALSE)

  # The values the codebook does not accept, as read_responses() found
  # them, or checked here for a data frame that did not come through it.
  problems <- attr(data, "sframe_problems") %||%
    sframe_response_problems(data, instrument, respondent_id = respondent_id %||% "respondent_id",
                             started_at = started_at %||% "started_at",
                             submitted_at = submitted_at %||% "submitted_at")

  report <- structure(
    list(
      summary = list(
        n_respondents  = n,
        n_items        = length(item_cols),
        n_flagged      = total_flags,
        flag_rate      = if (n == 0) 0 else total_flags / n,
        n_excluded     = length(ex_rows)
      ),
      attention    = attn_results,
      timing       = timing_result,
      straightline = sl_results,
      missing      = missing_result,
      duplicates   = dup_result,
      range        = range_result,
      problems     = problems,
      nonsubstantive = sframe_scale_nonsubstantive_choices(instrument),
      flags        = flags,
      exclude      = exclude,
      exclusions   = exclusions
    ),
    class = "sframe_quality_report"
  )

  report
}

#' @exportS3Method print sframe_quality_report
print.sframe_quality_report <- function(x, ...) {
  cat("Survey Data Quality Report\n")
  cat(sprintf("  Respondents:  %d\n", x$summary$n_respondents))
  cat(sprintf("  Items:        %d\n", x$summary$n_items))
  cat(sprintf("  Flagged:      %d (%.1f%%)\n",
              x$summary$n_flagged,
              x$summary$flag_rate * 100))
  if (length(x$attention) > 0) {
    cat("\nAttention checks:\n")
    for (chk in x$attention) {
      cat(sprintf("  %-20s pass %.0f%%  fail %d\n",
                  chk$check_id,
                  chk$pass_rate * 100,
                  chk$n_fail))
    }
  }
  if (isTRUE(x$timing$available)) {
    cat("\nTiming:\n")
    cat(sprintf("  Median completion time: %.1f seconds\n", x$timing$median_sec))
    if (!is.null(x$timing$threshold_seconds)) {
      cat(sprintf("  Below threshold: %d (%.1f%%) under %.0f seconds\n",
                  x$timing$n_flagged,
                  x$timing$flag_rate * 100,
                  x$timing$threshold_seconds))
    }
  }
  cat(sprintf("\nMissingness:  %.1f%% of respondents exceed %.0f%% threshold\n",
              mean(x$missing$respondent_miss > x$missing$flagged_threshold,
                   na.rm = TRUE) * 100,
              x$missing$flagged_threshold * 100))
  if (length(x$straightline) > 0) {
    cat("\nStraight-lining:\n")
    for (sl in x$straightline) {
      if (isFALSE(sl$checked)) {
        min_items <- sl$min_items %||% 4L
        cat(sprintf("  %-20s not checked, %d item%s, below straightline_min_items (%d)\n",
                    sl$scale_id, sl$n_items, if (sl$n_items == 1L) "" else "s",
                    min_items))
        cat(sprintf("  %-20s to check it, set straightline_min_items = %d\n",
                    "", sl$n_items))
      } else {
        cat(sprintf("  %-20s flagged %d (%.1f%%)\n",
                    sl$scale_id, length(sl$flagged_rows), sl$flag_rate * 100))
      }
    }
  }
  # Duplicates count towards Flagged, so the report says how many there were
  dup <- x$duplicates %||% list()
  cat("\nDuplicates:\n")
  if (isTRUE(dup$checked)) {
    n_dup <- dup$n_duplicates %||% 0L
    n_rows <- length(dup$flagged_rows)
    cat(sprintf("  %d repeated respondent ID%s, %d row%s flagged\n",
                n_dup, if (n_dup == 1L) "" else "s",
                n_rows, if (n_rows == 1L) "" else "s"))
  } else {
    cat("  not checked, pass respondent_id to check them\n")
  }
  if (isTRUE(dup$answers_checked)) {
    n_ans <- length(dup$answer_rows %||% integer(0))
    cat(sprintf("  %d submission%s with the same answers as an earlier one, within %s minutes\n",
                n_ans, if (n_ans == 1L) "" else "s", format(dup$window_minutes)))
  }
  rg <- x$range %||% list()
  if (isTRUE(rg$checked)) {
    n_out <- nrow(rg$values)
    cat(sprintf("\nOutside the accepted range: %d answer%s\n", n_out,
                if (n_out == 1L) "" else "s"))
  }
  pr <- x$problems
  if (is.data.frame(pr) && nrow(pr) > 0) {
    cat("\nValues the codebook does not accept (treated as missing in every analysis):\n")
    shown <- utils::head(pr, 10)
    for (k in seq_len(nrow(shown))) {
      cat(sprintf("  %-20s %-12s %s: %s, %s %s\n", shown$column[k],
                  paste0("\"", shown$value[k], "\""), shown$description[k],
                  sframe_count_noun(shown$count[k], "value"),
                  if (shown$count[k] == 1) "row" else "rows", shown$rows[k]))
    }
    if (nrow(pr) > 10) cat(sprintf("  and %d more, in x$problems\n", nrow(pr) - 10))
  }
  ns <- sframe_nonsubstantive_sentences(x$nonsubstantive)
  if (length(ns)) {
    cat("\nNon-substantive answers in scale choices:\n")
    for (s in ns) cat(paste0("  ", strwrap(s, width = 76, exdent = 2), collapse = "\n"), "\n", sep = "")
  }
  ex <- x$exclusions
  if (!is.null(ex) && nrow(ex) > 0) {
    cat(sprintf("\nExcluded: %d\n", nrow(ex)))
    for (k in seq_len(nrow(ex))) {
      cat(sprintf("  %-12s %s\n", ex$respondent[k], ex$reasons[k]))
    }
  }
  invisible(x)
}

# Rows whose answers repeat an earlier row's, started within `window`
# minutes of it. Needs start times and at least 3 answers; returns the
# later rows, the row each repeats, and the minutes between their starts.
sframe_answer_duplicates <- function(data, item_data, timing, window) {
  none <- list(rows = integer(0), of = integer(0), minutes = numeric(0),
               checked = FALSE)
  if (is.null(window) || !is.numeric(window) || length(window) != 1 ||
      is.na(window) || window <= 0) return(none)
  if (!isTRUE(timing$available) || ncol(item_data) == 0 || nrow(item_data) < 2) {
    return(none)
  }
  st <- as.numeric(sframe_parse_time(data[[timing$start_col]]))
  answered <- rowSums(!is.na(as.matrix(item_data)))
  key <- do.call(paste, c(lapply(item_data, function(x) {
    x <- as.character(x)
    ifelse(is.na(x), "\001", x)
  }), sep = "\037"))
  eligible <- which(answered >= 3 & !is.na(st))
  rows <- integer(0); of <- integer(0); mins <- numeric(0)
  for (g in split(eligible, key[eligible])) {
    if (length(g) < 2) next
    g <- g[order(st[g], g)]
    for (k in 2:length(g)) {
      gap <- (st[g[k]] - st[g[seq_len(k - 1)]]) / 60
      hit <- which(gap <= window)
      if (length(hit)) {
        rows <- c(rows, g[k])
        of <- c(of, g[hit[1]])
        mins <- c(mins, gap[hit[1]])
      }
    }
  }
  o <- order(rows)
  list(rows = rows[o], of = of[o], minutes = mins[o], checked = TRUE)
}

# Answers to numeric and slider questions outside the range the question
# declares with slider_min and slider_max. checked is FALSE when no question
# in the data declares a limit. values has 1 row per answer outside, with the
# row, the item, its wording, the value and the range as words.
sframe_range_check <- function(data, instrument) {
  values <- data.frame(row = integer(0), item = character(0),
                       label = character(0), value = numeric(0),
                       range = character(0), stringsAsFactors = FALSE)
  out <- list(checked = FALSE, items = character(0), values = values,
              flagged_rows = integer(0))
  limited <- Filter(function(it) {
    as.character(it$type %||% "")[1] %in% c("numeric", "slider") &&
      !is.null(it$id) && it$id %in% names(data) &&
      (!is.null(sframe_limit_value(it$slider_min)) ||
         !is.null(sframe_limit_value(it$slider_max)))
  }, instrument$items %||% list())
  if (length(limited) == 0) return(out)
  found <- list()
  for (it in limited) {
    lo <- sframe_limit_value(it$slider_min)
    hi <- sframe_limit_value(it$slider_max)
    v <- suppressWarnings(as.numeric(as.character(data[[it$id]])))
    bad <- which(!is.na(v) & (v < (lo %||% -Inf) | v > (hi %||% Inf)))
    if (length(bad) == 0) next
    words <- sframe_item_range_text(it)
    found[[length(found) + 1L]] <- data.frame(
      row = bad, item = it$id,
      label = as.character(it$label %||% it$id)[1], value = v[bad],
      range = words, stringsAsFactors = FALSE)
  }
  out$checked <- TRUE
  out$items <- vapply(limited, function(it) it$id, character(1))
  if (length(found)) {
    values <- do.call(rbind, found)
    values <- values[order(values$row, match(values$item, out$items)), , drop = FALSE]
    rownames(values) <- NULL
    out$values <- values
    out$flagged_rows <- sort(unique(values$row))
  }
  out
}

# One row per respondent and reason they were flagged, with whether the
# reason excludes them under `exclude` (and the attention checks' own
# fail_action). The respondent is named by id where there is one.
sframe_quality_flag_table <- function(n, ids, attention, timing, straightline,
                                      missing, duplicates, scale_labels,
                                      exclude, range = NULL) {
  who <- if (!is.null(ids)) as.character(ids) else paste0("Row ", seq_len(n))
  out <- list()
  add <- function(rows, check, reason, excluded) {
    if (length(rows) == 0) return(invisible())
    out[[length(out) + 1L]] <<- data.frame(
      row = as.integer(rows), respondent = who[rows], check = check,
      reason = reason, excluded = rep(excluded, length.out = length(rows)),
      stringsAsFactors = FALSE)
  }
  for (a in attention) {
    # "Failed the attention check (instructed answer: Agree)", or "Failed the
    # instructional attention check" where the label already names one.
    lab <- sub("^([A-Z])([a-z])", "\\L\\1\\E\\2", a$label, perl = TRUE)
    add(a$failed_rows, "Attention check",
        if (grepl("attention check$", lab, ignore.case = TRUE)) paste("Failed the", lab)
        else paste0("Failed the attention check (", lab, ")"),
        identical(a$fail_action, "exclude"))
  }
  if (length(timing$flagged_rows)) {
    add(timing$flagged_rows, "Too fast",
        sprintf("Took %s seconds, under the cut-off of %s seconds",
                format(round(timing$durations_sec[timing$flagged_rows]), trim = TRUE),
                format(round(timing$threshold_seconds), trim = TRUE)),
        "speed" %in% exclude)
  }
  for (sl in straightline) {
    if (!length(sl$flagged_rows)) next
    lab <- unname(scale_labels[sl$scale_id])
    if (length(lab) != 1 || is.na(lab)) lab <- sl$scale_id
    add(sl$flagged_rows, "Straight-lining",
        paste0("Gave the same answer to every item of ", lab),
        "straightline" %in% exclude)
  }
  if (length(missing$flagged_rows)) {
    add(missing$flagged_rows, "Missing answers",
        sprintf("Left %.0f%% of the questions shown unanswered, above the %.0f%% threshold",
                missing$respondent_miss[missing$flagged_rows] * 100,
                missing$flagged_threshold * 100),
        "missing" %in% exclude)
  }
  if (isTRUE(duplicates$checked) && !is.null(ids)) {
    rep_rows <- which(duplicated(ids) | duplicated(ids, fromLast = TRUE))
    later <- duplicated(ids)
    add(rep_rows, "Duplicate",
        sprintf("Respondent ID %s appears more than once", who[rep_rows]),
        ("duplicate" %in% exclude) & later[rep_rows])
  }
  if (length(duplicates$answer_rows)) {
    add(duplicates$answer_rows, "Duplicate",
        sprintf("Same answers as %s, started %s minutes later",
                who[duplicates$answer_of],
                format(round(duplicates$answer_minutes, 1))),
        "duplicate" %in% exclude)
  }
  rv <- range$values
  if (!is.null(rv) && nrow(rv) > 0) {
    add(rv$row, "Outside the accepted range",
        sprintf("Answered %s to \u201c%s\u201d, outside the accepted range %s",
                format(rv$value, trim = TRUE), rv$label, rv$range),
        "range" %in% exclude)
  }
  if (length(out) == 0) {
    return(data.frame(row = integer(0), respondent = character(0),
                      check = character(0), reason = character(0),
                      excluded = logical(0), stringsAsFactors = FALSE))
  }
  flags <- do.call(rbind, out)
  flags <- flags[order(flags$row), , drop = FALSE]
  rownames(flags) <- NULL
  flags
}

# Which cells hold no answer because skip logic never showed the question.
# A respondent the branching did not ask leaves an empty cell that is not a
# missing answer, so the missingness figures leave it out of both the count
# and the base. Returns a logical matrix, 1 row per respondent and 1 column
# per name in `cols`, TRUE where that column's item was hidden for that
# respondent. Without branching rules, or without an instrument, every cell
# is FALSE. Visibility is worked out from the respondent's own answers, as
# the survey page does: a hidden controlling question counts as unanswered,
# and a multi-select controls through the options its columns mark as chosen.
sframe_hidden_cells <- function(data, instrument, cols) {
  hidden <- matrix(FALSE, nrow(data), length(cols), dimnames = list(NULL, cols))
  if (is.null(instrument) || !inherits(instrument, "sframe") ||
      nrow(data) == 0 || length(cols) == 0) return(hidden)
  lookup <- sframe_branch_lookup(instrument)
  if (length(lookup) == 0) return(hidden)
  items <- instrument$items %||% list()
  item_ids <- vapply(items, function(it) as.character(it$id %||% "")[1], character(1))
  # The columns each branched item posts, among those asked about.
  owned <- list()
  for (k in seq_along(items)) {
    id <- item_ids[[k]]
    if (!nzchar(id) || is.null(lookup[[id]])) next
    mine <- intersect(sframe_item_response_columns(instrument, items[[k]]), cols)
    if (length(mine)) owned[[id]] <- mine
  }
  if (length(owned) == 0) return(hidden)
  deps <- unique(unlist(lapply(lookup, function(rules) vapply(rules, function(r)
    as.character(r$depends_on %||% "")[1], character(1)))))
  deps <- deps[nzchar(deps)]
  # How each controlling answer is read from the data.
  readers <- lapply(stats::setNames(deps, deps), function(id) {
    if (id %in% names(data)) {
      v <- data[[id]]
      return(function(r) { x <- v[r]; if (is.factor(x)) as.character(x) else x })
    }
    k <- match(id, item_ids)
    if (!is.na(k) && identical(items[[k]]$type, "multiple_choice")) {
      opt_cols <- setdiff(intersect(sframe_item_expansion_columns(instrument, items[k]), names(data)),
                          paste0(id, "__other_text"))
      opts <- sub(paste0("^", id, "__"), "", opt_cols)
      marks <- lapply(opt_cols, function(cc) suppressWarnings(as.numeric(as.character(data[[cc]]))))
      return(function(r) opts[vapply(marks, function(m) isTRUE(m[r] == 1), logical(1))])
    }
    function(r) NULL
  })
  for (r in seq_len(nrow(data))) {
    input <- lapply(readers, function(f) f(r))
    for (id in names(owned)) {
      if (!sframe_item_visible(list(id = id), input, lookup)) hidden[r, owned[[id]]] <- TRUE
    }
  }
  hidden
}

# The quality summary both report engines print, with the number excluded
# under the plan when the plan excludes anyone.
sframe_quality_summary_table <- function(qr, on = sframe_exclusions_on()) {
  metric <- c("Respondents", "Items", "Flagged", "Flag rate")
  value <- c(qr$summary$n_respondents, qr$summary$n_items, qr$summary$n_flagged,
             sprintf("%.1f%%", qr$summary$flag_rate * 100))
  n_ex <- qr$summary$n_excluded %||% 0L
  if (n_ex > 0 && isTRUE(on)) {
    metric <- c(metric, "Excluded under the plan", "Analysed")
    value <- c(value, n_ex, qr$summary$n_respondents - n_ex)
  }
  data.frame(Metric = metric, Value = as.character(value), stringsAsFactors = FALSE)
}

# The respondents the plan excludes, with the reasons, and a sentence that
# says the analyses leave them out. NULL when no one is excluded.
sframe_quality_exclusion_table <- function(qr, on = sframe_exclusions_on()) {
  ex <- qr$exclusions
  if (is.null(ex) || nrow(ex) == 0 || !isTRUE(on)) return(NULL)
  n_used <- qr$summary$n_respondents - nrow(ex)
  list(
    table = data.frame(Respondent = ex$respondent, Reasons = ex$reasons,
                       stringsAsFactors = FALSE),
    sentence = sprintf(paste0("The plan excludes %s for the reasons shown, so every ",
                              "analysis and table after this section uses the ",
                              "remaining %s."),
                       sframe_count_noun(nrow(ex), "respondent"),
                       sframe_count_noun(n_used, "respondent")))
}
