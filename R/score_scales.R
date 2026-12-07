# score_scales.R

# Column names response data already carries, which an item or scale id must
# never take, since score_scales() writes each score under its scale's id.
# data_status marks surveyframe's demonstration data, so
# read_responses() keeps it without being told, and the stamp it causes
# survives every read of a demo file.
sframe_reserved_response_columns <- c("respondent_id", "response_id",
                                      "started_at", "submitted_at", "data_status")

# The ids of items reversed within `scale`. Reversal belongs to the scale that
# declares it: the scale's own reverse_items, and items whose scale_id names
# this scale with reverse = TRUE. One instrument-wide map let a scale reverse
# an item that another scale owned and never asked to reverse, which moved
# that scale's scores and its alpha.
sframe_scale_reverse_ids <- function(instrument, scale) {
  members <- as.character(scale$items)
  declared <- intersect(as.character(scale$reverse_items %||% character(0)),
                        members)
  item_level <- vapply(instrument$items, function(i) {
    isTRUE(i$reverse) && identical(i$scale_id, scale$id) && i$id %in% members
  }, logical(1))
  item_ids <- vapply(instrument$items, function(i) i$id, character(1))
  unique(c(declared, item_ids[item_level]))
}

# The codes of a choice set that are scores: the longest run of its numeric
# codes at 1 even step (the smallest gap between them), the first where 2 are
# as long. 1 to 5 with 99 for "do not know" scores 1 to 5, 0 to 100 in steps
# of 25 scores all 5. A code outside the run is not a score: score_scales()
# reads it as missing and reversal ignores it. Reading every numeric code as a
# score made the bounds 1 to 99, so a reversed 1 became 99. NULL when
# the set has no numeric code. When 2 runs are longest (1, 2, 4, 5), which
# codes are scores is unclear: the result is empty, with the attribute "tie"
# holding the runs, and scoring refuses the scale.
sframe_score_codes <- function(values) {
  v <- suppressWarnings(as.numeric(as.character(values)))
  v <- sort(unique(v[!is.na(v)]))
  if (length(v) < 3) return(if (length(v)) v else NULL)
  gaps <- diff(v)
  step <- min(gaps)
  breaks <- c(0, which(abs(gaps - step) > 1e-9 * max(1, abs(step))), length(v))
  runs <- lapply(seq_len(length(breaks) - 1),
                 function(k) v[(breaks[k] + 1):breaks[k + 1]])
  longest <- which(lengths(runs) == max(lengths(runs)))
  if (length(longest) > 1) return(structure(numeric(0), tie = runs[longest]))
  runs[[longest]]
}

# "1 to 2 and 4 to 5" for the tied runs of sframe_score_codes().
sframe_runs_text <- function(runs) {
  paste(vapply(runs, function(r) paste(format(min(r)), "to", format(max(r))),
               character(1)), collapse = " and ")
}

# The choice set an item names, or NULL.
sframe_item_choice_set <- function(instrument, item) {
  if (is.null(item$choice_set)) return(NULL)
  for (cs in instrument$choices) if (identical(cs$id, item$choice_set)) return(cs)
  NULL
}

# The declared response bounds for an item, or NULL when it declares none:
# the range of its choice set's scoring codes (sframe_score_codes()), its
# slider limits, or 1 to rating_max.
sframe_item_bounds <- function(instrument, item_id) {
  item <- NULL
  for (i in instrument$items) if (identical(i$id, item_id)) item <- i
  if (is.null(item)) return(NULL)
  cs <- sframe_item_choice_set(instrument, item)
  if (!is.null(cs)) {
    vals <- sframe_score_codes(cs$values)
    if (length(vals) > 0) return(c(min(vals), max(vals)))
  }
  if (identical(item$type, "slider") && !is.null(item$slider_min) &&
      !is.null(item$slider_max)) {
    return(c(as.numeric(item$slider_min), as.numeric(item$slider_max)))
  }
  if (identical(item$type, "rating")) {
    return(c(1, as.numeric(item$rating_max %||% 5)))
  }
  NULL
}

# A response column as numbers. A factor is read through its labels: as.numeric()
# on a factor returns level positions, so a factor holding 10 and 20 scored as
# 1 and 2. A factor whose labels are not numbers is refused, since its levels
# have no measurement meaning. Character values that are not numbers become NA.
sframe_as_measure <- function(x, column) {
  if (is.factor(x)) {
    labels <- as.character(x)
    out <- suppressWarnings(as.numeric(labels))
    bad <- unique(labels[!is.na(labels) & is.na(out)])
    if (length(bad) > 0) {
      rlang::abort(
        c(paste0("Column '", column, "' is a factor with non-numeric levels, ",
                 "so it cannot be scored."),
          i = paste0("Levels that are not numbers: ",
                     paste(utils::head(bad, 5), collapse = ", "), "."),
          i = "Convert the column to its numeric codes before scoring."),
        class = "sframe_error"
      )
    }
    return(out)
  }
  suppressWarnings(as.numeric(x))
}

# The numeric item matrix for one scale, reversed within that scale on declared
# bounds. Reversing on the sample's own minimum and maximum gave the same answer
# a different reversed value as respondents were added, so an item with no
# declared bounds cannot be reversed.
sframe_scale_matrix <- function(data, instrument, scale, cols) {
  out <- as.data.frame(
    lapply(stats::setNames(cols, cols),
           function(col) sframe_as_measure(data[[col]], col)),
    check.names = FALSE
  )
  sframe_note_unreadable(data, out, scale)
  out <- sframe_drop_nonscore_codes(out, instrument, scale)
  for (col in intersect(sframe_scale_reverse_ids(instrument, scale), cols)) {
    rng <- sframe_item_bounds(instrument, col)
    if (is.null(rng)) {
      rlang::abort(
        c(paste0("Item '", col, "' is reverse-coded in scale '", scale$id,
                 "' but declares no response bounds."),
          i = paste0("Reversal needs the scale's fixed endpoints. Give the ",
                     "item a numeric choice set, or slider_min and slider_max.")),
        class = "sframe_error"
      )
    }
    out[[col]] <- (rng[1] + rng[2]) - out[[col]]
  }
  out
}

# A declared code outside its choice set's scoring run (sframe_score_codes()),
# such as 99 for "do not know", is missing in a scale's items, with 1 message
# per scale naming the codes and how many answers held them.
sframe_drop_nonscore_codes <- function(out, instrument, scale) {
  dropped <- character(0)
  n <- 0L
  undeclared <- numeric(0)
  n_undeclared <- 0L
  for (col in names(out)) {
    item <- NULL
    for (i in instrument$items) if (identical(i$id, col)) item <- i
    cs <- sframe_item_choice_set(instrument, item)
    if (is.null(cs)) next
    declared <- suppressWarnings(as.numeric(as.character(cs$values)))
    declared <- declared[!is.na(declared)]
    keep <- sframe_score_codes(cs$values)
    # A value the set does not declare, such as 7 on a 1 to 5 item, is
    # missing, with a message. It was scored as 7, and a reversed 0 became 6.
    # The rule is the one every analysis uses (sframe_clean_column()).
    if (length(declared)) {
      before <- out[[col]]
      cleaned <- sframe_clean_column(before, col, instrument)
      stray <- !is.na(before) & is.na(cleaned)
      if (any(stray)) {
        undeclared <- union(undeclared, before[stray])
        n_undeclared <- n_undeclared + sum(stray)
        out[[col]][stray] <- NA_real_
      }
    }
    tie <- attr(keep, "tie")
    if (!is.null(tie)) {
      rlang::abort(
        c(paste0("Scale '", scale$id, "' cannot be scored: choice set '", cs$id,
                 "' has 2 or more equally long runs of codes (",
                 sframe_runs_text(tie), "), so which codes are scores is unclear."),
          i = "Give the set 1 run of scoring codes, such as 1 to 5, and any other code outside it."),
        class = "sframe_error")
    }
    other <- setdiff(declared, keep)
    if (!length(other)) next
    hit <- !is.na(out[[col]]) & out[[col]] %in% other
    if (any(hit)) {
      dropped <- union(dropped, format(sort(unique(out[[col]][hit]))))
      n <- n + sum(hit)
      out[[col]][hit] <- NA_real_
    }
  }
  if (n_undeclared > 0) {
    message(sprintf(
      "Scale '%s': %s of %s, which no item's choice set declares, %s read as missing.",
      scale$id, sframe_count_noun(n_undeclared, "answer"), paste(format(sort(undeclared)), collapse = ", "),
      if (n_undeclared == 1) "is" else "are"))
  }
  if (n > 0) {
    message(sprintf(
      "Scale '%s': %s is not scored. %s of %s, outside the run of scoring codes, %s read as missing.",
      scale$id, paste(dropped, collapse = ", "),
      sframe_count_noun(n, "answer"), paste(dropped, collapse = ", "),
      if (n == 1) "is" else "are"))
  }
  out
}

# An answer that does not read as a number, such as "4,5", is missing in a
# scale, with a message naming up to 3 of them. It became NA without a word
# and counted as unanswered toward min_valid.
sframe_note_unreadable <- function(data, out, scale) {
  bad <- character(0)
  for (col in names(out)) {
    raw <- data[[col]]
    if (is.numeric(raw) || is.logical(raw)) next
    raw <- as.character(raw)
    hit <- !is.na(raw) & nzchar(trimws(raw)) & is.na(out[[col]])
    bad <- c(bad, raw[hit])
  }
  if (length(bad) > 0) {
    shown <- unique(bad)
    message(sprintf(
      "Scale '%s': %s that %s not read as a number (%s) %s read as missing.",
      scale$id, sframe_count_noun(length(bad), "answer"),
      if (length(bad) == 1) "does" else "do",
      paste0("\"", utils::head(shown, 3), "\"", collapse = ", "),
      if (length(bad) == 1) "is" else "are"))
  }
  invisible(NULL)
}

# Refuses scoring when a scale id names data score_scales() would overwrite: an
# item, an expansion column, or response metadata. validate_sframe() reports the
# same collision, and this guards instruments that were never validated.
#
# `data` matters as much as the declaration. The declared ids alone missed a
# collision with a column the responses actually carry and the instrument never
# mentions, so a scale called "site" replaced a collected "site" column with
# its own scores and the metadata was gone.
#
# The rule is explicit: a scale's score column has to be a new column. Scoring
# an already-scored frame is done by dropping those columns first, which says
# what is being replaced instead of replacing it silently.
sframe_check_score_columns <- function(instrument, data = NULL) {
  scale_ids <- vapply(instrument$scales, function(s) s$id, character(1))
  item_ids <- vapply(instrument$items, function(i) i$id, character(1))
  taken <- c(item_ids, sframe_item_expansion_columns(instrument),
             sframe_reserved_response_columns)
  clash <- intersect(scale_ids, taken)
  if (length(clash) > 0) {
    rlang::abort(
      c(paste0("Scale ID ", paste0("'", clash, "'", collapse = ", "),
               " matches an item, response or metadata column."),
        i = paste0("score_scales() stores each score in a column named by ",
                   "its scale ID, so scoring would overwrite that data. ",
                   "Rename the scale.")),
      class = c("sframe_validation_error", "sframe_error")
    )
  }
  if (!is.null(data)) {
    in_data <- intersect(scale_ids, colnames(data))
    if (length(in_data) > 0) {
      rlang::abort(
        c(paste0("The responses already hold a column named ",
                 paste0("'", in_data, "'", collapse = ", "),
                 ", which is also a scale ID."),
          i = paste0("score_scales() stores each score in a column named by ",
                     "its scale ID, so scoring would replace that data. ",
                     "Rename the scale, or drop the column first where it ",
                     "holds scores from an earlier run.")),
        class = c("sframe_validation_error", "sframe_error")
      )
    }
  }
  invisible(TRUE)
}

sframe_scale_weights <- function(scale, scale_item_ids) {
  if (is.null(scale$weights)) {
    return(rep(1, length(scale_item_ids)))
  }

  scale$weights[match(scale_item_ids, scale$items)]
}

sframe_composite_score <- function(scale_num, scale, scale_item_ids) {
  weights <- sframe_scale_weights(scale, scale_item_ids)
  # Every declared item's weight, for prorating a sum over the full scale,
  # absent columns included.
  all_weights <- if (is.null(scale$weights)) rep(1, length(scale$items)) else scale$weights

  if (!is.null(scale$weights) && any(is.na(weights))) {
    sframe_warn_scoring(
      paste0("Scale '", scale$id, "' has weights that must align with its items."),
      scale_id = scale$id
    )
    weights[is.na(weights)] <- 1
  }

  weighted_values <- sweep(scale_num, 2, weights, `*`)
  denom <- rowSums(sweep(!is.na(scale_num), 2, weights, `*`), na.rm = TRUE)
  scores <- rowSums(weighted_values, na.rm = TRUE) / denom
  scores[denom == 0] <- NA_real_
  if (scale$method == "sum") {
    # A prorated sum: the (weighted) mean of the answered items times the
    # (weighted) number of items, so an unanswered item is not a 0. 5 and 5
    # on 2 of 4 items scored 10, the middle of 4 to 20, where the mean method
    # gave the top. A respondent who answered every item gets the
    # plain sum, as before.
    scores <- scores * sum(all_weights, na.rm = TRUE)
  }
  scores
}

#' Score defined scales from survey responses
#'
#' Applies scale scoring rules from the instrument to response data. Handles
#' reverse coding, optional weighted composite score computation, and minimum
#' valid item thresholds. Returns a data frame with one scored column per
#' scale.
#'
#' @param data A `tibble` or `data.frame` of responses.
#' @param instrument An `sframe` object.
#' @param keep_items Logical. Whether to retain individual item columns in the
#'   output. Defaults to `TRUE`.
#' @param keep_meta Logical. Whether to retain non-item columns (metadata) in
#'   the output. Defaults to `TRUE`.
#'
#' @return A `data.frame` with scored scale columns appended. Scale columns are
#'   named using the scale `id`.
#' @section Sum scores with unanswered items:
#' With `method = "sum"` and a `min_valid` below the number of items, a
#' respondent who answered at least `min_valid` items gets a prorated sum:
#' the mean of the answered items times the number of items (with weights,
#' the weighted mean times the sum of the weights). 5 and 5 on 2 of 4 items
#' on a 1 to 5 scale scores 20. Before 0.4.3 an unanswered item counted as 0,
#' so the same respondent scored 10.
#' @section Codes that are not scores:
#' An item's scores are the longest run of its choice set's numeric codes at
#' 1 even step: 1 to 5, or 0 to 100 in steps of 25. A code outside that run,
#' such as 99 for "do not know" after 1 to 5, is read as missing, with a
#' message naming it and how many answers held it, and a reversed item is
#' reversed on the run's ends (1 + 5 - x). A set with 2 equally long runs,
#' such as 1, 2, 4, 5, has no clear run, and its scale is refused with an
#' error. [validate_sframe()] notes such a choice set. Before 0.4.3 every numeric code was a score, so the reversal
#' point moved to 1 + 99 and a 99 entered the mean.
#'
#' A code declared in a scale's choices is scored as a value. Leave
#' non-substantive answers out of the scale's choices, or treat them as
#' missing before scoring. [sframe_quality_results()] and the Check screen
#' name each scale whose choices carry one, by its label, compared without
#' regard to case: "Don't know", "Do not know", "Prefer not to say",
#' "Prefer not to answer", "Rather not say", "Not applicable", "N/A",
#' "Refused", "No opinion", "Can't say" and "Cannot say".
#' @export
#' @seealso [sframe_scale()], [sframe_reliability_results()]
#'
#' @examples
#' cs <- sframe_choice_set("ag5", 1:5,
#'                         c("Strongly disagree", "Disagree", "Neutral",
#'                           "Agree", "Strongly agree"))
#' i1 <- sframe_item("sat_1", "Item 1", type = "likert",
#'                   choice_set = "ag5", scale_id = "sat")
#' i2 <- sframe_item("sat_2", "Item 2", type = "likert",
#'                   choice_set = "ag5", scale_id = "sat")
#' i3 <- sframe_item("sat_3", "Item 3 (reverse)", type = "likert",
#'                   choice_set = "ag5", scale_id = "sat", reverse = TRUE)
#' scale <- sframe_scale("sat", "Satisfaction",
#'                       items = c("sat_1", "sat_2", "sat_3"), min_valid = 2L)
#' instr <- sframe_instrument("Demo", components = list(cs, i1, i2, i3, scale))
#'
#' responses <- data.frame(
#'   sat_1 = c(4, 5, 3),
#'   sat_2 = c(4, 4, 3),
#'   sat_3 = c(2, 1, 3),
#'   stringsAsFactors = FALSE
#' )
#'
#' scored <- score_scales(responses, instr)
#' scored$sat
#' @family Analyse functions
score_scales <- function(data, instrument, keep_items = TRUE, keep_meta = TRUE) {
  sframe_check_instrument(instrument)
  stopifnot(is.data.frame(data))

  item_ids <- vapply(instrument$items, function(i) i$id, character(1))
  sframe_check_score_columns(instrument, data)

  scored <- data

  for (scale in instrument$scales) {
    scale_item_ids <- intersect(scale$items, colnames(data))
    if (length(scale_item_ids) == 0) {
      sframe_warn_scoring(
        paste0("Scale '", scale$id, "' has no matching columns in data."),
        scale_id = scale$id
      )
      next
    }
    absent <- setdiff(scale$items, colnames(data))
    if (length(absent) > 0) {
      sframe_warn_scoring(
        paste0("Scale '", scale$id, "' has no column for ", sframe_plural(length(absent), "item"), " ",
               paste0("'", absent, "'", collapse = ", "),
               ". They count as unanswered toward min_valid."),
        scale_id = scale$id
      )
    }

    scale_num <- sframe_scale_matrix(data, instrument, scale, scale_item_ids)

    # Minimum valid items. The default is every declared item, whether or not
    # its column is present: counting only the columns present let a 3-item
    # scale with an absent column be scored on 2 items.
    valid_counts <- rowSums(!is.na(scale_num))
    min_valid    <- scale$min_valid %||% length(scale$items)

    composite <- sframe_composite_score(scale_num, scale, scale_item_ids)
    composite[valid_counts < min_valid] <- NA

    scored[[scale$id]] <- composite
  }

  # Optionally drop items and metadata
  all_meta  <- setdiff(colnames(data), item_ids)
  keep_cols <- character(0)
  if (keep_meta)  keep_cols <- c(keep_cols, all_meta)
  if (keep_items) keep_cols <- c(keep_cols, intersect(item_ids, colnames(scored)))
  scale_cols <- vapply(instrument$scales, function(s) s$id, character(1))
  keep_cols  <- c(keep_cols, intersect(scale_cols, colnames(scored)))

  sframe_as_data_frame(scored[, unique(keep_cols), drop = FALSE])
}

# Labels of non-substantive answers, compared after lower-casing, turning a
# curly apostrophe straight and dropping full stops. Documented in
# sframe_scale() and score_scales().
.sframe_nonsubstantive_labels <- c(
  "don't know", "do not know", "dont know", "prefer not to say",
  "prefer not to answer", "rather not say", "not applicable", "n/a",
  "refused", "no opinion", "can't say", "cannot say")

# The choices of each scale's items whose label is a non-substantive answer,
# with whether score_scales() scores the code (it lies in the run of scoring
# codes) or reads it as missing (it lies outside). 1 row per scale and code.
sframe_scale_nonsubstantive_choices <- function(instrument) {
  empty <- data.frame(scale = character(0), choice_set = character(0), code = character(0),
                      label = character(0), scored = logical(0), stringsAsFactors = FALSE)
  if (!inherits(instrument, "sframe")) return(empty)
  norm <- function(x) gsub(".", "", gsub("\u2019", "'", tolower(trimws(x))), fixed = TRUE)
  rows <- list()
  for (scale in instrument$scales %||% list()) {
    seen <- character(0)
    for (item in instrument$items %||% list()) {
      if (!item$id %in% scale$items) next
      cs <- sframe_item_choice_set(instrument, item)
      if (is.null(cs) || cs$id %in% seen) next
      seen <- c(seen, cs$id)
      labs <- as.character(cs$labels); vals <- as.character(cs$values)
      hit <- which(norm(labs) %in% .sframe_nonsubstantive_labels)
      if (!length(hit)) next
      run <- sframe_score_codes(cs$values)
      num <- suppressWarnings(as.numeric(vals[hit]))
      rows[[length(rows) + 1]] <- data.frame(
        scale = scale$id, choice_set = cs$id, code = vals[hit], label = labs[hit],
        scored = !is.na(num) & num %in% run, stringsAsFactors = FALSE)
    }
  }
  if (!length(rows)) return(empty)
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

# One sentence per row of sframe_scale_nonsubstantive_choices().
sframe_nonsubstantive_sentences <- function(ns) {
  if (!is.data.frame(ns) || !nrow(ns)) return(character(0))
  vapply(seq_len(nrow(ns)), function(k) {
    if (isTRUE(ns$scored[k])) {
      sprintf(paste(
        "Scale '%s' scores code %s, \"%s\", as a value. A code declared in a scale's",
        "choices is scored as a value. Leave non-substantive answers out of the scale's",
        "choices, or treat them as missing before scoring."), ns$scale[k], ns$code[k], ns$label[k])
    } else {
      sprintf(paste(
        "Scale '%s' reads code %s, \"%s\", as missing, since it lies outside the",
        "choice set's run of scores."), ns$scale[k], ns$code[k], ns$label[k])
    }
  }, character(1))
}
