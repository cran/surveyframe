# R/decision_data.R
# The data layer between collected responses and the MCDM computation layer.
# Getting judgement data from a phone screen into a square reciprocal matrix
# is where MCDM implementations fail, so assembly, aggregation and weight
# derivation live here, are unit tested on their own, and are the single
# source every decision runner resolves its inputs through.

# Item types whose responses arrive as one column per pair or per criterion.
sframe_expanded_comparison_types <- c("pairwise_comparison", "criteria_weight")

# ---------------------------------------------------------------------------
# Column encoding (the export contract)
# ---------------------------------------------------------------------------

# The unordered (saaty) or ordered (influence) pairs an item renders, in the
# declaration order of comparison_items. Returns a data frame of a/b columns
# so callers never have to re-derive the ordering.
sframe_comparison_pairs <- function(items, scale = "saaty") {
  items <- as.character(items)
  n <- length(items)
  if (n < 2) {
    return(data.frame(a = character(0), b = character(0),
                      stringsAsFactors = FALSE))
  }
  a <- character(0)
  b <- character(0)
  for (i in seq_len(n)) {
    for (j in seq_len(n)) {
      if (i == j) next
      if (identical(scale, "influence") || i < j) {
        a <- c(a, items[i])
        b <- c(b, items[j])
      }
    }
  }
  data.frame(a = a, b = b, stringsAsFactors = FALSE)
}

# The expansion column names for a decision item, following the item__sub
# convention already accepted by read_responses().
sframe_comparison_columns <- function(item) {
  items <- as.character(item$comparison_items %||% character(0))
  if (length(items) == 0) return(character(0))
  if (identical(item$type, "criteria_weight")) {
    return(paste0(item$id, "__", items))
  }
  if (!identical(item$type, "pairwise_comparison")) return(character(0))
  scale <- item$comparison_scale %||% "saaty"
  pairs <- sframe_comparison_pairs(items, scale)
  sep <- if (identical(scale, "influence")) "__to__" else "__vs__"
  paste0(item$id, "__", pairs$a, sep, pairs$b)
}

# Every expansion column an instrument's items produce in collected data,
# following the item__sub convention: matrix sub-items, ranking and
# multiple-choice options, decision pairs and criteria, and the "Other, please
# specify" columns of a choice set with allow_other.
#
# read_responses() and validate_sframe() both need this. They used to derive
# it separately, and validate_sframe()'s copy was never extended past the base
# item ids, so a real builder export failed design-time validation with
# "references unknown variable(s)" for columns the reader accepted happily.
# One definition, used by both, so they cannot drift apart again.
sframe_item_expansion_columns <- function(instrument, items = NULL) {
  items <- items %||% (instrument$items %||% list())
  choice_values_for <- function(id) {
    cs <- sframe_choice_set_by_id(instrument, id)
    if (is.null(cs)) character(0) else as.character(cs$values)
  }
  out <- lapply(items, function(i) {
    if (identical(i$type, "matrix") && length(i$matrix_items) > 0L) {
      paste0(i$id, "__", i$matrix_items)
    } else if (identical(i$type, "ranking") && !is.null(i$choice_set)) {
      vals <- choice_values_for(i$choice_set)
      if (length(vals) > 0L) paste0(i$id, "__", vals) else character(0)
    } else if (identical(i$type, "multiple_choice") && !is.null(i$choice_set)) {
      vals <- choice_values_for(i$choice_set)
      if (length(vals) == 0L) return(character(0))
      # "Other, please specify": an indicator beside the option columns, and
      # the typed text, as the static survey submits them.
      c(paste0(i$id, "__", vals),
        if (sframe_item_allows_other(instrument, i)) paste0(i$id, c("__other", "__other_text")))
    } else if (identical(i$type, "single_choice")) {
      # The code "other" arrives in the item's own column, and the typed text
      # in this one. The base column is not an expansion, so it is not listed.
      if (sframe_item_allows_other(instrument, i)) paste0(i$id, "__other_text") else character(0)
    } else if (i$type %in% sframe_expanded_comparison_types) {
      sframe_comparison_columns(i)
    } else {
      character(0)
    }
  })
  as.character(unlist(out, use.names = FALSE))
}

# Every column an item posts: its expansion columns for an item that expands
# (matrix, ranking, multiple choice, decision items), and otherwise its own
# id followed by any expansion, which for a single choice that allows Other
# is <id>__other_text. An expandable item with nothing to expand keeps its id.
sframe_item_response_columns <- function(instrument, item) {
  cols <- sframe_item_expansion_columns(instrument, list(item))
  if (length(cols) > 0L && !identical(item$type, "single_choice")) cols else c(item$id, cols)
}

# The columns a response file for `instrument` carries, in order: the
# collector's respondent_id, started_at and submitted_at, then every column
# each answerable item posts. Display-only items (section breaks and text
# blocks) collect no data and get no column. The Google Sheets collector,
# SurveyStudio's blank response template and run_survey() all read it here.
sframe_response_template_columns <- function(instrument) {
  response_items <- Filter(
    function(i) !identical(i$type %in% c("section_break", "text_block"), TRUE),
    instrument$items %||% list()
  )
  item_headers <- unlist(lapply(response_items, function(i) {
    sframe_item_response_columns(instrument, i)
  }), use.names = FALSE)
  unique(c("respondent_id", "started_at", "submitted_at", item_headers))
}

# Writes a header-only CSV with the columns of
# sframe_response_template_columns(), the blank file a researcher fills or
# matches when data was collected elsewhere.
sframe_write_response_template <- function(instrument, path) {
  cols <- sframe_response_template_columns(instrument)
  blank <- as.data.frame(stats::setNames(
    replicate(length(cols), character(0), simplify = FALSE), cols),
    check.names = FALSE, stringsAsFactors = FALSE)
  utils::write.csv(blank, path, row.names = FALSE, na = "")
  invisible(path)
}

# The choice set with id `id`, or NULL.
sframe_choice_set_by_id <- function(instrument, id) {
  if (is.null(id)) return(NULL)
  for (cs in instrument$choices %||% list()) {
    if (identical(as.character(cs$id)[1], as.character(id)[1])) return(cs)
  }
  NULL
}

# Whether a single or multiple choice item offers "Other, please specify",
# which is set on its choice set (allow_other).
sframe_item_allows_other <- function(instrument, item) {
  isTRUE(item$type %in% c("single_choice", "multiple_choice")) &&
    isTRUE(sframe_choice_set_by_id(instrument, item$choice_set)$allow_other)
}

# The <id>__other_text columns of the items given, which hold free text.
sframe_other_text_columns <- function(instrument, items = NULL) {
  items <- items %||% (instrument$items %||% list())
  ids <- unlist(lapply(items, function(i) {
    if (sframe_item_allows_other(instrument, i)) i$id
  }), use.names = FALSE)
  if (length(ids) == 0L) character(0) else paste0(ids, "__other_text")
}


sframe_decision_item <- function(instrument, item_id, types) {
  items <- instrument$items %||% list()
  for (item in items) {
    if (identical(item$id, item_id)) {
      if (!item$type %in% types) {
        sframe_abort_validation(sprintf(
          "Item '%s' is of type '%s'. This step needs an item of type %s.",
          item_id, item$type,
          paste0("'", types, "'", collapse = " or ")
        ))
      }
      return(item)
    }
  }
  sframe_abort_validation(sprintf(
    "Item '%s' is not declared in the instrument.", item_id
  ))
}

# ---------------------------------------------------------------------------
# Assembly: response columns to one square matrix per respondent
# ---------------------------------------------------------------------------

#' Assemble per-respondent comparison matrices
#'
#' Builds one square judgement matrix per respondent from the pair columns of
#' a `"pairwise_comparison"` item. A `"saaty"` item stores one signed integer
#' per unordered pair, so the reciprocal half of each matrix is rebuilt
#' from it here (a collected value of +5 becomes `m[a, b] = 5` and
#' `m[b, a] = 1/5`, and the diagonal is 1). An `"influence"` item stores one
#' unsigned integer per ordered pair, fills the directed cell only and has a
#' zero diagonal, because the influence of a on b says nothing about the
#' influence of b on a.
#'
#' Respondents who left any pair blank, or whose answer falls outside the
#' declared scale, are dropped whole and counted. Completing partial matrices
#' (the Harker approach) is deliberately out of scope.
#'
#' @param data A data frame of responses, as produced by [read_responses()].
#' @param instrument An `sframe` instrument declaring `item_id`.
#' @param item_id Character. The id of a `"pairwise_comparison"` item.
#' @return A list with `matrices` (a list of square numeric matrices with
#'   dimnames), `n_respondents`, `n_dropped`, `dropped` (a data frame of row
#'   number and reason), `items` and `scale`.
#' @export
#' @seealso [sframe_aggregate_judgements()], [sframe_collected_weights()]
#' @examples
#' crits <- c("price", "speed")
#' study <- sframe_instrument(
#'   title = "Demo", components = list(
#'     sframe_item("pairs", "Compare the criteria", type = "pairwise_comparison",
#'             comparison_items = crits)
#'   )
#' )
#' responses <- data.frame(pairs__price__vs__speed = c(3, -5))
#' sframe_assemble_pairwise(responses, study, "pairs")$matrices[[1]]
#' @family Decision analysis functions
sframe_assemble_pairwise <- function(data, instrument, item_id) {
  item <- sframe_decision_item(instrument, item_id, "pairwise_comparison")
  items <- as.character(item$comparison_items %||% character(0))
  scale <- item$comparison_scale %||% "saaty"
  cols <- sframe_comparison_columns(item)
  pairs <- sframe_comparison_pairs(items, scale)

  missing_cols <- setdiff(cols, colnames(data))
  if (length(missing_cols) > 0) {
    sframe_abort_import(sprintf(
      "Item '%s' is missing %d of its %s: %s.",
      item_id, length(missing_cols), sframe_count_noun(length(cols), "comparison column"),
      paste(missing_cols, collapse = ", ")
    ))
  }

  n <- length(items)
  # sframe_num() reads a factor through its labels. as.numeric() gave level
  # positions, turning a judgement of -9 into 1.
  values <- lapply(cols, function(cl) sframe_num(data[[cl]]))
  names(values) <- cols

  matrices <- list()
  dropped_rows <- integer(0)
  dropped_reason <- character(0)

  for (r in seq_len(nrow(data))) {
    v <- vapply(values, function(x) x[r], numeric(1), USE.NAMES = FALSE)
    if (anyNA(v)) {
      dropped_rows <- c(dropped_rows, r)
      dropped_reason <- c(dropped_reason, "incomplete")
      next
    }
    if (identical(scale, "influence")) {
      ok <- all(v == round(v)) && all(v >= 0 & v <= 4)
    } else {
      ok <- all(v == round(v)) && all(abs(v) >= 1 & abs(v) <= 9) &&
        !any(v == -1)
    }
    if (!ok) {
      dropped_rows <- c(dropped_rows, r)
      dropped_reason <- c(dropped_reason, "out of range")
      next
    }
    m <- matrix(if (identical(scale, "influence")) 0 else 1,
                nrow = n, ncol = n, dimnames = list(items, items))
    for (k in seq_len(nrow(pairs))) {
      a <- pairs$a[k]
      b <- pairs$b[k]
      if (identical(scale, "influence")) {
        m[a, b] <- v[k]
      } else if (v[k] >= 1) {
        m[a, b] <- v[k]
        m[b, a] <- 1 / v[k]
      } else {
        m[a, b] <- 1 / abs(v[k])
        m[b, a] <- abs(v[k])
      }
    }
    if (identical(scale, "influence")) diag(m) <- 0 else diag(m) <- 1
    matrices[[length(matrices) + 1L]] <- m
  }

  list(
    matrices      = matrices,
    n_respondents = length(matrices),
    n_dropped     = length(dropped_rows),
    dropped       = data.frame(row = dropped_rows, reason = dropped_reason,
                               stringsAsFactors = FALSE),
    items         = items,
    scale         = scale,
    item_id       = item_id
  )
}

# ---------------------------------------------------------------------------
# Consistency (Saaty)
# ---------------------------------------------------------------------------

# The random index for n = 1 to 10, as R. W. Saaty (1987, p. 171) gives it
# from 500 random reciprocal matrices: 0.58, 0.90, 1.12, 1.24, 1.32, 1.41,
# 1.45 and 1.49 for n = 3 to 10. The values match that table exactly.
# ahpsurvey and others use their own simulated values. AHP stays within 10
# criteria (R. W. Saaty, 1987, p. 172: fewer than 10 elements, so that each
# priority stays above about 10 per cent), so past 10 callers get NA rather
# than a clamped stand-in, and the weights are reported without a ratio.
# Extending the table is a 0.4.4 question.
sframe_saaty_ri <- c(0, 0, 0.58, 0.90, 1.12, 1.24, 1.32, 1.41, 1.45, 1.49)

# sframe_ahp_limit_reason() is in R/sf_item.R, beside the item check.
# The number of criteria an AHP plan block compares: its own criteria or
# matrix when it brings one, else its pairwise item's comparison_items.
sframe_ahp_block_criteria <- function(block, instrument) {
  opts <- if (is.list(block$options)) block$options else list()
  if (length(opts$criteria)) return(length(opts$criteria))
  if (!is.null(opts$matrix)) {
    mx <- opts$matrix
    return(if (is.matrix(mx) || is.data.frame(mx)) nrow(mx) else length(mx))
  }
  roles <- if (is.list(block$roles)) block$roles else list()
  ref <- as.character(unlist(roles[["pairwise"]] %||% character(0)))[1]
  if (is.na(ref) || !nzchar(ref)) return(0L)
  for (it in instrument$items %||% list()) {
    if (identical(it$id, ref)) return(length(it$comparison_items %||% character(0)))
  }
  0L
}

sframe_ahp_limit_message <- function(block_id, n) {
  paste0("Analysis plan '", block_id, "' runs AHP on ", n, " criteria. ",
         sframe_ahp_limit_reason(), " The weights will be computed with the ",
         "consistency ratio not available. Compare 10 criteria or fewer, or ",
         "group them into clusters of 10 or fewer.")
}

# The AHP limit warnings for an instrument's plan, one per block past 10.
# Read by validate_sframe(), Studio's Open and Design screens and the plan
# document.
sframe_ahp_limit_notes <- function(instrument) {
  out <- character(0)
  for (block in instrument$analysis_plan %||% list()) {
    method <- as.character(block$method %||% block$test %||% "")[1]
    if (!identical(method, "ahp")) next
    n <- sframe_ahp_block_criteria(block, instrument)
    if (n > length(sframe_saaty_ri)) {
      out <- c(out, sframe_ahp_limit_message(as.character(block$id %||% "")[1], n))
    }
  }
  out
}

sframe_principal_eigen <- function(m) {
  ev <- eigen(m)
  idx <- which.max(Re(ev$values))
  vec <- abs(Re(ev$vectors[, idx]))
  total <- sum(vec)
  weights <- if (total > 0) vec / total else rep(1 / nrow(m), nrow(m))
  names(weights) <- rownames(m)
  list(weights = weights, lambda_max = Re(ev$values[idx]))
}

sframe_consistency_ratio <- function(m) {
  n <- nrow(m)
  if (n > length(sframe_saaty_ri)) return(NA_real_)
  if (n < 3) return(0)
  e <- sframe_principal_eigen(m)
  # lambda max is at least n for a positive reciprocal matrix (Saaty, 1980),
  # equal for a consistent one. eigen() can return it a hair below n, which
  # printed a consistent matrix's ratio as CR = -0.000.
  ci <- max(0, (e$lambda_max - n) / (n - 1))
  ri <- sframe_saaty_ri[n]
  if (ri <= 0) return(0)
  ci / ri
}

# The per-respondent consistency distribution. Always computed for a saaty
# item, whether or not it is used to filter, because reviewers ask for it.
# A consistency ratio is unavailable past 10 criteria, where Saaty's random
# index table ends. Unavailable ratios are counted apart, and the summaries are
# NA when none is known. min() and max() over no known value gave Inf and
# -Inf, and the share above threshold gave NaN.
sframe_consistency_summary <- function(matrices) {
  if (length(matrices) == 0) {
    return(list(cr = numeric(0), min = NA_real_, median = NA_real_,
                max = NA_real_, share_above = NA_real_, n_unavailable = 0L,
                threshold = 0.10))
  }
  cr <- vapply(matrices, sframe_consistency_ratio, numeric(1))
  known <- cr[!is.na(cr)]
  list(
    cr            = cr,
    min           = if (length(known)) min(known) else NA_real_,
    median        = if (length(known)) stats::median(known) else NA_real_,
    max           = if (length(known)) max(known) else NA_real_,
    share_above   = if (length(known)) mean(known >= 0.10) else NA_real_,
    n_unavailable = sum(is.na(cr)),
    threshold     = 0.10
  )
}

# Checks every judgement matrix is square, finite and, when named, names the
# same criteria as the first on both axes, and returns them all in the first
# matrix's order. Stacking by position combined different judgements: the
# same A-over-B judgement from matrices ordered A,B and B,A averaged to
# indifference.
sframe_align_judgement_matrices <- function(matrices) {
  for (m in matrices) {
    if (!is.matrix(m) || !is.numeric(m) || nrow(m) != ncol(m)) {
      sframe_abort_validation("Every comparison matrix must be a square numeric matrix.")
    }
    if (!all(is.finite(m))) {
      sframe_abort_validation("The comparison matrices contain missing or infinite values.")
    }
  }
  named <- vapply(matrices, function(m) {
    !is.null(rownames(m)) && !is.null(colnames(m))
  }, logical(1))
  if (!any(named)) return(matrices)
  if (!all(named)) {
    sframe_abort_validation(paste0(
      "Some comparison matrices name their criteria and some do not, so they ",
      "cannot be matched. Name every matrix, or none."))
  }
  ref <- rownames(matrices[[1]])
  lapply(matrices, function(m) {
    if (!identical(sort(rownames(m)), sort(ref)) ||
        !identical(sort(colnames(m)), sort(ref)) || anyDuplicated(rownames(m))) {
      sframe_abort_validation(sprintf(
        "A comparison matrix names %s where the first names %s.",
        paste(rownames(m), collapse = ", "), paste(ref, collapse = ", ")))
    }
    m[ref, ref, drop = FALSE]
  })
}

# ---------------------------------------------------------------------------
# Aggregation across respondents
# ---------------------------------------------------------------------------

#' Aggregate individual judgement matrices
#'
#' Aggregation of individual judgements (AIJ) across respondents. The
#' element-wise geometric mean is the standard choice for reciprocal AHP
#' matrices, because it is the only mean that preserves reciprocity: the
#' arithmetic mean of `m[a, b]` and the arithmetic mean of `m[b, a]` are not
#' reciprocals of each other. DEMATEL matrices are not reciprocal, so they
#' aggregate arithmetically. Averaging reciprocal matrices arithmetically
#' signals a warning of class `sframe_design_warning` and records it in
#' `note`, because the result is no longer reciprocal and AHP weights refuse
#' it.
#'
#' @param matrices Either a list of square numeric matrices or the object
#'   returned by [sframe_assemble_pairwise()].
#' @param method `"geometric"` (the AHP default) or `"arithmetic"` (DEMATEL).
#' @param cr_filter Logical. When `TRUE`, individual matrices with a
#'   consistency ratio at or above 0.10 are dropped before aggregation.
#'   Applies to reciprocal matrices only. Defaults to `FALSE`.
#' @return A list with `matrix`, `method`, `note` (the reciprocity warning
#'   or `NULL`), `n_respondents`, `n_dropped`, `n_dropped_consistency` and
#'   `consistency` (the per-respondent CR distribution, or `NULL` for a
#'   non-reciprocal set).
#' @export
#' @seealso [sframe_assemble_pairwise()]
#' @examples
#' m1 <- matrix(c(1, 3, 1 / 3, 1), 2, 2)
#' m2 <- matrix(c(1, 5, 1 / 5, 1), 2, 2)
#' sframe_aggregate_judgements(list(m1, m2))$matrix
#' @family Decision analysis functions
sframe_aggregate_judgements <- function(matrices,
                                        method = c("geometric", "arithmetic"),
                                        cr_filter = FALSE) {
  method <- match.arg(method)
  assembly <- NULL
  if (is.list(matrices) && !is.null(matrices$matrices)) {
    assembly <- matrices
    matrices <- matrices$matrices
  }
  if (length(matrices) == 0) {
    sframe_abort_validation(
      "No complete comparison matrices are available to aggregate."
    )
  }
  matrices <- sframe_align_judgement_matrices(matrices)
  reciprocal <- identical(method, "geometric")
  if (reciprocal) {
    for (m in matrices) {
      if (any(m <= 0) || max(abs(m * t(m) - 1)) > 1e-6) {
        sframe_abort_validation(paste0(
          "Geometric aggregation needs positive reciprocal matrices, with ",
          "m[a, b] equal to 1 / m[b, a] and a unit diagonal."))
      }
    }
  }
  consistency <- if (reciprocal) sframe_consistency_summary(matrices) else NULL

  n_dropped_consistency <- 0L
  if (isTRUE(cr_filter) && reciprocal) {
    if (all(is.na(consistency$cr))) {
      sframe_abort_validation(sprintf(
        paste0("Consistency ratios are unavailable for all %d matrices, which ",
               "compare more than 10 criteria, so `cr_filter = TRUE` cannot ",
               "be applied."),
        length(matrices)))
    }
    keep <- !is.na(consistency$cr) & consistency$cr < consistency$threshold
    n_dropped_consistency <- sum(!keep)
    if (!any(keep)) {
      sframe_abort_validation(sprintf(
        paste0("All %d respondent matrices have a consistency ratio at or ",
               "above %.2f, so `cr_filter = TRUE` leaves nothing to ",
               "aggregate."),
        length(matrices), consistency$threshold
      ))
    }
    matrices <- matrices[keep]
  }

  dims <- vapply(matrices, function(m) paste(dim(m), collapse = "x"),
                 character(1))  # checked again after filtering
  if (length(unique(dims)) > 1) {
    sframe_abort_validation(
      "The comparison matrices do not all have the same dimensions."
    )
  }

  stacked <- simplify2array(matrices)
  agg <- if (identical(method, "geometric")) {
    if (any(stacked <= 0)) {
      sframe_abort_validation(
        "Geometric aggregation needs strictly positive judgements."
      )
    }
    exp(apply(log(stacked), c(1, 2), mean))
  } else {
    apply(stacked, c(1, 2), mean)
  }
  dimnames(agg) <- dimnames(matrices[[1]])

  # The arithmetic mean of reciprocal (AHP) matrices is not itself
  # reciprocal: mean(m[a, b]) and mean(m[b, a]) are not each other's
  # inverse. The result is legal for DEMATEL, but an AHP weight step refuses
  # it, so say so where the matrix is made.
  note <- NULL
  if (identical(method, "arithmetic")) {
    inputs_reciprocal <- all(vapply(matrices, function(m) {
      all(m > 0) && max(abs(m * t(m) - 1)) <= 1e-6
    }, logical(1)))
    if (inputs_reciprocal && max(abs(agg * t(agg) - 1)) > 1e-6) {
      note <- paste0(
        "The respondents' matrices are reciprocal, as AHP judgements are, ",
        "but their arithmetic mean is not: m[a, b] is no longer ",
        "1 / m[b, a]. AHP weights need a reciprocal matrix. Use ",
        "method = \"geometric\", the only mean that keeps reciprocity ",
        "(Aczel and Saaty, 1983).")
      sframe_warn_design(note)
    }
  }

  list(
    matrix                = agg,
    method                = method,
    note                  = note,
    n_respondents         = length(matrices),
    n_dropped             = assembly$n_dropped %||% 0L,
    n_dropped_consistency = n_dropped_consistency,
    consistency           = consistency
  )
}

# ---------------------------------------------------------------------------
# Collected weights
# ---------------------------------------------------------------------------

#' Criterion weights collected from respondents
#'
#' Resolves a weight vector from either kind of collected weight item, so that
#' a ranking runner never has to know which one the researcher used. A
#' `"criteria_weight"` item is renormalised to sum 1 per respondent before the
#' arithmetic mean is taken, so a respondent who allocated 90 points in total
#' carries the same influence as one who allocated exactly 100. A
#' `"pairwise_comparison"` item is assembled, aggregated geometrically and
#' reduced to its principal eigenvector.
#'
#' @param data A data frame of responses.
#' @param instrument An `sframe` instrument declaring `item_id`.
#' @param item_id Character. A `"criteria_weight"` or `"pairwise_comparison"`
#'   item id.
#' @param cr_filter Logical. Passed to [sframe_aggregate_judgements()] for a
#'   pairwise item. Ignored otherwise.
#' @return A list with `weights` (a named numeric vector summing to 1),
#'   `criteria`, `source`, `item_id`, `n_respondents`, `n_dropped` and
#'   `consistency` (pairwise items only).
#' @export
#' @seealso [sframe_assemble_pairwise()]
#' @examples
#' study <- sframe_instrument(
#'   title = "Demo", components = list(
#'     sframe_item("pts", "Divide 100 points", type = "criteria_weight",
#'             comparison_items = c("price", "speed"))
#'   )
#' )
#' sframe_collected_weights(
#'   data.frame(pts__price = c(60, 40), pts__speed = c(40, 60)), study, "pts"
#' )$weights
#' @family Decision analysis functions
sframe_collected_weights <- function(data, instrument, item_id,
                                     cr_filter = FALSE) {
  item <- sframe_decision_item(instrument, item_id,
                               sframe_expanded_comparison_types)

  if (identical(item$type, "pairwise_comparison")) {
    if (identical(item$comparison_scale %||% "saaty", "influence")) {
      sframe_abort_validation(sprintf(
        paste0("Item '%s' uses the influence scale, which measures directed ",
               "influence rather than relative importance, so it cannot ",
               "supply criterion weights."),
        item_id
      ))
    }
    assembly <- sframe_assemble_pairwise(data, instrument, item_id)
    agg <- sframe_aggregate_judgements(assembly, "geometric",
                                       cr_filter = cr_filter)
    eig <- sframe_principal_eigen(agg$matrix)
    return(list(
      weights       = eig$weights,
      criteria      = names(eig$weights),
      source        = "pairwise",
      item_id       = item_id,
      n_respondents = agg$n_respondents,
      n_dropped     = agg$n_dropped + agg$n_dropped_consistency,
      consistency   = agg$consistency,
      matrix        = agg$matrix
    ))
  }

  criteria <- as.character(item$comparison_items %||% character(0))
  cols <- sframe_comparison_columns(item)
  missing_cols <- setdiff(cols, colnames(data))
  if (length(missing_cols) > 0) {
    sframe_abort_import(sprintf(
      "Item '%s' is missing %d of its %s: %s.",
      item_id, length(missing_cols), sframe_count_noun(length(cols), "allocation column"),
      paste(missing_cols, collapse = ", ")
    ))
  }

  m <- vapply(cols, function(cl) sframe_num(data[[cl]]),
              numeric(nrow(data)))
  m <- matrix(m, nrow = nrow(data), ncol = length(cols),
              dimnames = list(NULL, criteria))
  keep <- stats::complete.cases(m) & rowSums(m) > 0 & apply(m >= 0, 1, all)
  n_dropped <- sum(!keep)
  if (!any(keep)) {
    sframe_abort_validation(sprintf(
      "Item '%s' has no usable point allocations.", item_id
    ))
  }
  m <- m[keep, , drop = FALSE]
  m <- m / rowSums(m)
  weights <- colMeans(m)
  weights <- weights / sum(weights)
  names(weights) <- criteria

  list(
    weights       = weights,
    criteria      = criteria,
    source        = "criteria_weight",
    item_id       = item_id,
    n_respondents = nrow(m),
    n_dropped     = n_dropped,
    consistency   = NULL
  )
}

# ---------------------------------------------------------------------------
# Path C: the rated performance matrix
# ---------------------------------------------------------------------------

#' Build a performance matrix from rated matrix items
#'
#' The third collection path: respondents rate every alternative on every
#' criterion with ordinary matrix items, one item per criterion with the
#' alternatives as its rows, and the decision matrix is the per-cell
#' aggregate. No new item type is needed. Per-cell counts and standard
#' deviations are kept so the report can show how firm each cell is.
#'
#' @param data A data frame of responses.
#' @param instrument An `sframe` instrument declaring every id in `items`.
#' @param items Character vector of `"matrix"` item ids, one per criterion, in
#'   the intended criterion order. Every item must declare the same
#'   `matrix_items` (the alternatives) in the same order. When a decision
#'   research question also collects weights through a `weights_item` whose criterion names
#'   differ from these ids, the items pair with its criteria in this order, and
#'   the result notes each pairing.
#' @param statistic `"mean"` (the default) or `"median"`.
#' @return A list with `matrix` (alternatives x criteria, with dimnames), `n`,
#'   `sd`, `alternatives`, `criteria` and `statistic`.
#' @export
#' @seealso [sframe_collected_weights()]
#' @examples
#' q5 <- sframe_choice_set("q5", 1:5,
#'                         c("Very poor", "Poor", "Fair", "Good", "Excellent"))
#' price <- sframe_item("rate_price", "Rate each supplier: value",
#'                      type = "matrix", matrix_items = c("Alpha", "Basilica"),
#'                      choice_set = "q5")
#' study <- sframe_instrument("Supplier selection", components = list(q5, price))
#' responses <- data.frame(rate_price__Alpha = c(3, 4), rate_price__Basilica = c(5, 5))
#' rm <- sframe_rated_matrix(responses, study, "rate_price")
#' rm$matrix
#' @family Decision analysis functions
sframe_rated_matrix <- function(data, instrument, items,
                                statistic = c("mean", "median")) {
  statistic <- match.arg(statistic)
  items <- as.character(items)
  if (length(items) == 0) {
    sframe_abort_validation(
      "A rated performance matrix needs at least one matrix item."
    )
  }
  declared <- lapply(items, function(id) {
    sframe_decision_item(instrument, id, "matrix")
  })
  alternatives <- as.character(declared[[1]]$matrix_items %||% character(0))
  if (length(alternatives) == 0) {
    sframe_abort_validation(sprintf(
      "Item '%s' declares no matrix_items, so it has no alternatives to rate.",
      items[1]
    ))
  }
  for (k in seq_along(declared)) {
    rows <- as.character(declared[[k]]$matrix_items %||% character(0))
    if (!identical(rows, alternatives)) {
      sframe_abort_validation(sprintf(
        paste0("Item '%s' rates %s, but item '%s' rates %s. Every rated ",
               "criterion must list the same alternatives in the same ",
               "order."),
        items[k], paste(rows, collapse = ", "),
        items[1], paste(alternatives, collapse = ", ")
      ))
    }
  }

  agg_fun <- if (identical(statistic, "median")) stats::median else mean
  out <- matrix(NA_real_, nrow = length(alternatives), ncol = length(items),
                dimnames = list(alternatives, items))
  counts <- out
  sds <- out
  for (j in seq_along(items)) {
    for (i in seq_along(alternatives)) {
      col <- paste0(items[j], "__", alternatives[i])
      if (!col %in% colnames(data)) {
        sframe_abort_import(sprintf(
          "Rated performance matrix needs column '%s', which is absent.", col
        ))
      }
      x <- sframe_num(data[[col]])
      x <- x[!is.na(x)]
      counts[i, j] <- length(x)
      if (length(x) == 0) next
      out[i, j] <- agg_fun(x)
      sds[i, j] <- if (length(x) > 1) stats::sd(x) else NA_real_
    }
  }
  empty <- which(is.na(out), arr.ind = TRUE)
  if (nrow(empty) > 0) {
    sframe_abort_validation(sprintf(
      "No usable ratings for alternative '%s' on criterion '%s'.",
      alternatives[empty[1, 1]], items[empty[1, 2]]
    ))
  }

  list(
    matrix       = out,
    n            = counts,
    sd           = sds,
    alternatives = alternatives,
    criteria     = items,
    statistic    = statistic
  )
}

# ---------------------------------------------------------------------------
# Serialisation of matrix-valued options
# ---------------------------------------------------------------------------

#' Normalise the decision options of a research question in the plan
#'
#' A researcher-supplied performance matrix round-trips through JSON as a list
#' of numeric row vectors with its dimnames dropped, so it is stored as
#' `options$matrix` plus the `options$alternatives` and `options$criteria`
#' label vectors and rebuilt here. Every length agreement between the matrix,
#' its labels, the weights and the criterion types is checked once, in one
#' place, with the exact mismatch named.
#'
#' @section PROMETHEE preference functions:
#' A PROMETHEE analysis takes `options$preference_function`, one of `"usual"`,
#' `"linear"` or `"level"`, and `options$thresholds` for the 2 that need
#' them. The default is `"usual"`, Brans and Vincke's type I step function,
#' which needs no thresholds and so adds no researcher degrees of freedom.
#'
#' This default differs from other MCDM implementations, which
#' default to the linear (V-shape) function and derive its thresholds from
#' the range of the supplied data. Deriving thresholds that way makes the
#' result depend on choices the researcher never declared, which is what this
#' package exists to prevent, so surveyframe requires a threshold-bearing
#' preference function to be asked for explicitly, with its thresholds: one
#' set per criterion, a preference threshold `preference` (p) and, where it
#' applies, an indifference threshold `indifference` (q) below it. A
#' threshold-bearing function with no thresholds stops with a message.
#'
#' With d the gap in the preferred direction, the 3 functions are Brans and
#' Vincke's (1985) generalised criteria:
#' * `"usual"`, type I: 0 for d <= 0 and 1 above.
#' * `"linear"` with p alone, type III (V-shape): d / p up to p and 1 above.
#'   With q declared as well, type V (linear with indifference): 0 up to q,
#'   (d - q) / (p - q) up to p, and 1 above.
#' * `"level"`, type IV: 0 up to q, 1/2 for q < d <= p, and 1 above p, as
#'   the PROMETHEE and mcdabench packages also set the boundary at d = p.
#'
#' The APA sentence and the table note name the type used.
#'
#' The choice changes the answer. Net flows always differ between the 2
#' functions, and the ranking itself often changes. So a ranking cross-checked against
#' an implementation that defaults to `"linear"` will often disagree unless
#' `preference_function = "linear"` is set here and the same thresholds are
#' supplied on both sides. The preference function actually used is always
#' named in the research question's APA sentence. Note also that `"usual"` produces tied
#' ranks readily, because a step function scores every non-zero difference
#' identically.
#'
#' @section Method variants:
#' Each method has variants in the literature. surveyframe uses these:
#' * TOPSIS: vector (Euclidean) normalisation, and relative closeness to the
#'   ideal point (Hwang & Yoon, 1981).
#' * VIKOR: Q with v = 0.5 by default, and Opricovic and Tzeng's (2004) 2
#'   acceptance conditions, acceptable advantage and acceptable stability.
#' * MOORA: the ratio system on vector normalisation, with the reference
#'   point method on the same weighted matrix reported beside it (Brauers &
#'   Zavadskas, 2006).
#' * SMART: a linear min-max value function, with a criterion on which all
#'   alternatives are equal scored 1 (Edwards, 1977).
#' * WASPAS: x / max for a benefit and min / x for a cost criterion, the
#'   weighted sum and product blended by lambda = 0.5 by default (Zavadskas
#'   et al., 2012).
#' * AHP: the principal eigenvector (T. L. Saaty, 1980), and a consistency
#'   ratio from the random index R. W. Saaty (1987, p. 171) gives from 500
#'   random reciprocal matrices: 0.58, 0.90, 1.12, 1.24, 1.32, 1.41, 1.45
#'   and 1.49 for 3 to 10 criteria. Other software, ahpsurvey among them,
#'   uses its own simulated random index values, so ratios can differ by a
#'   few per cent. A ratio below 0.10 passes and a ratio of 0.10 or more is
#'   flagged as inconsistent, since R. W. Saaty (1987, p. 171) asks for the
#'   judgements to be revised when the ratio is not less than 0.10. On pp.
#'   165 and 172 the same paper describes 0.10 as a tolerance, so a ratio
#'   just above it is a prompt to look at the judgements again.
#' * AHP compares at most 10 criteria. R. W. Saaty (1987, p. 172) keeps the
#'   elements compared below 10, so that each priority stays above about 10
#'   per cent, and the random index table ends at 10. [validate_sframe()]
#'   refuses a comparison item with more than 10 and warns about an AHP
#'   research question whose criteria pass 10. If a matrix with more than 10
#'   criteria reaches the runner, the weights are still computed and the
#'   consistency ratio is reported as not available, with a note.
#' * ANP: column normalisation, and the limit by power iteration for a
#'   primitive network or the stationary eigenvector for a periodic one
#'   (Saaty, 1996). A reducible network is refused, including a hierarchy
#'   written as a supermatrix with a goal node and alternatives that feed
#'   nothing back. A plain hierarchy goes to AHP.
#'
#' @section ELECTRE discordance:
#' ELECTRE I's discordance index takes the largest gap on a criterion where
#' the other alternative is better, divided by a scale. By default,
#' `options$discordance_scale = "range"`, the scale is that criterion's
#' observed range across the alternatives, a common generalisation of Roy
#' (1968) for criteria on different scales. With the range rule, adding or
#' removing an alternative can change the discordance between 2 others.
#'
#' Roy divides by the extent of the scale, one common value (20 in his
#' example). `options$discordance_scale = "scale"` applies his rule, with
#' `options$scale_extent` as 1 positive number or 1 per criterion. Without
#' `scale_extent`, each rated criterion takes its matrix item's declared
#' range (its choice set's codes, slider limits or rating maximum), and an
#' analysis stops when a criterion declares none, as a supplied matrix does.
#' The APA sentence and the table note name the rule used.
#'
#' 2 alternatives with identical scores outrank each other, since a tie
#' counts as at least as good, so they form a cycle and ELECTRE reports no
#' kernel. Roy (1968, p. 72) contracts such circuits into 1 node before
#' taking the kernel. surveyframe does not, and says that no unique kernel
#' is defined.
#'
#' Roy, B. (1968). Classement et choix en presence de points de vue multiples
#' (la methode ELECTRE). *Revue Francaise d'Informatique et de Recherche
#' Operationnelle*, *2*(1), 57-75.
#' <https://www.numdam.org/item/RO_1968__2_1_57_0/>
#'
#' @param options The `options` list of a decision analysis in the plan.
#' @return The same list with `matrix` rebuilt as a numeric matrix carrying
#'   dimnames, and `weights` and `criteria_types` coerced and checked.
#' @export
#' @seealso [run_analysis_plan()]
#' @examples
#' sframe_decision_options(list(
#'   matrix = list(c(4, 210), c(3, 180)),
#'   alternatives = c("Alpha", "Basilica"),
#'   criteria = c("service", "price"),
#'   criteria_types = c("benefit", "cost")
#' ))$matrix
#' @family Decision analysis functions
sframe_decision_options <- function(options) {
  options <- options %||% list()
  alternatives <- as.character(options[["alternatives"]] %||% character(0))
  criteria <- as.character(options[["criteria"]] %||% character(0))

  m <- options[["matrix"]]
  if (!is.null(m)) {
    if (is.data.frame(m)) {
      # A data.frame is also is.list()==TRUE, but its list elements are
      # columns, not rows: unlist()-ing it the way a genuine list-of-rows is
      # unlisted below would silently transpose the matrix (each data.frame
      # column read out in full before moving to the next). as.matrix()
      # preserves the row/column orientation the caller actually wrote.
      m <- as.matrix(m)
      storage.mode(m) <- "double"
    } else if (is.list(m)) {
      widths <- vapply(m, length, integer(1))
      if (length(unique(widths)) > 1) {
        sframe_abort_validation(sprintf(
          paste0("`options$matrix` rows have differing lengths (%s). Every ",
                 "row must have one value per criterion."),
          paste(widths, collapse = ", ")
        ))
      }
      m <- matrix(suppressWarnings(as.numeric(unlist(m, use.names = FALSE))),
                  nrow = length(m), byrow = TRUE)
    } else {
      m <- as.matrix(m)
      storage.mode(m) <- "double"
    }
    if (anyNA(m)) {
      sframe_abort_validation(
        "`options$matrix` contains values that are not numeric."
      )
    }
    if (length(alternatives) > 0 && length(alternatives) != nrow(m)) {
      sframe_abort_validation(sprintf(
        paste0("`options$alternatives` names %s but ",
               "`options$matrix` has %s."),
        sframe_count_noun(length(alternatives), "alternative"), sframe_count_noun(nrow(m), "row")
      ))
    }
    if (length(criteria) > 0 && length(criteria) != ncol(m)) {
      sframe_abort_validation(sprintf(
        paste0("`options$criteria` names %s but ",
               "`options$matrix` has %s."),
        sframe_count_noun(length(criteria), "criterion", "criteria"), sframe_count_noun(ncol(m), "column")
      ))
    }
    if (length(alternatives) == 0) {
      alternatives <- paste0("A", seq_len(nrow(m)))
    }
    if (length(criteria) == 0) {
      criteria <- paste0("C", seq_len(ncol(m)))
    }
    dimnames(m) <- list(alternatives, criteria)
    options[["matrix"]] <- m
    options[["alternatives"]] <- alternatives
    options[["criteria"]] <- criteria
  }

  n_criteria <- if (!is.null(m)) ncol(m) else length(criteria)

  if (!is.null(options[["weights"]])) {
    w_names <- names(options[["weights"]])
    w <- suppressWarnings(as.numeric(unlist(options[["weights"]],
                                            use.names = FALSE)))
    if (anyNA(w)) {
      sframe_abort_validation(
        "`options$weights` contains values that are not numeric."
      )
    }
    if (n_criteria > 0 && length(w) != n_criteria) {
      sframe_abort_validation(sprintf(
        "`options$weights` has %d entry/entries but there are %d criteria.",
        length(w), n_criteria
      ))
    }
    w <- sframe_align_to_criteria(w, w_names, criteria, "`options$weights`")
    options[["weights"]] <- w
  }

  if (!is.null(options[["criteria_types"]])) {
    ct_names <- names(options[["criteria_types"]])
    ct <- as.character(unlist(options[["criteria_types"]], use.names = FALSE))
    bad <- setdiff(unique(ct), c("benefit", "cost"))
    if (length(bad) > 0) {
      sframe_abort_validation(sprintf(
        paste0("`options$criteria_types` must be \"benefit\" or \"cost\". ",
               "Found: %s."),
        paste(bad, collapse = ", ")
      ))
    }
    if (n_criteria > 0 && length(ct) != n_criteria) {
      sframe_abort_validation(sprintf(
        paste0("`options$criteria_types` has %d entry/entries but there are ",
               "%d criteria."),
        length(ct), n_criteria
      ))
    }
    ct <- sframe_align_to_criteria(ct, ct_names, criteria,
                                   "`options$criteria_types`")
    options[["criteria_types"]] <- ct
  }

  options
}

# Orders a per-criterion vector by criterion name when it is named, and
# refuses names that differ from the criteria. An unnamed vector is taken in
# criterion order. Matching by count alone applied a weight to whichever
# criterion held its position.
sframe_align_to_criteria <- function(values, value_names, criteria, what) {
  named <- !is.null(value_names) && length(value_names) == length(values) &&
    all(nzchar(value_names))
  if (!named) {
    if (length(criteria) == length(values)) names(values) <- criteria
    return(values)
  }
  names(values) <- value_names
  if (length(criteria) == 0) return(values)
  if (anyDuplicated(value_names) || !setequal(value_names, criteria)) {
    sframe_abort_validation(sprintf(
      "%s names %s, but the criteria are %s.",
      what, paste(value_names, collapse = ", "), paste(criteria, collapse = ", ")))
  }
  values[criteria]
}
