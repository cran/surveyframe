# How the decision family reports its results: names in sentences, numbers
# in notes, where the weights and the performance matrix came from, and the
# format every MCDA table shares. One place, so the 10 methods say these
# things the same way.

# A criterion or alternative as a sentence or note names it, by the
# package's one rule for labels in text: a short name stays plain, and a
# question or a long label is set in quotation marks.
sframe_decision_names <- function(x) sframe_quote_long_label(as.character(x))

# A question as a note names it: by its wording, never its internal id.
sframe_question_text <- function(instrument, id) {
  id <- as.character(id %||% "")[1]
  label <- ""
  for (it in instrument$items %||% list()) {
    if (identical(it$id, id)) { label <- as.character(it$label %||% "")[1]; break }
  }
  if (is.na(label) || !nzchar(label)) return(sprintf("question %s", id))
  sprintf("the question \u201c%s\u201d", gsub("[.?!:]+$", "", label))
}

# A number that cannot exceed 1 (a weight, a closeness coefficient, a net
# flow), as APA 7 prints it: 3 decimals with no leading zero.
sframe_decision_num <- function(x, digits = 3) {
  sframe_apa_number(as.numeric(x), digits, bounded = TRUE, count = FALSE)
}

# The format every MCDA table carries (see sframe_apa_cells()): 3 decimals,
# since scores sit close together, and the columns that cannot exceed 1
# printed without their leading zero.
sframe_decision_table <- function(table, bounded = character(0), unbounded = character(0)) {
  rownames(table) <- NULL
  attr(table, "sframe_format") <- list(digits = 3, bounded = bounded, unbounded = unbounded)
  table
}

# The weight vector a ranking used, for the table note: each criterion's
# weight and where the weights came from.
sframe_decision_weights_note <- function(criteria, weights, resolved, instrument) {
  shown <- paste(sframe_decision_names(criteria), sframe_decision_num(weights))
  source <- sframe_decision_weights_source(resolved, instrument)
  sprintf("Criterion weights (summing to 1): %s. %s", sframe_and_list(shown), source)
}

# Where a ranking's weights came from, as a sentence.
sframe_decision_weights_source <- function(resolved, instrument) {
  if (!identical(resolved$weights_source, "collected")) {
    return("The weights were declared in the analysis plan.")
  }
  cw <- resolved$collected_weights
  q <- sframe_question_text(instrument, cw$item_id)
  dropped <- if ((cw$n_dropped %||% 0) > 0) {
    sprintf(", with %d dropped as incomplete or inconsistent", cw$n_dropped)
  } else ""
  if (identical(cw$source, "pairwise")) {
    sprintf(paste0("The weights are the principal eigenvector of the geometric mean of the ",
                   "pairwise judgements of %s to %s%s."),
            sframe_count_noun(cw$n_respondents, "respondent"), q, dropped)
  } else {
    sprintf(paste0("The weights are the mean of the point allocations of %s to %s, each ",
                   "allocation rescaled to sum to 1%s."),
            sframe_count_noun(cw$n_respondents, "respondent"), q, dropped)
  }
}

# Where a ranking's performance matrix came from, as a sentence.
sframe_decision_matrix_source <- function(resolved, instrument) {
  if (!identical(resolved$matrix_source, "collected")) {
    return("The performance matrix was declared in the analysis plan.")
  }
  rated <- resolved$rated
  ids <- resolved$performance_items %||% character(0)
  qs <- vapply(ids, function(i) sub("^the question ", "", sframe_question_text(instrument, i)), "")
  sprintf("The performance matrix is the respondent %s of the ratings on %s%s.",
          rated$statistic %||% "mean",
          if (length(qs) == 1) "the question " else "the questions ",
          sframe_and_list(qs))
}

# The figure note every MCDA chart carries: where its numbers came from.
sframe_decision_figure_note <- function(resolved, instrument, extra = NULL) {
  paste(c(extra,
          if (!is.null(resolved$weights_source)) sframe_decision_weights_source(resolved, instrument),
          if (!is.null(resolved$matrix_source)) sframe_decision_matrix_source(resolved, instrument)),
        collapse = " ")
}

# The notes of a ranking runner, as reader-facing sentences: the resolver's
# notes that are not replaced by the weights and matrix sentences.
sframe_decision_kept_notes <- function(notes) {
  notes <- unlist(notes)
  notes[!is.na(notes) & nzchar(notes) &
          !grepl("^(Weights come from|The performance matrix is the respondent)", notes)]
}

# The note under a ranking table: how the method computed its columns, the
# weights it used and their source, where the performance matrix came from,
# and any note the inputs raised.
sframe_decision_table_note <- function(method_text, resolved, checked, instrument, extra = NULL) {
  paste(c(method_text, extra,
          sframe_decision_weights_note(resolved$criterion_labels %||% resolved$criteria,
                                       checked$weights, resolved, instrument),
          sframe_decision_matrix_source(resolved, instrument),
          sframe_decision_kept_notes(c(resolved$notes, checked$note))),
        collapse = " ")
}

# What AHP and ANP report about the consistency of their judgements (Saaty,
# 1980): CR, lambda max, CI and RI for the matrix the weights came from,
# how the respondents' matrices were aggregated, and how many of them were
# inconsistent. `sentence` is the clause for the result line, `note` the
# table note's sentences.
sframe_decision_consistency <- function(m, resolved, instrument) {
  n <- nrow(m)
  reciprocal <- all(abs(diag(m) - 1) < 1e-8) && all(abs(m * t(m) - 1) < 1e-6)
  out <- list(sentence = "", note = character(0), cr = NA_real_, lambda_max = NA_real_)
  if (reciprocal) {
    eig <- sframe_principal_eigen(m)
    # At least n for a positive reciprocal matrix; eigen() can land a hair
    # below it (see sframe_consistency_ratio()).
    lambda <- max(n, eig$lambda_max %||% NA_real_)
    ci <- (lambda - n) / (n - 1)
    ri <- if (n <= length(sframe_saaty_ri)) sframe_saaty_ri[[n]] else NA_real_
    cr <- if (!is.na(ri) && ri > 0) ci / ri else NA_real_
    out$cr <- cr
    out$lambda_max <- lambda
    out$note <- if (is.na(cr)) {
      sprintf("\u03bbmax = %.3f and CI = %.3f. The consistency ratio is not available for %d criteria. AHP should compare fewer than 10 elements, so that each priority stays above about 10 per cent (R. W. Saaty, 1987, p. 172), and the random index table ends at %d.",
              lambda, ci, n, length(sframe_saaty_ri))
    } else {
      sprintf(paste0("CR = %.3f, \u03bbmax = %.3f, CI = %.3f and RI = %.2f for %d criteria ",
                     "(R. W. Saaty, 1987, p. 171). A CR below 0.10 is taken as acceptable."),
              cr, lambda, ci, ri, n)
    }
  }
  agg <- resolved$aggregate
  if (identical(resolved$matrix_source, "collected") && !is.null(agg)) {
    q <- sframe_question_text(instrument, resolved$pairwise_item)
    cons <- agg$consistency
    above <- if (!is.null(cons)) sum(!is.na(cons$cr) & cons$cr >= 0.10) else NA
    total <- if (!is.null(cons)) length(cons$cr) else agg$n_respondents
    out$aggregation <- sprintf(
      "the cell-by-cell geometric mean of the pairwise judgements of %s to %s",
      sframe_count_noun(agg$n_respondents, "respondent"), q)
    out$note <- c(out$note, sprintf("The judgement matrix is %s.", out$aggregation),
                  if (!is.na(above)) sprintf(
                    "Of the %s, %s had a consistency ratio at or above 0.10%s.",
                    sframe_count_noun(total, "respondent matrix", "respondent matrices"),
                    if (above == 0) "none" else above,
                    if ((agg$n_dropped_consistency %||% 0) > 0) " and were dropped" else ""))
    out$above <- above
    out$total <- total
  }
  out
}

# DEMATEL's total-relation matrix, the usual DEMATEL table: rows give
# influence, columns receive it, and a relation between 2 criteria at or
# above the threshold is marked.
sframe_dematel_supplement <- function(result) {
  tr <- result$total_relation
  if (!is.matrix(tr) || !length(result$threshold)) return(NULL)
  crit <- as.character(result$criteria %||% rownames(tr))
  cells <- matrix(formatC(tr, format = "f", digits = 3), nrow(tr))
  mark <- tr >= result$threshold & row(tr) != col(tr)
  # A dagger, since an asterisk reads as a p-value star in an APA table.
  cells[mark] <- paste0(cells[mark], "\u2020")
  out <- data.frame(Criterion = crit, stringsAsFactors = FALSE)
  for (j in seq_along(crit)) out[[crit[j]]] <- cells[, j]
  attr(out, "sframe_format") <- list(verbatim = crit)
  list(
    table = out,
    caption = "Total-relation matrix (each row's influence on each column)",
    note = sprintf(paste0("\u2020 A relation between 2 criteria at or above the threshold of %.3f, ",
                          "the mean of the matrix."), result$threshold))
}

# ELECTRE I's concordance and discordance for every ordered pair, and
# whether the first outranks the second at the declared thresholds.
sframe_electre_supplement <- function(result) {
  cc <- result$concordance
  dd <- result$discordance
  if (!is.matrix(cc) || !is.matrix(dd)) return(NULL)
  alts <- as.character(result$alternatives %||% rownames(cc))
  ord <- order(result$ranks %||% seq_along(alts))
  pairs <- expand.grid(b = ord, a = ord)
  pairs <- pairs[pairs$a != pairs$b, c("a", "b")]
  out <- data.frame(
    Alternative     = alts[pairs$a],
    `Compared with` = alts[pairs$b],
    Concordance     = cc[cbind(pairs$a, pairs$b)],
    Discordance     = dd[cbind(pairs$a, pairs$b)],
    Outranks        = ifelse(result$outranking[cbind(pairs$a, pairs$b)], "Yes", "No"),
    stringsAsFactors = FALSE, check.names = FALSE
  )
  out <- sframe_decision_table(out, bounded = c("Concordance", "Discordance"))
  list(
    table = out,
    caption = "Concordance and discordance of each pair of alternatives",
    note = sprintf(paste0("The first alternative outranks the second when the concordance is at ",
                          "least %.2f and the discordance at most %.2f."),
                   result$concordance_threshold %||% 0.7, result$discordance_threshold %||% 0.3))
}
