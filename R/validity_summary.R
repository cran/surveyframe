# R/validity_summary.R
#
# The validity of each declared scale, beside its alpha and omega, for
# SurveyStudio's Reliability and validity screen and both report engines.
# Each scale of 3 or more items gets 1 factor (psych::fa, minimum residual),
# whose standardised loadings give composite reliability and AVE through
# sframe_validity_results(). With 2 or more scales, HTMT is computed between
# them from the item correlations. The items and scales past the usual
# cut-offs are listed with sframe_item_flags()'s reasons.

sframe_scale_validity <- function(data, instrument) {
  if (is.null(data) || !requireNamespace("psych", quietly = TRUE)) return(NULL)
  scales <- Filter(function(s) length(intersect(s$items, names(data))) >= 2,
                   instrument$scales %||% list())
  if (!length(scales)) return(NULL)
  label_of <- stats::setNames(vapply(scales, function(s) as.character(s$label %||% s$id), character(1)),
                              vapply(scales, function(s) as.character(s$id), character(1)))
  # Every respondent's oriented answers, gaps kept, for HTMT's pairwise
  # correlations: filtering each scale to its own complete rows gave the
  # scales different respondents, and cor() between them failed.
  oriented <- lapply(scales, function(s) {
    sframe_scale_matrix(data, instrument, s, intersect(s$items, names(data)))
  })
  names(oriented) <- names(label_of)
  # Each scale's complete rows, for its factor loadings.
  items <- lapply(oriented, function(m) m[stats::complete.cases(m), , drop = FALSE])

  # 1 factor per scale of 3 or more items; 2 items cannot identify one.
  loadings <- list()
  for (id in names(items)) {
    m <- items[[id]]
    if (ncol(m) < 3 || nrow(m) < 10) next
    fit <- tryCatch(suppressMessages(suppressWarnings(
      psych::fa(m, nfactors = 1, fm = "minres", warnings = FALSE))), error = function(e) NULL)
    if (is.null(fit)) next
    lam <- as.numeric(fit$loadings[, 1])
    if (sum(lam) < 0) lam <- -lam
    loadings[[id]] <- stats::setNames(lam, colnames(m))
  }
  multi <- oriented[vapply(names(oriented), function(id) {
    ncol(oriented[[id]]) >= 2 && nrow(items[[id]]) >= 10
  }, logical(1))]
  if (!length(loadings) && length(multi) < 2) return(NULL)

  vr <- if (length(loadings)) {
    sframe_validity_results(loadings, items_by_construct = if (length(multi) >= 2) multi)
  }
  table <- if (!is.null(vr)) {
    rel <- vr$reliability
    # The instrument's scale order, as the reliability table above it.
    rel <- rel[order(match(rel$construct, names(label_of))), , drop = FALSE]
    data.frame(
      Scale = unname(label_of[rel$construct]),
      Items = rel$n_items,
      CR = sframe_apa_number(rel$composite_reliability, 2, bounded = TRUE),
      AVE = sframe_apa_number(rel$AVE, 2, bounded = TRUE),
      stringsAsFactors = FALSE, check.names = FALSE)
  }

  h <- if (length(multi) >= 2) tryCatch(sframe_henseler_htmt(multi), error = function(e) NULL)
  htmt <- NULL
  if (is.matrix(h) && nrow(h) >= 2) {
    pairs <- which(upper.tri(h), arr.ind = TRUE)
    htmt <- data.frame(
      `Scale 1` = unname(label_of[rownames(h)[pairs[, 1]]]),
      `Scale 2` = unname(label_of[colnames(h)[pairs[, 2]]]),
      HTMT = sframe_apa_number(h[pairs], 2),
      stringsAsFactors = FALSE, check.names = FALSE)
  }

  # The reasons, as sframe_item_flags() words them: loadings below .50, AVE
  # below .50 and HTMT above .85.
  # An item is named by its wording with its id after it, and its scale,
  # where the reason began with the id alone: "org_4: standardised loading".
  reasons <- character(0)
  item_label <- sframe_label_lookup(instrument)
  for (id in names(loadings)) {
    lam <- loadings[[id]]
    for (it in names(lam)[lam < 0.50]) {
      wording <- unname(item_label[it])
      who <- if (!is.na(wording) && !identical(wording, it))
        paste0(sframe_quote_long_label(wording), " (", it, ")") else it
      reasons <- c(reasons, sframe_item_flag_reason("absolute_standardised_loading", who,
                                                    label_of[[id]], lam[[it]], 0.50, label_of[[id]], NULL))
    }
  }
  if (!is.null(vr)) {
    vr_named <- vr
    vr_named$reliability$construct <- unname(label_of[vr$reliability$construct])
    if (is.matrix(h)) {
      vr_named$htmt <- h
      dimnames(vr_named$htmt) <- list(unname(label_of[rownames(h)]), unname(label_of[colnames(h)]))
    }
    fl <- tryCatch(sframe_item_flags(vr_named), error = function(e) NULL)
    if (is.data.frame(fl) && nrow(fl)) reasons <- c(reasons, fl$reason)
  } else if (is.matrix(h)) {
    for (k in seq_len(nrow(htmt))) {
      v <- h[pairs[k, 1], pairs[k, 2]]
      if (is.finite(v) && v > 0.85) {
        reasons <- c(reasons, sframe_item_flag_reason("HTMT", NA, paste(htmt[k, 1], htmt[k, 2], sep = "__"),
                                                      v, 0.85, "", NULL))
      }
    }
  }

  list(
    table = table, htmt = htmt, flags = unique(reasons),
    note = paste(
      "CR is composite reliability and AVE the average variance extracted, from the",
      "standardised loadings of 1 factor per scale of 3 or more items (minimum residual).",
      "HTMT is the heterotrait-monotrait ratio between scales. A loading or AVE below .50,",
      "and an HTMT above .85, are listed below the tables",
      "[@fornell_1981; @henseler_2015; @hair_2019]."))
}
