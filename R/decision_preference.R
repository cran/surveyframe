# R/decision_preference.R
# PROMETHEE II and ELECTRE I: the two outranking methods in the decision
# family. Both share the input-resolution and validation helpers in
# R/decision_methods.R (sframe_resolve_decision_inputs(),
# sframe_check_decision_input()) but need method-specific options
# (preference-function type and thresholds for PROMETHEE, concordance and
# discordance thresholds for ELECTRE) that the shared resolver does not know
# about, so those are read out of `resolved$options` directly inside each
# runner.

# ---------------------------------------------------------------------------
# PROMETHEE II computation
# ---------------------------------------------------------------------------

# Per-criterion preference degree P_j(a, b) in [0, 1], for 3 of Brans' 6
# generalised criteria (Brans & Vincke, 1985), with d the gap in
# the preferred direction, q the indifference and p the preference
# threshold:
# - "usual", type I: 0 for d <= 0, 1 for d > 0. No thresholds, the default.
# - "linear" with p alone, type III (V-shape): 0 for d <= 0, d / p up to p,
#   1 above. With q declared as well, type V (linear with indifference):
#   0 for d <= q, (d - q) / (p - q) between q and p, 1 above p.
# - "level", type IV: 0 for d <= q, 1/2 for q < d <= p, 1 for d > p.
# The level boundary follows PROMETHEE 1.1 (`d > PreferenceT` gives the full
# preference) and mcdabench 1.1.2 (`ifelse(d <= q, 0, ifelse(d > p, 1,
# 0.5))`): at d = p the degree is 1/2. A threshold-bearing function is used
# only with thresholds the researcher declared; none is derived from the
# data. The U-shape (type II) and Gaussian (type VI) are not offered.
.sframe_promethee_preference <- function(diff, fn, p = NULL, q = NULL) {
  if (fn == "usual") {
    return(ifelse(diff > 0, 1, 0))
  }
  if (fn == "linear") {
    if (!is.null(q)) {
      return(ifelse(diff <= q, 0, ifelse(diff > p, 1, (diff - q) / (p - q))))
    }
    return(ifelse(diff <= 0, 0, ifelse(diff > p, 1, diff / p)))
  }
  if (fn == "level") {
    q <- q %||% 0
    return(ifelse(diff <= q, 0, ifelse(diff > p, 1, 0.5)))
  }
  stop(sprintf("Unknown PROMETHEE preference function '%s'.", fn),
       call. = FALSE)
}

# The name of the preference function in use, with its type in Brans and
# Vincke (1985): "level (type IV)", "linear with indifference
# (type V)". "linear" is type V when every criterion declares an
# indifference threshold and type III when none does.
sframe_promethee_type <- function(fn, thresholds = NULL) {
  if (identical(fn, "usual")) return("usual (type I)")
  if (identical(fn, "level")) return("level (type IV)")
  has_q <- vapply(thresholds %||% list(), function(t) !is.null(t[["indifference"]]), logical(1))
  if (length(has_q) && all(has_q)) return("linear with indifference (type V)")
  if (length(has_q) && any(has_q)) return("linear (type V where an indifference threshold is declared, type III elsewhere)")
  "V-shape (type III)"
}

# The thresholds a threshold-bearing PROMETHEE function needs, when they are
# missing. Returns an error string, or NULL.
sframe_promethee_threshold_problem <- function(fn, thresholds, n_criteria) {
  if (identical(fn, "usual") || !is.null(thresholds)) return(NULL)
  need <- if (identical(fn, "level")) "a preference threshold and an indifference threshold"
          else "a preference threshold, and an indifference threshold for type V"
  sprintf(paste0("PROMETHEE's %s preference function needs declared thresholds: ",
                 "%s for each of the %d criteria, in `options$thresholds`. surveyframe ",
                 "does not derive them from the data."), fn, need, n_criteria)
}

# Preference-degree array, weighted global preference index, leaving
# (positive) and entering (negative) flows, and the PROMETHEE II net flow.
# Net flow is `positive_flow - negative_flow` by construction, so it is
# never computed independently; a test fixture below re-derives it from the
# two flows to check that identity holds for a real matrix, not just
# algebraically.
sframe_promethee_compute <- function(x, weights, criteria_types,
                                     preference_function = "usual",
                                     thresholds = NULL) {
  n <- nrow(x)
  p <- ncol(x)
  benefit <- criteria_types == "benefit"

  problem <- sframe_promethee_threshold_problem(preference_function, thresholds, p)
  if (!is.null(problem)) sframe_abort_validation(problem)

  preference <- array(0, dim = c(n, n, p))
  for (j in seq_len(p)) {
    col <- x[, j]
    diffs <- outer(col, col, function(a, b) a - b)
    if (!benefit[j]) diffs <- -diffs
    thr <- if (!is.null(thresholds)) thresholds[[j]] else NULL
    deg <- .sframe_promethee_preference(
      diffs, preference_function,
      p = thr[["preference"]], q = thr[["indifference"]]
    )
    diag(deg) <- 0
    preference[, , j] <- deg
  }

  global <- matrix(0, n, n, dimnames = list(rownames(x), rownames(x)))
  for (j in seq_len(p)) global <- global + weights[j] * preference[, , j]
  diag(global) <- 0

  positive_flow <- rowSums(global) / (n - 1)
  negative_flow <- colSums(global) / (n - 1)
  net_flow <- positive_flow - negative_flow
  names(net_flow) <- names(positive_flow) <- names(negative_flow) <-
    rownames(x)

  list(
    scores               = net_flow,
    ranks                = rank(-net_flow, ties.method = "min"),
    positive_flow        = positive_flow,
    negative_flow        = negative_flow,
    net_flow             = net_flow,
    preference_array     = preference,
    global_preference    = global,
    preference_function  = preference_function,
    preference_type      = sframe_promethee_type(preference_function, thresholds),
    thresholds           = thresholds
  )
}

# ---------------------------------------------------------------------------
# ELECTRE I computation
# ---------------------------------------------------------------------------

# ELECTRE I after Roy (1968), not the pseudo-criteria indifference/
# preference/veto variant the harvested mcdm source actually implemented
# under that name (that source's own veto check was a no-op loop, and the
# file is internally labelled "ELECTRE III"; the harvest audit calls for a
# rewrite against the published ELECTRE I definition rather than a port).
# Concordance index C(a,b): the share of total weight on criteria where a is
# at least as good as b. Discordance index D(a,b): the largest gap on a
# criterion where b beats a, divided by a scale, and 0 when a is at least as
# good as b everywhere. a outranks b when C(a,b) reaches the concordance
# threshold and D(a,b) does not exceed the discordance threshold.
#
# The scale each gap is divided by is `discordance_scale`:
# - "range" (the default): that criterion's observed range across the
#   alternatives. A common generalisation of Roy's rule for criteria on
#   different scales, but adding or removing an alternative can change the
#   discordance between 2 others.
# - "scale": Roy's own rule, the extent of the criterion's scale, given as
#   `scale_extent` (1 value for every criterion, as Roy's 20, or 1 per
#   criterion). Roy (1968, p. 68) divides by the common extent of the scale.
# Roy's kernel of an outranking graph: a set of alternatives none of which
# outranks another, such that every alternative outside it is outranked by one
# inside it. On an acyclic graph the kernel exists and is unique, and is built
# by taking the alternatives with no remaining incoming edge, removing what
# they outrank, and repeating. The set with no incoming edge alone, used
# before, can exclude an alternative that nothing in the set outranks. A graph
# with a cycle may have no kernel or several, so none is reported, and
# `defined` is FALSE.
sframe_electre_kernel <- function(outranking) {
  alts <- rownames(outranking) %||% paste0("A", seq_len(nrow(outranking)))
  n <- nrow(outranking)
  status <- rep("open", n)
  repeat {
    open <- which(status == "open")
    if (length(open) == 0) break
    sources <- open[vapply(open, function(j) {
      !any(outranking[open, j] & open != j)
    }, logical(1))]
    if (length(sources) == 0) {
      return(list(kernel = stats::setNames(rep(FALSE, n), alts), defined = FALSE))
    }
    status[sources] <- "in"
    beaten <- open[vapply(open, function(j) any(outranking[sources, j]), logical(1))]
    status[setdiff(beaten, sources)] <- "out"
  }
  list(kernel = stats::setNames(status == "in", alts), defined = TRUE)
}

sframe_electre_compute <- function(x, weights, criteria_types,
                                   concordance_threshold = 0.7,
                                   discordance_threshold = 0.3,
                                   discordance_scale = c("range", "scale"),
                                   scale_extent = NULL) {
  discordance_scale <- match.arg(discordance_scale)
  n <- nrow(x)
  p <- ncol(x)
  benefit <- criteria_types == "benefit"
  alt_names <- rownames(x) %||% paste0("A", seq_len(n))

  if (identical(discordance_scale, "scale")) {
    problem <- sframe_check_scale_extent(scale_extent, p)
    if (!is.null(problem)) sframe_abort_validation(problem)
    ranges <- rep_len(as.numeric(scale_extent), p)
  } else {
    ranges <- apply(x, 2, function(col) max(col) - min(col))
    ranges[ranges == 0] <- 1
  }

  concordance <- matrix(0, n, n, dimnames = list(alt_names, alt_names))
  discordance <- matrix(0, n, n, dimnames = list(alt_names, alt_names))

  for (i in seq_len(n)) {
    for (k in seq_len(n)) {
      if (i == k) next
      at_least_as_good <- logical(p)
      disagreement <- numeric(p)
      for (j in seq_len(p)) {
        if (benefit[j]) {
          at_least_as_good[j] <- x[i, j] >= x[k, j]
          disagreement[j] <- max(0, x[k, j] - x[i, j]) / ranges[j]
        } else {
          at_least_as_good[j] <- x[i, j] <= x[k, j]
          disagreement[j] <- max(0, x[i, j] - x[k, j]) / ranges[j]
        }
      }
      concordance[i, k] <- sum(weights[at_least_as_good])
      discordance[i, k] <- max(disagreement)
    }
  }

  outranking <- matrix(FALSE, n, n, dimnames = list(alt_names, alt_names))
  outranking[!diag(n) & concordance >= concordance_threshold &
               discordance <= discordance_threshold] <- TRUE
  diag(outranking) <- FALSE

  outrank_count <- rowSums(outranking)
  outranked_count <- colSums(outranking)
  # Best-effort score for the general Score/Rank reporting pattern: net
  # outranking count, matching the harvested source's own convention. This
  # is an approximation, not a total ranking: ELECTRE I's real output is
  # the outranking relation and the kernel below, and two alternatives with
  # the same net count can be genuinely incomparable rather than tied.
  scores <- outrank_count - outranked_count
  names(scores) <- alt_names

  kernel_fit <- sframe_electre_kernel(outranking)
  kernel <- kernel_fit$kernel

  list(
    scores                 = scores,
    ranks                  = rank(-scores, ties.method = "min"),
    concordance            = concordance,
    discordance            = discordance,
    outranking             = outranking,
    outrank_count          = outrank_count,
    outranked_count        = outranked_count,
    kernel                 = kernel,
    kernel_defined         = kernel_fit$defined,
    concordance_threshold  = concordance_threshold,
    discordance_threshold  = discordance_threshold,
    discordance_scale      = discordance_scale,
    scale_extent           = if (identical(discordance_scale, "scale")) ranges else NULL
  )
}

# What a method's page on surveyframe.org says beyond the generic text, read
# by pkgdown/build_method_docs.R and pkgdown/build_test_pages.R.
.sframe_method_notes <- c(
  ahp = paste(
    "AHP's weights are the principal eigenvector of the judgement matrix (T. L. Saaty, 1980). Its",
    "consistency ratio divides the consistency index by the random index for n criteria: 0.58,",
    "0.90, 1.12, 1.24, 1.32, 1.41, 1.45 and 1.49 for n = 3 to 10, the values R. W. Saaty (1987,",
    "p. 171) gives from 500 random reciprocal matrices. Other software, ahpsurvey among them, uses",
    "its own simulated random index values, so ratios can differ by a few per cent. A ratio below",
    "0.10 passes, and a ratio of 0.10 or more is flagged as inconsistent, since R. W. Saaty (1987,",
    "p. 171) asks for the judgements to be revised when the ratio is not less than 0.10. On pp. 165",
    "and 172 the same paper describes 0.10 as a tolerance, so a ratio just above it is a prompt to",
    "look at the judgements again. `cr_filter = TRUE` keeps the matrices below 0.10.",
    "AHP compares at most 10 criteria: R. W. Saaty (1987, p. 172) keeps the elements compared below",
    "10, so that each priority stays above about 10 per cent, and the random index table ends at 10.",
    "SurveyBuilder, Studio and `validate_sframe()` refuse an 11th criterion in an item and say why,",
    "and warn about a research question that brings more than 10 in its options. If a matrix with more",
    "reaches the runner, the weights are reported with the consistency ratio not available and a note."),
  anp = paste(
    "ANP normalises each column of the supermatrix to sum to 1 and takes its limit (Saaty, 1996),",
    "by power iteration when the network is primitive and as the stationary eigenvector when it is",
    "periodic. A reducible network is refused, since its limit depends on where it starts. That",
    "includes a hierarchy written as a supermatrix, with a goal node and alternatives that feed",
    "nothing back: a plain hierarchy goes to AHP."),
  topsis = paste(
    "TOPSIS normalises each criterion by its vector (Euclidean) norm, weights it, and ranks the",
    "alternatives by their relative closeness to the ideal point (Hwang & Yoon, 1981)."),
  vikor = paste(
    "VIKOR ranks by Q, which blends group utility S and individual regret R with v = 0.5 by",
    "default, and checks Opricovic and Tzeng's (2004) 2 acceptance conditions: acceptable",
    "advantage and acceptable stability. A lower Q ranks higher."),
  moora = paste(
    "MOORA's ranking is the ratio system: each criterion divided by its vector norm and weighted,",
    "benefit criteria summed and cost criteria subtracted (Brauers & Zavadskas, 2006). The",
    "reference point method, on the same weighted matrix, is reported beside it as a check."),
  smart = paste(
    "SMART scores each criterion with a linear min-max value function, 0 for the worst and 1 for",
    "the best alternative (a criterion on which all alternatives are equal scores 1), and sums",
    "the weighted values (Edwards, 1977)."),
  waspas = paste(
    "WASPAS normalises a benefit criterion as x / max and a cost criterion as min / x, then blends",
    "the weighted sum and the weighted product with lambda = 0.5 by default (Zavadskas et al., 2012)."),
  promethee = paste(
    "PROMETHEE II uses the usual preference function (type I) by default. The linear function",
    "is type III with a preference threshold alone and type V with an indifference threshold as",
    "well, and the level function is type IV, which gives 1/2 at a gap equal to the preference",
    "threshold (Brans & Vincke, 1985). Both need thresholds declared for every criterion:",
    "surveyframe does not derive them from the data."),
  electre = paste(
    "ELECTRE I divides each criterion's largest gap in the discordance index by that",
    "criterion's observed range across the alternatives, a common generalisation of Roy",
    "(1968) for criteria on different scales. Roy divides by the extent of the scale, one",
    "common value. With the range rule, adding or removing an alternative can change the",
    "discordance between 2 others. Set `discordance_scale = \"scale\"` in the plan options",
    "for Roy's rule, with `scale_extent` (1 number, or 1 per criterion) or, for rated",
    "criteria, each matrix item's declared scale. 2 alternatives with identical scores",
    "outrank each other, so they form a cycle and no kernel is reported. Roy (1968, p. 72)",
    "contracts such circuits into 1 node first, which surveyframe does not.")
)

# A scale_extent for ELECTRE's "scale" discordance rule: positive and finite,
# 1 value or 1 per criterion. Returns an error string, or NULL.
sframe_check_scale_extent <- function(scale_extent, n_criteria) {
  if (is.null(scale_extent)) {
    return(paste0("ELECTRE's \"scale\" discordance rule needs `scale_extent`, ",
                  "the extent of each criterion's scale."))
  }
  ok <- is.numeric(scale_extent) && length(scale_extent) %in% c(1L, n_criteria) &&
    all(is.finite(scale_extent)) && all(scale_extent > 0)
  if (!ok) {
    return(sprintf(paste0("ELECTRE's scale_extent must be positive and finite, ",
                          "either 1 number or 1 per criterion (%d)."), n_criteria))
  }
  NULL
}

# The scale ELECTRE divides discordance by, from the plan options. "range"
# needs nothing. "scale" takes `options$scale_extent`, or else each
# criterion's declared range from the questionnaire (the matrix item's
# choice set, slider limits or rating maximum), and stops when a criterion
# declares none. Returns list(scale, extent) or list(error).
sframe_electre_scale <- function(options, resolved, instrument) {
  scale <- options[["discordance_scale"]] %||% "range"
  if (identical(scale, "range")) return(list(scale = "range", extent = NULL))
  extent <- options[["scale_extent"]]
  n_criteria <- length(resolved$criteria)
  if (is.null(extent)) {
    bounds <- if (identical(resolved$matrix_source, "collected") && !is.null(instrument)) {
      lapply(resolved$criteria, function(id) sframe_item_bounds(instrument, id))
    } else rep(list(NULL), n_criteria)
    none <- resolved$criteria[vapply(bounds, function(b) length(b) != 2 || diff(b) <= 0, logical(1))]
    if (length(none)) {
      return(list(error = sprintf(paste0(
        "ELECTRE's \"scale\" discordance rule needs the extent of each criterion's ",
        "scale. %s no declared minimum and maximum: give `scale_extent` in the ",
        "plan options, or rate each criterion with an item whose scale is declared."),
        if (identical(resolved$matrix_source, "collected"))
          paste0("Criterion ", paste0("'", none, "'", collapse = ", "), sframe_plural(length(none), " has", " have"))
        else "A supplied matrix has")))
    }
    extent <- vapply(bounds, function(b) diff(b), numeric(1))
  }
  problem <- sframe_check_scale_extent(extent, n_criteria)
  if (!is.null(problem)) return(list(error = problem))
  list(scale = "scale", extent = extent)
}

# ---------------------------------------------------------------------------
# PROMETHEE II runner
# ---------------------------------------------------------------------------

sframe_run_promethee <- function(data, roles, options, instrument) {
  resolved <- sframe_resolve_decision_inputs(data, roles, options, instrument,
                                             method = "PROMETHEE II")
  if (!is.null(resolved$error)) {
    return(list(test = "promethee", error = resolved$error))
  }
  checked <- sframe_check_decision_input(resolved$matrix, resolved$weights,
                                         resolved$criteria_types)
  if (!is.null(checked$error)) {
    return(list(test = "promethee", error = checked$error))
  }

  tuning <- sframe_check_decision_tuning("promethee", resolved$options, ncol(checked$matrix))
  if (!is.null(tuning)) return(list(test = "promethee", error = tuning))
  preference_function <- resolved$options[["preference_function"]] %||% "usual"
  thresholds <- resolved$options[["thresholds"]]

  fit <- sframe_promethee_compute(checked$matrix, checked$weights,
                                  checked$criteria_types,
                                  preference_function = preference_function,
                                  thresholds = thresholds)

  alternatives <- resolved$alternatives
  order_by_rank <- order(fit$ranks)
  # The leaving and entering flows and the net flow they give.
  table <- data.frame(
    Alternative = alternatives[order_by_rank],
    pplus       = as.numeric(fit$positive_flow)[order_by_rank],
    pminus      = as.numeric(fit$negative_flow)[order_by_rank],
    phi         = as.numeric(fit$scores)[order_by_rank],
    Rank        = as.integer(fit$ranks)[order_by_rank],
    stringsAsFactors = FALSE
  )
  names(table)[2:4] <- c("\u03c6+", "\u03c6\u2212", "\u03c6")
  table <- sframe_decision_table(table, bounded = c("\u03c6+", "\u03c6\u2212", "\u03c6"))
  labels <- resolved$criterion_labels %||% resolved$criteria
  threshold_text <- if (is.null(thresholds)) "" else paste0(" (",
    paste(vapply(seq_along(thresholds), function(j) {
      t <- thresholds[[j]]
      paste0(sframe_decision_names(labels[j] %||% j), ": p = ", format(t[["preference"]]),
             if (!is.null(t[["indifference"]])) paste0(", q = ", format(t[["indifference"]])) else "")
    }, ""), collapse = "; "), ")")
  # The preference function's type is named under the table as well.
  notes <- c(resolved$notes, checked$note,
             sprintf("Preference function: %s (Brans & Vincke, 1985).", fit$preference_type))
  table_note <- sframe_decision_table_note(paste0(
    "\u03c6+ is the mean preference of an alternative over the others, \u03c6\u2212 the ",
    "mean preference of the others over it, and \u03c6 = \u03c6+ \u2212 \u03c6\u2212, ",
    "higher is better. Preference function: ", fit$preference_type, " for every criterion",
    threshold_text, " (Brans & Vincke, 1985)."), resolved, checked, instrument)

  list(
    test           = "promethee",
    apa            = sprintf(
      paste0("PROMETHEE II ranked %d alternatives on %d criteria using the ",
             "%s preference function%s. %s."),
      length(alternatives), ncol(checked$matrix), fit$preference_type,
      if (is.null(thresholds)) "" else paste0(" with declared thresholds", threshold_text),
      sframe_first_place_text(alternatives, fit$ranks, fit$scores, "a net flow")
    ),
    prompt         = paste0(
      "Report the full ranking, not the winner alone. Net flow near zero ",
      "for several alternatives means the outranking relation barely ",
      "separates them, so state where the weights and any preference ",
      "thresholds came from and check how far the ranking moves when they ",
      "are perturbed."
    ),
    table          = table,
    score_label    = "Net flow (\u03c6)",
    scores         = fit$scores,
    ranks          = fit$ranks,
    alternatives   = alternatives,
    criteria       = resolved$criteria,
    criteria_types = checked$criteria_types,
    weights        = checked$weights,
    weights_source = resolved$weights_source,
    matrix_source  = resolved$matrix_source,
    positive_flow  = fit$positive_flow,
    negative_flow  = fit$negative_flow,
    preference_function = fit$preference_function,
    thresholds     = fit$thresholds,
    criterion_labels = resolved$criterion_labels,
    consistency    = resolved$collected_weights$consistency,
    table_note     = table_note,
    figure_note    = sframe_decision_figure_note(resolved, instrument,
      "The net flow \u03c6, higher is better. Alternatives are ordered by rank, the first at the top."),
    notes          = notes[!vapply(notes, is.null, logical(1))]
  )
}

# ---------------------------------------------------------------------------
# ELECTRE I runner
# ---------------------------------------------------------------------------

sframe_run_electre <- function(data, roles, options, instrument) {
  resolved <- sframe_resolve_decision_inputs(data, roles, options, instrument,
                                             method = "ELECTRE I")
  if (!is.null(resolved$error)) {
    return(list(test = "electre", error = resolved$error))
  }
  checked <- sframe_check_decision_input(resolved$matrix, resolved$weights,
                                         resolved$criteria_types)
  if (!is.null(checked$error)) {
    return(list(test = "electre", error = checked$error))
  }

  # Standard textbook ELECTRE I thresholds. Neither of the two reference
  # sources supplies a directly reusable default: the harvested mcdm source
  # uses a bare concordance threshold of 0.75 alongside a discordance/veto
  # check the harvest audit flagged as a no-op bug, and RMCDA's
  # apply.ELECTRE1() derives both thresholds from the data itself (their
  # mean concordance/discordance), which is a hidden researcher degree of
  # freedom of the same kind the audit already ruled out for PROMETHEE.
  # 0.7 / 0.3 is the commonly taught textbook convention for the
  # concordance/discordance cutoff pair and is used here as an explicit,
  # overridable default.
  tuning <- sframe_check_decision_tuning("electre", resolved$options, ncol(checked$matrix))
  if (!is.null(tuning)) return(list(test = "electre", error = tuning))
  concordance_threshold <- resolved$options[["concordance_threshold"]] %||% 0.7
  discordance_threshold <- resolved$options[["discordance_threshold"]] %||% 0.3
  rule <- sframe_electre_scale(resolved$options, resolved, instrument)
  if (!is.null(rule$error)) return(list(test = "electre", error = rule$error))

  fit <- sframe_electre_compute(checked$matrix, checked$weights,
                                checked$criteria_types,
                                concordance_threshold = concordance_threshold,
                                discordance_threshold = discordance_threshold,
                                discordance_scale = rule$scale,
                                scale_extent = rule$extent)
  rule_text <- if (identical(rule$scale, "scale")) {
    ext <- unique(fit$scale_extent)
    sprintf("Discordance divides each criterion's largest gap by the extent of its scale (%s), as Roy (1968) does.",
            if (length(ext) == 1) format(ext) else paste(format(fit$scale_extent), collapse = ", "))
  } else {
    paste0("Discordance divides each criterion's largest gap by that criterion's observed range across ",
           "the alternatives, a common generalisation of Roy (1968), who divides by the extent of the scale.")
  }

  alternatives <- resolved$alternatives
  order_by_rank <- order(fit$ranks)
  table <- data.frame(
    Alternative      = alternatives[order_by_rank],
    Outranks         = as.integer(fit$outrank_count)[order_by_rank],
    `Outranked by`   = as.integer(fit$outranked_count)[order_by_rank],
    `Net outranking` = as.integer(fit$scores)[order_by_rank],
    `In kernel`      = if (isTRUE(fit$kernel_defined)) ifelse(fit$kernel[order_by_rank], "Yes", "No") else "Undefined",
    Rank             = as.integer(fit$ranks)[order_by_rank],
    stringsAsFactors = FALSE, check.names = FALSE
  )
  table <- sframe_decision_table(table)
  # The kernel listed in a stated order: by net outranking, then as the
  # alternatives were declared.
  kernel_members <- alternatives[order_by_rank][fit$kernel[order_by_rank]]
  # The discordance rule is named under the table as well as in the line.
  notes <- c(resolved$notes, checked$note, rule_text)
  # rule_text is said in the table note's own words, so it is not repeated.
  if (!isTRUE(fit$kernel_defined)) {
    notes <- c(notes, paste0(
      "The outranking relation contains a cycle, so ELECTRE I defines no ",
      "unique kernel for these alternatives, and none is reported. Adjusting ",
      "the thresholds can break the cycle."))
  }

  # An empty outranking relation is a non-result, not a tie for first place.
  # It happens when no alternative clears the concordance threshold against
  # any other, which gets more likely as the criterion count rises: on a 9
  # by 9 problem at the default 0.70 and 0.30 every score comes back 0 and
  # every alternative ranks 1. Left unsaid, the table reads as "all 9
  # alternatives are jointly best" and the APA sentence reports a kernel
  # containing everything, both of which sound like findings.
  if (all(fit$outrank_count == 0) && all(fit$outranked_count == 0)) {
    notes <- c(notes, paste0(
      "No alternative outranked any other at concordance ",
      sprintf("%.2f", concordance_threshold), " and discordance ",
      sprintf("%.2f", discordance_threshold),
      ", so ELECTRE I did not separate these alternatives at all. The equal ",
      "ranks below are an absence of evidence rather than a tie for first ",
      "place. Report it as a non-result, or re-run with thresholds declared ",
      "for this problem: a concordance cutoff that suits 4 criteria is often ",
      "unreachable with 9."
    ))
  }

  list(
    test           = "electre",
    apa            = paste0(
      sprintf(paste0("ELECTRE I built the outranking relation for %d alternatives ",
                     "on %d criteria (concordance threshold %.2f, discordance ",
                     "threshold %.2f). "),
              length(alternatives), ncol(checked$matrix), concordance_threshold,
              discordance_threshold),
      if (isTRUE(fit$kernel_defined)) {
        sprintf("The kernel contains %s, listed by net outranking count: %s.",
                sframe_count_noun(length(kernel_members), "alternative"),
                sframe_and_list(sframe_decision_names(kernel_members)))
      } else {
        "The relation contains a cycle, so no unique kernel is defined."
      },
      " ", rule_text
    ),
    discordance_scale = fit$discordance_scale,
    scale_extent   = fit$scale_extent,
    kernel_defined = isTRUE(fit$kernel_defined),
    prompt         = paste0(
      "ELECTRE I does not always produce a strict total ranking: two ",
      "alternatives can be genuinely incomparable rather than tied, so ",
      "report the outranking relation and the kernel set, not the Rank ",
      "column alone. Check how the kernel changes when the concordance ",
      "and discordance thresholds are perturbed, and state where the ",
      "weights came from."
    ),
    table          = table,
    score_label    = "Net outranking count",
    scores         = fit$scores,
    ranks          = fit$ranks,
    alternatives   = alternatives,
    criteria       = resolved$criteria,
    criteria_types = checked$criteria_types,
    weights        = checked$weights,
    weights_source = resolved$weights_source,
    matrix_source  = resolved$matrix_source,
    concordance    = fit$concordance,
    discordance    = fit$discordance,
    outranking     = fit$outranking,
    kernel         = fit$kernel,
    concordance_threshold = concordance_threshold,
    discordance_threshold = discordance_threshold,
    criterion_labels = resolved$criterion_labels,
    consistency    = resolved$collected_weights$consistency,
    table_note     = sframe_decision_table_note(paste0(sprintf(paste0(
      "An alternative outranks another when the concordance is at least %s and the ",
      "discordance at most %s (Roy, 1968). Net outranking is the number of alternatives it ",
      "outranks less the number that outrank it. The kernel is the set of alternatives no ",
      "kernel member outranks, from which every alternative outside it is outranked. "),
      formatC(concordance_threshold, format = "f", digits = 2),
      formatC(discordance_threshold, format = "f", digits = 2)), rule_text,
      " The concordance and discordance of every pair are in the next table."),
      resolved, checked, instrument,
      extra = setdiff(unlist(notes), c(unlist(resolved$notes), checked$note, rule_text))),
    figure_note    = sframe_decision_figure_note(resolved, instrument, paste0(
      "An arrow runs from an alternative to each alternative it outranks. Filled points are ",
      "the kernel, open points lie outside it.")),
    notes          = notes[!vapply(notes, is.null, logical(1))]
  )
}
