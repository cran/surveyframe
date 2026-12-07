# analysis_plan.R
# Functions for running pre-planned research-question-driven analyses
# and generating APA-formatted results with interpretation prompts.

# ---------------------------------------------------------------------------
# Citation library
# ---------------------------------------------------------------------------

.sframe_citations <- list(
  field_2018 = list(
    key  = "field_2018",
    apa  = "Field, A. (2018). *Discovering statistics using IBM SPSS statistics* (5th ed.). SAGE.",
    use  = c("chi_square", "fisher_exact", "t_test_ind", "t_test_pair",
             "anova_one", "correlation_pearson", "regression_linear")
  ),
  cohen_1988 = list(
    key  = "cohen_1988",
    apa  = "Cohen, J. (1988). *Statistical power analysis for the behavioral sciences* (2nd ed.). Lawrence Erlbaum.",
    use  = c("chi_square", "fisher_exact", "t_test_ind", "mann_whitney", "anova_one",
             "t_test_pair", "correlation_pearson", "correlation_spearman",
             "correlation_kendall", "partial_correlation", "kruskal_wallis",
             "wilcoxon_pair", "anova_two", "ancova", "repeated_anova")
  ),
  fisher_1925 = list(
    key = "fisher_1925",
    apa = "Fisher, R. A. (1925). *Statistical methods for research workers*. Oliver & Boyd.",
    use = c("anova_one", "anova_two", "ancova", "repeated_anova", "t_test_pair")
  ),
  shapiro_1965 = list(
    key = "shapiro_1965",
    apa = "Shapiro, S. S., & Wilk, M. B. (1965). An analysis of variance test for normality. *Biometrika*, *52*(3-4), 591-611.",
    use = c("anova_one", "anova_two", "ancova", "t_test_pair", "wilcoxon_pair")
  ),
  mann_1947 = list(
    key  = "mann_1947",
    apa  = "Mann, H. B., & Whitney, D. R. (1947). On a test of whether one of two random variables is stochastically larger than the other. *Annals of Mathematical Statistics*, *18*(1), 50-60.",
    use  = "mann_whitney"
  ),
  kruskal_1952 = list(
    key  = "kruskal_1952",
    apa  = "Kruskal, W. H., & Wallis, W. A. (1952). Use of ranks in one-criterion variance analysis. *Journal of the American Statistical Association*, *47*(260), 583-621.",
    use  = "kruskal_wallis"
  ),
  spearman_1904 = list(
    key  = "spearman_1904",
    apa  = "Spearman, C. (1904). The proof and measurement of association between two things. *The American Journal of Psychology*, *15*(1), 72-101.",
    use  = "correlation_spearman"
  ),
  kendall_1938 = list(
    key = "kendall_1938",
    apa = "Kendall, M. G. (1938). A new measure of rank correlation. *Biometrika*, *30*(1/2), 81-93.",
    use = "correlation_kendall"
  ),
  cronbach_1951 = list(
    key  = "cronbach_1951",
    apa  = "Cronbach, L. J. (1951). Coefficient alpha and the internal structure of tests. *Psychometrika*, *16*(3), 297-334.",
    use  = c("reliability_alpha", "reliability_omega")
  ),
  # Cited by the validity block of Reliability and validity, not by a method.
  fornell_1981 = list(
    key  = "fornell_1981",
    apa  = "Fornell, C., & Larcker, D. F. (1981). Evaluating structural equation models with unobservable variables and measurement error. *Journal of Marketing Research*, *18*(1), 39-50. https://doi.org/10.1177/002224378101800104",
    use  = "scale_validity"
  ),
  henseler_2015 = list(
    key  = "henseler_2015",
    apa  = "Henseler, J., Ringle, C. M., & Sarstedt, M. (2015). A new criterion for assessing discriminant validity in variance-based structural equation modeling. *Journal of the Academy of Marketing Science*, *43*(1), 115-135. https://doi.org/10.1007/s11747-014-0403-8",
    use  = "scale_validity"
  ),
  hair_2019 = list(
    key  = "hair_2019",
    apa  = "Hair, J. F., Black, W. C., Babin, B. J., & Anderson, R. E. (2019). *Multivariate data analysis* (8th ed.). Cengage.",
    use  = "scale_validity"
  ),
  mcdonald_1999 = list(
    key  = "mcdonald_1999",
    apa  = "McDonald, R. P. (1999). *Test theory: A unified treatment*. Lawrence Erlbaum.",
    use  = "reliability_omega"
  ),
  hosmer_2013 = list(
    key  = "hosmer_2013",
    apa  = "Hosmer, D. W., Lemeshow, S., & Sturdivant, R. X. (2013). *Applied logistic regression* (3rd ed.). Wiley.",
    use  = c("regression_logistic_binary", "regression_logistic_ordinal",
             "regression_logistic_multinomial", "firth_logistic")
  ),
  firth_1993 = list(
    key  = "firth_1993",
    apa  = "Firth, D. (1993). Bias reduction of maximum likelihood estimates. *Biometrika*, *80*(1), 27-38.",
    use  = "firth_logistic"
  ),
  heinze_2002 = list(
    key  = "heinze_2002",
    apa  = "Heinze, G., & Schemper, M. (2002). A solution to the problem of separation in logistic regression. *Statistics in Medicine*, *21*(16), 2409-2419.",
    use  = "firth_logistic"
  ),
  hwang_1981 = list(
    key  = "hwang_1981",
    apa  = "Hwang, C.-L., & Yoon, K. (1981). *Multiple attribute decision making: Methods and applications*. Springer.",
    use  = "topsis"
  ),
  saaty_1980 = list(
    key  = "saaty_1980",
    apa  = "Saaty, T. L. (1980). *The analytic hierarchy process*. McGraw-Hill.",
    use  = "ahp"
  ),
  # The source of the random index table (p. 171), the CR < 0.10 rule
  # (p. 171) and the advice to compare fewer than 10 elements (p. 172).
  # The author is R. W. Saaty.
  saaty_1987 = list(
    key  = "saaty_1987",
    apa  = "Saaty, R. W. (1987). The analytic hierarchy process: What it is and how it is used. *Mathematical Modelling*, *9*(3-5), 161-176. https://doi.org/10.1016/0270-0255(87)90473-8",
    use  = "ahp"
  ),
  # The 8 remaining decision methods. Every entry below was checked against
  # the publication record on 2026-07-31 rather than carried over from the
  # harvest audit's draft strings. That check produced one correction: ELECTRE
  # is volume 2 issue 1, not the "2(8)" the audit recorded. Numdam's scan of
  # the original journal is RO_1968__2_1_57_0.
  saaty_1996 = list(
    key  = "saaty_1996",
    apa  = "Saaty, T. L. (1996). *Decision making with dependence and feedback: The analytic network process*. RWS Publications.",
    use  = "anp"
  ),
  # DEMATEL has no single canonical publication. It was developed as a
  # programme at the Battelle Geneva Research Centre between 1972 and 1976
  # across at least 4 grey-literature reports, and secondary sources disagree
  # over which to cite and even over the author order. None can be sighted,
  # and an unverified reference must not be cited as though it were checked,
  # so the originating report is given for provenance and paired with a
  # peer-reviewed review a reader can actually obtain.
  gabus_1972 = list(
    key  = "gabus_1972",
    apa  = "Gabus, A., & Fontela, E. (1972). *World problems, an invitation to further thought within the framework of DEMATEL*. Battelle Geneva Research Centre.",
    use  = "dematel"
  ),
  si_2018 = list(
    key  = "si_2018",
    apa  = "Si, S.-L., You, X.-Y., Liu, H.-C., & Zhang, P. (2018). DEMATEL technique: A systematic review of the state-of-the-art literature on methodologies and applications. *Mathematical Problems in Engineering*, *2018*, 3696457. https://doi.org/10.1155/2018/3696457",
    use  = "dematel"
  ),
  opricovic_2004 = list(
    key  = "opricovic_2004",
    apa  = "Opricovic, S., & Tzeng, G.-H. (2004). Compromise solution by MCDM methods: A comparative analysis of VIKOR and TOPSIS. *European Journal of Operational Research*, *156*(2), 445-455. https://doi.org/10.1016/S0377-2217(03)00020-1",
    use  = "vikor"
  ),
  brauers_2006 = list(
    key  = "brauers_2006",
    apa  = "Brauers, W. K. M., & Zavadskas, E. K. (2006). The MOORA method and its application to privatization in a transition economy. *Control and Cybernetics*, *35*(2), 445-469.",
    use  = "moora"
  ),
  edwards_1977 = list(
    key  = "edwards_1977",
    apa  = "Edwards, W. (1977). How to use multiattribute utility measurement for social decisionmaking. *IEEE Transactions on Systems, Man, and Cybernetics*, *7*(5), 326-340. https://doi.org/10.1109/TSMC.1977.4309720",
    use  = "smart"
  ),
  zavadskas_2012 = list(
    key  = "zavadskas_2012",
    apa  = "Zavadskas, E. K., Turskis, Z., Antucheviciene, J., & Zakarevicius, A. (2012). Optimization of weighted aggregated sum product assessment. *Elektronika ir Elektrotechnika*, *122*(6), 3-6. https://doi.org/10.5755/j01.eee.122.6.1810",
    use  = "waspas"
  ),
  brans_1985 = list(
    key  = "brans_1985",
    apa  = "Brans, J. P., & Vincke, Ph. (1985). A preference ranking organisation method (The PROMETHEE method for multiple criteria decision-making). *Management Science*, *31*(6), 647-656. https://doi.org/10.1287/mnsc.31.6.647",
    use  = "promethee"
  ),
  hu_2004 = list(
    key  = "hu_2004",
    apa  = "Hu, M., & Liu, B. (2004). Mining and summarizing customer reviews. *Proceedings of the Tenth ACM SIGKDD International Conference on Knowledge Discovery and Data Mining*, 168-177. https://doi.org/10.1145/1014052.1014073",
    use  = "tidy_sentiment"
  ),
  roy_1968 = list(
    key  = "roy_1968",
    apa  = "Roy, B. (1968). Classement et choix en presence de points de vue multiples (la methode ELECTRE). *Revue Francaise d'Informatique et de Recherche Operationnelle*, *2*(1), 57-75. https://www.numdam.org/item/RO_1968__2_1_57_0/",
    use  = "electre"
  ),
  macKinnon_2008 = list(
    key = "mackinnon_2008",
    apa = "MacKinnon, D. P. (2008). *Introduction to statistical mediation analysis*. Lawrence Erlbaum.",
    use = "mediation"
  ),
  aiken_1991 = list(
    key = "aiken_1991",
    apa = "Aiken, L. S., & West, S. G. (1991). *Multiple regression: Testing and interpreting interactions*. SAGE.",
    use = "moderation"
  ),
  blondel_2008 = list(
    key  = "blondel_2008",
    apa  = "Blondel, V. D., Guillaume, J.-L., Lambiotte, R., & Lefebvre, E. (2008). Fast unfolding of communities in large networks. *Journal of Statistical Mechanics: Theory and Experiment*, *2008*(10), P10008. https://doi.org/10.1088/1742-5468/2008/10/P10008",
    use  = "co_occurrence_network"
  ),
  fruchterman_1991 = list(
    key  = "fruchterman_1991",
    apa  = "Fruchterman, T. M. J., & Reingold, E. M. (1991). Graph drawing by force-directed placement. *Software: Practice and Experience*, *21*(11), 1129-1164. https://doi.org/10.1002/spe.4380211102",
    use  = "co_occurrence_network"
  ),
  r_core = list(
    key  = "r_core",
    apa  = "R Core Team. ({r_year}). *R: A language and environment for statistical computing*. R Foundation for Statistical Computing.",
    use  = "all"
  ),
  surveyframe = list(
    key  = "surveyframe",
    apa  = "Sharafuddin, M. A. ({year}). *surveyframe: Design, Plan, Seal and Report Questionnaire Studies* (Version {version}) [Computer software]. https://doi.org/10.32614/CRAN.package.surveyframe",
    use  = "all"
  )
)

sframe_citations_for_test <- function(test) {
  citations <- .sframe_citations
  matching <- Filter(function(cit) {
    "all" %in% cit$use || test %in% cit$use
  }, citations)
  # Fill the templates from the installed package and the running R, so the
  # version and the years never go stale on a release bump or a new year.
  ver <- tryCatch(as.character(utils::packageVersion("surveyframe")),
                  error = function(e) "0.3.2")
  fill <- c("{version}" = ver, "{year}" = .sframe_release_year(),
            "{r_year}" = R.version$year)
  lapply(matching, function(cit) {
    apa <- cit$apa
    for (k in names(fill)) apa <- gsub(k, fill[[k]], apa, fixed = TRUE)
    apa
  })
}

# The year this build of surveyframe was released: CRAN's publication date,
# else the date the tarball was built, else today for a source load.
.sframe_release_year <- function() {
  desc <- tryCatch(utils::packageDescription("surveyframe"),
                   error = function(e) list())
  for (field in c("Date/Publication", "Packaged", "Date")) {
    value <- desc[[field]]
    if (!is.null(value) && !is.na(value) &&
        grepl("^[0-9]{4}-", value)) return(substr(value, 1L, 4L))
  }
  format(Sys.Date(), "%Y")
}

# ---------------------------------------------------------------------------
# Effect size helpers
# ---------------------------------------------------------------------------

sframe_cohens_d <- function(x, y) {
  nx <- length(x[!is.na(x)])
  ny <- length(y[!is.na(y)])
  if (nx < 2 || ny < 2) return(NA_real_)
  pooled_sd <- sqrt(((nx - 1) * stats::var(x, na.rm = TRUE) +
                     (ny - 1) * stats::var(y, na.rm = TRUE)) / (nx + ny - 2))
  if (pooled_sd == 0) return(NA_real_)
  # Signed, first group minus second. Size labels read the magnitude.
  (mean(x, na.rm = TRUE) - mean(y, na.rm = TRUE)) / pooled_sd
}

# The 2 (or more) groups of a grouping column in their declared order: the
# codes of the item's choice set as the instrument lists them, then factor
# levels, then sorted values. Never row order, so re-sorting the responses
# cannot flip the sign of a test. Values the choice set does not list follow
# its codes, numbers in numeric order and other text in radix (code point)
# order, which no session locale changes. With no instrument given,
# the one the plan runner set around the block is used.
sframe_group_order <- function(x, instrument = .sframe_text_label_env$instrument,
                               group_col = NULL) {
  present <- x[!is.na(x)]
  if (is.factor(present)) present <- as.character(droplevels(present))
  values <- unique(present)
  shown <- as.character(values)
  declared <- if (!is.null(group_col)) {
    names(sframe_item_value_labels(instrument, group_col))
  } else character(0)
  if (length(declared) == 0 && is.factor(x)) declared <- levels(x)
  first <- declared[declared %in% shown]
  rest <- values[!shown %in% declared]
  as_num <- suppressWarnings(as.numeric(as.character(rest)))
  rest <- if (length(rest) && !anyNA(as_num)) rest[order(as_num)]
          else sort(rest, method = "radix")
  c(values[match(first, shown)], rest)
}

# A block's seed: the plan seed plus a polynomial hash of the block id, both
# modulo 2^31 - 1, so it is a valid integer seed, the same in every session
# and for every order of the plan's blocks.
sframe_block_seed <- function(seed, id) {
  m <- 2147483647
  h <- 0
  for (code in utf8ToInt(enc2utf8(as.character(id %||% "")[1]))) h <- (h * 31 + code) %% m
  as.integer((as.numeric(seed) %% m + h) %% m)
}

# The significance level a result's sentence compares p with: options$alpha,
# else the alpha of the block being run, else .05. Only the t test and the
# one-way ANOVA read the block's alpha, and the other sentences compared p
# with a fixed .05, so a block declaring alpha .001 called p = .014
# significant.
sframe_alpha <- function(options = list()) {
  a <- options$alpha %||% .sframe_text_label_env$alpha %||% 0.05
  if (!is.numeric(a) || length(a) != 1 || !is.finite(a) || a <= 0 || a >= 1) 0.05 else a
}

# The advisory for an inferential result from fewer than 30 cases, or NULL.
# A parametric method is pointed to its small-sample alternative. A method
# already suited to small samples (exact, rank-based or penalised) is named
# as suited, with the caution that power is low. Before 0.4.3 no result
# carried an advisory at all, so a block of 18 cases said nothing.
sframe_result_small_sample_advisory <- function(result) {
  test <- as.character(result$test %||% "")[1]
  alternative <- c(
    t_test_ind = "the Mann-Whitney U test",
    t_test_pair = "the Wilcoxon signed-rank test",
    anova_one = "the Kruskal-Wallis test",
    repeated_anova = "the Friedman test",
    correlation_pearson = "Spearman's rho or Kendall's tau",
    crosstab = "Fisher's exact test",
    chi_square = "Fisher's exact test",
    regression_logistic_binary = "Firth's penalised logistic regression",
    regression_linear = "bootstrap confidence intervals for the coefficients",
    anova_two = "bootstrap confidence intervals, after checking the residuals",
    ancova = "bootstrap confidence intervals, after checking the residuals",
    regression_logistic_ordinal = "merging sparse outcome categories",
    regression_logistic_multinomial = "merging sparse outcome categories")
  suited <- c(
    mann_whitney = "The Mann-Whitney U test", wilcoxon_pair = "The Wilcoxon signed-rank test",
    kruskal_wallis = "The Kruskal-Wallis test", friedman = "The Friedman test",
    fisher_exact = "Fisher's exact test", mcnemar = "McNemar's test",
    correlation_spearman = "Spearman's rho", correlation_kendall = "Kendall's tau",
    firth_logistic = "Firth's penalised logistic regression")
  if (!test %in% c(names(alternative), names(suited))) return(NULL)
  n <- if (is.numeric(result$n1) && is.numeric(result$n2)) {
    result$n1 + result$n2
  } else if (is.numeric(result$n) && length(result$n) >= 1) {
    max(result$n, na.rm = TRUE)
  } else NA_real_
  if (length(n) != 1 || !is.finite(n) || n >= 30) return(NULL)
  if (test %in% names(alternative)) {
    sprintf(paste0("Small sample (N = %d): the p value of this %s rests on ",
                   "large-sample assumptions, so check it against %s."),
            as.integer(n), sframe_method_label(test), alternative[[test]])
  } else {
    sprintf(paste0("Small sample (N = %d): %s suits a sample this size, and ",
                   "its power is low, so read the effect size and its ",
                   "interval beside the p value."),
            as.integer(n), suited[[test]])
  }
}

# ", higher in <group>" for a signed two-group effect, empty when the effect
# is zero or missing, or when p is not below alpha: a difference that is not
# significant has no direction to report.
sframe_higher_group <- function(effect, groups, p = NA_real_, alpha = sframe_alpha()) {
  if (is.na(effect) || effect == 0 || length(groups) < 2) return("")
  if (is.na(p) || p >= alpha) return("")
  paste0(", higher in ", if (effect > 0) groups[1] else groups[2])
}

# The two groups' (or measures') central values for a two-group sentence, as
# APA 7 writes them: "A (M = 3.40, SD = 0.90)". When the result is
# significant, the higher one is named first, ", higher in A (M = ...) than
# B (M = ...)". Otherwise both are given in their own order with no
# direction, "; A (M = ...), B (M = ...)". symbol is "M" or "Mdn", and
# sds, when given, adds each group's SD.
sframe_group_values <- function(effect, groups, values, p = NA_real_,
                                alpha = sframe_alpha(), symbol = "M", sds = NULL) {
  if (length(groups) < 2 || length(values) < 2) return("")
  num <- function(v) sframe_apa_number(v, 2, count = FALSE)
  part <- vapply(1:2, function(k) {
    if (!is.finite(values[k])) return(groups[k])
    stat <- sprintf("%s = %s", symbol, num(values[k]))
    if (!is.null(sds) && length(sds) >= k && is.finite(sds[k])) {
      stat <- sprintf("%s, SD = %s", stat, num(sds[k]))
    }
    sprintf("%s (%s)", groups[k], stat)
  }, character(1))
  higher <- sframe_higher_group(effect, groups, p, alpha)
  if (nzchar(higher)) {
    first <- if (effect > 0) 1L else 2L
    return(sprintf(", higher in %s than %s", part[first], part[3L - first]))
  }
  sprintf("; %s, %s", part[1], part[2])
}

# A paired measure as the "higher in" phrase names it: its label when that is
# short (40 characters or fewer), otherwise its column name in words ("confidence_after" reads
# "confidence after"). A paired line quoted a whole question, as in 'higher
# in "After the training, how confident are you applying this skill? (0 to
# 100)"'.
sframe_short_var <- function(id) {
  lab <- sframe_text_var(id)
  vapply(seq_along(id), function(k) {
    l <- lab[k]
    plain <- gsub('^"|"$', "", l)
    if (!is.na(l) && nchar(plain) <= 40) return(l)
    gsub("_+", " ", id[k])
  }, character(1))
}

sframe_effect_label <- function(d, type = "d") {
  if (is.na(d)) return("could not be computed")
  d <- abs(d)
  if (type == "d") {
    if (d < 0.2) return("negligible")
    if (d < 0.5) return("small")
    if (d < 0.8) return("medium")
    return("large")
  }
  if (type == "r") {
    if (d < 0.1) return("negligible")
    if (d < 0.3) return("small")
    if (d < 0.5) return("medium")
    return("large")
  }
  if (type == "eta2") {
    if (d < 0.01) return("negligible")
    if (d < 0.06) return("small")
    if (d < 0.14) return("medium")
    return("large")
  }
  "unknown"
}

# APA 7 asks for no leading zero on a statistic that cannot exceed 1, and p is
# one of those, so "= 0.032" becomes "= .032". 3 decimals for an exact p is
# within the guide's 2-or-3. A p of exactly 1 keeps its digit, since there is
# no leading zero to drop.
sframe_p_string <- function(p) {
  if (is.na(p)) return("= NA")
  if (p < .001) return("< .001")
  # APA 7: above .999 is written > .999, since "= 1.000" claims certainty
  if (p > .999) return("> .999")
  sprintf("= %s", sframe_p_digits(p))
}

# A p value's digits with no leading zero: 3 decimals, or as many as it takes
# (up to 6) to stay below the alpha in force when 3 would round up to it, so
# .04996 beside "significant" no longer reads .050.
sframe_p_digits <- function(p, alpha = sframe_alpha()) {
  out <- formatC(p, digits = 3, format = "f")
  if (is.finite(p) && p < alpha && as.numeric(out) >= alpha) {
    for (d in 4:6) {
      out <- formatC(p, digits = d, format = "f")
      if (as.numeric(out) < alpha) break
    }
  }
  sub("^0\\.", ".", out)
}

# ---------------------------------------------------------------------------
# Individual test runners
# ---------------------------------------------------------------------------

# One weight check for every weighted method. `w` is the weight
# column and `column` its name. A negative, non-finite or non-numeric weight,
# or a usable total of zero, is an `error` string for the block. A missing
# (NA or blank) weight drops its row: `keep` marks the rows to use, `dropped`
# counts the rest and `note` says so.
sframe_check_weights <- function(w, column) {
  raw <- trimws(as.character(w))
  w <- sframe_num(w)
  missing <- is.na(raw) | !nzchar(raw)
  bad <- !missing & (is.na(w) | !is.finite(w) | w < 0)
  keep <- !missing
  out <- list(error = NULL, keep = keep, dropped = sum(missing), note = NULL)
  if (any(bad)) {
    out$error <- sprintf(
      "The weight column '%s' has %s. Weights must be finite numbers of zero or more.",
      column, sframe_count_noun(sum(bad), "negative, non-finite or non-numeric value"))
    return(out)
  }
  if (sum(w[keep]) <= 0) {
    out$error <- sprintf("The weights in '%s' sum to zero, so no weighted result can be computed.",
                         column)
    return(out)
  }
  if (out$dropped > 0) {
    out$note <- sprintf("%s with a missing weight in '%s' %s dropped.",
                        sframe_count_noun(out$dropped, "row"), column,
                        if (out$dropped == 1) "was" else "were")
  }
  out
}

# Checks the weight column of `data` when one is named and present. Returns
# the usable data with the check, or an error to hand back as the block error.
sframe_apply_weights <- function(data, weights) {
  if (is.null(weights) || is.na(weights) || !nzchar(weights)) {
    return(list(data = data, dropped = 0L, note = NULL, error = NULL))
  }
  # A named weight the responses lack used to be skipped, which gave an
  # unweighted result under a weighted plan.
  if (!weights %in% colnames(data)) {
    return(list(data = data, dropped = 0L, note = NULL, error = sprintf(
      "The weight column '%s' is not in the responses. Add it, read with read_responses(meta_cols = \"%s\"), or remove the weights role.",
      weights, weights)))
  }
  chk <- sframe_check_weights(data[[weights]], weights)
  list(data = data[chk$keep, , drop = FALSE], dropped = chk$dropped,
       note = chk$note, error = chk$error)
}

# One frequency table per variable. A block may name 1 variable or more,
# through `variable` or `variables`. With an instrument, each row shows the
# label from the item's own choice set and keeps the stored code in `Code`,
# and a declared choice nobody picked appears with a count of 0.
sframe_run_frequency <- function(data, vars, weights = NULL, instrument = NULL) {
  data <- sframe_analysis_frame(data)
  vars <- unique(as.character(vars[!is.na(vars) & nzchar(vars)]))
  if (length(vars) == 0) {
    return(list(test = "frequency",
                error = "Frequency table needs at least one variable."))
  }
  err <- sframe_require_columns(data, c(vars, weights), "Frequency table")
  if (!is.null(err)) return(list(test = "frequency", error = err))
  usable <- sframe_apply_weights(data, weights)
  if (!is.null(usable$error)) return(list(test = "frequency", error = usable$error))
  data <- usable$data
  parts <- lapply(vars, function(col) {
    sframe_frequency_one(data, col, weights, instrument)
  })
  names(parts) <- vars
  if (length(parts) == 1) {
    one <- parts[[1]]
    one$test <- "frequency"
    one$weights_dropped <- usable$dropped
    if (!is.null(usable$note)) {
      one$note <- usable$note
      one$apa <- paste(one$apa, usable$note)
    }
    return(one)
  }
  stacked <- do.call(rbind, lapply(vars, function(col) {
    tb <- parts[[col]]$table
    cbind(data.frame(Variable = col, stringsAsFactors = FALSE), tb)
  }))
  rownames(stacked) <- NULL
  out <- list(
    test     = "frequency",
    variable = vars,
    weights  = weights,
    weights_dropped = usable$dropped,
    n        = vapply(parts, function(p) p$n, integer(1)),
    tables   = parts,
    table    = stacked,
    apa      = paste(vapply(vars, function(col) {
      sframe_frequency_sentence(col, parts[[col]]$n, parts[[col]]$missing)
    }, character(1)), collapse = " "),
    prompt   = "Describe each distribution. Note any dominant category and whether the distribution was expected."
  )
  if (!is.null(usable$note)) {
    out$note <- usable$note
    out$apa <- paste(out$apa, usable$note)
  }
  out
}

# "Frequency distribution for "Region" (N = 72, 18 missing)." N is the
# number who answered, the denominator of every percentage.
sframe_frequency_sentence <- function(col, answered, missing) {
  sprintf("Frequency distribution for %s (N = %d%s).", sframe_text_var(col),
          as.integer(answered),
          if (missing > 0) paste0(", ", missing, " missing") else "")
}

sframe_frequency_one <- function(data, col, weights = NULL, instrument = NULL) {
  vals <- data[[col]]
  if (is.factor(vals)) vals <- as.character(vals)
  # Empty strings are non-responses (a collected sheet stores "" for items a
  # respondent never saw); count them as missing, not as a category.
  vals[!is.na(vals) & vals == ""] <- NA
  codes <- ifelse(is.na(vals), NA_character_, as.character(vals))
  value_labels <- sframe_item_value_labels(instrument, col)
  if (length(value_labels) > 0) {
    # Declared order, then any code the choice set does not list, then missing
    lev <- c(names(value_labels),
             sort(setdiff(unique(codes[!is.na(codes)]), names(value_labels)),
                  method = "radix"))
    tbl <- table(factor(codes, levels = lev), useNA = "ifany")
  } else {
    tbl <- sort(table(codes, useNA = "ifany"), decreasing = TRUE)
    # The missing row goes last, below every answer, as when an order is
    # declared, so the cumulative percent runs down the answers unbroken.
    tbl <- tbl[c(which(!is.na(names(tbl))), which(is.na(names(tbl))))]
  }
  code_col <- names(tbl)
  shown <- ifelse(!is.na(code_col) & code_col %in% names(value_labels),
                  unname(value_labels[code_col]), code_col)
  # Percent of those who answered (valid percent), the denominator of the
  # weighted table and of a descriptives block's counts. It was of every row,
  # missing included, so North was 28.9% here and 36.1% beside it with every
  # weight 1, and the sentence gave N = 90 where 72 answered. The
  # missing row keeps its count and has no percentage.
  answered <- sum(tbl[!is.na(names(tbl))])
  missing <- sum(tbl[is.na(names(tbl))])
  pct <- if (answered > 0) round(as.numeric(tbl) / answered * 100, 1) else rep(NA_real_, length(tbl))
  pct[is.na(names(tbl))] <- NA_real_
  # The running total of the valid percent, down the categories in their
  # declared order (or by frequency when no order is declared), as SPSS and
  # jamovi print it. The missing row has none.
  cum <- rep(NA_real_, length(tbl))
  ok <- !is.na(names(tbl))
  if (answered > 0) cum[ok] <- round(cumsum(as.numeric(tbl)[ok]) / answered * 100, 1)
  weighted <- NULL
  if (!is.null(weights) && nzchar(weights) && weights %in% colnames(data)) {
    w <- sframe_num((data[[weights]]))
    weighted <- stats::aggregate(
      w,
      by = list(Value = codes),
      FUN = sum,
      na.rm = TRUE
    )
    names(weighted)[names(weighted) == "x"] <- "Weighted_Frequency"
    weighted$Weighted_Percent <- if (sum(weighted$Weighted_Frequency, na.rm = TRUE) > 0) {
      round(weighted$Weighted_Frequency / sum(weighted$Weighted_Frequency, na.rm = TRUE) * 100, 1)
    } else {
      NA_real_
    }
    if (length(value_labels) > 0) {
      weighted$Code <- weighted$Value
      hit <- weighted$Value %in% names(value_labels)
      weighted$Value[hit] <- unname(value_labels[weighted$Value[hit]])
    }
  }
  list(
    test      = "frequency",
    variable  = col,
    weights   = weights,
    n         = sum(!is.na(codes)),
    table     = data.frame(
      Value     = shown,
      Code      = code_col,
      Frequency = as.integer(tbl),
      Percent   = pct,
      `Cumulative percent` = cum,
      stringsAsFactors = FALSE, check.names = FALSE
    ),
    weighted_table = weighted,
    missing   = missing,
    apa       = sframe_frequency_sentence(col, answered, missing),
    prompt    = "Describe the distribution. Note any dominant category and whether the distribution was expected."
  )
}


# Counts with a Total row and column, and the percentages over the chosen
# denominator. Each percentage margin describes its own
# denominator: the Total row of row percentages is the column distribution,
# and the Total column of column percentages is the row distribution. The
# first column holds the row levels, then a column per column level and Total.
sframe_crosstab_margins <- function(tbl, row_var, percent = NULL) {
  frame <- function(m) {
    out <- data.frame(level = rownames(m), check.names = FALSE, stringsAsFactors = FALSE)
    names(out) <- row_var
    for (j in colnames(m)) out[[j]] <- as.numeric(m[, j])
    out
  }
  m <- unclass(tbl)
  counts <- stats::addmargins(tbl)
  dimnames(counts) <- list(c(rownames(m), "Total"), c(colnames(m), "Total"))
  nr <- nrow(m); nc <- ncol(m)
  pct <- NULL
  if (!is.null(percent)) {
    full <- matrix(NA_real_, nr + 1, nc + 1, dimnames = dimnames(counts))
    n <- sum(m)
    if (identical(percent, "row")) {
      full[seq_len(nr), seq_len(nc)] <- prop.table(tbl, 1) * 100
      full[seq_len(nr), nc + 1] <- 100
      full[nr + 1, seq_len(nc)] <- prop.table(margin.table(tbl, 2)) * 100
      full[nr + 1, nc + 1] <- 100
    } else if (identical(percent, "column")) {
      full[seq_len(nr), seq_len(nc)] <- prop.table(tbl, 2) * 100
      full[nr + 1, seq_len(nc)] <- 100
      full[seq_len(nr), nc + 1] <- prop.table(margin.table(tbl, 1)) * 100
      full[nr + 1, nc + 1] <- 100
    } else {
      full[] <- unclass(counts) / n * 100
    }
    # A row or column with no answers has no percentage to give.
    full[is.nan(full)] <- 0
    pct <- frame(full)
  }
  list(totals = frame(unclass(counts)), percent_table = pct)
}

# The table of 2 categorical columns that crosstab, chi-square and Fisher's
# test share: complete pairs only, both axes in their declared order
# (sframe_category_factor()) and named by their own item's choice labels.
# The table carried the codes, and the instrument-wide lookup after the
# runner relabels only a code with 1 meaning across every set, so a channel
# item coded 1 to 3 kept "1", "2", "3" and a 0:1 item showed "No" and "1".
# sframe_text_value() reads the item's own set. Fisher's test called table()
# on the raw codes, which sorts them alphabetically, so on the same 2
# variables it read Keynotes, Panel, Workshops where crosstab read
# Workshops, Keynotes, Panel. attr "complete" marks the rows used.
sframe_category_table <- function(data, vars) {
  r <- data[[vars[1]]]
  c <- data[[vars[2]]]
  # Empty strings are non-responses, not a category (see sframe_run_frequency)
  r[!is.na(r) & r == ""] <- NA
  c[!is.na(c) & c == ""] <- NA
  complete <- !is.na(r) & !is.na(c)
  r <- sframe_category_factor(r[complete], vars[1])
  c <- sframe_category_factor(c[complete], vars[2])
  tbl <- table(r, c)
  names(dimnames(tbl)) <- NULL
  label_axis <- function(codes, item) {
    labs <- sframe_text_value(item, codes)
    if (anyDuplicated(labs)) codes else labs
  }
  dimnames(tbl) <- list(label_axis(rownames(tbl), vars[1]),
                        label_axis(colnames(tbl), vars[2]))
  attr(tbl, "complete") <- complete
  attr(tbl, "factors") <- list(r = r, c = c)
  tbl
}

# Every category a column declares, as the tables name them, in declared
# order: the key a chart's colours are assigned on, so a category keeps its
# colour across figures whichever categories have answers. NULL when the
# column has no choice set.
sframe_declared_category_names <- function(column) {
  codes <- sframe_declared_codes(column)
  if (!length(codes)) return(NULL)
  labs <- sframe_text_value(column, codes)
  if (anyDuplicated(labs)) codes else labs
}

sframe_run_crosstab <- function(data, vars, options = list()) {
  data <- sframe_analysis_frame(data)
  weights <- options$weights %||% NULL
  percent <- options$percent %||% NULL
  if (!is.null(percent) && (!is.character(percent) || length(percent) != 1 ||
                            !percent %in% c("row", "column", "total"))) {
    return(list(test = "crosstab", error = paste0(
      "options$percent must be row, column or total: the denominator of the ",
      "percentages.")))
  }
  err <- sframe_require_columns(data, c(vars[1:2], weights), "Cross-tabulation")
  if (!is.null(err)) return(list(test = "crosstab", error = err))
  usable <- sframe_apply_weights(data, weights)
  if (!is.null(usable$error)) return(list(test = "crosstab", error = usable$error))
  data <- usable$data
  tbl <- sframe_category_table(data, vars)
  complete <- attr(tbl, "complete")
  r <- attr(tbl, "factors")$r
  c <- attr(tbl, "factors")$c
  attr(tbl, "complete") <- NULL
  attr(tbl, "factors") <- NULL
  # 1 category leaves no association to test. chisq.test() of a 1 by k table
  # tests the k counts against equal shares, a goodness-of-fit test that was
  # reported as a test of association.
  constant <- vars[1:2][dim(tbl) < 2]
  if (length(constant) > 0) {
    return(list(test = "crosstab", error = paste0(
      paste(sframe_text_var(constant), collapse = " and "),
      if (length(constant) == 1) " has" else " have",
      " only 1 category with answers, so there is no association to test. ",
      "A chi-square test of association needs at least 2 categories in each variable.")))
  }
  ct <- tryCatch(
    suppressWarnings(stats::chisq.test(tbl, correct = FALSE)),
    error = function(e) e
  )
  if (inherits(ct, "error")) {
    return(list(test = "crosstab", error = sframe_test_failure(ct, data)))
  }
  if (any(ct$expected < 5) && isTRUE(options$simulate_p_value)) {
    ct <- tryCatch(
      suppressWarnings(stats::chisq.test(tbl, correct = FALSE, simulate.p.value = TRUE)),
      error = function(e) ct
    )
  }
  margins <- sframe_crosstab_margins(tbl, vars[1], percent)
  n <- sum(tbl)
  r_dim <- nrow(tbl)
  c_dim <- ncol(tbl)
  denom <- n * min(r_dim - 1, c_dim - 1)
  effect <- if (denom > 0) sqrt(unname(ct$statistic) / denom) else NA_real_
  effect_name <- if (r_dim == 2 && c_dim == 2) "phi" else "Cramer's V"
  effect_symbol <- if (identical(effect_name, "phi")) "\u03c6" else "V"
  v_ci <- sframe_cramers_v_ci(tbl)
  weighted_table <- NULL
  if (!is.null(weights) && nzchar(weights) && weights %in% colnames(data)) {
    w <- sframe_num((data[[weights]][complete]))
    weighted_table <- stats::xtabs(w ~ r + c)
    names(dimnames(weighted_table)) <- NULL
    dimnames(weighted_table) <- dimnames(tbl)
  }
  out <- list(
    test     = "crosstab",
    vars     = vars,
    column_categories = sframe_declared_category_names(vars[2]),
    weights  = weights,
    weights_dropped = usable$dropped,
    n        = n,
    table    = as.data.frame.matrix(tbl),
    totals   = margins$totals,
    percent  = percent,
    percent_table = margins$percent_table,
    weighted_table = if (!is.null(weighted_table)) as.data.frame.matrix(weighted_table) else NULL,
    chi_sq   = unname(ct$statistic),
    df       = unname(ct$parameter),
    p        = ct$p.value,
    expected = ct$expected,
    sparse_warning = any(ct$expected < 5),
    effect   = unname(effect),
    effect_name = effect_name,
    phi      = if (identical(effect_name, "phi")) unname(effect) else NA_real_,
    cramer_v = if (!identical(effect_name, "phi")) unname(effect) else NA_real_,
    v_ci     = v_ci,
    effect_label = sframe_effect_label(effect, "r"),
    # A simulated p value has no degrees of freedom (chisq.test() gives NA),
    # so the line omits them and says the p value is simulated, where it
    # printed "chi-square(NA, N = 4)".
    apa      = if (is.na(ct$parameter)) {
      sprintf(
        "\u03c7\u00b2(N = %d) = %.2f, p %s (simulated from %d tables), %s = %.2f%s",
        n, ct$statistic, sframe_p_string(ct$p.value),
        as.integer(sub("^.*based on ([0-9]+) replicates.*$", "\\1", ct$method)),
        effect_symbol, effect, sframe_ci_string(v_ci))
    } else {
      sprintf(
        "\u03c7\u00b2(%d, N = %d) = %.2f, p %s, %s = %.2f%s",
        ct$parameter, n, ct$statistic, sframe_p_string(ct$p.value),
        effect_symbol, effect, sframe_ci_string(v_ci))
    },
    prompt   = sprintf(
      "The chi-square test %s significant association between %s and %s (%s = %.2f%s, %s effect). Describe the pattern in the cross-tabulation.",
      if (ct$p.value < sframe_alpha()) "revealed a" else "found no",
      sframe_text_var(vars[1]), sframe_text_var(vars[2]), effect_name, effect, sframe_ci_string(v_ci),
      sframe_effect_label(effect, "r")
    ),
    p_method = if (isTRUE(options$simulate_p_value) && any(ct$expected < 5)) "simulated" else "asymptotic",
    warnings = if (any(ct$expected < 5)) {
      "Some expected counts are below 5; consider Fisher's exact test or simulated p-values for sparse tables."
    } else character(0)
  )
  if (!is.null(usable$note)) {
    out$note <- usable$note
    out$apa <- paste(out$apa, usable$note)
  }
  # The test, N, V and its interval are of the unweighted counts, and the
  # weighted table sits beside them. Neither the sentence nor a note said
  # which was tested.
  if (!is.null(weighted_table)) {
    unweighted <- paste0("The test uses the unweighted counts. The counts weighted by ",
                         sframe_text_var(weights), " are in the weighted table.")
    out$note <- paste(c(out$note, unweighted), collapse = " ")
    out$apa <- paste0(sub("\\.?$", ".", out$apa), " ", unweighted)
  }
  out
}

# One- or two-sided, as the plan declares in options$alternative: "two.sided"
# (the default), "greater" (the first group or measure higher, a positive
# correlation) or "less". Every test ran 2-sided, so a directional hypothesis
# could not be tested as preregistered.
# The methods that analyse their variables with complete cases only, so each
# result states N used and N excluded (sframe_run_one_block()).
sframe_listwise_methods <- c("t_test_ind", "t_test_pair", "mann_whitney", "wilcoxon_pair",
  "anova_one", "anova_two", "ancova", "kruskal_wallis", "repeated_anova", "friedman",
  "chi_square", "crosstab", "fisher_exact", "mcnemar", "cochran_q",
  "correlation_pearson", "correlation_spearman", "correlation_kendall", "partial_correlation",
  "regression_linear", "regression_logistic_binary", "regression_logistic_ordinal",
  "regression_logistic_multinomial", "firth_logistic", "moderation", "mediation")
sframe_alternative_methods <- c("t_test_ind", "t_test_pair", "mann_whitney", "wilcoxon_pair",
                                "correlation_pearson", "correlation_spearman", "correlation_kendall")
sframe_alternative <- function(options) {
  alt <- options[["alternative"]] %||% "two.sided"
  if (!(is.character(alt) && length(alt) == 1 && alt %in% c("two.sided", "greater", "less"))) "two.sided" else alt
}

# A one-sided result says so: "(one-sided)" after its p, in the sentence and
# the prompt, and what the plan expected, in its advisory.
sframe_mark_one_sided <- function(result, alternative) {
  result$alternative <- alternative
  if (identical(alternative, "two.sided") || !is.null(result$error)) return(result)
  mark <- function(x) {
    if (is.null(x)) return(x)
    if (grepl("p [=<>] ?[0-9.]+ \\(exact\\)", x)) return(sub("\\(exact\\)", "(exact, one-sided)", x))
    sub("(p [=<>] ?[0-9.]+)", "\\1 (one-sided)", x)
  }
  result$apa <- mark(result$apa)
  result$prompt <- mark(result$prompt)
  vars <- result$vars %||% character(0)
  higher <- alternative == "greater"
  expected <- if (grepl("^correlation_", result$test %||% "")) {
    if (higher) "a positive correlation" else "a negative correlation"
  } else if (length(result$groups) >= 2) {
    g <- sframe_text_value(vars[1], result$groups[1:2])
    if (higher) paste(g[1], "higher than", g[2]) else paste(g[1], "lower than", g[2])
  } else if (length(vars) >= 2) {
    v <- sframe_short_var(vars[1:2])
    if (higher) paste(v[1], "higher than", v[2]) else paste(v[1], "lower than", v[2])
  } else alternative
  result$p_note <- paste(c(paste0("One-sided test, as the plan declares: ", expected, " expected."),
                           result$p_note), collapse = " ")
  result
}

# An EFA block's solution. With no number of factors in the plan it used 1;
# it now uses parallel analysis's suggestion (psych::fa.parallel(), seeded by
# the block, so a rerun gives the same number), and says so. A plan that
# declares options$nfactors keeps it.
sframe_efa_solution_planned <- function(data, instrument, items, options, id) {
  declared <- options[["nfactors"]]
  nf <- declared
  note <- NULL
  if (is.null(nf)) {
    seed <- sframe_block_seed(options[["seed"]] %||% 1L, id)
    item_data <- tryCatch({
      cols <- if (length(items)) items else unique(unlist(lapply(instrument$scales, function(s) s$items)))
      as.data.frame(lapply(data[, intersect(cols, names(data)), drop = FALSE], sframe_num))
    }, error = function(e) NULL)
    pa <- if (!is.null(item_data) && ncol(item_data) >= 3) sframe_with_seed(seed, tryCatch({
      out <- NULL
      invisible(utils::capture.output(type = "message", invisible(utils::capture.output(
        suppressWarnings(suppressMessages(out <- psych::fa.parallel(item_data, plot = FALSE)))))))
      out$nfact
    }, error = function(e) NULL))
    nf <- if (is.numeric(pa) && length(pa) == 1 && pa >= 1) as.integer(pa) else 1L
    note <- if (is.numeric(pa) && length(pa) == 1 && pa >= 1) {
      sprintf("The plan declares no number of factors, so parallel analysis chose %d (psych::fa.parallel(), seed %d). Declare options$nfactors to fix it in advance.", nf, seed)
    } else "The plan declares no number of factors and parallel analysis could not run, so 1 factor was extracted. Declare options$nfactors."
  }
  res <- sframe_result_from_report(sframe_efa_solution(data, instrument, items = items, nfactors = nf), "efa_solution")
  if (is.null(res$error)) {
    res$nfactors_source <- if (is.null(declared)) "parallel analysis" else "plan"
    res$p_note <- note
  }
  res
}

# The estimators a result table prints, named so a reader can match them
# against other software: the form of d, the sums of squares, how p was
# found. "" for a method with nothing beyond its column headings to name.
sframe_estimator_note <- function(result) {
  test <- result$test %||% ""
  switch(test,
    t_test_ind = paste0(
      if (isTRUE(result$var_equal)) "Student's t with pooled variances. " else
        "Welch's t, which does not assume equal variances. ",
      "d is the mean difference over the pooled standard deviation, with a ",
      "percentile bootstrap 95% CI."),
    t_test_pair = paste(
      "d_z is the mean of the paired differences over their standard deviation,",
      "with a percentile bootstrap 95% CI."),
    anova_two = paste(
      "Sums of squares are Type III, with sum-to-zero contrasts, as car::Anova(type = 3),",
      "SPSS and jamovi give. Partial \u03b7\u00b2 is each term's sum of squares over",
      "itself plus the residual sum of squares."),
    ancova = paste(
      "Each term is tested after all others, as Type III sums of squares give",
      "in a model with no interaction. Partial \u03b7\u00b2 is each term's sum",
      "of squares over itself plus the residual sum of squares."),
    mann_whitney = ,
    wilcoxon_pair = sprintf("p is %s.", if (identical(result$p_method, "exact"))
      "exact (R's wilcox.test() gives an exact p with fewer than 50 cases)" else
        "the normal approximation with continuity correction"),
    "")
}

# wilcox.test() with R's own rule for the p value, as jamovi uses it: exact
# when each group (or the pairs) has fewer than 50 cases, otherwise the normal
# approximation with continuity correction. R 4.6.0 and later give the exact
# (conditional) p with ties too; earlier R falls back to the approximation
# with ties or zero differences, so the result records which p it is. The p
# values were always the uncorrected normal approximation, even for the small
# samples the small-sample advisory sends to these tests. Returns the test,
# how its p was found, and why it is not exact when it could have been.
sframe_wilcox <- function(x, y, paired = FALSE, alternative = "two.sided") {
  note <- NULL
  wt <- tryCatch(withCallingHandlers(
    stats::wilcox.test(x, y, paired = paired, conf.int = TRUE, alternative = alternative),
    warning = function(w) {
      msg <- conditionMessage(w)
      if (grepl("ties", msg)) note <<- "ties"
      if (grepl("zeroes|zeros", msg)) note <<- c(note, "zero differences")
      invokeRestart("muffleWarning")
    }), error = function(e) e)
  if (inherits(wt, "error")) return(wt)
  # The estimate's interval stays 2-sided when the test is 1-sided: the
  # direction changes the p value, not how precisely the shift is known.
  if (!identical(alternative, "two.sided")) {
    two <- tryCatch(suppressWarnings(stats::wilcox.test(x, y, paired = paired, conf.int = TRUE)),
                    error = function(e) NULL)
    if (!is.null(two)) { wt$conf.int <- two$conf.int; wt$estimate <- two$estimate }
  }
  exact <- grepl("exact", wt$method, fixed = TRUE)
  wt$p_method <- if (exact) "exact" else "normal approximation with continuity correction"
  # Ties are read from the data: R 4.6.0 and later give an exact p with ties
  # and no warning, so the warning alone cannot say whether there were any.
  ranked <- if (paired) {
    d <- x - y
    d[!is.na(d) & d != 0]
  } else c(x, y)
  tied <- anyDuplicated(ranked[!is.na(ranked)]) > 0
  wt$p_note <- if (exact && tied) {
    "The p value is exact, conditional on the tied ranks, as R 4.6.0 and later compute it."
  } else if (!exact && length(note)) {
    paste0("The exact p value cannot be computed with ", paste(unique(note), collapse = " and "),
           if (getRversion() < "4.6.0") " in R before 4.6.0",
           ", so the normal approximation with continuity correction is used.")
  } else if (!exact) {
    "With 50 or more cases, the p value is the normal approximation with continuity correction."
  }
  wt
}

sframe_run_mann_whitney <- function(data, vars, instrument = NULL, options = list()) {
  data <- sframe_analysis_frame(data)
  group_col <- vars[1]
  outcome_col <- vars[2]
  groups <- sframe_group_order(data[[group_col]], instrument, group_col)
  if (length(groups) != 2) {
    return(list(test = "mann_whitney",
                error = "Mann-Whitney requires exactly two groups."))
  }
  g1 <- sframe_num((data[[outcome_col]][data[[group_col]] == groups[1]]))
  g2 <- sframe_num((data[[outcome_col]][data[[group_col]] == groups[2]]))
  g1 <- g1[!is.na(g1)]; g2 <- g2[!is.na(g2)]
  shown <- sframe_text_value(group_col, groups)
  alpha <- sframe_alpha(options)
  wt <- sframe_wilcox(g1, g2, alternative = sframe_alternative(options))
  if (inherits(wt, "error")) {
    return(list(test = "mann_whitney", error = sframe_test_failure(wt, data, outcome_col)))
  }
  # p is wilcox.test()'s, exact where it can be (sframe_wilcox()). z, r and
  # the r interval use the tie-corrected normal approximation, the effect
  # size's own definition, and z is signed by group order. z rebuilt from p/2
  # was always negative, and the interval described a different r.
  n <- length(g1) + length(g2)
  z <- sframe_rank_z(g1, g2)
  r <- z / sqrt(n)
  r_ci <- sframe_rank_r_ci(g1, g2)
  hl_shift <- unname(wt$estimate)
  hl_conf_int <- as.numeric(wt$conf.int)
  hl_ci_named <- structure(c(lower = hl_conf_int[1], upper = hl_conf_int[2]),
                           level = attr(hl_conf_int, "conf.level") %||% 0.95)
  list(
    test     = "mann_whitney",
    vars     = vars,
    groups   = as.character(groups),
    n1       = length(g1), n2 = length(g2),
    median1  = stats::median(g1), median2 = stats::median(g2),
    U        = unname(wt$statistic),
    z        = z, p = wt$p.value, p_method = wt$p_method, p_note = wt$p_note, r = r,
    r_ci     = r_ci,
    hl_shift = hl_shift,
    hl_conf_int = hl_conf_int,
    effect_label = sframe_effect_label(r, "r"),
    apa      = sprintf(
      "U = %.0f, z = %.2f, p %s%s, r = %.2f%s, Hodges-Lehmann shift = %.2f%s%s",
      wt$statistic, z, sframe_p_string(wt$p.value), if (identical(wt$p_method, "exact")) " (exact)" else "", r,
      sframe_ci_string(r_ci), hl_shift, sframe_ci_string(hl_ci_named),
      sframe_group_values(r, shown, c(stats::median(g1), stats::median(g2)),
                          wt$p.value, alpha, symbol = "Mdn")
    ),
    prompt   = sprintf(
      "The Mann-Whitney test %s a significant difference between %s (Mdn = %.2f) and %s (Mdn = %.2f), U = %.0f, p %s, r = %.2f%s (%s effect%s). Interpret the direction and practical significance.",
      if (wt$p.value < alpha) "revealed" else "did not reveal",
      shown[1], stats::median(g1),
      shown[2], stats::median(g2),
      wt$statistic, sframe_p_string(wt$p.value),
      r, sframe_ci_string(r_ci), sframe_effect_label(r, "r"),
      sframe_higher_group(r, shown, wt$p.value, alpha)
    )
  )
}

sframe_run_t_test <- function(data, vars, options = list(), instrument = NULL) {
  data <- sframe_analysis_frame(data)
  alpha <- sframe_alpha(options)
  var_equal <- isTRUE(options$var_equal)
  group_col <- vars[1]
  outcome_col <- vars[2]
  groups <- sframe_group_order(data[[group_col]], instrument, group_col)
  if (length(groups) != 2) {
    return(list(test = "t_test_ind",
                error = "Independent t-test requires exactly two groups."))
  }
  g1 <- sframe_num((data[[outcome_col]][data[[group_col]] == groups[1]]))
  g2 <- sframe_num((data[[outcome_col]][data[[group_col]] == groups[2]]))
  g1 <- g1[!is.na(g1)]; g2 <- g2[!is.na(g2)]
  shown <- sframe_text_value(group_col, groups)
  tt <- tryCatch(stats::t.test(g1, g2, var.equal = var_equal, alternative = sframe_alternative(options)),
                 error = function(e) e)
  if (inherits(tt, "error")) {
    return(list(test = "t_test_ind", error = sframe_test_failure(tt, data, outcome_col)))
  }
  d <- sframe_cohens_d(g1, g2)
  d_ci <- sframe_cohens_d_ci(g1, g2)
  list(
    test     = "t_test_ind",
    vars     = vars,
    var_equal = var_equal,
    groups   = as.character(groups),
    n1       = length(g1), n2 = length(g2),
    mean1    = mean(g1), mean2 = mean(g2),
    sd1      = stats::sd(g1), sd2 = stats::sd(g2),
    t        = unname(tt$statistic),
    df       = unname(tt$parameter),
    p        = tt$p.value, d = d,
    d_ci     = d_ci,
    effect_label = sframe_effect_label(d, "d"),
    apa      = sprintf(
      "t(%.2f) = %.2f, p %s, d = %.2f%s%s",
      tt$parameter, tt$statistic, sframe_p_string(tt$p.value), d,
      sframe_ci_string(d_ci),
      sframe_group_values(d, shown, c(mean(g1), mean(g2)), tt$p.value, alpha,
                          sds = c(stats::sd(g1), stats::sd(g2)))
    ),
    prompt   = sprintf(
      "The independent-samples t-test %s a significant difference between %s (M = %.2f, SD = %.2f) and %s (M = %.2f, SD = %.2f), t(%.2f) = %.2f, p %s, d = %.2f%s (%s effect%s). Discuss the direction and magnitude.",
      if (tt$p.value < alpha) "revealed" else "did not reveal",
      shown[1], mean(g1), stats::sd(g1),
      shown[2], mean(g2), stats::sd(g2),
      tt$parameter, tt$statistic,
      sframe_p_string(tt$p.value), d, sframe_ci_string(d_ci),
      sframe_effect_label(d, "d"), sframe_higher_group(d, shown, tt$p.value, alpha)
    )
  )
}

# Brown-Forsythe's test of equal variances: Levene's test on deviations from
# each group's median, robust to non-normal data.
sframe_brown_forsythe <- function(y, g) {
  g <- droplevels(as.factor(g))
  dev <- abs(y - stats::ave(y, g, FUN = stats::median))
  s <- summary(stats::aov(dev ~ g))[[1]]
  list(F = s[["F value"]][1], df1 = s[["Df"]][1], df2 = s[["Df"]][2], p = s[["Pr(>F)"]][1])
}

# Welch's F for k groups (Welch, 1951), computed from the group means,
# variances and sizes: what oneway.test(var.equal = FALSE) gives, without its
# formula interface. Once logistf (Firth's regression) is loaded,
# formula.tools changes formula indexing and oneway.test() refuses every
# formula for the rest of the R session.
sframe_welch_anova <- function(y, g) {
  g <- droplevels(as.factor(g)); k <- nlevels(g)
  n <- tapply(y, g, length); m <- tapply(y, g, mean); v <- tapply(y, g, stats::var)
  if (k < 2 || any(n < 2) || any(!is.finite(v)) || any(v <= 0)) {
    stop("Welch's F needs at least 2 values with some spread in every group.", call. = FALSE)
  }
  w <- n / v; sw <- sum(w); mw <- sum(w * m) / sw
  tmp <- sum((1 - w / sw)^2 / (n - 1)) / (k^2 - 1)
  F <- sum(w * (m - mw)^2) / ((k - 1) * (1 + 2 * (k - 2) * tmp))
  df2 <- 1 / (3 * tmp)
  list(statistic = F, parameter = c(k - 1, df2), p.value = stats::pf(F, k - 1, df2, lower.tail = FALSE))
}

# Games-Howell pairwise comparisons, for unequal variances: Welch's standard
# error and df for each pair, p from the studentized range. The post hoc that
# goes with Welch's ANOVA; Tukey's HSD assumes equal variances.
sframe_games_howell <- function(y, g) {
  g <- droplevels(as.factor(g)); lv <- levels(g); k <- length(lv)
  m <- tapply(y, g, mean); v <- tapply(y, g, stats::var); n <- tapply(y, g, length)
  pairs <- utils::combn(k, 2)
  out <- lapply(seq_len(ncol(pairs)), function(j) {
    a <- pairs[1, j]; b <- pairs[2, j]
    se2 <- v[a] / n[a] + v[b] / n[b]
    df <- se2^2 / ((v[a] / n[a])^2 / (n[a] - 1) + (v[b] / n[b])^2 / (n[b] - 1))
    diff <- m[b] - m[a]
    q <- abs(diff) / sqrt(se2 / 2)
    p <- stats::ptukey(q, k, df, lower.tail = FALSE)
    half <- stats::qtukey(0.95, k, df) * sqrt(se2 / 2)
    data.frame(comparison = paste(lv[b], "-", lv[a]), diff = unname(diff),
               lwr = unname(diff - half), upr = unname(diff + half),
               t = unname(diff / sqrt(se2)), df = unname(df), p_adj = unname(p),
               stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

sframe_run_anova_one <- function(data, vars, options = list()) {
  data <- sframe_analysis_frame(data)
  alpha <- sframe_alpha(options)
  group_col <- vars[1]
  outcome_col <- vars[2]
  outcome <- sframe_num((data[[outcome_col]]))
  group <- as.factor(data[[group_col]])
  complete <- !is.na(outcome) & !is.na(group)
  n <- sum(complete)
  k <- length(levels(droplevels(group[complete])))

  if (n < 3 || k < 2) {
    return(list(test = "anova_one",
                error = "One-way ANOVA requires at least two groups and three complete observations."))
  }

  fit <- tryCatch(
    stats::aov(outcome[complete] ~ group[complete]),
    error = function(e) e
  )
  if (inherits(fit, "error")) {
    return(list(test = "anova_one", error = sframe_test_failure(fit, data, outcome_col)))
  }

  s <- summary(fit)[[1]]
  F_classic <- s[["F value"]][1]
  p_classic <- s[["Pr(>F)"]][1]
  ss_between <- s[["Sum Sq"]][1]
  ss_total <- sum(s[["Sum Sq"]], na.rm = TRUE)
  eta2 <- ss_between / ss_total

  # Equal variances are tested, and Welch's F is used when they differ. The
  # classic F assumes them and was always reported. options[["welch"]]
  # declares it before the data: "auto" (Brown-Forsythe p under .05), TRUE
  # (always Welch) or FALSE (always the classic F).
  rule <- options[["welch"]] %||% "auto"
  bf <- tryCatch(sframe_brown_forsythe(outcome[complete], group[complete]), error = function(e) NULL)
  use_welch <- if (isTRUE(rule)) TRUE else if (isFALSE(rule)) FALSE else isTRUE(bf$p < 0.05)
  welch <- if (use_welch) tryCatch(sframe_welch_anova(outcome[complete], group[complete]), error = function(e) e)
  # Welch's F that cannot be computed is reported as such, never replaced by
  # the classic F it was chosen over.
  if (inherits(welch, "error")) {
    return(list(test = "anova_one", error = conditionMessage(welch)))
  }
  F_stat <- if (use_welch) welch$statistic else F_classic
  p_val <- if (use_welch) welch$p.value else p_classic
  df1 <- if (use_welch) welch$parameter[1] else k - 1
  df2 <- if (use_welch) welch$parameter[2] else n - k
  bf_text <- if (is.null(bf)) "" else sprintf("Brown-Forsythe test of equal variances: F(%d, %d) = %.2f, p %s.",
                                               as.integer(bf$df1), as.integer(bf$df2), bf$F, sframe_p_string(bf$p))
  decision <- if (use_welch) {
    if (identical(rule, "auto")) "Welch's F is reported because the variances differ." else "Welch's F is reported, as the plan declares."
  } else if (isFALSE(rule)) "The classic F is reported, as the plan declares." else "The variances do not differ, so the classic F is reported."

  group_means <- tapply(outcome[complete], group[complete], mean, na.rm = TRUE)
  group_means_str <- paste(
    paste(sframe_text_value(vars[1], names(group_means)), sprintf("M=%.2f", group_means), sep = " "),
    collapse = ", "
  )

  significant <- !is.na(p_val) && p_val < alpha && k > 2
  tukey <- if (significant && !use_welch) {
    tryCatch(
      utils::capture.output(stats::TukeyHSD(fit)),
      error = function(e) NULL
    )
  } else NULL
  games_howell <- if (significant && use_welch) {
    tryCatch(sframe_games_howell(outcome[complete], group[complete]), error = function(e) NULL)
  } else NULL
  df_text <- function(x) if (use_welch) sprintf("%.2f", x) else sprintf("%d", as.integer(x))

  eta_ci <- sframe_eta_sq_ci(outcome[complete], group[complete])

  list(
    test = "anova_one",
    vars = vars,
    n = n,
    k = k,
    F_stat = F_stat,
    df1 = df1,
    df2 = df2,
    p = p_val,
    welch = use_welch,
    F_classic = F_classic, p_classic = p_classic,
    brown_forsythe = bf,
    eta2 = eta2,
    eta_ci = eta_ci,
    group_means = as.list(group_means),
    tukey = tukey,
    games_howell = games_howell,
    effect_label = sframe_effect_label(eta2, "eta2"),
    p_note = trimws(paste(bf_text, decision)),
    apa = sprintf(
      "%sF(%s, %s) = %.2f, p %s, \u03b7\u00b2 = %.3f%s",
      if (use_welch) "Welch's " else "",
      sprintf("%d", as.integer(round(df1))), df_text(df2), F_stat, sframe_p_string(p_val), eta2,
      sframe_ci_string(eta_ci)
    ),
    prompt = sprintf(
      "The one-way ANOVA %s a significant effect of %s on %s, %sF(%s, %s) = %.2f, p %s, \u03b7\u00b2 = %.3f%s (%s effect). Group means: %s. %s",
      if (!is.na(p_val) && p_val < alpha) "revealed" else "did not reveal",
      sframe_text_var(vars[1]), sframe_text_var(vars[2]),
      if (use_welch) "Welch's " else "", sprintf("%d", as.integer(round(df1))), df_text(df2), F_stat, sframe_p_string(p_val),
      eta2, sframe_ci_string(eta_ci), sframe_effect_label(eta2, "eta2"),
      group_means_str,
      if (!is.null(tukey))
        "Tukey HSD post-hoc comparisons are included in the result object."
      else if (!is.null(games_howell))
        "Games-Howell post-hoc comparisons, for unequal variances, are included in the result object."
      else ""
    )
  )
}

sframe_run_t_test_pair <- function(data, vars, options = list()) {
  x <- sframe_num((data[[vars[1]]]))
  y <- sframe_num((data[[vars[2]]]))

  complete <- !is.na(x) & !is.na(y)
  x <- x[complete]
  y <- y[complete]
  n <- length(x)

  if (n < 2) {
    return(list(test = "t_test_pair",
                error = "Fewer than 2 complete pairs available."))
  }

  tt <- tryCatch(stats::t.test(x, y, paired = TRUE, alternative = sframe_alternative(options)),
                 error = function(e) e)
  if (inherits(tt, "error")) {
    return(list(test = "t_test_pair", error = sframe_test_failure(tt, data, vars)))
  }

  alpha <- sframe_alpha(options)
  diff <- x - y
  dz <- mean(diff, na.rm = TRUE) / stats::sd(diff, na.rm = TRUE)
  d_ci <- sframe_bootstrap_ci(diff, FUN = function(v) {
    s <- stats::sd(v)
    if (is.na(s) || s == 0) NA_real_ else mean(v) / s
  })

  list(
    test = "t_test_pair",
    vars = vars,
    n = n,
    mean_x = mean(x),
    mean_y = mean(y),
    sd_x = stats::sd(x),
    sd_y = stats::sd(y),
    mean_diff = mean(diff),
    sd_diff = stats::sd(diff),
    t = unname(tt$statistic),
    df = unname(tt$parameter),
    p = tt$p.value,
    d_z = dz,
    d_ci = d_ci,
    effect_label = sframe_effect_label(abs(dz), "d"),
    apa = sprintf(
      "t(%d) = %.2f, p %s, d_z = %.2f%s%s",
      unname(tt$parameter), unname(tt$statistic),
      sframe_p_string(tt$p.value), dz, sframe_ci_string(d_ci),
      sframe_group_values(dz, sframe_short_var(vars), c(mean(x), mean(y)),
                          tt$p.value, alpha, sds = c(stats::sd(x), stats::sd(y)))
    ),
    prompt = sprintf(
      "The paired-samples t-test %s a significant mean difference between %s (M = %.2f) and %s (M = %.2f), t(%d) = %.2f, p %s, d_z = %.2f%s (%s effect%s). Interpret the direction and practical significance of the change.",
      if (tt$p.value < alpha) "revealed" else "did not reveal",
      sframe_text_var(vars[1]), mean(x), sframe_text_var(vars[2]), mean(y),
      unname(tt$parameter), unname(tt$statistic),
      sframe_p_string(tt$p.value),
      dz, sframe_ci_string(d_ci), sframe_effect_label(abs(dz), "d"),
      sframe_higher_group(dz, sframe_short_var(vars), tt$p.value, alpha)
    )
  )
}

sframe_run_wilcoxon_pair <- function(data, vars, options = list()) {
  x <- sframe_num((data[[vars[1]]]))
  y <- sframe_num((data[[vars[2]]]))

  complete <- !is.na(x) & !is.na(y)
  x <- x[complete]
  y <- y[complete]
  n <- length(x)

  if (n < 2) {
    return(list(test = "wilcoxon_pair",
                error = "Fewer than 2 complete pairs available."))
  }

  wt <- sframe_wilcox(x, y, paired = TRUE, alternative = sframe_alternative(options))
  if (inherits(wt, "error")) {
    return(list(test = "wilcoxon_pair", error = sframe_test_failure(wt, data, vars)))
  }

  # z and r use the non-zero differences, as the effect size has always done.
  # V and p are both wilcox.test()'s, so they follow the same rule in every R
  # version: R 4.6.0 keeps zero differences in the ranking for its exact p,
  # and R-devel (4.7.0) keeps them for the normal approximation too (Pratt's
  # rule). V was computed here with the zeros dropped, which printed a V and
  # a p from different rules when a pair was tied.
  n_nonzero <- sum((x - y) != 0)
  differences <- x - y
  V <- unname(wt$statistic)
  z <- sframe_signed_rank_z(differences)
  p <- wt$p.value
  alpha <- sframe_alpha(options)
  r <- z / sqrt(n_nonzero)
  r_ci <- sframe_signed_rank_r_ci(differences)
  pseudomedian <- unname(wt$estimate)
  pseudomedian_conf_int <- as.numeric(wt$conf.int)
  pm_ci_named <- structure(c(lower = pseudomedian_conf_int[1], upper = pseudomedian_conf_int[2]),
                           level = attr(pseudomedian_conf_int, "conf.level") %||% 0.95)

  list(
    test = "wilcoxon_pair",
    vars = vars,
    n = n,
    n_nonzero = n_nonzero,
    median_x = stats::median(x),
    median_y = stats::median(y),
    V = V,
    z = z,
    p = p,
    p_method = wt$p_method,
    p_note = wt$p_note,
    r = r,
    r_ci = r_ci,
    pseudomedian = pseudomedian,
    pseudomedian_conf_int = pseudomedian_conf_int,
    effect_label = sframe_effect_label(r, "r"),
    apa = sprintf(
      "V = %.0f, z = %.2f, p %s%s, r = %.2f%s, pseudomedian = %.2f%s%s",
      V, z, sframe_p_string(p), if (identical(wt$p_method, "exact")) " (exact)" else "", r,
      sframe_ci_string(r_ci), pseudomedian, sframe_ci_string(pm_ci_named),
      sframe_group_values(r, sframe_short_var(vars),
                          c(stats::median(x), stats::median(y)), p, alpha,
                          symbol = "Mdn")
    ),
    prompt = sprintf(
      "The Wilcoxon signed-rank test %s a significant difference between %s (Mdn = %.2f) and %s (Mdn = %.2f), V = %.0f, z = %.2f, p %s, r = %.2f%s (%s effect%s). Discuss the direction and practical significance.",
      if (p < alpha) "revealed" else "did not reveal",
      sframe_text_var(vars[1]), stats::median(x),
      sframe_text_var(vars[2]), stats::median(y),
      V, z,
      sframe_p_string(p),
      r, sframe_ci_string(r_ci), sframe_effect_label(r, "r"),
      sframe_higher_group(r, sframe_short_var(vars), p, alpha)
    )
  )
}

sframe_run_kruskal <- function(data, vars) {
  data <- sframe_analysis_frame(data)
  group_col <- vars[1]
  outcome_col <- vars[2]
  outcome <- sframe_num((data[[outcome_col]]))
  group   <- data[[group_col]]
  complete <- !is.na(outcome) & !is.na(group)
  kt <- tryCatch(
    stats::kruskal.test(outcome[complete] ~ as.factor(group[complete])),
    error = function(e) e
  )
  if (inherits(kt, "error")) {
    return(list(test = "kruskal_wallis", error = sframe_test_failure(kt, data, vars[2])))
  }
  n <- sum(complete)
  eta2 <- (kt$statistic - length(unique(group[complete])) + 1) / (n - length(unique(group[complete])))
  eta2 <- max(0, unname(eta2))
  eta_ci <- sframe_kw_eta_sq_ci(outcome[complete], group[complete])
  list(
    test     = "kruskal_wallis",
    vars     = vars,
    H        = unname(kt$statistic),
    df       = unname(kt$parameter),
    p        = kt$p.value,
    eta2     = eta2,
    eta_ci   = eta_ci,
    effect_label = sframe_effect_label(eta2, "eta2"),
    apa      = sprintf(
      "H(%d) = %.2f, p %s, \u03b7\u00b2 = %.3f%s",
      kt$parameter, kt$statistic, sframe_p_string(kt$p.value), eta2,
      sframe_ci_string(eta_ci)
    ),
    prompt   = sprintf(
      "The Kruskal-Wallis test %s a significant difference across groups, H(%d) = %.2f, p %s, \u03b7\u00b2 = %.3f%s (%s effect). If significant, describe which groups differed and in what direction.",
      if (kt$p.value < sframe_alpha()) "revealed" else "did not reveal",
      kt$parameter, kt$statistic,
      sframe_p_string(kt$p.value), eta2, sframe_ci_string(eta_ci),
      sframe_effect_label(eta2, "eta2")
    )
  )
}

sframe_run_correlation <- function(data, vars, method = "pearson", options = list()) {
  x <- sframe_num((data[[vars[1]]]))
  y <- sframe_num((data[[vars[2]]]))
  complete <- !is.na(x) & !is.na(y)
  n <- sum(complete)
  ct <- tryCatch(
    suppressWarnings(stats::cor.test(x[complete], y[complete], method = method,
                                     alternative = sframe_alternative(options))),
    error = function(e) e
  )
  if (inherits(ct, "error")) {
    return(list(test = paste0("correlation_", method),
                error = sframe_test_failure(ct, data, vars[1:2])))
  }
  r <- unname(ct$estimate)
  # APA 7's symbols: tau as the Greek letter, r_s with its subscript set by
  # each renderer.
  sym <- switch(method, pearson = "r", spearman = "r_s", kendall = "\u03c4", "r")
  # Fisher z is analytic for Pearson; the rank correlations bootstrap.
  ci <- if (identical(method, "pearson")) {
    sframe_fisher_z_ci(r, n)
  } else {
    sframe_cor_boot_ci(x[complete], y[complete], method)
  }
  # cor.test() produces no df for Kendall, so tau reports N instead.
  kendall <- identical(method, "kendall")
  head <- if (kendall) sym else sprintf("%s(%d)", sym, n - 2)
  tail <- if (kendall) sprintf(", N = %d", n) else ""
  out <- list(
    test     = paste0("correlation_", method),
    vars     = vars,
    method   = method,
    n        = n,
    r        = r,
    p        = ct$p.value,
    ci       = ci,
    effect_label = sframe_effect_label(abs(r), "r"),
    apa      = sprintf(
      "%s = %.2f%s, p %s%s",
      head, r, sframe_ci_string(ci), sframe_p_string(ct$p.value), tail
    ),
    prompt   = sprintf(
      "There was a %s, %s %s correlation between %s and %s, %s = %.2f%s, p %s%s. Explain what this means for your research question.",
      if (r > 0) "positive" else "negative",
      sframe_effect_label(abs(r), "r"),
      if (ct$p.value < sframe_alpha()) "significant" else "non-significant",
      sframe_text_var(vars[1]), sframe_text_var(vars[2]),
      head, r, sframe_ci_string(ci), sframe_p_string(ct$p.value), tail
    )
  )
  if (!kendall) out$df <- n - 2
  # Pearson's r is reported with Spearman's rho beside it. The 2 measure
  # different things, a straight-line and a monotonic association, so a gap
  # between them is a diagnostic: outliers, a curve, or ties.
  if (identical(method, "pearson")) {
    sp <- tryCatch(suppressWarnings(stats::cor.test(x[complete], y[complete], method = "spearman",
                                                    alternative = sframe_alternative(options))),
                   error = function(e) NULL)
    if (!is.null(sp)) {
      out$rho <- unname(sp$estimate)
      out$rho_p <- sp$p.value
      gap <- abs(r - out$rho)
      out$p_note <- if (gap > 0.10) {
        sprintf(paste0("Spearman's rho = %.2f, p %s, differs from r by %.2f, more than .10: ",
                       "outliers, a curved but monotonic relationship or ties can do this, so look at the scatterplot ",
                       "and weigh rho, which these do not distort as much."),
                out$rho, sframe_p_string(out$rho_p), gap)
      } else {
        sprintf("Spearman's rho = %.2f, p %s, agrees with r within .10.", out$rho, sframe_p_string(out$rho_p))
      }
    }
  }
  out
}

sframe_run_regression <- function(data, vars) {
  data <- sframe_analysis_frame(data)
  outcome <- sframe_num((data[[vars[length(vars)]]]))
  predictors <- vars[-length(vars)]
  pred_data <- sframe_predictor_frame(data, predictors)
  pred_data[[vars[length(vars)]]] <- outcome
  complete <- complete.cases(pred_data)
  n <- sum(complete)
  model_data <- droplevels(pred_data[complete, , drop = FALSE])
  coding <- sframe_predictor_coding(model_data, predictors)
  formula_str <- paste(vars[length(vars)], "~",
                       paste(predictors, collapse = " + "))
  fit <- tryCatch(
    stats::lm(stats::as.formula(formula_str), data = model_data),
    error = function(e) e
  )
  if (inherits(fit, "error")) {
    return(list(test = "regression_linear", error = sframe_test_failure(fit, data, vars)))
  }
  s <- summary(fit)
  f_stat <- s$fstatistic
  p_val  <- stats::pf(f_stat[1], f_stat[2], f_stat[3], lower.tail = FALSE)
  co <- as.data.frame(s$coefficients)
  # The 95% CI for each B, and beta, the slope in standard deviations, as
  # APA 7 reports both beside B.
  ci <- stats::confint(fit, level = 0.95)
  co$ci_low <- unname(ci[rownames(co), 1])
  co$ci_high <- unname(ci[rownames(co), 2])
  co$beta <- sframe_regression_beta(model_data, formula_str, vars[length(vars)],
                                    predictors, rownames(co))
  factor_preds <- predictors[vapply(predictors, function(p) is.factor(model_data[[p]]),
                                    logical(1))]
  # Plain data frame, not the lm object itself: keeps the result
  # JSON-serialisable (jsonlite::toJSON on an lm object is unstable across
  # sessions) while still carrying what sframe_plot_regression_diagnostics()
  # needs for the four standard diagnostic panels.
  diagnostics <- data.frame(
    fitted    = unname(stats::fitted(fit)),
    resid     = unname(stats::residuals(fit)),
    std_resid = unname(stats::rstandard(fit)),
    hat       = unname(stats::hatvalues(fit)),
    cooksd    = unname(stats::cooks.distance(fit))
  )
  list(
    test     = "regression_linear",
    vars     = vars,
    n        = n,
    r2       = s$r.squared,
    adj_r2   = s$adj.r.squared,
    F        = unname(f_stat[1]),
    df1      = unname(f_stat[2]),
    df2      = unname(f_stat[3]),
    p        = p_val,
    coefficients = co,
    predictor_coding = coding,
    beta_note = if (length(factor_preds)) sprintf(
      paste0("\u03b2 is not given for %s: standardising the indicator codes of a ",
             "categorical predictor has no agreed meaning."),
      paste(sframe_text_var(factor_preds), collapse = " and ")),
    diagnostics  = diagnostics,
    apa      = sframe_with_coding(sprintf(
      "R\u00b2 = %.3f, F(%d, %d) = %.2f, p %s",
      s$r.squared, f_stat[2], f_stat[3], f_stat[1], sframe_p_string(p_val)
    ), coding),
    prompt   = sprintf(
      "The regression model %s (R\u00b2 = %.3f, F(%d, %d) = %.2f, p %s). Interpret the direction and significance of each predictor and discuss the variance explained.",
      if (p_val < sframe_alpha()) "was statistically significant" else "was not statistically significant",
      s$r.squared, f_stat[2], f_stat[3], f_stat[1], sframe_p_string(p_val)
    )
  )
}

# Standardised coefficients (beta) of a linear model: the same model fitted
# to the outcome and the numeric predictors after scale(). A categorical
# predictor keeps its indicator codes and gets no beta, nor does the
# intercept. NA where a beta cannot be computed (a constant column).
sframe_regression_beta <- function(model_data, formula_str, outcome, predictors, terms) {
  beta <- stats::setNames(rep(NA_real_, length(terms)), terms)
  numeric_preds <- predictors[vapply(predictors, function(p) is.numeric(model_data[[p]]),
                                     logical(1))]
  if (!length(numeric_preds)) return(unname(beta))
  z <- model_data
  for (col in c(outcome, numeric_preds)) z[[col]] <- as.numeric(scale(z[[col]]))
  fit_z <- tryCatch(stats::lm(stats::as.formula(formula_str), data = z),
                    error = function(e) NULL)
  if (is.null(fit_z)) return(unname(beta))
  b <- stats::coef(fit_z)
  hit <- intersect(numeric_preds, intersect(names(b), terms))
  beta[hit] <- unname(b[hit])
  unname(beta)
}

sframe_run_logistic_binary <- function(data, vars, options = list()) {
  data <- sframe_analysis_frame(data)
  outcome_col <- vars[length(vars)]
  predictors <- vars[-length(vars)]

  coded <- sframe_binary_outcome(data[[outcome_col]], outcome_col, options$event)
  if (!is.null(coded$error)) {
    return(list(test = "regression_logistic_binary", error = coded$error))
  }

  pred_data <- sframe_predictor_frame(data, predictors)
  pred_data[[outcome_col]] <- coded$y
  complete <- stats::complete.cases(pred_data)
  n <- sum(complete)

  if (n < 3) {
    return(list(test = "regression_logistic_binary",
                error = "Fewer than 3 complete observations available."))
  }

  formula_str <- paste(outcome_col, "~", paste(predictors, collapse = " + "))
  model_data <- droplevels(pred_data[complete, , drop = FALSE])
  coding <- sframe_predictor_coding(model_data, predictors)

  fit <- tryCatch(
    stats::glm(
      stats::as.formula(formula_str),
      data = model_data,
      family = stats::binomial(link = "logit")
    ),
    error = function(e) e
  )
  if (inherits(fit, "error")) {
    return(list(test = "regression_logistic_binary",
                error = sframe_test_failure(fit, data, predictors)))
  }

  s <- summary(fit)
  coefficients <- as.data.frame(s$coefficients)
  coefficients$odds_ratio <- exp(coefficients$Estimate)
  if ("Std. Error" %in% names(coefficients)) {
    # The 95% Wald interval with the exact normal quantile, as confint.default().
    z <- stats::qnorm(0.975)
    coefficients$or_ci_low <- exp(coefficients$Estimate - z * coefficients[["Std. Error"]])
    coefficients$or_ci_high <- exp(coefficients$Estimate + z * coefficients[["Std. Error"]])
  }
  predicted <- stats::predict(fit, type = "response")
  class_table <- table(
    observed = pred_data[[outcome_col]][complete],
    predicted = ifelse(predicted >= 0.5, 1L, 0L)
  )
  null_dev <- fit$null.deviance
  resid_dev <- fit$deviance
  df_null <- fit$df.null
  mcfadden_r2 <- 1 - resid_dev / null_dev
  chi_val <- null_dev - resid_dev
  chi_df <- df_null - fit$df.residual
  chi_p <- stats::pchisq(chi_val, df = chi_df, lower.tail = FALSE)

  list(
    test = "regression_logistic_binary",
    vars = vars,
    n = n,
    mcFadden_r2 = mcfadden_r2,
    chi_sq = chi_val,
    chi_df = chi_df,
    chi_p = chi_p,
    coefficients = coefficients,
    classification_table = as.data.frame.matrix(class_table),
    event = coded$event,
    reference_level = coded$reference,
    predictor_coding = coding,
    apa = sframe_with_coding(paste0(sprintf(
      "\u03c7\u00b2(%d) = %.2f, p %s, McFadden R\u00b2 = %.3f. ",
      chi_df, chi_val, sframe_p_string(chi_p), mcfadden_r2
    ), sframe_event_sentence(outcome_col, coded)), coding),
    prompt = sprintf(
      "The binary logistic regression model was %s overall, \u03c7\u00b2(%d) = %.2f, p %s, McFadden R\u00b2 = %.3f. Interpret the direction and odds ratio for each significant predictor.",
      if (chi_p < sframe_alpha()) "statistically significant" else "not statistically significant",
      chi_df, chi_val, sframe_p_string(chi_p), mcfadden_r2
    )
  )
}

# ---------------------------------------------------------------------------
# Dispatcher
# ---------------------------------------------------------------------------

sframe_model_by_id <- function(instrument, id) {
  models <- instrument$models %||% list()
  if (length(models) == 0 || is.null(id) || !nzchar(id)) {
    return(NULL)
  }
  hit <- models[vapply(models, function(model) identical(model$id, id), logical(1))]
  if (length(hit) == 0) NULL else hit[[1]]
}

# Why a test could not be computed, in words a researcher can act on. It
# used to say "Test failed." whatever the cause. `numeric`
# names the columns the test reads as numbers.
sframe_test_failure <- function(e, data, numeric = character(0)) {
  infinite <- sframe_infinite_columns(data, numeric)
  if (length(infinite) > 0) {
    return(sframe_infinite_message(infinite, e))
  }
  no_numbers <- Filter(function(v) {
    col <- data[[v]]
    !is.null(col) && any(!is.na(col)) && all(is.na(sframe_num(col)))
  }, numeric)
  if (length(no_numbers) > 0) {
    return(paste0("The test needs numbers, and ",
                  paste0("'", no_numbers, "'", collapse = " and "),
                  if (length(no_numbers) > 1) " hold" else " holds",
                  " none. Check the item type each role names."))
  }
  msg <- conditionMessage(e)
  if (grepl("not enough|too few|fewer than", msg, ignore.case = TRUE)) {
    return(paste0("Too few responses with a value for this test (", msg, ")."))
  }
  paste0("The test could not be computed: ", msg)
}

# The columns among `vars` that hold an infinite value (Inf or -Inf), which no
# test in the plan can use.
sframe_infinite_columns <- function(data, vars) {
  vars <- unique(as.character(vars))
  vars <- vars[vars %in% names(data)]
  Filter(function(v) {
    col <- data[[v]]
    if (is.factor(col)) return(FALSE)
    any(is.infinite(suppressWarnings(as.numeric(col))), na.rm = TRUE)
  }, vars)
}

sframe_infinite_message <- function(columns, e) {
  paste0(paste0("'", columns, "'", collapse = " and "),
         if (length(columns) > 1) " hold" else " holds",
         " infinite values (Inf or -Inf), which the test cannot use. ",
         "Recode them as missing or remove those rows, then run the block again. ",
         "R said: ", conditionMessage(e))
}

# The message for a runner that caught a condition: the data problem, the
# remedy and what R said, so the cause survives. The block id and the method
# are added once, in sframe_block_error().
sframe_runner_failure <- function(problem, remedy, e) {
  paste0(problem, " ", remedy, " R said: ", conditionMessage(e))
}

# How a method is named in an error message.
sframe_method_label <- function(test) {
  # The method chooser's names (inst/extdata/method_tree.json), in sentence
  # case for use mid-sentence. Several read "t-test" or "Mann-Whitney test",
  # and methods without an entry printed their id with spaces.
  known <- c(
    t_test_ind = "independent t test", t_test_pair = "paired t test",
    mann_whitney = "Mann-Whitney U test", wilcoxon_pair = "Wilcoxon signed-rank test",
    anova_one = "one-way ANOVA", anova_two = "two-way ANOVA", ancova = "ANCOVA",
    repeated_anova = "repeated-measures ANOVA", kruskal_wallis = "Kruskal-Wallis test",
    friedman = "Friedman test", mcnemar = "McNemar's test", cochran_q = "Cochran's Q test",
    chi_square = "chi-squared test", crosstab = "chi-squared test", fisher_exact = "Fisher's exact test",
    correlation_pearson = "Pearson correlation", correlation_spearman = "Spearman correlation",
    correlation_kendall = "Kendall's tau", partial_correlation = "partial correlation",
    regression_linear = "linear regression", regression_logistic_binary = "binary logistic regression",
    regression_logistic_ordinal = "ordinal logistic regression",
    regression_logistic_multinomial = "multinomial logistic regression",
    firth_logistic = "Firth logistic regression", moderation = "moderation model",
    mediation = "mediation model", efa_readiness = "EFA readiness check",
    efa_solution = "exploratory factor analysis"
  )
  if (test %in% names(known)) known[[test]] else gsub("_", " ", test)
}

# Names the block and the method at the front of a block error, once, for
# every runner. An error that already opens with the block id is left alone.
sframe_block_error <- function(msg, id, test) {
  id <- as.character(id %||% "")[1]
  label <- sframe_method_label(test)
  head <- if (nzchar(id)) paste0(id, " (", label, "): ") else paste0(label, ": ")
  if (startsWith(msg, head)) return(msg)
  paste0(head, msg)
}

# The variables a block names that the responses lack, as a message, or NULL
# when every one is there. A multiple-choice or matrix item is present
# through its expansion columns (item__option).
sframe_missing_variables_problem <- function(vars, data, instrument) {
  cols <- names(data)
  present <- vapply(vars, function(v) {
    v %in% cols || any(startsWith(cols, paste0(v, "__")))
  }, logical(1))
  missing <- unique(vars[!present])
  if (length(missing) == 0) return(NULL)
  item_ids <- vapply(instrument$items %||% list(), function(i) as.character(i$id)[1], character(1))
  scale_ids <- vapply(instrument$scales %||% list(), function(s) as.character(s$id)[1], character(1))
  why <- vapply(missing, function(v) {
    if (v %in% item_ids) paste0("'", v, "' is an item with no column in the responses")
    else if (v %in% scale_ids) paste0("'", v, "' is a scale with no scored column in the responses")
    else paste0("'", v, "' is neither an item nor a scale of the instrument")
  }, character(1))
  paste0("The block names variables the responses lack: ",
         paste(why, collapse = ", "), ".")
}

sframe_vars_for_method <- function(method, roles, block) {
  vars <- as.character(block$variables %||% character(0))
  if (length(roles) == 0) return(vars)
  switch(
    method,
    frequency = sframe_role_values(roles, c("variable", "variables")),
    descriptives = sframe_role_values(roles, c("variables", "items", "scales")),
    missing_data = sframe_role_values(roles, c("variables", "items")),
    crosstab = sframe_role_values(roles, c("row", "column", "variables")),
    chi_square = sframe_role_values(roles, c("row", "column", "variables")),
    fisher_exact = sframe_role_values(roles, c("row", "column", "variables")),
    mcnemar = sframe_role_values(roles, c("before", "after", "variables")),
    cochran_q = sframe_role_values(roles, c("measures", "variables")),
    t_test_ind = c(sframe_role_values(roles, "group"),
                   sframe_role_values(roles, c("outcome", "dependent"))),
    t_test_pair = c(sframe_role_values(roles, c("before", "x")),
                    sframe_role_values(roles, c("after", "y"))),
    mann_whitney = c(sframe_role_values(roles, "group"),
                     sframe_role_values(roles, c("outcome", "dependent"))),
    wilcoxon_pair = c(sframe_role_values(roles, c("before", "x")),
                      sframe_role_values(roles, c("after", "y"))),
    anova_one = c(sframe_role_values(roles, "group"),
                  sframe_role_values(roles, c("outcome", "dependent"))),
    anova_two = c(sframe_role_values(roles, c("factor1", "factor_a")),
                  sframe_role_values(roles, c("factor2", "factor_b")),
                  sframe_role_values(roles, c("outcome", "dependent"))),
    ancova = c(sframe_role_values(roles, c("group", "factor")),
               sframe_role_values(roles, c("covariates", "covariate")),
               sframe_role_values(roles, c("outcome", "dependent"))),
    repeated_anova = sframe_role_values(roles, c("measures", "variables")),
    efa_solution = sframe_role_values(roles, c("items", "variables")),
    kruskal_wallis = c(sframe_role_values(roles, "group"),
                       sframe_role_values(roles, c("outcome", "dependent"))),
    friedman = sframe_role_values(roles, c("measures", "variables")),
    correlation_pearson = c(sframe_role_values(roles, "x"),
                            sframe_role_values(roles, "y")),
    correlation_spearman = c(sframe_role_values(roles, "x"),
                             sframe_role_values(roles, "y")),
    correlation_kendall = c(sframe_role_values(roles, "x"),
                            sframe_role_values(roles, "y")),
    # Each role alias the runner reads, so the resolver and the runner agree.
    partial_correlation = c(sframe_role_values(roles, c("x", "predictor")),
                            sframe_role_values(roles, c("y", "outcome", "dependent")),
                            sframe_role_values(roles, c("controls", "control", "covariates"))),
    regression_linear = c(sframe_role_values(roles, c("predictors", "covariates")),
                          sframe_role_values(roles, c("dependent", "outcome"))),
    regression_logistic_binary = c(sframe_role_values(roles, c("predictors", "covariates")),
                                   sframe_role_values(roles, c("dependent", "outcome"))),
    regression_logistic_ordinal = c(sframe_role_values(roles, c("predictors", "covariates")),
                                    sframe_role_values(roles, c("dependent", "outcome"))),
    regression_logistic_multinomial = c(sframe_role_values(roles, c("predictors", "covariates")),
                                        sframe_role_values(roles, c("dependent", "outcome"))),
    firth_logistic = c(sframe_role_values(roles, c("predictors", "covariates")),
                       sframe_role_values(roles, c("dependent", "outcome"))),
    moderation = c(sframe_role_values(roles, "predictor"),
                   sframe_role_values(roles, "moderator"),
                   sframe_role_values(roles, c("outcome", "dependent"))),
    mediation = c(sframe_role_values(roles, c("predictor", "x")),
                  sframe_role_values(roles, "mediator"),
                  sframe_role_values(roles, c("outcome", "dependent", "y"))),
    vars
  )
}

sframe_result_from_report <- function(report, test = report$method %||% "") {
  out <- sframe_plain(unclass(report))
  out$test <- test
  # Keep the original classed object too: sframe_plot_for_result() dispatches
  # plot.sframe_quality_report()/plot.sframe_reliability_report()/etc. on
  # this, since the unclassed, analysis-plan-field-merged `out` above is not
  # safe to iterate as if every element were still a per-scale/report entry.
  sframe_set_runtime(out, "report", report)
}

# Objects a result needs in this R session alone: the classed report behind
# a psychometric result, a fitted topic model. They sit in an attribute,
# which jsonlite::toJSON() leaves out, so every result list serialises as it
# stands. A fitted stm model inside the list stopped a host serialising the
# results at all. Read them with sframe_runtime().
sframe_set_runtime <- function(result, name, value) {
  runtime <- attr(result, "sframe_runtime") %||% list()
  runtime[[name]] <- value
  attr(result, "sframe_runtime") <- runtime
  result
}

sframe_runtime <- function(result, name) {
  attr(result, "sframe_runtime")[[name]]
}

# A report's own fields as plain data: classed lists unclassed, and calls,
# functions, environments and S4 objects dropped, since none of them has a
# JSON form. psych's KMO and parallel-analysis objects carry their call.
sframe_plain <- function(x) {
  if (is.data.frame(x)) return(x)
  if (is.list(x)) {
    keep <- !vapply(x, function(v) {
      is.language(v) || is.function(v) || is.environment(v) || isS4(v)
    }, logical(1))
    x <- x[keep]
    if (!is.null(oldClass(x))) x <- unclass(x)
    x[] <- lapply(x, sframe_plain)
  }
  x
}

#' The second table a result carries, if it has one
#'
#' Some results hold a table beside their main one that a reader needs: a
#' quanteda result's leading features, a moderation's conditional slopes at
#' the moderator's own values, or the counts a descriptives analysis gives for the
#' choice items it names. Both report engines render whatever this returns,
#' under its own caption, so the 2 cannot drift on what a result shows.
#'
#' This is exported because the Quarto report template runs in a separate R
#' session against the installed package, so everything it calls has to be
#' part of the public surface. A template calling an internal through `:::`
#' fails there and the renderer falls back to the built-in HTML engine without
#' saying why.
#'
#' @param result One research question's result from [run_analysis_plan()].
#'
#' @return A list with `table` and `caption`, or `NULL` where the result has no
#'   second table.
#' @noRd
#' @seealso [run_analysis_plan()], [render_report()], [sframe_syntax_result()]
#'
#' @examples
#' instr <- sframe_instrument("Moderation demo", components = list(
#'   sframe_item("y", "Outcome", type = "numeric"),
#'   sframe_item("x", "Predictor", type = "numeric"),
#'   sframe_item("w", "Moderator", type = "numeric")
#' ))
#' sframe_plan(instr) <- list(list(
#'   id = "RQ1", research_question = "Does w moderate x?",
#'   family = "inferential", method = "moderation",
#'   roles = list(outcome = "y", predictor = "x", moderator = "w")
#' ))
#'
#' set.seed(1)
#' n <- 80
#' responses <- data.frame(x = rnorm(n), w = rnorm(n))
#' responses$y <- 0.4 * responses$x + 0.3 * responses$w +
#'   0.35 * responses$x * responses$w + rnorm(n, sd = 0.6)
#' results <- run_analysis_plan(responses, instr)
#'
#' # the conditional slopes, at the moderator's own values
#' sframe_result_supplement(results$RQ1)
#' @family Report functions
sframe_result_supplement <- function(result) {
  if (!is.list(result)) return(NULL)
  test <- result$test %||% ""

  # MCDA: the matrices the ranking table summarises.
  if (identical(test, "quality")) return(sframe_problems_supplement(result))
  if (identical(test, "dematel")) return(sframe_dematel_supplement(result))
  if (identical(test, "electre")) return(sframe_electre_supplement(result))

  if (identical(test, "moderation") &&
      is.data.frame(result$conditional_effects) &&
      nrow(result$conditional_effects) > 0) {
    grid <- result$conditional_effects
    vars <- result$vars %||% character(0)
    shown <- function(v) { l <- result$var_labels[v]; if (length(l) && !is.na(l)) sframe_quote_long_label(unname(l)) else v }
    mod_name <- if (length(vars) >= 3) shown(vars[[3]]) else "moderator"
    x_name <- if (length(vars) >= 2) shown(vars[[2]]) else "predictor"
    out <- data.frame(
      Level = as.character(grid$level %||% seq_len(nrow(grid))),
      check.names = FALSE, stringsAsFactors = FALSE
    )
    # Each simple slope with its SE, 95% CI, t and p (Aiken & West, 1991),
    # as numbers the APA layer formats. A result saved before 0.4.3 has no
    # SE, and leaves those columns blank.
    na <- rep(NA_real_, nrow(grid))
    out[[sprintf("%s value", mod_name)]] <- grid$moderator_value
    out[[sprintf("Slope of %s", x_name)]] <- grid$simple_slope
    out$SE <- grid$se %||% na
    out$ci_low <- grid$ci_low %||% na
    out$ci_high <- grid$ci_high %||% na
    out$t <- grid$t %||% na
    out$p <- grid$p %||% na
    return(list(
      table = out,
      caption = sprintf("Conditional effect of %s at values of %s",
                        x_name, mod_name)))
  }

  # A cross-tab with percent set: each count with its percentage beside it,
  # totals included, as APA 7 shows a contingency table.
  if (identical(test, "crosstab") && is.data.frame(result$percent_table)) {
    tot <- result$totals
    pct <- result$percent_table
    out <- tot
    for (j in names(tot)[-1]) {
      out[[j]] <- sprintf("%s (%.1f%%)", format(tot[[j]], trim = TRUE), pct[[j]])
    }
    label <- c(row = "row percentages", column = "column percentages",
               total = "percentages of the total")[[result$percent]]
    return(list(table = out, caption = sprintf("Counts with %s", label)))
  }

  # The quanteda DFM runner's leading features, which its own prompt asks a
  # reader to review.
  if (is.data.frame(result$top_features) && nrow(result$top_features) > 0) {
    return(list(table = result$top_features, caption = "Leading features"))
  }

  # A descriptives block that named choice items alongside numeric ones counts
  # the choice items in a table of their own.
  if (identical(test, "descriptives") && is.data.frame(result$categorical) &&
      nrow(result$categorical) > 0 &&
      !identical(result$categorical, result[["table"]])) {
    return(list(table = result$categorical,
                caption = "Counts and percentages for choice items"))
  }
  NULL
}

# v0.3.4: formatted result tables for the inferential runners, suitable for
# knitr::kable(). Built centrally from each runner's existing fields so the
# runners themselves stay untouched; results that already carry a table
# (frequency, crosstab) keep it.
sframe_result_table <- function(result) {
  # [[ ]], not $: $ matches a name partly, so a result with a table_note and
  # no table returned its note as the table, and the report printed none.
  if (!is.null(result[["table"]]) || !is.null(result[["error"]])) return(result[["table"]])
  # A value that rounds to 0 prints as 0.00, not -0.00, and a model
  # coefficient below .01 in size gets 3 decimals, so a slope of 0.004 with
  # p < .001 no longer prints as 0.00.
  fmt <- function(x, d = 2) {
    x <- as.numeric(x)
    s <- formatC(x, digits = d, format = "f")
    s <- sub("^-(0\\.0+)$", "\\1", s)
    ifelse(is.na(x), "", s)
  }
  coef_fmt <- function(x) {
    x <- as.numeric(x)
    ifelse(!is.na(x) & x != 0 & abs(x) < .01, fmt(x, 3), fmt(x))
  }
  # An odds ratio past 999 comes from separation, not from data, and its
  # digits mean nothing (an OR of 25475448.66): it prints as >999, and
  # its reciprocal as <0.001.
  or_fmt <- function(x) {
    x <- as.numeric(x)
    ifelse(!is.na(x) & x > 999, ">999",
           ifelse(!is.na(x) & x < 0.001, "<0.001", fmt(x)))
  }
  test <- result$test %||% ""
  # Every column is numeric where it holds a number, named by its statistic,
  # so sframe_apa_cells() prints it as APA 7 asks in every engine and in
  # Studio: p as .032 or <.001 with no = sign, a statistic bounded by 1
  # without its leading zero, a CI as its lower and upper limits under 1
  # heading. Only an odds ratio stays text, for its >999 cap.
  ci_cols <- function(ci) {
    ci <- as.numeric(ci)
    if (length(ci) >= 3) ci <- ci[2:3]
    if (length(ci) < 2) ci <- c(NA_real_, NA_real_)
    list(ci_low = ci[1], ci_high = ci[2])
  }
  switch(
    test,
    correlation_pearson  = ,
    correlation_spearman = ,
    correlation_kendall  = {
      sym <- switch(result$method, spearman = "r_s", kendall = "tau", "r")
      out <- data.frame(
        Statistic = switch(result$method, pearson = "Pearson r", spearman = "Spearman rho",
                           kendall = "Kendall tau", "Correlation"),
        n = result$n, df = result$df %||% NA_real_,
        est = result$r, p = result$p,
        ci_cols(result$ci),
        `Effect size` = result$effect_label %||% "",
        check.names = FALSE, stringsAsFactors = FALSE)
      names(out)[names(out) == "est"] <- sym
      if (is.null(result$df)) out$df <- NULL
      # A correlation's interval is bounded by 1 like the estimate, so APA 7
      # drops its leading zero too (.48, .71).
      attr(out, "sframe_format") <- list(bounded = c("ci_low", "ci_high"))
      out
    },
    regression_linear = {
      co <- result$coefficients
      if (!is.data.frame(co)) return(NULL)
      # APA 7's order: B, its SE and 95% CI, then beta, t and p. A result
      # saved before 0.4.3 has no interval or beta, and leaves them blank.
      na <- rep(NA_real_, nrow(co))
      out <- data.frame(
        Predictor = rownames(co),
        B = co[[1]], SE = co[[2]],
        `95% CI LL` = co[["ci_low"]] %||% na,
        `95% CI UL` = co[["ci_high"]] %||% na,
        beta = co[["beta"]] %||% na,
        t = co[[3]], p = co[[4]],
        check.names = FALSE, stringsAsFactors = FALSE, row.names = NULL
      )
      names(out)[names(out) == "beta"] <- "\u03b2"
      out
    },
    t_test_ind = data.frame(
      Group = result$groups,
      n = c(result$n1, result$n2),
      Mean = c(result$mean1, result$mean2),
      SD = c(result$sd1, result$sd2),
      stringsAsFactors = FALSE
    ),
    mann_whitney = data.frame(
      Group = result$groups,
      n = c(result$n1, result$n2),
      Median = c(result$median1, result$median2),
      stringsAsFactors = FALSE
    ),
    anova_one = data.frame(
      Statistic = if (isTRUE(result$welch)) "Welch's F" else "F",
      df1 = result$df1,
      df2 = round(result$df2, 2),
      F = result$F_stat,
      p = result$p,
      eta2 = result$eta2,
      check.names = FALSE, stringsAsFactors = FALSE
    ),
    kruskal_wallis = data.frame(
      Statistic = "H",
      df = result$df,
      H = result$H,
      p = result$p,
      eta2 = result$eta2,
      check.names = FALSE, stringsAsFactors = FALSE
    ),
    t_test_pair = data.frame(
      Variable = result$vars,
      n = result$n,
      Mean = c(result$mean_x, result$mean_y),
      SD = c(result$sd_x %||% NA_real_, result$sd_y %||% NA_real_),
      stringsAsFactors = FALSE
    ),
    wilcoxon_pair = data.frame(
      Variable = result$vars,
      n = result$n,
      Median = c(result$median_x, result$median_y),
      stringsAsFactors = FALSE
    ),
    friedman = data.frame(
      Statistic = "Friedman \u03c7\u00b2",
      df = result$df, n = result$n,
      chi2 = result$statistic,
      p = result$p,
      W = result$W %||% (result$statistic / (result$n * (length(result$vars) - 1))),
      check.names = FALSE, stringsAsFactors = FALSE
    ),
    partial_correlation = {
      out <- data.frame(
        Statistic = "Partial r",
        n = result$n,
        r = result$r,
        p = result$p,
        ci_cols(result$ci),
        Controls = paste(result$controls, collapse = ", "),
        check.names = FALSE, stringsAsFactors = FALSE
      )
      attr(out, "sframe_format") <- list(bounded = c("ci_low", "ci_high"))
      out
    },
    regression_logistic_binary = {
      co <- result$coefficients
      if (!is.data.frame(co)) return(NULL)
      data.frame(
        Term = rownames(co),
        B = co[["Estimate"]], SE = co[["Std. Error"]],
        z = co[["z value"]] %||% (co[["Estimate"]] / co[["Std. Error"]]),
        p = co[["Pr(>|z|)"]],
        OR = or_fmt(co[["odds_ratio"]]),
        `95% CI LL` = or_fmt(co[["or_ci_low"]] %||% NA_real_),
        `95% CI UL` = or_fmt(co[["or_ci_high"]] %||% NA_real_),
        check.names = FALSE, stringsAsFactors = FALSE, row.names = NULL
      )
    },
    firth_logistic = {
      co <- result$coefficients
      if (!is.data.frame(co)) return(NULL)
      data.frame(
        Term = rownames(co),
        B = co[["Estimate"]],
        OR = or_fmt(co[["odds_ratio"]]),
        `95% CI LL` = or_fmt(co[["or_ci_low"]]),
        `95% CI UL` = or_fmt(co[["or_ci_high"]]),
        p = co[["p"]],
        check.names = FALSE, stringsAsFactors = FALSE, row.names = NULL
      )
    },
    regression_logistic_ordinal = {
      co <- result$coefficients
      if (!is.data.frame(co)) return(NULL)
      data.frame(
        Term = rownames(co),
        B = co[["Value"]], SE = co[["Std. Error"]],
        p = co[["p"]] %||% rep(NA_real_, nrow(co)),
        OR = or_fmt(co[["odds_ratio"]]),
        `95% CI LL` = or_fmt(co[["or_ci_low"]]),
        `95% CI UL` = or_fmt(co[["or_ci_high"]]),
        check.names = FALSE, stringsAsFactors = FALSE, row.names = NULL
      )
    },
    regression_logistic_multinomial = {
      co <- result$coefficients
      se <- result$std_errors
      if (!is.matrix(co) || !is.matrix(se)) return(NULL)
      ref <- result$reference %||% "the reference category"
      crit <- stats::qnorm(1 - (1 - (result$conf_level %||% 0.95)) / 2)
      cats <- rownames(co)
      terms <- colnames(co)
      g <- expand.grid(i = seq_along(cats), j = seq_along(terms))
      b <- co[cbind(g$i, g$j)]
      s <- se[cbind(g$i, g$j)]
      data.frame(
        Outcome = paste(cats[g$i], "vs", ref),
        Term = terms[g$j],
        B = b, SE = s, z = b / s,
        p = 2 * stats::pnorm(-abs(b / s)),
        OR = or_fmt(exp(b)),
        `95% CI LL` = or_fmt(exp(b - crit * s)),
        `95% CI UL` = or_fmt(exp(b + crit * s)),
        check.names = FALSE, stringsAsFactors = FALSE, row.names = NULL
      )
    },
    moderation = {
      co <- result$coefficients
      if (!is.data.frame(co)) return(NULL)
      na <- rep(NA_real_, nrow(co))
      data.frame(
        Term = rownames(co),
        B = co[[1]], SE = co[[2]],
        `95% CI LL` = co[["ci_low"]] %||% na,
        `95% CI UL` = co[["ci_high"]] %||% na,
        t = co[[3]], p = co[[4]],
        check.names = FALSE, stringsAsFactors = FALSE, row.names = NULL
      )
    },
    mediation = {
      # vars is outcome, predictor, mediator, as sframe_run_mediation() builds
      # it. Naming them, and reporting a and b, is what lets a reader tell
      # which model produced these effects and see the signs behind the
      # product: 2 negatives give the same positive indirect effect as 2
      # positives, and the table used to show neither. Only the indirect
      # effect has a bootstrap CI; the other rows' limits are blank.
      shown <- function(v) { l <- result$var_labels[v]; if (length(l) && !is.na(l)) sframe_quote_long_label(unname(l)) else v }
      y <- shown(result$vars[[1]]); x <- shown(result$vars[[2]]); m <- shown(result$vars[[3]])
      ci <- as.numeric(unlist(result$indirect_ci)[1:2])
      if (length(ci) < 2 || !all(is.finite(ci))) ci <- c(NA_real_, NA_real_)
      data.frame(
        Effect = c(
          sprintf("a (%s \u2192 %s)", x, m),
          sprintf("b (%s \u2192 %s)", m, y),
          sprintf("Direct (c', %s \u2192 %s)", x, y),
          sprintf("Indirect (a\u00D7b, %s \u2192 %s \u2192 %s)", x, m, y),
          sprintf("Total (c, %s \u2192 %s)", x, y)
        ),
        B = c(result$a_path, result$b_path, result$direct, result$indirect, result$total),
        `95% CI LL` = c(NA, NA, NA, ci[1], NA),
        `95% CI UL` = c(NA, NA, NA, ci[2], NA),
        check.names = FALSE, stringsAsFactors = FALSE
      )
    },
    quality = {
      qr <- sframe_runtime(result, "report")
      if (is.null(qr)) NULL else sframe_quality_checks_table(qr)
    },
    reliability_alpha = {
      rr <- sframe_runtime(result, "report")
      if (is.null(rr)) NULL else sframe_reliability_table(rr, c(alpha = "Alpha", alpha_std = "Alpha (std.)"))
    },
    reliability_omega = {
      rr <- sframe_runtime(result, "report")
      if (is.null(rr)) NULL else sframe_reliability_table(rr, c(alpha = "Alpha", omega_t = "Omega"))
    },
    item_diagnostics = {
      ir <- sframe_runtime(result, "report")
      if (is.null(ir)) NULL else sframe_item_diagnostics_table(ir)
    },
    efa_readiness = {
      er <- sframe_runtime(result, "report")
      # One row, a column per statistic, so each column holds 1 kind of
      # number: KMO, then Bartlett's test of sphericity.
      if (is.null(er)) NULL else data.frame(
        KMO = er$kmo$MSA,
        chi2 = er$bartlett$chisq,
        df = as.integer(er$bartlett$df),
        p = er$bartlett$p.value,
        `Suggested factors` = as.integer(er$suggested_nfactors),
        check.names = FALSE, stringsAsFactors = FALSE
      )
    },
    efa_solution = {
      es <- sframe_runtime(result, "report")
      if (is.null(es) || !is.data.frame(es$loadings_long)) NULL else {
        wide <- stats::reshape(es$loadings_long, direction = "wide",
                               idvar = "item_id", timevar = "factor")
        names(wide) <- sub("^loading\\.", "", names(wide))
        names(wide)[names(wide) == "item_id"] <- "Item"
        num_cols <- vapply(wide, is.numeric, logical(1))
        wide[num_cols] <- lapply(wide[num_cols], function(col) round(col, 3))
        wide
      }
    },
    NULL
  )
}

# One row per scale, flattening sframe_reliability_results()'s per-scale summaries
# into a kable-ready table. `columns` is a named vector mapping the report's
# field name to the column heading to use, since reliability_alpha and
# reliability_omega only ever populate one coefficient or the other.
sframe_reliability_table <- function(rr, columns) {
  rows <- lapply(rr, function(s) {
    if (!is.list(s) || is.null(s$scale_id)) return(NULL)
    row <- data.frame(
      Scale = s$label %||% s$scale_id, `N items` = s$n_items, N = s$n,
      check.names = FALSE, stringsAsFactors = FALSE
    )
    for (field in names(columns)) {
      # Unrounded: the table cell rounds once, as the APA sentence does, so
      # the 2 never differ by a double-rounding step (.8049 read .81 and .80).
      row[[columns[[field]]]] <- s[[field]] %||% NA_real_
    }
    row
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) return(NULL)
  # The scale label stays as the row name: the reference results file keys
  # each value by it, as in "Perceived organisation: Alpha".
  do.call(rbind, rows)
}

# The APA sentence of a reliability block, 1 clause per scale. The omega
# block gives alpha beside omega, since the gap between them is the point:
# omega above alpha says the items load unequally on the scale, which alpha
# assumes away (McDonald, 1999).
sframe_reliability_apa <- function(result) {
  rr <- sframe_runtime(result, "report")
  if (is.null(rr) || !length(rr)) return(result)
  num <- function(v) sprintf("%.2f", v)
  # Alpha with its Feldt interval where one was computed.
  ci <- function(s) {
    if (length(s$alpha_ci) != 2 || any(!is.finite(s$alpha_ci))) return("")
    sprintf(", 95%% CI [%s, %s],", num(s$alpha_ci[[1]]), num(s$alpha_ci[[2]]))
  }
  parts <- vapply(rr, function(s) {
    if (!is.list(s) || is.null(s$scale_id)) return("")
    what <- sprintf("%s (%d items, N = %d)", s$label %||% s$scale_id, s$n_items, s$n)
    if (identical(result$test, "reliability_alpha")) {
      if (is.null(s$alpha)) return("")
      return(sprintf("Cronbach's \u03b1 = %s%s for %s", num(s$alpha), ci(s), what))
    }
    if (is.null(s$omega_t)) {
      return(sprintf("McDonald's \u03c9 was not computed for %s, %s", what,
                     s$omega_note %||% "omega could not be computed"))
    }
    alpha <- if (is.null(s$alpha)) "" else sprintf(", against \u03b1 = %s", num(s$alpha))
    sprintf("McDonald's \u03c9 = %s for %s%s", num(s$omega_t), what, alpha)
  }, character(1))
  parts <- parts[nzchar(parts)]
  if (length(parts)) result$apa <- paste0(paste(parts, collapse = "; "), ".")
  result
}

# sframe_item_results() is keyed by scale id, each holding its own item-level
# diagnostics data.frame; stack them into one table with a Scale column so
# every item across every scale shows in one place.
sframe_item_diagnostics_table <- function(ir) {
  rows <- lapply(ir, function(s) {
    if (!is.list(s) || !is.data.frame(s$diagnostics)) return(NULL)
    d <- s$diagnostics
    d$Scale <- s$label %||% s$scale_id
    d
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) return(NULL)
  out <- do.call(rbind, rows)
  out <- out[, c("Scale", setdiff(colnames(out), "Scale")), drop = FALSE]
  rownames(out) <- NULL
  out
}

# sframe_quality_results() covers several distinct checks (attention, straight-
# lining, duplicates) in separate nested sections; flatten them into one
# table, one row per check, so the "Do respondents meet quality
# thresholds?" research question has a single table to point at.
sframe_quality_checks_table <- function(qr) {
  rows <- list()
  for (a in qr$attention %||% list()) {
    rows[[length(rows) + 1]] <- data.frame(
      Check = a$label %||% a$check_id %||% "", Type = "Attention check",
      Result = sprintf("%.1f%% pass (%d fail)", (a$pass_rate %||% NA_real_) * 100, a$n_fail %||% NA_integer_),
      stringsAsFactors = FALSE
    )
  }
  for (s in qr$straightline %||% list()) {
    # A scale below straightline_min_items carries flag_rate = NA and
    # checked = FALSE (see sframe_quality_results()), so it is reported as
    # not checked rather than as sprintf() silently rendering "NA% flagged".
    result_text <- if (isFALSE(s$checked)) {
      sprintf("not checked, %d items, minimum %d (straightline_min_items)",
              s$n_items %||% NA_integer_, s$min_items %||% 4L)
    } else {
      sprintf("%.1f%% flagged", (s$flag_rate %||% NA_real_) * 100)
    }
    rows[[length(rows) + 1]] <- data.frame(
      Check = s$scale_id %||% "", Type = "Straight-lining",
      Result = result_text,
      stringsAsFactors = FALSE
    )
  }
  if (!is.null(qr$timing$threshold_seconds) && isTRUE(qr$timing$available)) {
    rows[[length(rows) + 1]] <- data.frame(
      Check = sprintf("Under %.0f seconds", qr$timing$threshold_seconds),
      Type = "Too fast",
      Result = sprintf("%d flagged", length(qr$timing$flagged_rows)),
      stringsAsFactors = FALSE)
  }
  # The check covers every answer, named so beside the scales and questions
  # of the other rows, where it read "duplicates".
  rows[[length(rows) + 1]] <- data.frame(
    Check = "All answers", Type = "Duplicate rows",
    Result = if (isFALSE(qr$duplicates$checked)) {
      "not checked, no respondent ID column"
    } else {
      sprintf("%d flagged", qr$duplicates$n_duplicates %||% 0L)
    },
    stringsAsFactors = FALSE
  )
  if (isTRUE(qr$duplicates$answers_checked)) {
    rows[[length(rows) + 1]] <- data.frame(
      Check = sprintf("Within %s minutes", format(qr$duplicates$window_minutes)),
      Type = "Repeated answers",
      Result = sprintf("%d flagged", length(qr$duplicates$answer_rows %||% integer(0))),
      stringsAsFactors = FALSE)
  }
  if (isTRUE(qr$range$checked)) {
    rows[[length(rows) + 1]] <- data.frame(
      Check = sprintf("%d question%s with limits", length(qr$range$items),
                      if (length(qr$range$items) == 1L) "" else "s"),
      Type = "Outside the accepted range",
      Result = sprintf("%d flagged", length(qr$range$flagged_rows)),
      stringsAsFactors = FALSE)
  }
  # Values the codebook does not accept (sframe_response_problems()), set
  # aside as missing in every analysis. Spaces trimmed and row problems
  # (ids, times) are reported by their own rows above.
  pr <- qr$problems
  if (is.data.frame(pr)) {
    coded <- pr[pr$problem %in% .sframe_problem_stops, , drop = FALSE]
    rows[[length(rows) + 1]] <- data.frame(
      Check = "Every coded answer", Type = "Outside the codebook",
      Result = if (!nrow(coded)) "none" else sprintf(
        "%s in %s, treated as missing", sframe_count_noun(sum(coded$count), "value"),
        sframe_count_noun(length(unique(coded$column)), "column")),
      stringsAsFactors = FALSE)
  }
  if (isTRUE((qr$summary$n_excluded %||% 0L) > 0)) {
    rows[[length(rows) + 1]] <- data.frame(
      Check = "Under the plan", Type = "Excluded",
      Result = sprintf("%d excluded", qr$summary$n_excluded),
      stringsAsFactors = FALSE)
  }
  do.call(rbind, rows)
}

# A condition no runner caught, as a message. Infinite values in the block's
# variables are the cause R does not name, so they are checked first.
sframe_condition_error <- function(e, data, roles, vars) {
  named <- c(vars, unlist(roles, use.names = FALSE))
  infinite <- sframe_infinite_columns(data, named)
  if (length(infinite) > 0) return(sframe_infinite_message(infinite, e))
  msg <- conditionMessage(e)
  if (grepl("is empty|must have|no (usable|complete)|0 \\(non-NA\\) cases", msg)) {
    return(paste0("No usable responses are left for this research question after removing missing values. ",
                  "Check that its variables hold answers. R said: ", msg))
  }
  msg
}

# Runs 1 block. sframe_run_one_block() (R/assumption_checks.R) wraps it, to
# report a pre-declared alternative when an assumption check fails.
sframe_run_one_block_core <- function(block, data, instrument, plots = FALSE,
                                      plot_palette = "web") {
  data <- sframe_analysis_frame(data)
  test <- sframe_analysis_method(block)
  roles <- sframe_analysis_roles(block)
  vars <- sframe_vars_for_method(test, roles, block)
  options <- block$options %||% list()
  # The shared cleaning rule (sframe_clean_data()): a value the codebook
  # does not accept is missing in every analysis, as score_scales() treats
  # it, and the note says how many were set aside. The data quality check
  # sees the responses as collected, and the decision methods validate
  # their own judgements.
  invalid_counts <- integer(0)
  if (!test %in% c("quality", sframe_decision_methods)) {
    data <- sframe_clean_data(data, instrument)
    invalid_counts <- attr(data, "n_invalid") %||% integer(0)
  }
  weights <- sframe_role_values(roles, c("weights", "weight"))
  # Decision methods take their criterion weights through `weights_item` or
  # `options$weights` (a numeric vector), so the frequency-weighting variable
  # role must never be folded into their options.
  if (test %in% sframe_decision_methods) weights <- character(0)
  if (length(weights) > 0 && is.null(options$weights)) {
    options$weights <- weights[1]
  }
  # Optional `group` role on term_freq/tidy_sentiment: resolved into options the same way weights is above, so the 2
  # runners read options$group without knowing about roles at all. Additive
  # only, so every other method's options are untouched.
  if (test %in% c("term_freq", "tidy_sentiment")) {
    group <- sframe_role_values(roles, "group")
    if (length(group) > 0 && is.null(options$group)) {
      options$group <- group[1]
    }
  }
  if (!is.null(block$alpha) && sframe_method_uses_alpha(test)) {
    options$alpha <- block$alpha
  }
  # Every runner's sentence compares p with the block's alpha, read through
  # sframe_alpha(), including the runners that take no options.
  old_alpha <- .sframe_text_label_env$alpha
  .sframe_text_label_env$alpha <- options$alpha
  on.exit(.sframe_text_label_env$alpha <- old_alpha, add = TRUE)

  # A block whose roles give its method no variables would compute on
  # nothing and report N = 0 as a result. It reports why, as an error.
  unread <- sframe_unread_roles_problem(test, roles, block)
  # A direction declared on a method that cannot test one is refused, never
  # dropped in silence.
  # [[ ]], not $: a decision block's options$alternatives would partly match
  alt <- options[["alternative"]]
  alt_problem <- NULL
  if (!is.null(alt) && !identical(alt, "two.sided")) {
    if (!(is.character(alt) && length(alt) == 1 && alt %in% c("greater", "less"))) {
      alt_problem <- "options$alternative must be \"two.sided\", \"greater\" or \"less\"."
    } else if (!test %in% sframe_alternative_methods) {
      alt_problem <- paste0("A one-sided test is not available for ", sframe_method_label(test),
                            ". Remove options$alternative, or plan a method that tests a direction.")
    }
  }
  absent <- if (is.null(unread)) alt_problem %||% sframe_missing_variables_problem(vars, data, instrument)
  # Runners name variables and groups by their labels in result text, set
  # once here for every runner.
  result <- if (!is.null(unread)) {
    list(test = test, error = paste0("No variables to analyse: ", unread))
  } else if (!is.null(absent)) {
    list(test = test, error = absent)
  } else .sframe_with_text_labels(instrument, tryCatch({
    switch(test,
      frequency          = sframe_run_frequency(data, vars, weights = options$weights, instrument = instrument),
      descriptives       = sframe_run_descriptives_result(data, roles, options, instrument),
      missing_data       = sframe_run_missing_result(data, instrument, roles),
      quality            = sframe_result_from_report(sframe_run_quality(data, instrument, roles, options), "quality"),
      scale_descriptives = sframe_run_descriptives_result(data, list(variables = vapply(instrument$scales, function(s) s$id, character(1))), options),
      reliability_alpha  = sframe_reliability_apa(sframe_result_from_report(sframe_reliability_results(data, instrument, scales = sframe_block_scales(roles, instrument), omega = FALSE), "reliability_alpha")),
      reliability_omega  = sframe_reliability_apa(sframe_result_from_report(sframe_reliability_results(data, instrument, scales = sframe_block_scales(roles, instrument), omega = TRUE), "reliability_omega")),
      item_diagnostics   = sframe_result_from_report(sframe_item_results(data, instrument, scales = sframe_block_scales(roles, instrument)), "item_diagnostics"),
      # seeded as the solution is, so both report the same parallel analysis
      efa_readiness      = sframe_with_seed(sframe_block_seed(options[["seed"]] %||% 1L, block$id),
        sframe_result_from_report(sframe_efa_readiness_results(data, instrument, scales = sframe_block_scales(roles, instrument), nfactors = options[["nfactors"]]), "efa_readiness")),
      efa_solution       = sframe_efa_solution_planned(data, instrument, sframe_role_values(roles, c("items", "variables")), options, block$id),
      cfa_lavaan_syntax  = {
        model_id <- sframe_role_values(roles, "model", "")[1]
        model <- sframe_model_by_id(instrument, model_id)
        syntax <- sframe_syntax_cfa(instrument = instrument, model = model, ordered = isTRUE(options$ordered))
        list(test = test, syntax = syntax, apa = "CFA lavaan syntax generated.", prompt = "Fit the generated syntax with lavaan when ready.")
      },
      sem_lavaan_syntax  = {
        model_id <- sframe_role_values(roles, "model", "")[1]
        model <- sframe_model_by_id(instrument, model_id)
        if (is.null(model)) list(test = test, error = "SEM syntax requires a saved model role.")
        else list(test = test, syntax = sframe_syntax_sem(model, instrument), apa = "CB-SEM lavaan syntax generated.", prompt = "Inspect measurement and structural syntax before fitting.")
      },
      # pls_sem is accepted as an alias: real instruments declare the method
      # by the model type, so both ids resolve to the seminr syntax runner
      pls_sem            = ,
      seminr_syntax      = {
        model_id <- sframe_role_values(roles, "model", "")[1]
        model <- sframe_model_by_id(instrument, model_id)
        if (is.null(model)) list(test = test, error = "PLS-SEM syntax requires a saved model role.")
        else list(test = test, syntax = sframe_syntax_pls(model), apa = "PLS-SEM seminr syntax generated.", prompt = "Fit with seminr only when the optional package is installed.")
      },
      crosstab           = sframe_run_crosstab(data, vars, options),
      chi_square         = sframe_run_crosstab(data, vars, options),
      fisher_exact       = sframe_run_fisher(data, roles, options),
      mcnemar            = sframe_run_mcnemar(data, roles, options),
      cochran_q          = sframe_run_cochran_q(data, roles),
      mann_whitney       = sframe_run_mann_whitney(data, vars, instrument, options),
      t_test_ind         = sframe_run_t_test(data, vars, options, instrument),
      t_test_pair        = sframe_run_t_test_pair(data, vars, options),
      kruskal_wallis     = sframe_run_kruskal(data, vars),
      anova_one          = sframe_run_anova_one(data, vars, options),
      anova_two          = sframe_run_anova_two(data, roles),
      ancova             = sframe_run_ancova(data, roles),
      repeated_anova     = sframe_run_repeated_anova(data, roles, options),
      friedman           = sframe_run_friedman(data, roles),
      wilcoxon_pair      = sframe_run_wilcoxon_pair(data, vars, options),
      correlation_pearson  = sframe_run_correlation(data, vars, "pearson", options),
      correlation_spearman = sframe_run_correlation(data, vars, "spearman", options),
      correlation_kendall  = sframe_run_kendall(data, roles, options),
      partial_correlation  = sframe_run_partial_correlation(data, roles, options),
      regression_linear    = sframe_run_regression(data, vars),
      regression_logistic_binary = sframe_run_logistic_binary(data, vars, options),
      regression_logistic_ordinal = sframe_run_ordinal_logistic(data, roles, options),
      regression_logistic_multinomial = sframe_run_multinomial_logistic(data, roles, options),
      firth_logistic     = sframe_run_firth_logistic(data, roles, options),
      topsis             = sframe_run_topsis(data, roles, options, instrument),
      ahp                = sframe_run_ahp(data, roles, options, instrument),
      anp                = sframe_run_anp(data, roles, options, instrument),
      dematel            = sframe_run_dematel(data, roles, options, instrument),
      vikor              = sframe_run_vikor(data, roles, options, instrument),
      moora              = sframe_run_moora(data, roles, options, instrument),
      smart              = sframe_run_smart(data, roles, options, instrument),
      waspas             = sframe_run_waspas(data, roles, options, instrument),
      promethee          = sframe_run_promethee(data, roles, options, instrument),
      electre            = sframe_run_electre(data, roles, options, instrument),
      moderation = sframe_run_moderation(data, roles),
      mediation = sframe_run_mediation(data, roles, options),
      term_freq = sframe_run_term_freq(data, roles, options, instrument),
      co_occurrence = sframe_run_co_occurrence(data, roles, options, instrument),
      topic_model_lda = sframe_run_topic_model_lda(data, roles, options, instrument),
      stm_topics = sframe_run_stm_topics(data, roles, options, instrument),
      ngram_freq = sframe_run_ngram_freq(data, roles, options, instrument),
      term_context = sframe_run_term_context(data, roles, options, instrument),
      co_occurrence_network = sframe_run_cooccurrence_network(data, roles, options, instrument),
      tidy_sentiment = sframe_run_tidy_sentiment(data, roles, options, instrument),
      quanteda_dfm = sframe_run_quanteda_dfm(data, roles, options, instrument),
      list(test = test, error = paste0("Test '", test, "' is unavailable."))
    )
  }, error = function(e) {
    list(test = test, error = sframe_condition_error(e, data, roles, vars))
  }))
  if (!is.null(result$error)) {
    result$error <- sframe_block_error(result$error, block$id, test)
  }

  # Weight sensitivity is opt-in per block via options$sensitivity = TRUE.
  # Attached here, once, rather than inside each of the 7 ranking runners,
  # for the same reason label substitution below is handled centrally.
  result <- tryCatch(
    sframe_attach_sensitivity(result, data, roles, options, instrument),
    error = function(e) result
  )

  # N used and N excluded, for the methods that analyse a fixed set of
  # variables with complete cases only. Responses missing any of them were
  # dropped without a word.
  if (is.null(result$error) && test %in% sframe_listwise_methods && length(vars) &&
      all(vars %in% names(data))) {
    used <- stats::complete.cases(data[, vars, drop = FALSE])
    result$n_total <- nrow(data)
    result$n_used <- sum(used)
    result$n_excluded <- nrow(data) - sum(used)
    if (result$n_excluded > 0) {
      result$p_note <- paste(c(result$p_note, .sframe_with_text_labels(instrument, sprintf(
        "N = %d of %d responses: %d excluded for a missing answer on %s.",
        result$n_used, result$n_total, result$n_excluded,
        paste(sframe_text_var(vars[colSums(is.na(data[, vars, drop = FALSE])) > 0]), collapse = ", ")))),
        collapse = " ")
    }
  }
  # Descriptives and frequency describe each variable on its own answers, so
  # their counts are per variable: every response, those with an answer, and
  # those without one (a blank, or a value outside the codebook set aside
  # above). Named by column, as the table rows are.
  if (is.null(result$error) && test %in% c("descriptives", "frequency")) {
    described <- intersect(unique(c(vars, as.character(result[["table"]]$variable %||% character(0)))),
                           names(data))
    if (length(described)) {
      answered <- vapply(described, function(v) {
        x <- data[[v]]
        sum(!is.na(x) & !(is.character(x) & sframe_is_blank(x)))
      }, integer(1))
      result$n_total <- nrow(data)
      result$n_used <- answered
      result$n_excluded <- nrow(data) - answered
    }
  }
  # The estimator behind each figure the table prints, named in its note.
  if (is.null(result$error)) {
    est <- sframe_estimator_note(result)
    if (length(est) && nzchar(est) &&
        !grepl(est, paste(result$table_note %||% "", collapse = " "), fixed = TRUE)) {
      result$table_note <- paste(c(result$table_note, est), collapse = " ")
    }
  }
  # Values outside the codebook in this block's columns, set aside above.
  block_invalid <- invalid_counts[names(invalid_counts) %in% vars |
                                    sub("__.*$", "", names(invalid_counts)) %in% vars]
  if (is.null(result$error) && length(block_invalid) && sum(block_invalid) > 0) {
    result$n_invalid <- sum(block_invalid)
    result$p_note <- paste(c(result$p_note, sframe_invalid_note(block_invalid)), collapse = " ")
  }
  # The assumption check of a parametric, chi-squared or logistic result.
  if (is.null(result$error) && test %in% sframe_assumption_checked) {
    chk <- tryCatch(.sframe_with_text_labels(instrument, sframe_block_assumptions(test, data, vars)),
                    error = function(e) NULL)
    if (!is.null(chk)) {
      result$assumptions <- chk
      result$p_note <- paste(c(result$p_note, chk$sentence), collapse = " ")
    }
  }
  # A text result states the settings it used, defaults or declared.
  if (is.null(result$error) && test %in% names(sframe_text_defaults)) {
    result$p_note <- paste(c(result$p_note, sframe_text_settings_note(options, test)), collapse = " ")
  }
  # Every text result gives the answers analysed and blank, and how the text
  # was prepared, in its table note.
  if (is.null(result$error) && test %in% .sframe_text_method_ids) {
    item_id <- sframe_role_values(roles, "item", "")[1]
    if (nzchar(item_id) && item_id %in% names(data)) {
      n_used <- length(sframe_clean_text(data, item_id, instrument = instrument))
      result$n_total <- nrow(data)
      result$n_used <- n_used
      result$n_blank <- nrow(data) - n_used
      # The question as the chart names it: its wording, not its id.
      lab <- sframe_label_lookup(instrument)[item_id]
      result$variable_label <- if (length(lab) && !is.na(lab) && nzchar(lab)) unname(lab) else item_id
      result$table_note <- paste(c(result$table_note,
                                   sframe_text_table_note(data, item_id, options, test, n_used)),
                                 collapse = " ")
    }
  }
  # A result with a bootstrap interval says how many resamples it used: 5000
  # everywhere (Hayes, 2018, for indirect effects; Hair et al., 2022, for
  # PLS-SEM). Effect-size intervals used 2000, indirect effects 1000.
  if (is.null(result$error)) {
    boots <- unlist(lapply(result, function(el) if (is.numeric(el)) attr(el, "resamples")))
    n_boot <- c(boots, if (is.numeric(result$nboot)) result$nboot)
    if (length(n_boot)) {
      result$p_note <- paste(c(result$p_note, sprintf("Bootstrap confidence intervals use %s resamples.",
        format(max(n_boot), big.mark = ","))), collapse = " ")
    }
  }
  if (test %in% sframe_alternative_methods) {
    # inside the label lookup, so the expected direction names groups by label
    result <- .sframe_with_text_labels(instrument, sframe_mark_one_sided(result, sframe_alternative(options)))
  }
  # 4 methods returned a table and no sentence, so the report had nothing
  # to quote. Each gets an APA 7 sentence from the numbers it computed.
  if (is.null(result$error) && !nzchar(paste(unlist(result$apa), collapse = ""))) {
    result$apa <- tryCatch(sframe_summary_sentence(result, test), error = function(e) NULL)
  }
  # APA 7 writes a statistic bounded by 1 with no leading zero. Done here,
  # once, for every runner's text.
  result$apa <- sframe_apa_text(result$apa)
  result$prompt <- sframe_apa_text(result$prompt)

  result$research_question <- block$research_question
  result$block_id          <- block$id
  result$family            <- block$family %||% ""
  result$roles             <- roles
  result$options           <- options
  result$options_ignored   <- sframe_ignored_options(test, options)
  result$hypotheses        <- block$hypotheses %||% NULL
  result$decision_rule     <- block$decision_rule %||% ""
  result$interpretation    <- block$interpretation %||% ""
  result$citations         <- sframe_citations_for_test(test)
  # The labels of the model's variables, for the tables built from
  # result$vars (the mediation paths, the moderation conditional effects),
  # which printed ids such as content_quality beside the labels.
  if (length(result$vars)) {
    vl <- sframe_label_lookup(instrument)[as.character(unlist(result$vars))]
    result$var_labels <- vl[!is.na(vl)]
  }
  if (is.null(result[["table"]])) {
    result$table <- tryCatch(sframe_result_table(result), error = function(e) NULL)
  }
  # A small sample gets an advisory naming what suits it.
  if (is.null(result$error) && is.null(result$advisory)) {
    result$advisory <- sframe_result_small_sample_advisory(result)
  }
  # How p was found, where that needs saying: a rank test that could not give
  # its exact p, a repeated-measures ANOVA's sphericity test and correction.
  if (is.null(result$error) && !is.null(result$p_note)) {
    result$advisory <- paste(c(result$advisory, sframe_apa_text(result$p_note)), collapse = " ")
  }
  # A multinomial model fits in nnet, a package a reader may not know, so it
  # carries the R that refits it, as the syntax methods do.
  if (identical(result$test, "regression_logistic_multinomial") &&
      is.null(result$error) && is.null(result$syntax)) {
    result$syntax <- tryCatch(
      paste(sframe_syntax_result(result), collapse = "\n"),
      error = function(e) NULL)
  }
  # The runners above compute on the raw response codes (item ids, coded
  # choice values), so the table they build carries those, not what a
  # reader sees. Substitute labels here, once, for every test type, rather
  # than teaching each runner about the instrument's labels. A text-family
  # id's free-text columns (term, term_a/term_b, before/match/after) are
  # excluded via .sframe_text_free_text_cols: those hold a respondent's own
  # words, not coded values, and humanising them risks silently relabelling
  # a term that happens to collide with an unrelated item's choice code. A
  # coded column on the same table, such as term_freq's `group`, is not in
  # that exclusion list and keeps humanising normally.
  result$table <- tryCatch(
    sframe_humanize_table(result[["table"]], sframe_label_lookup(instrument),
                          exclude_cols = c(.sframe_text_free_text_cols[[test]], "Code")),
    error = function(e) result[["table"]]
  )
  # A cross-tab's totals and percentages name their levels as the counts
  # table does: the row levels in the first column and the column levels in
  # the header. Only those are relabelled, since every other cell is a number.
  lk <- sframe_label_lookup(instrument)
  relabel_levels <- function(tab) {
    if (!is.data.frame(tab) || length(lk) == 0) return(tab)
    swap <- function(x) { h <- lk[x]; ifelse(is.na(h), x, unname(h)) }
    tab[[1]] <- swap(tab[[1]])
    names(tab)[-1] <- swap(names(tab)[-1])
    tab
  }
  result$totals <- relabel_levels(result$totals)
  result$percent_table <- relabel_levels(result$percent_table)
  # A two-group table's Group column holds the group item's codes, which the
  # lookup above leaves alone when several choice sets share them (1 and 2),
  # so it read "1" and "2" beside a sentence naming "Returning guest".
  # It is relabelled from the group item's own choice set.
  if (result$test %in% c("t_test_ind", "mann_whitney") &&
      is.data.frame(result[["table"]]) && "Group" %in% names(result[["table"]]) &&
      length(result$vars) >= 1) {
    labs <- sframe_item_value_labels(instrument, result$vars[1])
    g <- as.character(result[["table"]]$Group)
    hit <- !is.na(g) & g %in% names(labs)
    g[hit] <- unname(labs[g[hit]])
    result[["table"]]$Group <- g
  }
  # Charts name variables by their instrument labels, as the tables do.
  plot_labels <- if (isTRUE(plots)) sframe_label_lookup(instrument) else character(0)
  if (isTRUE(plots) && is.null(result$plot)) {
    result$plot <- .sframe_with_plot_labels(plot_labels,
      sframe_plot_for_result(result, data, palette = plot_palette), instrument)
    if (identical(result$test, "regression_logistic_multinomial")) {
      result$plot <- sframe_relabel_terms(result$plot, plot_labels)
    }
  }
  # A second chart beside the first (first contact section 4a): the
  # standardised coefficients of a regression with 2 predictors or more, and
  # a mediation's path diagram. Each is titled, and both engines draw it
  # after the result's own chart.
  if (isTRUE(plots) && is.null(result$extra_plots)) {
    extra <- switch(result$test %||% "",
      regression_linear = list(list(title = "Standardised coefficients",
        plot = sframe_plot_coefficients(result, data, palette = plot_palette))),
      mediation = list(list(title = "Path diagram",
        plot = sframe_plot_mediation_path(result, palette = plot_palette))),
      NULL)
    extra <- Filter(function(x) inherits(x$plot, "ggplot"), extra %||% list())
    for (k in seq_along(extra)) {
      extra[[k]]$plot <- sframe_relabel_terms(
        .sframe_with_plot_labels(plot_labels, extra[[k]]$plot, instrument), plot_labels)
    }
    if (length(extra)) result$extra_plots <- extra
  }
  if (isTRUE(plots) && identical(result$test, "regression_linear") &&
      is.data.frame(result$diagnostics) && is.null(result$diagnostic_plots)) {
    result$diagnostic_plots <- .sframe_with_plot_labels(plot_labels,
      sframe_plot_regression_diagnostics(result, palette = plot_palette), instrument)
  }
  result
}

#' Run a pre-planned analysis from an instrument's analysis plan
#'
#' Executes every research question defined in the instrument's `analysis_plan`
#' slot against the supplied response data, one research question at a time,
#' as they were planned in SurveyBuilder or in R.
#' Results include APA-formatted statistics, effect sizes, interpretation
#' prompts and reporting references.
#'
#' @param data A `tibble` or `data.frame` of responses, typically produced by
#'   [read_responses()] or [read_sheet_responses()].
#' @param instrument An `sframe` object containing an `analysis_plan`.
#' @param scored Logical. Whether to automatically score scales before running
#'   the analysis. Defaults to `TRUE`.
#' @param plots Logical. When `TRUE` and ggplot2 is installed, supported
#'   research questions gain a `$plot` element holding a brand-styled ggplot object:
#'   bar charts for frequency and chi-square analyses, scatter plots with a
#'   regression overlay for correlation and linear-regression analyses.
#'   Defaults to `FALSE`.
#' @param seed Integer or `NULL`. The random seed the analysis runs under.
#'   Defaults to a fixed value so the same instrument and the same data give
#'   the same answer every time, which is what makes a rendered report usable
#'   as an audit artefact. Every bootstrap confidence interval in the plan, and
#'   the parallel analysis behind the EFA family, depend on it. Pass `NULL` for
#'   the unseeded behaviour of releases before 0.4.1. Each research question's stream
#'   starts from this seed and the research question's id, so a research question gives the same
#'   interval whatever research questions come before it. The caller's own random
#'   stream is restored afterwards, so seeding here does not affect anything
#'   that runs later.
#' @param plot_palette One of `"web"` (brand colours, for on-screen use) or
#'   `"print"` (black, grey and white, for journal-ready print figures).
#'   Applied to every plot attached when `plots = TRUE`. See
#'   [theme_surveyframe()].
#'
#' @param strict Logical. When `TRUE`, an error is raised if any research question fails
#'   or scale scoring fails, listing each failure. When `FALSE`, the default,
#'   failures are kept in the results and counted in their `status`.
#' @param exclusions Logical. When `TRUE`, the default, respondents the plan
#'   excludes are left out of every research question but the data quality
#'   check. The plan excludes through its data quality question: the
#'   `exclude` option names the flags that exclude (`"speed"`,
#'   `"straightline"`, `"missing"`, `"duplicate"`, `"range"`), and an attention check
#'   excludes when its `fail_action` is `"exclude"`. See
#'   [sframe_quality_results()]. The excluded rows and their reasons are in
#'   `attr(results, "exclusions")`, and their number in the `status`. A plan
#'   with no exclusion rule leaves everyone in. `FALSE` analyses everyone.
#'
#' @return An object of class `sframe_analysis_results`, a list with one
#'   element per research question, named by research question id. Its `status` attribute
#'   holds `blocks`, `succeeded`, `failed`, `failed_blocks` and `scoring`, the
#'   outcome of scoring scales before analysis. A normal return can hold
#'   failed research questions, so check `attr(results, "status")$failed` or use
#'   `strict = TRUE`. Each element contains the test result,
#'   APA string, interpretation prompt and reporting-reference metadata.
#'   Inferential analyses also carry a `$table` data frame suitable for
#'   `knitr::kable()`. Pass to [render_results()] to generate a formatted
#'   report.
#' @section Cross-tabulations:
#' A `crosstab` or `chi_square` research question's result carries `$totals`, the
#' counts with a Total row and column. Set `options = list(percent = "row")`,
#' `"column"` or `"total"` for `$percent_table`, the percentages over that
#' denominator. The Total row of row percentages is the column distribution,
#' and the Total column of column percentages is the row distribution. The
#' report then shows each count with its percentage beside it, and the chart
#' draws the percentages.
#' @section Weights:
#' A frequency, descriptives, cross-tabulation or chi-square analysis may name a
#' case-weight column in its `weights` role. The researcher sets a design
#' weight, so it may be a column that is not an
#' item: [validate_sframe()] notes it, and it must then be in the responses,
#' read with `read_responses(meta_cols = )`. A research question whose weight column is
#' missing, or holds a negative, non-finite or non-numeric value, fails with
#' a message saying so.
#'
#' @section Estimators:
#' Each result table's note names the estimator behind its figures. In brief:
#' * Skewness is \eqn{b_1} and kurtosis \eqn{b_2 - 3} (type 3 in e1071),
#'   which SPSS and jamovi replace with the bias-adjusted \eqn{G_1} and
#'   \eqn{G_2}. See [sframe_descriptives_results()].
#' * An independent t-test is Welch's unless `options$var_equal = TRUE`, and
#'   its d is the mean difference over the pooled standard deviation. A
#'   paired t-test gives \eqn{d_z}, the mean difference over the standard
#'   deviation of the differences. Both intervals are percentile bootstraps
#'   under `seed`.
#' * A two-way ANOVA uses Type III sums of squares with sum-to-zero
#'   contrasts, as `car::Anova(type = 3)`, SPSS and jamovi give, so each
#'   effect is tested after the others. ANCOVA also tests each term after
#'   all the others. Partial \eqn{\eta^2} is a term's
#'   sum of squares over itself plus the residual sum of squares.
#' * Mann-Whitney and Wilcoxon signed-rank p values follow R's
#'   `wilcox.test()`: exact with fewer than 50 cases, otherwise the normal
#'   approximation with continuity correction. R 4.6.0 and later give the
#'   exact p with tied ranks too, conditional on the ties. Earlier R uses the
#'   approximation whenever there are ties or zero differences. The result's
#'   `p_method` and `p_note` say which was used, so the same data can give a
#'   slightly different p on an older R.
#' * A chi-square p is asymptotic, or simulated when
#'   `options$simulate_p_value = TRUE` and an expected count is below 5.
#'   McNemar's test on a 2 by 2 table gives the exact binomial p for fewer
#'   than 25 discordant pairs, unless a continuity correction is asked for.
#'
#' @section How answers are coded:
#' Categories follow 1 order in every locale: the codes of the item's choice
#' set as the instrument declares them, then factor levels, then any other
#' value, numbers by value and other text in code point order. A category
#' nobody chose is dropped before a model is fitted.
#' * McNemar's test lays both items out on that order, so each category is
#'   paired with itself. 2 items with different choice sets are refused.
#' * An ordinal logistic outcome is ordered as its choice set declares. The
#'   result's `$outcome_levels` and its sentence give the order.
#' * In every model (linear, binary, ordinal, multinomial and Firth logistic
#'   regression, and the ANCOVA covariates) a `single_choice` or
#'   `multiple_choice` item enters as a category, with 1 indicator term per
#'   category after the first, whatever its codes look like. The first
#'   category with answers is the reference. The result's
#'   `$predictor_coding` lists each categorical predictor's levels, and the
#'   sentence names each reference category.
#' * A binary or Firth logistic model gives the odds of its event, the last
#'   category of its outcome in that order (1 of 0 and 1, the last declared
#'   code of a choice set). `options = list(event = "yes")` names another.
#'   The result's `$event` and `$reference_level`, and its sentence, name
#'   both. A multinomial model's reference is the first category.
#' * In a logistic model's table, an odds ratio above 999 prints as ">999"
#'   and one below 0.001 as "<0.001", since such a value comes from
#'   separation and its digits carry no meaning. That column is text for
#'   this reason. The raw values are numbers in the result's
#'   `$coefficients` (`odds_ratio`, `or_ci_low` and `or_ci_high`).
#' @export
#' @seealso [render_results()], [read_sheet_responses()]
#'
#' @examples
#' instr <- read_sframe(
#'   system.file("extdata", "demos", "two_group.sframe",
#'               package = "surveyframe")
#' )
#' responses <- read_responses(
#'   system.file("extdata", "demos", "two_group_responses.csv",
#'               package = "surveyframe"),
#'   instr,
#'   respondent_id = "respondent_id",
#'   submitted_at = "submitted_at",
#'   meta_cols = "started_at"
#' )
#' \donttest{
#' results <- run_analysis_plan(responses, instr)
#' print(results)
#' }
#' @family Analyse functions
run_analysis_plan <- function(data, instrument, scored = TRUE, plots = FALSE,
                              plot_palette = c("web", "print"), seed = 20260828L,
                              strict = FALSE, exclusions = TRUE) {
  stage_caller <- parent.frame()
  plot_palette <- match.arg(plot_palette)
  sframe_check_instrument(instrument)
  stopifnot(is.data.frame(data))
  # Responses a report already screened carry everyone with them; the plan
  # works out its exclusions from everyone itself.
  if (!sframe_exclusions_on(data)) exclusions <- FALSE
  data <- sframe_unscreened(data)

  # Seeded by default so the same instrument and data give the same answer
  # every time, which is what makes a rendered report usable as evidence.
  # Seeding once here covers every bootstrap interval and the EFA parallel
  # analysis. sframe_with_seed() restores the caller's RNG state on exit.
  # Pass seed = NULL for the pre-0.4.1 behaviour.
  if (!is.null(seed)) {
    old_plan_seed <- .sframe_text_label_env$plan_seed
    .sframe_text_label_env$plan_seed <- seed
    on.exit(.sframe_text_label_env$plan_seed <- old_plan_seed, add = TRUE)
    out <- sframe_with_seed(seed, run_analysis_plan(
      data, instrument, scored = scored, plots = plots,
      plot_palette = plot_palette, seed = NULL, strict = strict,
      exclusions = exclusions))
    # Recorded so render_report() can print it next to the instrument hash: a
    # report should state what reproducing it would take.
    attr(out, "seed") <- seed
    sframe_next_stage(
      paste0("Ran ", length(out), " planned analyses."),
      "write the report with render_report(instrument, responses).",
      caller = stage_caller)
    return(out)
  }
  if (isTRUE(plots)) {
    rlang::check_installed("ggplot2",
      reason = "to attach plots to analysis results (plots = TRUE).")
  }

  plan <- instrument$analysis_plan
  if (is.null(plan) || length(plan) == 0) {
    rlang::abort(
      "No analysis plan found in this instrument. Add research questions to instrument$analysis_plan, or use the SurveyBuilder Analyse menu to build the plan visually.",
      class = "sframe_error"
    )
  }

  # Results are named by block id, so a repeated id makes a block impossible
  # to retrieve by name.
  ids <- vapply(plan, function(b) as.character(b$id %||% "")[1], character(1))
  repeated <- unique(ids[nzchar(ids) & duplicated(ids)])
  if (length(repeated) > 0) {
    rlang::abort(
      paste0("Research question ", sframe_plural(length(repeated), "id"), " used more than once: ",
             paste0("'", repeated, "'", collapse = ", "),
             ". Give every research question its own id."),
      class = "sframe_error"
    )
  }

  # The plan's own exclusion rule, worked out on the data as collected. The
  # data quality check still sees everyone, so it reports whom it excluded.
  # SurveyStudio can switch the rule off for a whole session (see
  # sframe_with_exclusions()).
  excluded <- NULL
  if (isTRUE(exclusions) && sframe_exclusions_on()) {
    ex <- sframe_plan_exclusions(data, instrument)
    if (!is.null(ex) && nrow(ex) > 0) excluded <- ex
  }

  # Score scales first if requested. The outcome is recorded in the results,
  # so an analysis that ran on unscored data says so.
  scoring <- if (!scored) "not requested"
             else if (length(instrument$scales) == 0) "no scales declared"
             else "scored"
  if (scored && length(instrument$scales) > 0) {
    data <- tryCatch(
      score_scales(data, instrument, keep_items = TRUE, keep_meta = TRUE),
      error = function(e) {
        scoring <<- paste0("failed, so blocks ran on unscored data: ",
                           conditionMessage(e))
        sframe_warn_scoring(paste0("Scale scoring failed before analysis, so ",
                                   "blocks run on unscored data: ",
                                   conditionMessage(e)))
        data
      }
    )
  }

  # Each block starts its own random stream from the plan seed and its id, so
  # adding, removing or moving a block leaves every other block's bootstrap
  # interval as it was. 1 stream for the whole plan gave a t test's d
  # interval [0.097, 1.221] alone and [0.079, 1.180] after a Spearman block
  # The caller's stream is restored by sframe_with_seed() above.
  plan_seed <- .sframe_text_label_env$plan_seed
  screened <- if (is.null(excluded)) data else data[-excluded$row, , drop = FALSE]
  results <- lapply(plan, function(block) {
    if (!is.null(plan_seed)) set.seed(sframe_block_seed(plan_seed, block$id))
    is_quality <- identical(tryCatch(sframe_analysis_method(block),
                                     error = function(e) ""), "quality")
    sframe_run_one_block(block, data = if (is_quality) data else screened,
                         plot_palette = plot_palette,
                         instrument = instrument, plots = plots)
  })
  names(results) <- ids
  failed <- vapply(results, function(r) !is.null(r$error), logical(1))
  status <- list(
    blocks = length(results),
    succeeded = sum(!failed),
    failed = sum(failed),
    failed_blocks = unname(ids[failed]),
    scoring = scoring,
    excluded = if (is.null(excluded)) 0L else nrow(excluded)
  )
  if (isTRUE(strict) && (status$failed > 0 || startsWith(scoring, "failed"))) {
    rlang::abort(
      c(sprintf("%d of %d analysis blocks failed.", status$failed, status$blocks),
        if (status$failed > 0)
          stats::setNames(paste0("'", ids[failed], "': ",
                                 vapply(results[failed], function(r) r$error, character(1))),
                          rep("x", status$failed)),
        if (startsWith(scoring, "failed")) c(x = paste("Scale scoring", scoring))),
      class = "sframe_error"
    )
  }
  # Every APA sentence from demonstration data says so.
  if (sframe_is_demo_data(data)) {
    for (k in seq_along(results)) {
      a <- if (is.list(results[[k]])) results[[k]]$apa else NULL
      if (length(a) == 1 && !is.na(a) && nzchar(a)) {
        results[[k]]$apa <- sframe_demo_stamp(a, on = TRUE)
      }
    }
  }
  sframe_next_stage(
    paste0("Ran ", length(results), " planned analyses."),
    "write the report with render_report(instrument, responses).",
    caller = stage_caller)
  structure(results, class = "sframe_analysis_results", status = status,
            exclusions = excluded)
}

# Runs `code` with the plan's exclusions switched on or off, for SurveyStudio,
# whose reports call run_analysis_plan() themselves.
sframe_with_exclusions <- function(apply, code) {
  old <- .sframe_text_label_env$exclusions
  .sframe_text_label_env$exclusions <- isTRUE(apply)
  on.exit(.sframe_text_label_env$exclusions <- old, add = TRUE)
  force(code)
}

#' @exportS3Method print sframe_analysis_results
print.sframe_analysis_results <- function(x, ...) {
  cat(sprintf("Analysis Results: %s\n", sframe_count_noun(length(x), "research question")))
  status <- attr(x, "status")
  if (!is.null(status)) {
    if (status$failed > 0) {
      cat(sprintf("  %d of %d blocks failed: %s\n", status$failed, status$blocks,
                  paste(status$failed_blocks, collapse = ", ")))
    }
    if (!status$scoring %in% c("scored", "not requested", "no scales declared")) {
      cat(sprintf("  Scale scoring %s\n", status$scoring))
    }
    if (isTRUE((status$excluded %||% 0L) > 0)) {
      cat(sprintf("  %s excluded under the plan's data quality rule\n",
                  sframe_count_noun(status$excluded, "respondent")))
    }
  }
  cat("\n")
  for (i in seq_along(x)) {
    r <- x[[i]]
    cat(sprintf("RQ %d: %s\n", i, r$research_question %||% "(untitled)"))
    if (!is.null(r$error)) {
      cat(sprintf("  Error: %s\n\n", r$error))
    } else {
      cat(sprintf("  Test: %s\n", r$test))
      cat(sprintf("  APA:  %s\n", sframe_apa_plain(r$apa %||% "")))
      if (!is.null(r$advisory)) cat(sprintf("  Note: %s\n", r$advisory))
      cat("\n")
    }
  }
  invisible(x)
}

# Escape HTML and render the limited markdown used in citations (*italic*) so
# references show as italics rather than literal asterisks.
sframe_md_em <- function(x) {
  x <- htmltools_escape(x)
  gsub("\\*([^*]+)\\*", "<em>\\1</em>", x)
}

#' Render analysis results to a formatted HTML report
#'
#' Generates a self-contained HTML report from the output of
#' [run_analysis_plan()]. Each section corresponds to one research question
#' and includes the APA-formatted statistical result, an interpretation space
#' and a reference list.
#'
#' @param results An `sframe_analysis_results` object from [run_analysis_plan()].
#' @param instrument An `sframe` object.
#' @param output_file Character or NULL. Path to the output HTML file. When
#'   NULL, a temporary file is written and its path returned.
#' @param output_path Character or NULL. Alias for `output_file`.
#' @param citation_format Character. The reference format, `"apa"` (APA 7),
#'   the only one the report writes. `"ama"` and `"vancouver"` were accepted
#'   before 0.4.3 and never applied, so they are refused with a message.
#' @param title Character or NULL. Report title. Defaults to the instrument
#'   title with `" -- Results"` appended.
#' @param interpretations Named list or NULL. Written interpretations keyed
#'   by research question id, added after the results are known. A research question
#'   with an entry shows that text in its Interpretation section, labelled
#'   as written after the results. The hypotheses and planned decision rule
#'   a research question declared print before its result, with or without an entry.
#'   Interpretations are
#'   report content only and are never written into the instrument.
#'
#' @return The output file path, invisibly.
#' @export
#' @seealso [run_analysis_plan()], [render_report()]
#'
#' @examples
#' instr <- read_sframe(
#'   system.file("extdata", "demos", "two_group.sframe",
#'               package = "surveyframe")
#' )
#' responses <- read_responses(
#'   system.file("extdata", "demos", "two_group_responses.csv",
#'               package = "surveyframe"),
#'   instr,
#'   respondent_id = "respondent_id",
#'   submitted_at = "submitted_at",
#'   meta_cols = "started_at"
#' )
#' \donttest{
#' results <- run_analysis_plan(responses, instr)
#' out <- render_results(results, instr,
#'                       output_file = tempfile(fileext = ".html"))
#' sframe_show(out)
#' }
#' @family Report functions
render_results <- function(
    results         = NULL,
    instrument,
    output_file     = NULL,
    output_path     = NULL,
    citation_format = "apa",
    title           = NULL,
    interpretations = NULL
) {
  sframe_check_instrument(instrument)
  # The references are written in APA 7 alone. "ama" and "vancouver" passed
  # arg_match() and were never used, so 3 formats gave 1 document and a
  # methods section could name a style the report never applied.
  if (!identical(citation_format, "apa")) {
    shown <- if (is.character(citation_format)) paste(citation_format, collapse = ", ")
             else class(citation_format)[1]
    rlang::abort(
      c(paste0("`citation_format = \"", shown, "\"` is not supported: render_results() ",
               "writes its references in APA 7 only."),
        i = "Use citation_format = \"apa\". \"ama\" and \"vancouver\" were accepted before 0.4.3 and never applied."),
      class = "sframe_error")
  }
  interpretations <- sframe_clean_interpretations(interpretations)

  dest <- output_file %||% output_path %||% tempfile(fileext = ".html")

  # If called with instrument only (no pre-computed results), delegate
  if (is.null(results)) {
    return(render_report(instrument, output_file = dest,
                         interpretations = interpretations, open = FALSE))
  }

  stopifnot(inherits(results, "sframe_analysis_results"))
  report_title <- title %||% paste0(instrument$meta$title, " -- Results")
  report_title_html <- htmltools_escape(report_title)
  instrument_title_html <- htmltools_escape(instrument$meta$title)
  instrument_version_html <- htmltools_escape(instrument$meta$version)

  # Collect all unique citations
  all_citations <- list()
  for (r in results) {
    for (cit_key in names(r$citations %||% list())) {
      all_citations[[cit_key]] <- r$citations[[cit_key]]
    }
  }

  # Build HTML sections
  sections_html <- paste(vapply(seq_along(results), function(i) {
    r <- results[[i]]
    rq <- htmltools_escape(r$research_question %||% paste("Research Question", i))
    apa_str <- r$apa %||% ""
    prompt  <- r$interpretation_prompt %||% r$prompt %||% ""
    interp  <- sframe_written_interpretation(r, interpretations)
    declared <- sframe_declaration_html(r)
    # Cited in text, author and year. The works are listed once, at the end.
    cits <- htmltools_escape(sframe_intext_citation(names(r$citations %||% list())))

    if (!is.null(r$error)) {
      return(sprintf(
        '<section class="rq-block"><h2>RQ %d: %s</h2>
         <div class="error-box">Error: %s</div></section>',
        i, rq, htmltools_escape(r$error)
      ))
    }

    # Build APA-style results table, and the same again for a second table
    # the result carries (see sframe_result_supplement())
    table_html <- function(tbl, caption = NULL) {
      if (!is.data.frame(tbl)) return("")
      # Cells as every report engine prints them.
      tbl <- sframe_apa_cells(tbl)
      # Each value is escaped on its own. htmltools_escape() pastes a vector
      # into one string, which put a whole row, and the whole header, in a
      # single cell.
      escape_each <- function(v) {
        vapply(as.character(v), function(x) htmltools_escape(trimws(x)),
               character(1), USE.NAMES = FALSE)
      }
      # A column of numbers is set flush right, as the other engines set
      # it, from the alignment the table spec gives each column.
      spec_align <- attr(tbl, "sframe_table_spec")$columns$align
      num <- if (length(spec_align) == ncol(tbl)) {
        ifelse(spec_align == "right", ' class="num"', "")
      } else rep("", ncol(tbl))
      rows <- paste(apply(tbl, 1, function(row) {
        cells <- paste(sprintf("<td%s>%s</td>", num, escape_each(row)), collapse = "")
        sprintf("<tr>%s</tr>", cells)
      }), collapse = "")
      headers <- paste(sprintf("<th%s>%s</th>", num, sframe_apa_headings(colnames(tbl))),
                      collapse = "")
      has_pval <- any(grepl(
        "^p$|^p\\.value$|^p_value$|^Pr\\(>",
        colnames(tbl), ignore.case = TRUE
      ))
      foot_html <- if (has_pval) {
        paste0(
          '<tfoot><tr><td colspan="', ncol(tbl), '">',
          "* <em>p</em> &lt; .05, ** <em>p</em> &lt; .01, *** <em>p</em> &lt; .001",
          "</td></tr></tfoot>"
        )
      } else ""
      sprintf(
        '<table class="results-table">%s<thead><tr>%s</tr></thead><tbody>%s</tbody>%s</table>',
        if (is.null(caption)) "" else sframe_apa_caption(caption),
        headers, rows, foot_html
      )
    }
    # Every table titled, and numbered once the page is assembled.
    tbl_html <- table_html(r[["table"]], sframe_result_float_title(r, i))
    supplement <- sframe_result_supplement(r)
    if (!is.null(supplement)) {
      tbl_html <- paste0(tbl_html, table_html(supplement$table, supplement$caption))
    }

    effect_badge <- ""
    if (!is.null(r$effect_label)) {
      effect_class <- gsub("[^a-zA-Z0-9_-]", "", r$effect_label)
      effect_badge <- sprintf(
        '<span class="effect-badge effect-%s">%s effect</span>',
        effect_class, htmltools_escape(r$effect_label)
      )
    }

    sprintf(
      '<section class="rq-block">
        <div class="rq-header">
          <span class="rq-number">RQ %d</span>
          <h2>%s</h2>
        </div>
        <div class="declaration">%s</div>
        <div class="result-box">
          <div class="apa-string">%s %s</div>
          %s
        </div>
        <div class="interpretation-section">
          <h3>%s</h3>
          <div class="prompt-box">%s</div>
          <div class="interp-text">%s</div>
        </div>
        <p class="citation-list">References for this analysis: %s</p>
      </section>',
      i, rq, declared, sframe_apa_html(apa_str), effect_badge,
      tbl_html,
      sframe_interpretation_label,
      sframe_apa_html(prompt),
      if (nzchar(interp)) htmltools_escape(interp) else
        '<span class="empty-interp">Your interpretation will appear here.</span>',
      cits
    )
  }, character(1)), collapse = "\n")

  references_html <- if (length(all_citations) > 0) {
    # Alphabetical, unnumbered and with a hanging indent, as APA lists them.
    entries <- sort(unique(unlist(all_citations)))
    items <- paste(
      sprintf('<div class="csl-entry">%s</div>', vapply(entries, sframe_md_em, character(1))),
      collapse = "\n"
    )
    sprintf('<section class="references"><h2>References</h2>%s</section>', items)
  } else ""

  html <- sprintf('<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="UTF-8">
<meta name="viewport" content="width=device-width, initial-scale=1.0">
<title>%s</title>
<style>
  body { font-family: system-ui, -apple-system, "Segoe UI", Roboto, sans-serif; max-width: 900px;
         margin: 0 auto; padding: 32px 24px; color: #1a1a2e; line-height: 1.6; }
  h1 { font-size: 26px; border-bottom: 3px solid #1a1a2e; padding-bottom: 12px; }
  h2 { font-size: 19px; color: #1a1a2e; margin-top: 0; }
  h3 { font-size: 15px; color: #444; margin: 16px 0 8px; }
  h4 { font-size: 13px; color: #666; margin: 12px 0 6px; }
  .rq-block { background: #fff; border: 1px solid #e0e3ea; border-radius: 10px;
               padding: 28px; margin-bottom: 28px;
               box-shadow: 0 1px 4px rgba(0,0,0,.07); }
  .rq-header { display: flex; align-items: flex-start; gap: 14px; margin-bottom: 20px; }
  .rq-number { background: #1a1a2e; color: #fff; border-radius: 20px;
                padding: 4px 12px; font-size: 12px; font-weight: 700;
                white-space: nowrap; margin-top: 3px; }
  .result-box { background: #e6f7f7; border-left: 4px solid #16B3B1;
                 padding: 14px 18px; border-radius: 0 8px 8px 0; margin-bottom: 18px; }
  .sf-foot { text-align: center; font-size: 12px; color: #94a3b8; margin-top: 40px;
              padding-top: 16px; border-top: 1px solid #eee; }
  .sf-foot a { color: #16B3B1; font-weight: 600; text-decoration: none; }
  .apa-string { font-size: 15px; color: #1a1a2e; }
  .effect-badge { display: inline-block; margin-left: 10px; padding: 2px 9px;
                   border-radius: 12px; font-size: 12px; font-weight: 600; }
  .effect-negligible { background: #f5f5f5; color: #666; }
  .effect-small      { background: #e8f5e9; color: #2e7d32; }
  .effect-medium     { background: #fff3e0; color: #e65100; }
  .effect-large      { background: #fce4ec; color: #c62828; }
  .interpretation-section { margin-bottom: 16px; }
  .prompt-box { background: #fffde7; border: 1px solid #f9a825;
                 border-radius: 6px; padding: 10px 14px; font-size: 13px;
                 color: #5d4037; margin-bottom: 10px; }
  .prompt-box::before { content: "Writing prompt: "; font-weight: 700; }
  .interp-text { font-size: 15px; color: #333; padding: 8px 0; }
  .empty-interp { color: #aaa; font-style: italic; }
  .citation-list { font-size: 13px; color: #555; line-height: 1.8; }
  .results-table { width: 100%%; border-collapse: collapse; font-size: 14px;
                    display: block; overflow-x: auto; max-width: 100%%;
                    margin: 12px 0; }
  .results-table thead tr { border-top: 2px solid #000; border-bottom: 1px solid #000; }
  .results-table tbody tr:last-child td { border-bottom: 2px solid #000; }
  .results-table th { background: none; color: #000; padding: 6px 12px;
                       text-align: left; font-weight: 700; border: none; }
  .results-table td { padding: 5px 12px; border: none; }
  .results-table th.num, .results-table td.num { text-align: right;
                       font-variant-numeric: tabular-nums; }
  .results-table tfoot td { font-size: 12px; font-style: italic; color: #444;
                              border: none; padding-top: 4px; }
  .error-box { background: #fde8e8; border-left: 4px solid #b91c1c;
                padding: 10px 14px; border-radius: 0 6px 6px 0; color: #7f1d1d; }
  .references { margin-top: 40px; border-top: 2px solid #eee; padding-top: 20px; }
  .references .csl-entry { font-size: 14px; margin-bottom: 8px; color: #333; padding-left: 2em; text-indent: -2em; }
  .meta { color: #777; font-size: 13px; margin-bottom: 32px; }
</style>
</head>
<body>
<h1>%s</h1>
<div class="meta">
  Instrument: %s v%s &nbsp;|&nbsp;
  Generated: %s &nbsp;|&nbsp;
  surveyframe package
</div>
%s
%s
<div class="sf-foot">Built with <a href="https://cran.r-project.org/package=surveyframe" target="_blank" rel="noopener">surveyframe</a></div>
</body>
</html>',
    report_title_html, report_title_html,
    instrument_title_html, instrument_version_html,
    htmltools_escape(format(Sys.Date(), "%B %d, %Y")),
    sections_html, references_html
  )

  # Tables numbered in reading order.
  writeLines(sframe_apa_number_floats(html), dest)
  invisible(dest)
}


# An APA 7 sentence for the methods whose runners give a table only: data
# quality, item diagnostics, factor analysis readiness and the factor
# solution. NULL for any other method, or when the numbers are not there.
sframe_summary_sentence <- function(result, test) {
  num <- function(v, d = 2) sframe_apa_number(v, d, bounded = TRUE)
  p_text <- function(p) if (is.na(p)) "" else if (p < .001) "p < .001" else paste0("p = ", num(p, 3))
  switch(test,
    quality = {
      s <- result$summary
      if (is.null(s$n_respondents)) return(NULL)
      n_ex <- as.integer(s$n_excluded %||% 0L)
      paste0(sprintf("Data quality checks flagged %d of %d respondents (%s%%).",
                     as.integer(s$n_flagged %||% 0L), as.integer(s$n_respondents),
                     formatC(100 * (s$flag_rate %||% 0), format = "f", digits = 1)),
             if (n_ex > 0) sprintf(" The plan excludes %d of them, so the other analyses use %d.",
                                   n_ex, as.integer(s$n_respondents) - n_ex))
    },
    item_diagnostics = {
      tab <- result[["table"]] %||% tryCatch(sframe_result_table(result), error = function(e) NULL)
      if (!is.data.frame(tab) || !all(c("Scale", "item_rest_r") %in% names(tab))) return(NULL)
      parts <- vapply(unique(tab$Scale), function(sc) {
        r <- tab$item_rest_r[tab$Scale == sc]
        r <- r[is.finite(r)]
        if (!length(r)) return("")
        lo <- num(min(r)); hi <- num(max(r))
        if (identical(lo, hi)) sprintf("%s for %s", lo, sc) else sprintf("%s to %s for %s", lo, hi, sc)
      }, character(1))
      parts <- parts[nzchar(parts)]
      if (!length(parts)) return(NULL)
      joined <- if (length(parts) == 1) parts
        else if (length(parts) == 2) paste(parts, collapse = " and ")
        else paste0(paste(parts[-length(parts)], collapse = "; "), "; and ", parts[length(parts)])
      paste0("Corrected item-total correlations were ", joined, ".")
    },
    efa_readiness = {
      k <- result$kmo$MSA; b <- result$bartlett
      if (is.null(k) || is.null(b$chisq)) return(NULL)
      sig <- isTRUE(b$p.value < .05)
      sprintf(paste0("Sampling adequacy was measured by the Kaiser-Meyer-Olkin statistic (KMO = %s), and Bartlett's ",
                     "test of sphericity was %s, \u03c7\u00b2(%d) = %s, %s."),
              num(k), if (sig) "significant" else "not significant",
              as.integer(b$df), formatC(b$chisq, format = "f", digits = 2), p_text(b$p.value))
    },
    efa_solution = {
      vt <- result$variance_table
      nf <- result$nfactors
      if (is.null(nf) || !is.data.frame(vt) || !nrow(vt)) return(NULL)
      extraction <- switch(result$method %||% "", minres = "minimum residual", ml = "maximum likelihood",
                           pa = "principal axis", result$method %||% "")
      source <- if (identical(result$nfactors_source, "parallel analysis")) ", the number suggested by parallel analysis" else ""
      sprintf(paste0("An exploratory factor analysis (%s extraction, %s rotation) retained %d %s%s, ",
                     "which together explained %s%% of the variance."),
              extraction, result$rotation %||% "no", as.integer(nf), if (nf == 1) "factor" else "factors",
              source, formatC(100 * utils::tail(vt$cumulative_var, 1), format = "f", digits = 1))
    },
    NULL)
}
