# The APA 7 spec every table, result line and figure is held to.
#
# Started from an APA 7 benchmark script (apa7_spec.R), whose rules are
# kept as they were, and extended with what each table type and each chart
# must contain.
#
# Sources, by key:
#   PM7     Publication Manual of the American Psychological Association,
#           7th ed. (2020). Chapter 6 (numbers, statistics) and chapter 7
#           (tables and figures, with the sample tables of section 7.21 and
#           sample figures of section 7.36).
#   JARS    Appelbaum, M., Cooper, H., Kline, R. B., Mayo-Wilson, E., Nezu,
#           A. M., & Rao, S. M. (2018). Journal article reporting standards
#           for quantitative research in psychology. American Psychologist,
#           73(1), 3-25. https://doi.org/10.1037/amp0000191
#   BENCH   the APA 7 benchmark scripts, 16_apa7.R and apa7_spec.R.
#   METHOD  the method's own reporting convention, named in `source`.
#
# `confirm = TRUE` marks a rule whose source could not be read while the
# spec was written: the APA Style site answers scripted requests with a
# bot check, the Manual is a book, and JARS is on PsycNet, which the
# session's network does not reach. Such a rule is the spec writer's
# reading of the source and is still to be confirmed. It is never a
# rule made up to fit the code.

# ---- In-text statistics (BENCH) -------------------------------------------
#
# As the benchmark wrote them, with 3 patterns corrected in the port, each a
# flaw in the pattern, not a rule change:
#   V    \\b before the Greek phi never matched (phi is not a word
#        character), so "phi = .19" failed the crosstab rule;
#   p    "p > .999", the form APA 7 gives for a p above .999, did not match;
#   tau  required degrees of freedom, tau(58) =, which neither APA 7 nor
#        the package's other rank statistic (r_s gets them) asks of tau.
#        The sentence gives N instead. Still to be confirmed.
#   chi_or_LR  did not accept chi-square(1, N = 18), the form the "chi"
#        pattern accepts and APA 7 writes.

APA_EL <- list(
  t        = "\\bt\\(\\d+(\\.\\d+)?\\)\\s*=",
  F        = "\\bF\\(\\d+(\\.\\d+)?,\\s*\\d+(\\.\\d+)?\\)\\s*=",
  chi      = "(\u03c7\u00b2|chi-square)\\(\\d+(,\\s*N\\s*=\\s*\\d+)?\\)\\s*=",
  chiN     = "\u03c7\u00b2\\(\\d+,\\s*N\\s*=\\s*\\d+\\)\\s*=",
  H_or_chi = "(\\bH\\(\\d+\\)|\u03c7\u00b2\\(\\d+(,\\s*N\\s*=\\s*\\d+)?\\))\\s*=",
  chi_or_LR = "(\u03c7\u00b2\\(\\d+(,\\s*N\\s*=\\s*\\d+)?\\)|\\bLR\\s*\u03c7\u00b2\\(\\d+\\))\\s*=",
  U        = "\\bU\\s*=",
  VWT      = "\\b(V|W|T)\\s*=",
  Q        = "\\bQ\\(\\d+(,\\s*N\\s*=\\s*\\d+)?\\)\\s*=",
  r        = "\\br\\(\\d+\\)\\s*=",
  rs       = "\\br(s|_s|\u209b)\\(\\d+\\)\\s*=",
  tau      = "(\u03c4|\\btau)(\\(\\d+\\))?\\s*=",
  p        = "\\bp\\s*(=\\s*\\.\\d{2,3}\\b|=\\s*1\\.0{2,3}\\b|<\\s*\\.001\\b|>\\s*\\.999\\b)",
  d        = "\\b(d|g|dz|d_z|d\u2093|d\u2090\u1d65)\\s*=",
  r_es     = "\\br\\s*=",
  eta      = "(\u03b7\u00b2|\u03b7p\u00b2|\u03b7\u209a\u00b2|partial \u03b7\u00b2|\u03c9\u00b2|\u03b5\u00b2)\\s*=",
  R2       = "R\u00b2\\s*=",
  V        = "(\\bV|\u03c6|\\bphi)\\s*=",
  V_or_OR  = "(\\bV|\u03c6|\\bphi|\\bOR)\\s*=",  # phi is not a word character, so no word boundary before it, as for V
  Wk       = "\\bW\\s*=",
  OR       = "\\bOR\\s*=",
  b        = "(\\bb|\\bB|\u03b2)\\s*=",
  alpha    = "\u03b1\\s*=",
  omega    = "\u03c9\\s*=",
  KMO      = "KMO\\s*=",
  indirect = "[Ii]ndirect effect",
  variance = "(variance|% of the variance)",
  CI       = "\\d+%\\s*(bootstrap\\s+)?CI\\s*\\[-?[0-9.]+,\\s*-?[0-9.]+\\]"
)

# What each inferential method's result line must report. Source: JARS,
# Table 1, results section: the test statistic with its degrees of freedom,
# the exact p value, an effect size, and a confidence interval for the
# effect where one can be given. confirm = TRUE (JARS not readable here).
APA_METHOD <- list(
  t_test_ind = list(req = c("t", "p", "d"), rec = "CI"),
  t_test_pair = list(req = c("t", "p", "d"), rec = "CI"),
  mann_whitney = list(req = c("U", "p", "r_es"), rec = "CI"),
  wilcoxon_pair = list(req = c("VWT", "p", "r_es"), rec = "CI"),
  anova_one = list(req = c("F", "p", "eta"), rec = "CI"),
  anova_two = list(req = c("F", "p", "eta")),
  ancova = list(req = c("F", "p", "eta")),
  repeated_anova = list(req = c("F", "p", "eta")),
  kruskal_wallis = list(req = c("H_or_chi", "p", "eta")),
  friedman = list(req = c("chi", "p", "Wk")),
  cochran_q = list(req = c("Q", "p")),
  mcnemar = list(req = c("chi", "p"), rec = "OR"),
  crosstab = list(req = c("chiN", "p", "V"), rec = "CI"),
  fisher_exact = list(req = c("p", "V_or_OR")),
  correlation_pearson = list(req = c("r", "p"), rec = "CI"),
  correlation_spearman = list(req = c("rs", "p"), rec = "CI"),
  correlation_kendall = list(req = c("tau", "p"), rec = "CI"),
  partial_correlation = list(req = c("r", "p"), rec = "CI"),
  regression_linear = list(req = c("R2", "F", "p")),
  regression_logistic_binary = list(req = c("chi", "p", "R2")),
  regression_logistic_ordinal = list(req = c("chi", "p")),
  regression_logistic_multinomial = list(req = c("chi", "p")),
  firth_logistic = list(req = c("chi_or_LR", "p")),
  moderation = list(req = c("b", "p"), rec = "CI"),
  mediation = list(req = c("indirect", "CI")),
  reliability_alpha = list(req = "alpha", rec = "CI"),
  reliability_omega = list(req = "omega"),
  efa_readiness = list(req = c("KMO", "chi", "p")),
  efa_solution = list(req = "variance")
)

# Formatting rules every result line is held to. Each is a perl regex; a
# match is a violation. Source: PM7 sections 6.36 (no leading zero for a
# value that cannot exceed 1), 6.40 to 6.44 (statistics in text, symbols,
# p values, confidence intervals); BENCH for plural-s and missing values.
APA_FORMAT <- list(
  list(id = "leading-zero", severity = "required",
       what = "no leading zero before a value that cannot exceed 1 (p, r, R\u00b2, \u03b7\u00b2, \u03c9\u00b2, \u03b1, \u03c9, V, \u03c6, \u03c4, W, KMO): p = .03, r = .45",
       re = "(?<![\\w])(p|r|rs|r_s|phi|R\u00b2|\u03b7\u00b2|\u03b7p\u00b2|\u03c9\u00b2|\u03b5\u00b2|\u03b1|\u03c9|V|\u03c6|\u03c4|tau|W|KMO|\u03c1)(\\(\\d+(\\.\\d+)?\\))?\\s*[=<>]\\s*-?0\\.\\d"),
  list(id = "p-format", severity = "required",
       what = "p exact to 2 or 3 decimals, or p < .001; never p = .000 or more than 3 decimals",
       re = "\\bp\\s*(=\\s*0?\\.000\\b|=\\s*0?\\.\\d{4,}|<\\s*0?\\.000\\d|=\\s*0\\b)"),
  list(id = "symbol-spelt", severity = "required",
       what = "a statistic is given by its APA symbol: \u03c7\u00b2 not chi-square, \u03c4 not tau, \u03b7\u00b2 not eta-squared, Cram\u00e9r with its accent",
       re = "(chi-square\\s*\\(|\\btau\\s*\\(|\\btau\\s*=|\\bphi\\s*=|eta-squared|\\bCramer's)"),
  list(id = "underscore-subscript", severity = "required",
       what = "subscripts are typeset, not written with an underscore (d_z, r_s)",
       re = "\\b[A-Za-z]{1,2}_[a-z]{1,3}\\b"),
  list(id = "missing-value", severity = "required",
       what = "no NA, NaN, Inf or NULL in reported text",
       re = "\\b(NA|NaN|Inf|NULL)\\b"),
  list(id = "plural-s", severity = "required",
       what = "numbers agree with their nouns: '1 step', '4 alternatives', never 'step(s)'",
       re = "\\w\\(s\\)"),
  list(id = "decimals", severity = "recommended",
       what = "statistics to 2 decimals (3 for p); no number with 4 or more decimals",
       re = "\\d\\.\\d{4,}"),
  list(id = "ci-format", severity = "required",
       what = "a confidence interval reads 95% CI [LL, UL]",
       re = "\\bCI\\b(?!\\s*\\[)")
)

# ---- Table format (BENCH, PM7 sections 7.8 to 7.20) -----------------------

APA_TABLE_RULES <- c(
  number = "each table has a bold number above it: Table 1, Table 2, in order",
  title = "each table has an italic title, a brief description, not a generic word such as 'Results table'",
  consecutive = "tables are numbered in the order they appear",
  headers = "every column has a heading",
  missing_cell = "no NA, NaN, Inf or NULL in a cell (an empty cell or an em dash, with a note)",
  decimals = "a column of numbers uses one number of decimals",
  leading_zero = "no leading zero in a column of values that cannot exceed 1 (p, r, \u03b1, R\u00b2, \u03b7\u00b2, loadings)",
  italic_symbol = "a statistical symbol used as a heading (M, SD, n, p, t, F, r, df) is in italics",
  subgroup_n = "n, not N, for the size of a subgroup",
  note = "a note under a table begins with Note. in italics",
  vertical_rules = "no vertical rules; horizontal rules only above and below the headings and at the foot",
  align = "columns of numbers are not left-aligned (centred, right or decimal-aligned)",
  engines_agree = "the same table has the same headings in both report engines",
  p_cell = "a p column holds .032, <.001 or >.999, with no = sign (the sign belongs to the sentence)",
  symbol_heading = "a statistic heads its column by its symbol (\u03b7\u00b2, not Eta squared; df, not Df1)"
)
GENERIC_TITLES <- c("", "results table", "results", "table", "output")
# Latin-letter symbols only. The benchmark also listed beta, alpha, omega and
# eta squared, but APA 7 sets Greek letters in roman type (PM7 6.45, still
# to be confirmed), so those were dropped in the port.
ITALIC_SYMBOLS <- c("M", "SD", "SE", "N", "n", "p", "t", "F", "r", "df", "U", "z", "H", "Q",
                    "b", "B", "d", "OR", "R\u00b2", "V", "W")
BOUNDED_HEADERS <- "^(p|p value|r|rs|R\u00b2|\u03b1|alpha|\u03c9|omega|\u03b7\u00b2|partial \u03b7\u00b2|\u03c9\u00b2|V|\u03c6|\u03c4|W|KMO|h\u00b2|communality|loading|\u03c1|cronbach's \u03b1|mcdonald's \u03c9)$"
GROUP_HEADERS <- c("group", "condition", "level", "category", "value")
# Headings that spell out a statistic APA 7 heads by its symbol.
SPELT_HEADINGS <- "^(eta squared|partial eta squared|partial eta sq|df[12]|std\\. error|alpha|omega|kendall's w|odds ratio|ci low|ci high)$"

# ---- Table content, per table type ----------------------------------------
#
# `columns` lists the headings a table must print, in this order, each a
# regex matched against the heading's text (italics stripped, spaces
# squeezed). Other columns may sit between them. A CI pair is matched by its
# LL and UL headings, under a spanning "95% CI" heading in the built-in
# engine and flat as "95% CI LL" in the Quarto engine, so a regex accepts
# both. `ci` is "required" where the APA sample table or JARS shows one,
# "recommended" where JARS asks for it "when possible", "none" where neither
# does. `owner` names a choice still open.

ci_ll <- "^(95% CI )?LL$"
ci_ul <- "^(95% CI )?UL$"
p_head <- "^p$"

apa_table <- function(family, columns, source, ci = "none", effect = "",
                      decimals = "2 decimals; p to 3 decimals or <.001",
                      notes = character(0), title = "", confirm = TRUE,
                      owner = character(0), stub = TRUE) {
  list(family = family, columns = columns, source = source, ci = ci,
       effect = effect, decimals = decimals, notes = notes, title = title,
       confirm = confirm, owner = owner, stub = stub)
}

APA7_TABLES <- list(
  # Descriptive
  frequency = apa_table("descriptive",
    c(category = "^(Value|Response|Category)$", n = "^(n|Frequency)$", pct = "^(%|Percent)$"),
    source = "PM7 7.21, sample demographic characteristics table (Characteristic, n, %)",
    decimals = "counts whole; percentages to 1 or 2 decimals, one number per column",
    title = "the question's label"),
  descriptives = apa_table("descriptive",
    c(variable = "^Variable$", n = "^(Valid n|n)$", M = "^M$", SD = "^SD$", ll = ci_ll, ul = ci_ul),
    source = "PM7 7.21, sample descriptive statistics table (Variable, n, M, SD); JARS, descriptive statistics for each variable",
    ci = "recommended", decimals = "2 decimals; counts whole",
    notes = "CI = confidence interval; LL = lower limit; UL = upper limit, when the CI is shown"),
  # Group comparisons
  t_test_ind = apa_table("group",
    c(group = "^Group$", n = "^n$", M = "^M$", SD = "^SD$"),
    source = "PM7 7.21, sample table of several t tests (M and SD per group, t, df, p, d)",
    ci = "recommended", effect = "Cohen's d, in the result line",
    owner = "whether the table repeats t, df, p, d and the CI of the difference, as the APA sample table does, or leaves them to the result line"),
  mann_whitney = apa_table("group",
    c(group = "^Group$", n = "^n$", Mdn = "^Mdn$"),
    source = "METHOD, a rank test reports the median per group (Field, 2018; no APA sample table)",
    effect = "r, in the result line"),
  t_test_pair = apa_table("group",
    c(variable = "^Variable$", n = "^n$", M = "^M$", SD = "^SD$"),
    source = "PM7 7.21, sample table of t tests (M and SD per measure)",
    ci = "recommended", effect = "d_z, in the result line"),
  wilcoxon_pair = apa_table("group",
    c(variable = "^Variable$", n = "^n$", Mdn = "^Mdn$"),
    source = "METHOD, a rank test reports the median per measure (no APA sample table)",
    effect = "r, in the result line"),
  anova_one = apa_table("group",
    c(stat = "^Statistic$", df1 = "^df1$", df2 = "^df2$", value = "^(Value|Estimate|F)$", p = p_head, eta = "^\u03b7\u00b2$"),
    source = "PM7 7.21, sample ANOVA table (df, F, p, \u03b7\u00b2)",
    effect = "\u03b7\u00b2, without its leading zero, 2 or 3 decimals"),
  kruskal_wallis = apa_table("group",
    c(stat = "^Statistic$", df = "^df$", value = "^(Value|Estimate|H)$", p = p_head, eta = "^\u03b7\u00b2(H)?$"),
    source = "METHOD, Tomczak & Tomczak (2014) for \u03b7\u00b2(H); PM7 6.36 for the leading zero",
    effect = "\u03b7\u00b2"),
  posthoc = apa_table("group",
    c(comp = "^Comparison$", diff = "^(Mdiff|M diff|Difference)$", ll = ci_ll, ul = ci_ul, p = p_head),
    source = "PM7 7.21, sample table of a priori or post hoc comparisons (difference, CI, adjusted p)",
    ci = "required", notes = "the correction (Tukey HSD or Holm)",
    owner = "sframe_posthoc_results() returns R's own output (diff, lwr, upr, p adj), printed by no report: whether to give it an APA table"),
  anova_two = apa_table("group",
    c(source = "^(Source|Effect)$", df = "^df$", SS = "^SS$", MS = "^MS$", F = "^F$", p = p_head, eta = "^(Partial \u03b7\u00b2|\u03b7p\u00b2)$"),
    source = "PM7 7.21, sample factorial ANOVA table (Source, df, SS, MS, F, p, partial \u03b7\u00b2)",
    effect = "partial \u03b7\u00b2", notes = "the type of sums of squares"),
  ancova = apa_table("group",
    c(source = "^(Source|Effect)$", df = "^df$", SS = "^SS$", MS = "^MS$", F = "^F$", p = p_head, eta = "^(Partial \u03b7\u00b2|\u03b7p\u00b2)$"),
    source = "PM7 7.21, sample ANOVA table; JARS asks an effect size for every effect",
    effect = "partial \u03b7\u00b2", notes = "the type of sums of squares"),
  repeated_anova = apa_table("group",
    c(stat = "^Statistic$", corr = "^Correction$", df1 = "^df1$", df2 = "^df2$", value = "^(Value|Estimate|F)$", p = p_head, eta = "^(Partial \u03b7\u00b2|\u03b7p\u00b2)$"),
    source = "PM7 7.21, sample ANOVA table; JARS asks the sphericity correction to be named",
    effect = "partial \u03b7\u00b2"),
  friedman = apa_table("group",
    c(stat = "^Statistic$", df = "^df$", n = "^n$", value = "^(Value|Estimate|\u03c7\u00b2)$", p = p_head, W = "^W$"),
    source = "METHOD, Kendall's W for Friedman's test (no APA sample table)",
    effect = "Kendall's W, without its leading zero"),
  crosstab = apa_table("association",
    c(),
    source = "PM7 7.21, sample chi-square table (counts per cell by category)",
    effect = "Cram\u00e9r's V, in the result line", stub = TRUE),
  mcnemar = apa_table("association", c(), source = "PM7 7.21, sample chi-square table", stub = TRUE),
  fisher_exact = apa_table("association", c(), source = "PM7 7.21, sample chi-square table", stub = TRUE),
  # Correlation
  correlation_pearson = apa_table("correlation",
    c(stat = "^Statistic$", n = "^n$", r = "^(Value|Estimate|r)$", p = p_head),
    source = "PM7 7.21, sample correlation table; JARS asks a CI for the effect",
    ci = "recommended", effect = "r, without its leading zero"),
  correlation_spearman = apa_table("correlation",
    c(stat = "^Statistic$", n = "^n$", r = "^(Value|Estimate|rs)$", p = p_head),
    source = "PM7 7.21, sample correlation table", ci = "recommended", effect = "rs"),
  correlation_kendall = apa_table("correlation",
    c(stat = "^Statistic$", n = "^n$", r = "^(Value|Estimate|\u03c4)$", p = p_head),
    source = "PM7 7.21, sample correlation table", ci = "recommended", effect = "\u03c4"),
  partial_correlation = apa_table("correlation",
    c(stat = "^Statistic$", n = "^n$", r = "^(Value|Estimate|r)$", p = p_head, ll = ci_ll, ul = ci_ul),
    source = "JARS, a CI for each effect; the benchmark's apa-mrec-partial_correlation",
    ci = "recommended", effect = "partial r"),
  # Regression
  regression_linear = apa_table("regression",
    c(pred = "^Predictor$", B = "^B$", SE = "^SE$", ll = ci_ll, ul = ci_ul, beta = "^\u03b2$", t = "^t$", p = p_head),
    source = "PM7 7.21, sample multiple regression table (B, 95% CI [LL, UL], SE, \u03b2)",
    ci = "required", effect = "\u03b2 and R\u00b2",
    notes = c("CI = confidence interval; LL = lower limit; UL = upper limit",
              "why a categorical predictor's rows have no \u03b2"),
    confirm = TRUE),
  regression_logistic_binary = apa_table("regression",
    c(term = "^(Term|Predictor)$", B = "^B$", SE = "^SE$", p = p_head, OR = "^OR$", ll = ci_ll, ul = ci_ul),
    source = "JARS, an effect size with its CI; METHOD, Hosmer, Lemeshow & Sturdivant (2013) report B, SE, the odds ratio and its 95% CI",
    ci = "required", effect = "odds ratio"),
  regression_logistic_ordinal = apa_table("regression",
    c(term = "^(Term|Predictor)$", B = "^B$", SE = "^SE$", p = p_head, OR = "^OR$", ll = ci_ll, ul = ci_ul),
    source = "JARS; METHOD, Agresti (2010) for the proportional-odds model",
    ci = "required", effect = "odds ratio"),
  regression_logistic_multinomial = apa_table("regression",
    c(outcome = "^Outcome$", term = "^(Term|Predictor)$", B = "^(b|B)$", SE = "^SE$", z = "^z$", p = p_head, OR = "^OR$", ll = ci_ll, ul = ci_ul),
    source = "JARS; METHOD, Hosmer, Lemeshow & Sturdivant (2013)",
    ci = "required", effect = "odds ratio, with its reference category in the Outcome column"),
  firth_logistic = apa_table("regression",
    c(term = "^(Term|Predictor)$", B = "^B$", OR = "^OR$", ll = ci_ll, ul = ci_ul, p = p_head),
    source = "METHOD, Heinze & Schemper (2002): profile-likelihood CI for the odds ratio",
    ci = "required", effect = "odds ratio"),
  moderation = apa_table("regression",
    c(term = "^(Term|Predictor)$", B = "^B$", SE = "^SE$", t = "^t$", p = p_head),
    source = "PM7 7.21, sample regression table; JARS asks a CI for each effect",
    ci = "recommended", effect = "the interaction's B"),
  mediation = apa_table("regression",
    c(effect = "^Effect$", B = "^(B|Estimate)$", ll = ci_ll, ul = ci_ul),
    source = "METHOD, Hayes (2022): each path with the indirect effect's bootstrap CI; JARS asks a CI for each effect",
    ci = "required", effect = "the indirect effect a\u00d7b",
    notes = "the number of bootstrap samples and the CI type"),
  # Scales
  reliability_alpha = apa_table("scales",
    c(scale = "^Scale$", items = "^(Items|N items|k)$", n = "^(n|N)$", alpha = "^\u03b1$"),
    source = "JARS, reliability of each scale; METHOD, Feldt et al. (1987) for alpha's CI",
    ci = "recommended", effect = "", decimals = "2 decimals, no leading zero"),
  reliability_omega = apa_table("scales",
    c(scale = "^Scale$", items = "^(Items|N items|k)$", n = "^(n|N)$", alpha = "^\u03b1$", omega = "^\u03c9$"),
    source = "JARS; METHOD, McDonald (1999) via psych::omega",
    decimals = "2 decimals, no leading zero"),
  item_diagnostics = apa_table("scales",
    c(scale = "^Scale$", item = "^Item$", M = "^M$", SD = "^SD$", r = "^Item-rest r$"),
    source = "METHOD, item analysis (Nunnally & Bernstein, 1994); no APA sample table",
    owner = "the table prints floor and ceiling twice, as a proportion and as a percentage: which to keep"),
  efa_readiness = apa_table("factor",
    c(KMO = "^KMO$", chi2 = "^\u03c7\u00b2$", df = "^df$", p = p_head),
    source = "METHOD, Kaiser (1974) for KMO; Bartlett (1950); JARS asks the test of sphericity",
    decimals = "KMO without its leading zero; p as .032 or <.001"),
  efa_solution = apa_table("factor",
    c(item = "^Item$"),
    source = "PM7 7.21, sample factor analysis table (items by factor loadings, with the extraction and rotation in a note)",
    notes = "extraction method, rotation, and what bold or a blank cell means",
    owner = "whether loadings keep their leading zero (pattern loadings can exceed 1 after an oblique rotation)"),
  # Quality and missing data (no APA sample table)
  quality = apa_table("quality", c(check = "^Check$", type = "^Type$", result = "^Result$"),
    source = "BENCH; no APA sample table", confirm = FALSE),
  missing_data = apa_table("quality",
    c(variable = "^Variable$", missing = "^Missing n$", valid = "^Valid n$"),
    source = "JARS, missing data per variable", owner = "the table prints missingness twice, as a proportion and as a percentage: which to keep"),
  # Text analysis
  term_freq = apa_table("text", c(term = "^Term$", n = "^n$", pct = "^(%|Percent)$"),
    source = "METHOD, Silge & Robinson (2017), tidytext counts", confirm = FALSE),
  ngram_freq = apa_table("text", c(term = "^(Term|N-gram)$", n = "^n$", pct = "^(%|Percent)$"),
    source = "METHOD, Silge & Robinson (2017)", confirm = FALSE),
  term_context = apa_table("text", c(resp = "^Respondent$", before = "^Before$", match = "^Match$", after = "^After$"),
    source = "METHOD, keyword in context as quanteda::kwic() lays it out (pre, keyword, post)", confirm = FALSE),
  co_occurrence = apa_table("text", c(a = "^Term a$", b = "^Term b$", n = "^n$"),
    source = "METHOD, Silge & Robinson (2017), pairwise counts", confirm = FALSE),
  tidy_sentiment = apa_table("text", c(sent = "^Sentiment$", n = "^n$"),
    source = "METHOD, Silge & Robinson (2017); the lexicon named in a note", confirm = FALSE,
    notes = "the lexicon"),
  topic_model_lda = apa_table("text", c(topic = "^Topic$", term = "^Term$", beta = "^\u03b2$|^Beta$"),
    source = "METHOD, Blei, Ng & Jordan (2003); topicmodels", confirm = FALSE,
    notes = "k, the seed and the method"),
  stm_topics = apa_table("text", c(topic = "^Topic$", term = "^Term$"),
    source = "METHOD, Roberts, Stewart & Tingley (2019); stm", confirm = FALSE,
    notes = "k and the seed"),
  # MCDA
  ahp = apa_table("mcda", c(crit = "^Criterion$", w = "^Weight$", rank = "^Rank$"),
    source = "METHOD, Saaty (1980): priority vector with CR, lambda max, CI and n",
    notes = c("CR, \u03bbmax, CI and n", "how judgements were aggregated"), confirm = TRUE),
  anp = apa_table("mcda", c(node = "^(Node|Criterion)$", w = "^Weight$", rank = "^Rank$"),
    source = "METHOD, Saaty (1996): limit supermatrix priorities", notes = "CR of each comparison"),
  dematel = apa_table("mcda", c(crit = "^Criterion$", D = "^D$", R = "^R$", prom = "^(D \\+ R|Prominence)", rel = "^(D \u2212 R|D - R|Relation)", role = "^Role$"),
    source = "METHOD, Fontela & Gabus (1976); the threshold named in a note", notes = "the threshold"),
  topsis = apa_table("mcda", c(alt = "^Alternative$", dp = "^D\\+$", dm = "^D[-\u2212]$", score = "^Closeness", rank = "^Rank$"),
    source = "METHOD, Hwang & Yoon (1981)", notes = "the weights and their source"),
  vikor = apa_table("mcda", c(alt = "^Alternative$", S = "^S$", R = "^R$", Q = "^Q$", rank = "^Rank$"),
    source = "METHOD, Opricovic & Tzeng (2004): S, R and Q, with the 2 acceptance conditions", notes = "v and the 2 conditions"),
  moora = apa_table("mcda", c(alt = "^Alternative$", score = "^Ratio", rank = "^Rank$"),
    source = "METHOD, Brauers & Zavadskas (2006)", notes = "the reference point"),
  smart = apa_table("mcda", c(alt = "^Alternative$", score = "^(Weighted (utility|score))", rank = "^Rank$"),
    source = "METHOD, Edwards & Barron (1994)"),
  waspas = apa_table("mcda", c(alt = "^Alternative$", wsm = "^WSM$", wpm = "^WPM$", Q = "^Q$", rank = "^Rank$"),
    source = "METHOD, Zavadskas et al. (2012): WSM, WPM and their weighted joint Q", notes = "\u03bb"),
  promethee = apa_table("mcda", c(alt = "^Alternative$", pp = "^\u03c6\\+$", pm = "^\u03c6[-\u2212]$", net = "^\u03c6$|^Net flow", rank = "^Rank$"),
    source = "METHOD, Brans & Vincke (1985)", notes = "each criterion's preference function, q and p"),
  electre = apa_table("mcda", c(alt = "^Alternative$", score = "^(Net outranking|Score)", rank = "^Rank$"),
    source = "METHOD, Roy (1968): concordance and discordance thresholds and the kernel",
    notes = c("the concordance and discordance thresholds", "the discordance rule (range or scale)"))
)

# ---- Figures (BENCH, PM7 sections 7.22 to 7.36) ---------------------------

APA_FIGURE_RULES <- c(
  number = "each figure has a bold number above it: Figure 1, Figure 2, in order",
  title = "each figure has an italic title above it",
  alt = "each figure has alt text (APA 7 on figure accessibility)",
  axes = "both axes of a chart with axes have titles, with units where there are units",
  font = "text in the image is legible: 8 to 14 point at the printed size",
  greyscale = "groups stay distinguishable in greyscale (the print palette)",
  legend = "a legend names its variable and its levels by label, never a code",
  no_title_in_image = "the title sits above the image as text, not inside it, when a report captions the chart",
  error_bars = "error bars are explained in the figure note (95% CI or SE)",
  zero_base = "a bar chart of counts or means starts at 0",
  values_match = "plotted values equal the table's at 1e-6"
)

# Per chart type: the geoms that make the right chart, what the error bars
# show, whether bars start at 0, and the table values the plot must equal
# (checked in test-apa7-figures.R). `confirm = TRUE` where the source is
# PM7's sample figures, not readable here.
apa_figure <- function(chart, geoms, source, error_bars = "", zero = FALSE,
                       match = "", confirm = TRUE, owner = character(0)) {
  list(chart = chart, geoms = geoms, source = source, error_bars = error_bars,
       zero = zero, match = match, confirm = confirm, owner = owner)
}

APA7_FIGURES <- list(
  frequency = apa_figure("bar chart of counts", "GeomCol", "PM7 7.36, sample bar chart", zero = TRUE, match = "Frequency"),
  descriptives = apa_figure("distribution (violin and box plot)", c("GeomViolin", "GeomBoxplot"), "METHOD, Tukey (1977) for the box plot"),
  t_test_ind = apa_figure("box plot with points by group", c("GeomBoxplot", "GeomPoint"), "PM7 7.36, sample figures; Weissgerber et al. (2015) show the data",
    owner = "whether the group chart should be bars of means with 95% CI error bars, as the APA 7 sample says, or the box plot it draws now"),
  mann_whitney = apa_figure("box plot by group", "GeomBoxplot", "METHOD, medians shown for a rank test"),
  t_test_pair = apa_figure("paired lines", c("GeomLine", "GeomPoint"), "METHOD, a paired design drawn as connected points"),
  wilcoxon_pair = apa_figure("paired lines", c("GeomLine", "GeomPoint"), "METHOD"),
  anova_one = apa_figure("box plot by group", "GeomBoxplot", "PM7 7.36", owner = "as for t_test_ind"),
  kruskal_wallis = apa_figure("box plot by group", "GeomBoxplot", "METHOD"),
  ancova = apa_figure("box plot by group", "GeomBoxplot", "PM7 7.36"),
  repeated_anova = apa_figure("line of means with error bars", c("GeomLine", "GeomErrorbar"), "PM7 7.36, sample line graph",
    error_bars = "SE, stated in the note", match = "means and SE"),
  anova_two = apa_figure("interaction plot: lines of cell means with error bars", c("GeomLine", "GeomPoint", "GeomErrorbar"),
    "PM7 7.36, sample line graph", error_bars = "95% CI, stated in the note", match = "cell means"),
  friedman = apa_figure("line of medians", "GeomLine", "METHOD"),
  crosstab = apa_figure("grouped bar chart of counts", "GeomCol", "PM7 7.36, sample bar chart", zero = TRUE, match = "cell counts"),
  fisher_exact = apa_figure("grouped bar chart of counts", "GeomCol", "PM7 7.36", zero = TRUE, match = "cell counts"),
  correlation_pearson = apa_figure("scatter with fitted line", c("GeomPoint", "GeomSmooth"), "PM7 7.36, sample scatterplot"),
  correlation_spearman = apa_figure("scatter with fitted line", c("GeomPoint", "GeomSmooth"), "PM7 7.36"),
  correlation_kendall = apa_figure("scatter with fitted line", c("GeomPoint", "GeomSmooth"), "PM7 7.36"),
  partial_correlation = apa_figure("scatter with fitted line", c("GeomPoint", "GeomSmooth"), "PM7 7.36"),
  regression_linear = apa_figure("observed against fitted", c("GeomPoint", "GeomAbline"), "METHOD, a model-fit plot",
    owner = "whether to add a coefficient plot with 95% CIs, the APA 7 sample for regression"),
  regression_logistic_binary = apa_figure("odds ratios with 95% CI", c("GeomPoint", "GeomErrorbar"), "METHOD, a forest plot",
    error_bars = "95% CI", match = "OR and its CI"),
  regression_logistic_ordinal = apa_figure("odds ratios with 95% CI", c("GeomPoint", "GeomErrorbar"), "METHOD", error_bars = "95% CI", match = "OR and its CI"),
  regression_logistic_multinomial = apa_figure("odds ratios with 95% CI", c("GeomPoint", "GeomErrorbar"), "METHOD", error_bars = "95% CI", match = "OR and its CI"),
  firth_logistic = apa_figure("odds ratios with 95% CI", c("GeomPoint", "GeomErrorbar"), "METHOD", error_bars = "95% CI", match = "OR and its CI"),
  mediation = apa_figure("effects with 95% CI", c("GeomCol", "GeomErrorbar"), "METHOD, Hayes (2022)", error_bars = "95% CI",
    owner = "whether a path diagram, the APA 7 sample for mediation, should replace the bar chart"),
  moderation = apa_figure("simple slopes", c("GeomLine"), "METHOD, Aiken & West (1991)"),
  reliability_alpha = apa_figure("bar chart of coefficients", "GeomCol", "METHOD", zero = TRUE, match = "alpha"),
  reliability_omega = apa_figure("bar chart of coefficients", "GeomCol", "METHOD", zero = TRUE),
  item_diagnostics = apa_figure("bar chart of item-rest r", "GeomCol", "METHOD", zero = TRUE, match = "item-rest r"),
  efa_readiness = apa_figure("scree plot", c("GeomLine", "GeomPoint"), "METHOD, Cattell (1966)"),
  efa_solution = apa_figure("loadings heat map", "GeomTile", "METHOD", match = "loadings"),
  missing_data = apa_figure("bar chart of missing counts", "GeomCol", "METHOD", zero = TRUE),
  term_freq = apa_figure("bar chart of counts", "GeomCol", "METHOD", zero = TRUE, match = "n", confirm = FALSE),
  ngram_freq = apa_figure("bar chart of counts", "GeomCol", "METHOD", zero = TRUE, match = "n", confirm = FALSE),
  tidy_sentiment = apa_figure("bar chart of counts", "GeomCol", "METHOD", zero = TRUE, confirm = FALSE),
  topic_model_lda = apa_figure("bar chart of term probabilities", "GeomCol", "METHOD", zero = TRUE, confirm = FALSE),
  stm_topics = apa_figure("bar chart of term probabilities", "GeomCol", "METHOD", zero = TRUE, confirm = FALSE),
  ahp = apa_figure("dot plot of weights", "GeomPoint", "dot plots for rankings", match = "Weight", confirm = FALSE),
  anp = apa_figure("dot plot of weights", "GeomPoint", "dot plots for rankings", match = "Weight", confirm = FALSE),
  dematel = apa_figure("influence map", c("GeomPoint", "GeomText"), "METHOD, Fontela & Gabus (1976)", confirm = FALSE),
  topsis = apa_figure("dot plot of scores", "GeomPoint", "dot plots for rankings", match = "score", confirm = FALSE),
  vikor = apa_figure("dot plot of Q", "GeomPoint", "dot plots for rankings", match = "Q", confirm = FALSE),
  moora = apa_figure("dot plot of scores", "GeomPoint", "dot plots for rankings", match = "score", confirm = FALSE),
  smart = apa_figure("dot plot of scores", "GeomPoint", "dot plots for rankings", match = "score", confirm = FALSE),
  waspas = apa_figure("dot plot of Q", "GeomPoint", "dot plots for rankings", match = "Q", confirm = FALSE),
  promethee = apa_figure("dot plot of net flow", "GeomPoint", "dot plots for rankings", match = "net flow", confirm = FALSE),
  electre = apa_figure("outranking graph", c("GeomSegment", "GeomPoint"), "outranking graph for ELECTRE", confirm = FALSE)
)

# ---- Report-level tables, found by caption --------------------------------
#
# render_report() adds tables of its own around the plan's results. The
# documentary ones (provenance, plan, survey items, amendments) carry no
# statistic and are held to the format rules only. These carry statistics.

APA7_REPORT_TABLES <- list(
  descriptives_centre = c(apa_table("descriptive",
    c(variable = "^Variable$", n = "^(Valid n|n)$", M = "^M$", SD = "^SD$"),
    source = "PM7 7.21, sample descriptive statistics table; JARS"),
    caption = "^Descriptive statistics: centre and spread"),
  descriptives_shape = c(apa_table("descriptive",
    c(variable = "^Variable$", ll = ci_ll, ul = ci_ul),
    source = "PM7 7.16, a CI in a table names its limits LL and UL under a spanning heading",
    ci = "required"),
    caption = "^Descriptive statistics: shape and interval"),
  scale_reliability = c(apa_table("scales",
    c(scale = "^Scale$", items = "^(Items|k)$", n = "^(n|N)$", alpha = "^α$", omega = "^ω$"),
    source = "JARS, reliability of each scale; PM7 6.36 for the leading zero",
    decimals = "2 decimals, no leading zero"),
    caption = "^Scale reliability"),
  cr_ave = c(apa_table("scales",
    c(scale = "^Scale$", items = "^(Items|k)$", CR = "^CR$", AVE = "^AVE$"),
    source = "METHOD, Fornell & Larcker (1981): CR and AVE per construct",
    decimals = "2 decimals, no leading zero (neither can exceed 1)"),
    caption = "^Composite reliability and average variance extracted"),
  htmt = c(apa_table("scales",
    c(a = "^Scale 1$", b = "^Scale 2$", htmt = "^HTMT$"),
    source = "METHOD, Henseler, Ringle & Sarstedt (2015): the .85 or .90 threshold in a note",
    decimals = "2 decimals, with the leading zero (HTMT can exceed 1)",
    notes = "the threshold used"),
    caption = "^Heterotrait-monotrait ratio"),
  conditional_effects = c(apa_table("regression",
    c(level = "^Level$", slope = "^(Slope|B)", SE = "^SE$", ll = ci_ll, ul = ci_ul, p = p_head),
    source = "METHOD, Hayes (2022) and Aiken & West (1991): each simple slope with its SE, CI and p; JARS asks a CI for each effect",
    ci = "required", decimals = "2 decimals"),
    caption = "^Conditional effect of"),
  item_missing = c(apa_table("quality",
    c(variable = "^Variable$", missing = "^Missing n$", valid = "^Valid n$"),
    source = "JARS, missing data per variable", confirm = TRUE),
    caption = "^Item-wise missingness")
)
