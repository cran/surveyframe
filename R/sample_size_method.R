# R/sample_size_method.R
# How many respondents a planned method needs, for the Plan dialog's "How many
# respondents?" panel. SurveyStudio sends the method and the expected effect,
# and this answers with sframe_sample_size_plan()'s numbers, or base R's
# power.t.test() for a paired design. A rank test takes the t test's or
# ANOVA's number, enlarged by its asymptotic relative efficiency: 0.955 when
# the data are normal, at least 0.864 whatever their shape (Lehmann, 1975).

sframe_sample_size_for_method <- function(method, effect = NULL, power = 0.80, alpha = 0.05,
                                          groups = 2L, predictors = 1L) {
  rank <- method %in% c("mann_whitney", "wilcoxon_pair", "kruskal_wallis")
  base <- switch(method,
    t_test_ind = , mann_whitney = "t_test",
    t_test_pair = , wilcoxon_pair = "paired",
    anova_one = , kruskal_wallis = "anova",
    correlation_pearson = , correlation_spearman = , correlation_kendall = "correlation",
    regression_linear = "regression",
    NULL)
  if (is.null(base)) {
    return(list(supported = FALSE, method = method,
                message = paste0("No sample-size calculation is built in for ", sframe_method_label(method),
                                 ". Use G*Power or the pwr package, and enter the planned size in Study settings.")))
  }
  effect_name <- switch(base, t_test = "d", paired = "dz", anova = "f", correlation = "r", regression = "f2")
  conventional <- c(d = 0.5, dz = 0.5, f = 0.25, r = 0.30, f2 = 0.15)[[effect_name]]
  assumed <- is.null(effect) || !is.finite(effect)
  if (assumed) effect <- conventional
  n <- switch(base,
    paired = ceiling(stats::power.t.test(delta = effect, sd = 1, sig.level = alpha, power = power,
                                         type = "paired")$n),
    {
      args <- list(type = base, alpha = alpha, power = power)
      args[[switch(base, t_test = "d", anova = "f", correlation = "r", regression = "f2")]] <- effect
      if (base == "anova") args$groups <- groups
      if (base == "regression") args$predictors <- predictors
      suppressWarnings(do.call(sframe_sample_size_plan, args))$estimated_n
    })
  per_group <- if (base %in% c("t_test", "anova")) ceiling(n / if (base == "t_test") 2 else groups)
  out <- list(supported = TRUE, method = method, effect_name = effect_name, effect = effect,
              assumed = assumed, power = power, alpha = alpha, n = as.integer(n),
              per_group = if (!is.null(per_group)) as.integer(per_group))
  unit <- if (base == "paired") "pairs" else "respondents"
  basis <- sprintf("%s = %s, power %s, alpha %s", effect_name, format(effect), format(power), format(alpha))
  out$message <- if (rank) {
    normal <- ceiling(n / 0.955); worst <- ceiling(n / 0.864)
    out$n_rank_normal <- as.integer(normal); out$n_rank_any <- as.integer(worst)
    sprintf("%d %s if the data are normal, up to %d otherwise (the %s's %d, divided by the rank test's efficiency, 0.955 or 0.864). %s.",
            normal, unit, worst, if (base == "paired") "paired t test" else if (base == "anova") "one-way ANOVA" else "t test",
            n, basis)
  } else {
    sprintf("%d %s%s. %s.", n, unit,
            if (!is.null(per_group)) sprintf(" in total, %d per group", per_group) else "", basis)
  }
  if (assumed) out$message <- paste0(out$message, " The effect is the conventional medium one, a placeholder: enter the effect you expect from a pilot or prior studies.")
  out
}
