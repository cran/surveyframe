# APA 7 figures, against APA7_FIGURES and APA_FIGURE_RULES in
# helper-apa7-spec.R: the right chart for the result, titled axes, no title
# inside a captioned image, error bars named, bars from 0, legible text,
# greyscale contrast, and the plotted values equal to the table's at 1e-6
# (Step 1b). Charts are checked as the report draws them, through
# sframe_figure_plot().

apa7_charts <- function() {
  out <- list()
  for (nm in APA7_DEMOS) for (r in apa7_results(nm)) {
    if (!is.null(r$error) || !inherits(r$plot, "ggplot")) next
    r$.demo <- nm
    out[[length(out) + 1]] <- r
  }
  out
}

apa7_where <- function(r) sprintf("%s %s:%s", r$test, r$.demo, r$block_id)

apa7_geoms <- function(p) vapply(p$layers, function(l) class(l$geom)[1], "")

# A layer's values on the data scale: ggplot_build() gives transformed
# values for a log axis, so they are transformed back.
apa7_layer_values <- function(p, geom, aes) {
  b <- ggplot2::ggplot_build(p)
  i <- which(apa7_geoms(p) == geom)
  if (!length(i)) return(numeric(0))
  ld <- b$data[[i[1]]]
  v <- unlist(lapply(aes, function(a) as.numeric(ld[[a]])))
  axis <- if (all(grepl("^x", aes))) "x" else "y"
  sc <- b$plot$scales$get_scales(axis)
  if (!is.null(sc) && !is.null(sc$trans) && !identical(sc$trans$name, "identity")) v <- sc$trans$inverse(v)
  if (!is.null(sc) && !is.null(sc$transformation) && !identical(sc$transformation$name, "identity"))
    v <- sc$transformation$inverse(v)
  v[is.finite(v)]
}

# Every expected value has a plotted value within tol, and back.
apa7_same_values <- function(plotted, expected, tol = 1e-6) {
  expected <- as.numeric(expected[is.finite(as.numeric(expected))])
  if (!length(expected) || !length(plotted)) return(FALSE)
  near <- function(a, b) all(vapply(a, function(v) min(abs(b - v)) < tol, TRUE))
  near(expected, plotted) && near(plotted, expected)
}

num <- function(x) suppressWarnings(as.numeric(as.character(x)))

# What each chart plots, and the table or result values it must equal. NULL
# expected values mean the table holds nothing the chart could be checked
# against, itself a problem: a reader cannot find the plotted numbers.
APA7_FIGURE_MATCH <- list(
  frequency = list("GeomCol", "y", function(r) r$table$Frequency),
  crosstab = list("GeomCol", "y", function(r) unlist(r$table[vapply(r$table, is.numeric, TRUE)])),
  fisher_exact = list("GeomCol", "y", function(r) unlist(r$table[vapply(r$table, is.numeric, TRUE)])),
  reliability_alpha = list("GeomCol", "y", function(r) num(r$table$Alpha %||% r$table[["α"]])),
  reliability_omega = list("GeomCol", "y", function(r) c(num(r$table$Alpha %||% r$table[["α"]]), num(r$table$Omega %||% r$table[["ω"]]))),
  item_diagnostics = list("GeomCol", "x", function(r) r$table$item_rest_r %||% r$table[["Item-rest r"]]),
  repeated_anova = list("GeomPoint", "y", function(r) r$descriptives$mean),
  anova_two = list("GeomPoint", "y", function(r) r$cell_means$mean),
  friedman = list("GeomPoint", "y", function(r) r$descriptives$median),
  regression_logistic_binary = list("GeomPoint", "x", function(r) r$coefficients$odds_ratio[-1]),
  regression_logistic_ordinal = list("GeomPoint", "x", function(r) r$coefficients$odds_ratio),
  firth_logistic = list("GeomPoint", "x", function(r) r$coefficients$odds_ratio[-1]),
  regression_logistic_multinomial = list("GeomPoint", "x", function(r) {
    co <- r$coefficients; exp(co[, colnames(co) != "(Intercept)", drop = FALSE]) }),
  mediation = list("GeomCol", "x", function(r) c(r$direct, r$indirect, r$total)),
  missing_data = list("GeomCol", "y", function(r) r$table$missing_prop[r$table$missing_prop > 0]),
  term_freq = list("GeomCol", "y", function(r) r$table$n),
  ngram_freq = list("GeomCol", "y", function(r) r$table$n),
  tidy_sentiment = list("GeomCol", c("ymin", "ymax"), function(r) c(0, r$table$n[r$table$sentiment == "positive"], -r$table$n[r$table$sentiment == "negative"])),
  topic_model_lda = list("GeomCol", "y", function(r) r$table$beta),
  stm_topics = list("GeomCol", "y", function(r) r$table$beta),
  ahp = list(c("GeomPoint", "GeomCol"), c("x", "y"), function(r) r$table$Weight),
  anp = list(c("GeomPoint", "GeomCol"), c("x", "y"), function(r) r$table$Weight),
  topsis = list(c("GeomPoint", "GeomCol"), c("x", "y"), function(r) r$table[["Closeness coefficient"]]),
  vikor = list(c("GeomPoint", "GeomCol"), c("x", "y"), function(r) r$table$Q %||% r$table$Score),
  moora = list(c("GeomPoint", "GeomCol"), c("x", "y"), function(r) r$table[["Ratio system"]]),
  smart = list(c("GeomPoint", "GeomCol"), c("x", "y"), function(r) r$table[["Weighted utility"]]),
  waspas = list(c("GeomPoint", "GeomCol"), c("x", "y"), function(r) r$table$Q %||% r$table$Score),
  promethee = list(c("GeomPoint", "GeomCol"), c("x", "y"), function(r) r$table[["\u03c6"]]),
  dematel = list("GeomPoint", "x", function(r) r$table[["D + R"]])
)

test_that("every chart is the right chart for its result", {
  apa7_skip()
  problems <- character(0)
  for (r in apa7_charts()) {
    spec <- APA7_FIGURES[[r$test]]
    # A descriptives block on choice items is a frequency table, drawn as
    # the frequency chart is (a violin of category codes would be wrong).
    if (identical(r$test, "descriptives") && is.data.frame(r$table) && "Frequency" %in% names(r$table) &&
        !any(c("mean", "Mean") %in% names(r$table))) spec <- APA7_FIGURES$frequency
    if (is.null(spec)) next
    g <- apa7_geoms(r$plot)
    if (!all(spec$geoms %in% g))
      problems <- c(problems, sprintf("%s: draws %s, the spec asks %s (%s)", apa7_where(r),
                                      paste(g, collapse = "+"), paste(spec$geoms, collapse = "+"), spec$chart))
  }
  expect_apa7_clean(problems)
})

test_that("charts have titled axes and no title inside the image", {
  apa7_skip()
  problems <- character(0)
  for (r in apa7_charts()) {
    p <- sframe_figure_plot(r$plot)
    if (nzchar(paste(p$labels$title %||% "", collapse = "")))
      problems <- c(problems, sprintf("%s: a title inside the image", apa7_where(r)))
    b <- tryCatch(ggplot2::ggplot_build(p), error = function(e) NULL)
    if (is.null(b)) next
    th <- ggplot2::theme_get() + p$theme
    blank <- function(el) inherits(tryCatch(ggplot2::calc_element(el, th), error = function(e) NULL), "element_blank")
    pp <- b$layout$panel_params[[1]]
    if (is.null(pp$x) || is.null(pp$y) || r$test %in% c("co_occurrence_network")) next
    labs <- tryCatch(ggplot2::get_labs(p), error = function(e) p$labels)
    for (ax in c("x", "y")) {
      if (blank(paste0("axis.title.", ax)) && blank(paste0("axis.text.", ax))) next
      if (!nzchar(paste(labs[[ax]] %||% "", collapse = "")))
        problems <- c(problems, sprintf("%s: the %s axis has no title", apa7_where(r), ax))
    }
  }
  expect_apa7_clean(problems)
})

test_that("error bars say what they show, and bar charts start at 0", {
  apa7_skip()
  problems <- character(0)
  for (r in apa7_charts()) {
    p <- sframe_figure_plot(r$plot)
    g <- apa7_geoms(p)
    labs <- tryCatch(ggplot2::get_labs(p), error = function(e) p$labels)
    said <- paste(unlist(labs[c("x", "y", "subtitle", "caption")]), collapse = " ")
    if (any(g %in% c("GeomErrorbar", "GeomErrorbarh", "GeomLinerange", "GeomPointrange")) &&
        !grepl("CI|confidence interval|SE|standard error", said))
      problems <- c(problems, sprintf("%s: error bars not named (labels: %s)", apa7_where(r), said))
    spec <- APA7_FIGURES[[r$test]]
    if (isTRUE(spec$zero) && "GeomCol" %in% g) {
      b <- ggplot2::ggplot_build(p)
      pp <- b$layout$panel_params[[1]]
      rng <- c(pp$y.range, pp$x.range)
      ld <- b$data[[which(g == "GeomCol")[1]]]
      base <- c(ld$ymin, ld$xmin)
      if (!any(base == 0, na.rm = TRUE))
        problems <- c(problems, sprintf("%s: bars do not start at 0", apa7_where(r)))
    }
  }
  expect_apa7_clean(problems)
})

test_that("chart text is legible and groups survive greyscale", {
  apa7_skip()
  lum <- function(cols) {
    m <- grDevices::col2rgb(cols) / 255
    f <- function(c) ifelse(c <= 0.03928, c / 12.92, ((c + 0.055) / 1.055)^2.4)
    0.2126 * f(m[1, ]) + 0.7152 * f(m[2, ]) + 0.0722 * f(m[3, ])
  }
  problems <- character(0)
  for (r in apa7_charts()) {
    p <- r$plot
    th <- ggplot2::theme_get() + p$theme
    sz <- suppressWarnings(as.numeric(tryCatch(ggplot2::calc_element("axis.text.x", th)$size, error = function(e) NA))[1])
    if (isTRUE(sz < 8 || sz > 14)) problems <- c(problems, sprintf("%s: axis text %.1f pt", apa7_where(r), sz))
    b <- tryCatch(ggplot2::ggplot_build(p), error = function(e) NULL)
    if (is.null(b)) next
    for (ld in b$data) for (aes in c("fill", "colour")) {
      sc <- tryCatch(b$plot$scales$get_scales(aes), error = function(e) NULL)
      if (is.null(sc) || !inherits(sc, "ScaleDiscrete")) next
      cols <- unique(ld[[aes]]); cols <- cols[!is.na(cols) & cols != "transparent"]
      if (length(cols) >= 2 && length(cols) <= 8 && min(diff(sort(lum(cols)))) < 0.05)
        problems <- c(problems, sprintf("%s: %s levels %s are near-identical in greyscale", apa7_where(r), aes, paste(cols, collapse = " ")))
    }
  }
  expect_apa7_clean(unique(problems))
})

test_that("plotted values equal the table's at 1e-6", {
  apa7_skip()
  problems <- character(0)
  for (r in apa7_charts()) {
    m <- APA7_FIGURE_MATCH[[r$test]]
    if (is.null(m)) next
    g <- apa7_geoms(r$plot)
    k <- which(m[[1]] %in% g)[1]
    if (is.na(k)) { problems <- c(problems, sprintf("%s: no %s layer", apa7_where(r), paste(m[[1]], collapse = " or "))); next }
    aes <- if (length(m[[1]]) > 1) m[[2]][k] else m[[2]]
    plotted <- apa7_layer_values(r$plot, m[[1]][k], aes)
    expected <- tryCatch(m[[3]](r), error = function(e) NULL)
    if (is.null(expected) || !length(expected)) {
      problems <- c(problems, sprintf("%s: the chart plots %s, which no table or result field holds", apa7_where(r), paste(utils::head(round(plotted, 3), 4), collapse = ", ")))
      next
    }
    if (!apa7_same_values(plotted, expected))
      problems <- c(problems, sprintf("%s: plotted %s, table %s", apa7_where(r),
                                      paste(utils::head(signif(plotted, 6), 6), collapse = ", "),
                                      paste(utils::head(signif(num(unlist(expected)), 6), 6), collapse = ", ")))
  }
  expect_apa7_clean(problems)
})
