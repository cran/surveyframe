# Two-way ANOVA: a result line with F, df, p and partial eta squared for each
# term, stored cell means, and an interaction plot whose points are those
# means.

two_way_result <- function(palette = "web") {
  dm <- sframe_demo("multi_group", preview = FALSE)
  res <- run_analysis_plan(dm$responses, dm$instrument, plots = TRUE, plot_palette = palette)
  r <- Filter(function(z) identical(z$test, "anova_two"), res)
  list(result = r[[1]], demo = dm)
}

test_that("the anova_two result line gives F, df, p and partial eta squared per term", {
  r <- two_way_result()$result
  terms <- r$table$effect[r$table$effect != "Residuals"]
  expect_length(terms, 3)
  pieces <- strsplit(r$apa, "; ", fixed = TRUE)[[1]]
  expect_length(pieces, 3)
  res_df <- r$table$df[r$table$effect == "Residuals"]
  for (k in seq_along(terms)) {
    expect_match(pieces[k], sprintf("F\\(%d, %d\\) = %.2f", as.integer(r$table$df[k]),
                                    as.integer(res_df), r$table$F[k]))
    expect_match(pieces[k], "p [=<] ")
    expect_match(pieces[k], "partial \u03b7\u00b2 = ", fixed = TRUE)
  }
  expect_match(r$apa, "Type III, with sum-to-zero contrasts", fixed = TRUE)
})

test_that("cell means equal tapply() over the complete rows, in declared order", {
  x <- two_way_result()
  r <- x$result; d <- x$demo$responses
  v <- r$vars
  cc <- d[stats::complete.cases(d[, v]), v]
  y <- sframe_num(cc[[v[3]]])
  m <- tapply(y, list(as.character(cc[[v[1]]]), as.character(cc[[v[2]]])), mean)
  n <- tapply(y, list(as.character(cc[[v[1]]]), as.character(cc[[v[2]]])), length)
  cm <- r$cell_means
  for (k in seq_len(nrow(cm))) {
    expect_equal(cm$mean[k], m[cm[[v[1]]][k], cm[[v[2]]][k]], tolerance = 1e-12)
    expect_identical(cm$n[k], as.integer(n[cm[[v[1]]][k], cm[[v[2]]][k]]))
  }
  expect_identical(sum(cm$n), r$n)
  expect_identical(r$n, as.integer(sum(r$table$df) + 1))
  # The 95% interval is t on n - 1 df.
  k <- 1
  half <- stats::qt(0.975, cm$n[k] - 1) * cm$sd[k] / sqrt(cm$n[k])
  expect_equal(c(cm$ci_low[k], cm$ci_high[k]), cm$mean[k] + c(-half, half), tolerance = 1e-12)
  # Declared order: the levels follow the choice set, not the alphabet.
  declared <- names(sframe_item_value_labels(x$demo$instrument, v[1]))
  expect_identical(unique(cm[[v[1]]]), intersect(declared, unique(cm[[v[1]]])))
})

test_that("the interaction plot draws the stored cell means with 95% CIs", {
  skip_if_not_installed("ggplot2")
  r <- two_way_result()$result
  p <- r$plot
  expect_s3_class(p, "ggplot")
  geoms <- vapply(p$layers, function(l) class(l$geom)[1], "")
  expect_true(all(c("GeomLine", "GeomPoint", "GeomErrorbar") %in% geoms))
  b <- ggplot2::ggplot_build(p)
  pts <- b$data[[which(geoms == "GeomPoint")]]
  expect_equal(sort(pts$y), sort(r$cell_means$mean), tolerance = 1e-9)
  bars <- b$data[[which(geoms == "GeomErrorbar")]]
  expect_equal(sort(bars$ymin), sort(r$cell_means$ci_low), tolerance = 1e-9)
  expect_equal(sort(bars$ymax), sort(r$cell_means$ci_high), tolerance = 1e-9)
  expect_match(p$labels$caption, "95% confidence intervals", fixed = TRUE)
})

test_that("the interaction plot names factors and levels by label, and survives greyscale", {
  skip_if_not_installed("ggplot2")
  x <- two_way_result("print")
  r <- x$result; inst <- x$demo$instrument
  p <- r$plot
  b <- ggplot2::ggplot_build(p)
  lab1 <- sframe_item_value_labels(inst, r$vars[1])
  lab2 <- sframe_item_value_labels(inst, r$vars[2])
  expect_identical(b$layout$panel_params[[1]]$x$get_labels(),
                   unname(lab1[unique(r$cell_means[[r$vars[1]]])]))
  lookup <- sframe_label_lookup(inst)
  expect_identical(p$labels$x, lookup[[r$vars[1]]])
  expect_identical(p$labels$colour, lookup[[r$vars[2]]])
  # Each line has its own line type and shape, so colour is not the only cue.
  pts <- b$data[[which(vapply(p$layers, function(l) class(l$geom)[1], "") == "GeomPoint")]]
  lines <- b$data[[which(vapply(p$layers, function(l) class(l$geom)[1], "") == "GeomLine")]]
  expect_identical(length(unique(pts$shape)), length(lab2))
  expect_identical(length(unique(lines$linetype)), length(lab2))
  legend_levels <- levels(p$data$line)
  expect_identical(legend_levels, unname(lab2[unique(r$cell_means[[r$vars[2]]])]))
})

test_that("sframe_plot_for_result dispatches anova_two to the interaction plot", {
  skip_if_not_installed("ggplot2")
  x <- two_way_result()
  p <- sframe_plot_for_result(x$result, x$demo$responses)
  expect_s3_class(p, "ggplot")
  expect_true("GeomErrorbar" %in% vapply(p$layers, function(l) class(l$geom)[1], ""))
  expect_null(sframe_plot_interaction(list(vars = c("a", "b")), x$demo$responses))
})
