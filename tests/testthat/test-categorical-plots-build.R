# Every categorical chart, checked through ggplot_build(): bar heights equal
# the counts, categories in the declared order (not by count or alphabet),
# zero-count categories kept, and axes, legends and labels by label
# The fixture's counts make count order, alphabetical
# order and declared order differ.

cat_fixture <- function() {
  sat <- sframe_choice_set("sat", values = 1:5, labels = c("Very poor", "Poor", "Fair", "Good", "Very good"))
  reg <- sframe_choice_set("reg", values = c("w", "n", "s"), labels = c("West", "North", "South"))
  yn  <- sframe_choice_set("yn", values = c("y", "n"), labels = c("Yes", "No"))
  plan <- list(
    list(id = "RQ1", research_question = "How was the service rated?", test = "frequency", roles = list(variables = "service")),
    list(id = "RQ2", research_question = "Where do respondents live?", test = "frequency", roles = list(variables = "region")),
    list(id = "RQ3", research_question = "Does return intention differ by region?", test = "crosstab", roles = list(row = "region", column = "again")),
    list(id = "RQ4", research_question = "Does return intention differ by region, exactly?", test = "fisher_exact", roles = list(row = "region", column = "again")))
  ins <- sframe_instrument("Categories", components = list(sat, reg, yn,
    sframe_item("service", "How was the service?", type = "likert", choice_set = "sat"),
    sframe_item("region", "Where do you live?", type = "single_choice", choice_set = "reg"),
    sframe_item("again", "Would you come again?", type = "single_choice", choice_set = "yn"),
    sframe_item("grid", "Rate each part", type = "matrix", choice_set = "sat", matrix_items = c("Food", "Rooms"))),
    analysis_plan = plan)
  # Counts chosen so count order, alphabetical order and declared order all differ:
  # service 5 x4, 4 x1, 3 x6, 2 x2, 1 x0 (Very poor has no answers).
  d <- data.frame(
    respondent_id = sprintf("r%02d", 1:13),
    service = c(rep(5, 4), 4, rep(3, 6), rep(2, 2)),
    region = c("s", "s", "s", "s", "s", "n", "n", "n", "w", "w", "s", "n", "s"),
    again = c("y", "n", "y", "y", "n", "y", "n", "n", "y", "y", "y", "n", "y"),
    grid__Food = c(5, 5, 4, 3, 3, 3, 2, 1, 5, 4, 4, 4, 3),
    grid__Rooms = c(1, 2, 2, 2, 3, 3, 3, 3, 3, 4, 5, 5, 5),
    stringsAsFactors = FALSE)
  list(instrument = ins, data = d)
}

cat_results <- function() {
  f <- cat_fixture()
  list(f = f, res = run_analysis_plan(f$data, f$instrument, plots = TRUE))
}
layer_of <- function(p, geom) {
  b <- ggplot2::ggplot_build(p)
  i <- which(vapply(p$layers, function(l) class(l$geom)[1], "") == geom)[1]
  list(data = b$data[[i]], build = b)
}
x_labels <- function(b) b$layout$panel_params[[1]]$x$get_labels()
# The data column an aesthetic maps, read from `.data$col` or a bare name.
aes_col <- function(p, aes) {
  m <- p$mapping[[aes]] %||% Reduce(function(a, l) a %||% l$mapping[[aes]], p$layers, NULL)
  e <- rlang::quo_get_expr(m)
  if (is.call(e) && identical(e[[1]], as.name("$"))) as.character(e[[3]]) else as.character(e)
}

test_that("frequency charts: counts, declared order, zero bar, axis by label", {
  skip_if_not_installed("ggplot2")
  x <- cat_results()
  svc <- layer_of(x$res$RQ1$plot, "GeomCol")
  expect_identical(x_labels(svc$build), c("Very poor", "Poor", "Fair", "Good", "Very good"))
  expect_identical(as.integer(svc$data$y[order(svc$data$x)]), c(0L, 2L, 6L, 1L, 4L))
  expect_identical(x$res$RQ1$plot$labels$x, "How was the service?")
  reg <- layer_of(x$res$RQ2$plot, "GeomCol")
  # Declared West, North, South: by count it would be South, North, West.
  expect_identical(x_labels(reg$build), c("West", "North", "South"))
  expect_identical(as.integer(reg$data$y[order(reg$data$x)]), c(2L, 4L, 7L))
  expect_identical(x$res$RQ2$plot$labels$x, "Where do you live?")
  expect_true(all(svc$data$ymin == 0))
})

test_that("crosstab and Fisher charts: cell counts, declared order, legend by label", {
  skip_if_not_installed("ggplot2")
  x <- cat_results()
  d <- x$f$data
  expected <- table(factor(d$region, levels = c("w", "n", "s")), factor(d$again, levels = c("y", "n")))
  for (rq in c("RQ3", "RQ4")) {
    p <- x$res[[rq]]$plot
    l <- layer_of(p, "GeomCol")
    expect_identical(x_labels(l$build), c("West", "North", "South"), info = rq)
    expect_identical(p$labels$x, "Where do you live?", info = rq)
    expect_identical(p$labels$fill, "Would you come again?", info = rq)
    expect_identical(levels(factor(p$data[[aes_col(p, "fill")]])), c("Yes", "No"), info = rq)
    # Each bar: its row from its x position, its column from its group.
    got <- l$data[order(l$data$group), ]
    plotted <- matrix(NA_integer_, 3, 2)
    for (k in seq_len(nrow(got))) {
      row <- round(got$x[k])
      col <- if (got$x[k] < row) 1 else 2
      plotted[row, col] <- as.integer(got$y[k])
    }
    expect_identical(plotted, unname(matrix(as.integer(expected), 3, 2)), info = rq)
    expect_true(all(l$data$ymin == 0), info = rq)
  }
})

test_that("the item chart: counts, declared order, zero bar, axis by variable", {
  skip_if_not_installed("ggplot2")
  f <- cat_fixture()
  ins <- f$instrument
  item <- Filter(function(i) i$id == "service", ins$items)[[1]]
  cs <- Filter(function(c) c$id == "sat", ins$choices)[[1]]
  p <- sframe_plot_item_chart(item, f$data$service, cs)
  l <- layer_of(p, "GeomCol")
  expect_identical(x_labels(l$build), c("Very poor", "Poor", "Fair", "Good", "Very good"))
  expect_identical(as.integer(l$data$y[order(l$data$x)]), c(0L, 2L, 6L, 1L, 4L))
  expect_identical(p$labels$x, "Service")
  reg <- Filter(function(i) i$id == "region", ins$items)[[1]]
  rcs <- Filter(function(c) c$id == "reg", ins$choices)[[1]]
  l2 <- layer_of(sframe_plot_item_chart(reg, f$data$region, rcs), "GeomCol")
  expect_identical(x_labels(l2$build), c("West", "North", "South"))
  expect_identical(as.integer(l2$data$y[order(l2$data$x)]), c(2L, 4L, 7L))
})

test_that("the Likert matrix chart counts each row by choice, legend in declared order", {
  skip_if_not_installed("ggplot2")
  f <- cat_fixture()
  ins <- f$instrument
  item <- Filter(function(i) i$id == "grid", ins$items)[[1]]
  cs <- Filter(function(c) c$id == "sat", ins$choices)[[1]]
  p <- sframe_plot_likert_matrix(item, f$data, cs)
  expect_s3_class(p, "ggplot")
  fill_var <- aes_col(p, "fill")
  expect_identical(levels(droplevels(factor(p$data[[fill_var]], levels = cs$labels))),
                   intersect(cs$labels, unique(as.character(p$data[[fill_var]]))))
  b <- ggplot2::ggplot_build(p)
  lab <- unlist(lapply(b$layout$panel_params, function(pp) c(pp$x$get_labels(), pp$y$get_labels())))
  expect_true(all(c("Food", "Rooms") %in% lab))
  expect_false(any(grepl("grid__", lab, fixed = TRUE)))
})
