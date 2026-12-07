# tests/testthat/test-report-figure-titles.R
# A report prints each chart under its APA figure number and title, and the
# chart drew a title of its own inside the image ("Relationship between How
# many times did you use ...", "Direct, indirect, and total effects"), so
# the reader met the title twice. A chart in a report now has no title of
# its own; a chart drawn directly keeps it.

test_that("sframe_figure_plot drops the title and keeps the subtitle", {
  skip_if_not_installed("ggplot2")
  p <- ggplot2::ggplot(data.frame(x = 1:3, y = 1:3), ggplot2::aes(x, y)) +
    ggplot2::geom_point() +
    ggplot2::labs(title = "A title", subtitle = "Dashed line: guideline")
  q <- sframe_figure_plot(p)
  expect_null(ggplot2::get_labs(q)$title)
  expect_identical(ggplot2::get_labs(q)$subtitle, "Dashed line: guideline")
  # the caller's chart keeps its title
  expect_identical(ggplot2::get_labs(p)$title, "A title")
  expect_identical(sframe_figure_plot("not a plot"), "not a plot")
})

test_that("the built-in engine draws no chart title, and names each diagnostic panel", {
  skip_if_not_installed("ggplot2")
  drawn <- list()
  local_mocked_bindings(.render_report_ggplot_png = function(gg, alt = "") {
    drawn[[length(drawn) + 1L]] <<- gg
    "<img src=\"data:image/png;base64,AAAA\" alt=\"chart\">"
  })
  old <- options(surveyframe.use_quarto = FALSE)
  on.exit(options(old), add = TRUE)
  d <- sframe_demo("correlation_regression", preview = FALSE)
  out <- tempfile(fileext = ".html")
  on.exit(unlink(out), add = TRUE)
  suppressMessages(render_report(d$instrument, d$responses, output_file = out, open = FALSE))
  expect_gt(length(drawn), 4)
  titles <- vapply(drawn, function(g) surveyframe:::sframe_plot_title(g), character(1))
  expect_identical(unique(titles), "")
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_match(html, "Residuals vs fitted for", fixed = TRUE)
  expect_false(grepl("Regression diagnostic panel 1", html, fixed = TRUE))
})

test_that("the Quarto template passes every chart through sframe_figure_plot", {
  skip_if_not_installed("ggplot2")
  seen <- character(0)
  local_mocked_bindings(sframe_figure_plot = function(p) {
    seen <<- c(seen, surveyframe:::sframe_plot_title(p))
    p + ggplot2::labs(title = NULL)
  })
  d <- sframe_demo("mediation_moderation", preview = FALSE)
  report <- sframe_report_data(instrument = d$instrument, data = d$responses)
  # Drawn on a PNG device, as a report draws it: the default PDF device
  # cannot encode the prime in the path diagram's "c'".
  png_file <- tempfile(fileext = ".png")
  grDevices::png(png_file)
  on.exit({ grDevices::dev.off(); unlink(png_file) }, add = TRUE)
  invisible(utils::capture.output(sframe_report_section(report, "results")))
  # the mediation chart, its path diagram and the moderation chart
  expect_gte(length(seen), 3)
  expect_true("Direct, indirect, and total effects" %in% seen)
})
