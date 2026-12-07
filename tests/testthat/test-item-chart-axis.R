# A numeric item's chart names the variable on its axis and keeps the
# question for the figure title, and draws Sturges' number of bars, so 40
# ages are not 30 bars with gaps between them.

test_that("the axis title is the variable's name, or the question when the id is a code", {
  an <- surveyframe:::sframe_axis_name
  expect_identical(an(list(id = "age", label = "How old are you?")), "Age")
  expect_identical(an(list(id = "sessions_attended", label = "How many?")), "Sessions attended")
  expect_identical(an(list(id = "q3", label = "How old are you?")), "How old are you?")
  expect_identical(an(list(id = "item12", label = "Your age")), "Your age")
})

test_that("a numeric item's histogram has Sturges' bars and the variable on its axis", {
  skip_if_not_installed("ggplot2")
  set.seed(1)
  ages <- round(stats::runif(40, 17, 61))
  gg <- surveyframe:::sframe_plot_item_chart(
    list(id = "age", label = "How old are you?", type = "numeric"), ages, NULL)
  expect_identical(gg$labels$x, "Age")
  built <- ggplot2::ggplot_build(gg)
  expect_identical(nrow(built$data[[1]]), as.integer(grDevices::nclass.Sturges(ages)))
})
