# A matrix row's column (item__row) answers on its matrix's choice set and
# reads as its question and row, wherever item labels are looked up.

matrix_demo <- function() sframe_demo("matrix_likert", preview = FALSE)

test_that("a matrix row resolves to its parent's choice set and row label", {
  dm <- matrix_demo()
  labs <- sframe_item_value_labels(dm$instrument, "session__Lectures")
  expect_identical(unname(labs), c("Poor", "Fair", "Good", "Very good", "Excellent"))
  expect_identical(names(labs), as.character(1:5))
  lookup <- sframe_label_lookup(dm$instrument)
  expect_true("session__Lectures" %in% names(lookup))
  expect_match(lookup[["session__Lectures"]], "Lectures$")
  expect_false(grepl("__", lookup[["session__Lectures"]], fixed = TRUE))
})

test_that("frequency tables a matrix row in declared order, zero counts kept", {
  dm <- matrix_demo()
  d <- dm$responses
  # Nobody answers Poor, so its row must stay, in first place, with 0.
  d$session__Lectures[sframe_num(d$session__Lectures) %in% 1] <- 2
  r <- sframe_run_frequency(d, "session__Lectures", instrument = dm$instrument)
  tab <- r$table[!is.na(r$table$Code), ]
  expect_identical(tab$Value, c("Poor", "Fair", "Good", "Very good", "Excellent"))
  expect_identical(tab$Code, as.character(1:5))
  expect_identical(tab$Frequency[1], 0L)
  counts <- as.integer(table(factor(sframe_num(d$session__Lectures), levels = 1:5)))
  expect_identical(as.integer(tab$Frequency), counts)
})

test_that("the frequency chart of a matrix row has bars equal to the counts, in declared order", {
  skip_if_not_installed("ggplot2")
  dm <- matrix_demo()
  r <- sframe_run_frequency(dm$responses, "session__Lectures", instrument = dm$instrument)
  b <- ggplot2::ggplot_build(sframe_plot_frequency(r))
  counts <- as.integer(table(factor(sframe_num(dm$responses$session__Lectures), levels = 1:5)))
  expect_identical(as.integer(b$data[[1]]$y[order(b$data[[1]]$x)]), counts)
  expect_identical(b$layout$panel_params[[1]]$x$get_labels(),
                   c("Poor", "Fair", "Good", "Very good", "Excellent"))
})

test_that("the variable distribution plot titles a matrix row by its label", {
  skip_if_not_installed("ggplot2")
  dm <- matrix_demo()
  panels <- sframe_plot_variable_distribution(dm$responses, "session__Lectures",
                                              instrument = dm$instrument)
  label <- sframe_label_lookup(dm$instrument)[["session__Lectures"]]
  expect_identical(panels$histogram$labels$title, paste("Distribution of", label))
  expect_identical(panels$histogram$labels$x, label)
  expect_identical(panels$boxplot$labels$y, label)
  expect_false(grepl("session__", panels$qq$labels$title, fixed = TRUE))
  b <- ggplot2::ggplot_build(panels$histogram)
  expect_identical(b$layout$panel_params[[1]]$x$get_labels(),
                   c("Poor", "Fair", "Good", "Very good", "Excellent"))
})

test_that("the variable distribution plot drops a value outside the codebook", {
  skip_if_not_installed("ggplot2")
  dm <- matrix_demo()
  d <- dm$responses
  d$session__Lectures <- as.character(d$session__Lectures)
  d$session__Lectures[1] <- "9"
  panels <- sframe_plot_variable_distribution(d, "session__Lectures", instrument = dm$instrument)
  b <- ggplot2::ggplot_build(panels$boxplot)
  expect_lte(max(b$data[[1]]$ymax_final, na.rm = TRUE), 5)
  # Without the instrument, the column is plotted as it stands.
  plain <- sframe_plot_variable_distribution(d, "session__Lectures")
  b2 <- ggplot2::ggplot_build(plain$boxplot)
  expect_equal(max(b2$data[[1]]$ymax_final, na.rm = TRUE), 9)
})
