# Fisher's test tabled raw codes alphabetically
# while crosstab used the declared order, so on the same 2 variables the
# categories read in a different order and took different colours.

co_fill <- function(p) {
  b <- ggplot2::ggplot_build(p)
  d <- b$data[[1]]
  labs <- b$plot$scales$get_scales("fill")$get_labels()
  vals <- b$plot$scales$get_scales("fill")$palette.cache %||%
    b$plot$scales$get_scales("fill")$map(labs)
  stats::setNames(as.character(vals), labs)
}

test_that("crosstab, chi-square and Fisher's test give 1 table in the declared order", {
  dm <- sframe_demo("categorical", preview = FALSE)
  res <- run_analysis_plan(dm$responses, dm$instrument, plots = TRUE)
  ct <- Filter(function(r) identical(r$test, "crosstab"), res)[[1]]
  fe <- Filter(function(r) identical(r$test, "fisher_exact"), res)[[1]]
  expect_identical(fe$table, ct$table)
  expect_identical(names(ct$table), c("Workshops", "Keynotes", "Panel discussions"))
  # Each category has the same colour in both charts.
  expect_identical(co_fill(fe$plot), co_fill(ct$plot))
})

test_that("a category keeps its colour in a figure where another has no answers", {
  dm <- sframe_demo("categorical", preview = FALSE)
  blk <- Filter(function(b) identical(sframe_analysis_method(b), "fisher_exact"),
                dm$instrument$analysis_plan)[[1]]
  full <- sframe_run_one_block(blk, dm$responses, dm$instrument, plots = TRUE)
  first <- names(full$table)[1]
  code <- names(sframe_item_value_labels(dm$instrument, "preferred_session_type"))[1]
  part <- dm$responses[dm$responses$preferred_session_type != code, ]
  sub <- sframe_run_one_block(blk, part, dm$instrument, plots = TRUE)
  expect_false(first %in% names(sub$table))
  a <- co_fill(full$plot)
  b <- co_fill(sub$plot)
  shared <- intersect(names(a), names(b))
  expect_length(shared, 2)
  expect_identical(b[shared], a[shared])
})
