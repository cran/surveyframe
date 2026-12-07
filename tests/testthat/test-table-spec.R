# tests/testthat/test-table-spec.R
#
# G10: 1 table spec, built from the raw table, that every report format
# prints from: each column's kind, heading, alignment and group, and the
# table's note. It replaces each writer guessing from column names.

test_that("each column gets its kind, alignment and heading", {
  x <- data.frame(variable = "age", n = 40L, M = 31.456, SD = 8.2, Mdn = 30,
                  p = 0.0004, r = 0.53, ci_low = 1.2, ci_high = 3.4)
  spec <- surveyframe:::sframe_table_spec(x)
  cols <- spec$columns
  expect_identical(cols$kind, c("text", "count", "number", "number", "number", "p", "bounded", "number", "number"))
  expect_identical(cols$align, c("left", rep("right", 8)))
  expect_identical(cols$group, c(rep("", 7), "95% CI", "95% CI"))
  expect_identical(cols$heading_md[3:4], c("*M*", "*SD*"))
  expect_match(spec$note, "CI = confidence interval", fixed = TRUE)
  expect_match(spec$note, "Mdn = median", fixed = TRUE)
})

test_that("the cells are formatted by the spec, which travels with them", {
  x <- data.frame(n = 40L, p = 0.0004, r = 0.53, M = 3.14159)
  out <- sframe_apa_cells(x)
  expect_identical(unname(unlist(out[1, ])), c("40", "<.001", ".53", "3.14"))
  expect_identical(attr(out, "sframe_table_spec")$columns$name, names(x))
})

test_that("the built-in engine aligns numbers, spans the interval and prints the note", {
  x <- data.frame(Variable = "age", M = 31.4, ci_low = 1.2, ci_high = 3.4)
  html <- surveyframe:::.render_report_table(x, caption = "Ages")
  expect_match(html, "<th scope=\"colgroup\" colspan=\"2\" class=\"num\">95% CI</th>", fixed = TRUE)
  expect_match(html, "<th scope=\"col\" class=\"num\"><em>LL</em></th><th scope=\"col\" class=\"num\"><em>UL</em></th>", fixed = TRUE)
  expect_match(html, "<td class=\"num\">31.40</td>", fixed = TRUE)
  expect_match(html, "<em>Note.</em> CI = confidence interval; LL = lower limit; UL = upper limit.", fixed = TRUE)
  # No significance stars are printed, so no note claims them.
  y <- surveyframe:::.render_report_table(data.frame(t = 2.1, p = 0.04), caption = "Test")
  expect_false(grepl("p < .05, **", y, fixed = TRUE))
})

test_that("a table split in 2 keeps its alignment and each part's own note", {
  d <- sframe_demo("input_types", preview = FALSE)
  dr <- surveyframe:::sframe_report_descriptives(d$instrument, d$responses)
  sc <- attr(dr$centre, "sframe_table_spec")
  sh <- attr(dr$shape, "sframe_table_spec")
  expect_identical(sc$columns$name, names(dr$centre))
  expect_identical(sh$columns$name, names(dr$shape))
  expect_match(sc$note, "IQR = interquartile range", fixed = TRUE)
  expect_false(grepl("CI =", sc$note, fixed = TRUE))
  expect_match(sh$note, "CI = confidence interval", fixed = TRUE)
  html <- surveyframe:::.render_report_table(dr$centre, "Centre", note = dr$note)
  expect_match(html, "<td class=\"num\">", fixed = TRUE)
  expect_equal(lengths(regmatches(html, gregexpr("<em>Note.</em>", html, fixed = TRUE))), 1L)
})
