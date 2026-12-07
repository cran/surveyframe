# tests/testthat/test-apa-layer.R
# The one APA layer: result text, table cells and
# headings, and numbered tables and figures, formatted in one place for
# every renderer.

test_that("a statistic bounded by 1 loses its leading zero, others keep it", {
  expect_identical(
    sframe_apa_text("r(58) = 0.53, 95% CI [0.33, 0.69], p < .001"),
    "r(58) = .53, 95% CI [.33, .69], p < .001")
  expect_identical(sframe_apa_text("tau = -0.39, 95% CI [-0.60, -0.10], p = .004, N = 60"),
                   "tau = -.39, 95% CI [-.60, -.10], p = .004, N = 60")
  expect_identical(sframe_apa_text("r_s(28) = 0.55"), "r_s(28) = .55")
  expect_identical(sframe_apa_text("R\u00b2 = 0.362, F(2, 57) = 16.20, p < .001"),
                   "R\u00b2 = .362, F(2, 57) = 16.20, p < .001")
  expect_identical(
    sframe_apa_text("\u03c7\u00b2(1, N = 60) = 1.20, p = .273, Cramer's V = 0.24"),
    "\u03c7\u00b2(1, N = 60) = 1.20, p = .273, Cramer's V = .24")
  expect_identical(sframe_apa_text("F(2, 57) = 3.10, p = .052, \u03b7\u00b2 = 0.098"),
                   "F(2, 57) = 3.10, p = .052, \u03b7\u00b2 = .098")
  expect_identical(sframe_apa_text("phi = 0.15"), "phi = .15")
  # d, t, z, means and other unbounded values keep the zero.
  unbounded <- "t(57.30) = 0.45, p = .652, d = 0.12, 95% CI [-0.40, 0.63], z = 0.80, M = 0.50"
  expect_identical(sframe_apa_text(unbounded), unbounded)
  expect_identical(sframe_apa_text("net causal role (D - R = 0.893)"),
                   "net causal role (D - R = 0.893)")
  expect_identical(sframe_apa_text(c("r = 1.00", NA)), c("r = 1.00", NA))
})

test_that("a run block's result text and prompt carry no leading zero on r", {
  set.seed(2)
  d <- data.frame(a = 1:40, b = 1:40 + stats::rnorm(40, sd = 15))
  instr <- sframe_instrument("APA", components = list(
    sframe_item("a", "A", type = "numeric"), sframe_item("b", "B", type = "numeric")))
  sframe_plan(instr) <- list(list(id = "RQ1", research_question = "Is a related to b?",
    family = "relationship", method = "correlation_pearson",
    roles = list(x = "a", y = "b")))
  res <- run_analysis_plan(d, instr)
  expect_match(res$RQ1$apa, "^r\\(38\\) = -?\\.[0-9]{2}, 95% CI \\[-?\\.[0-9]+, -?\\.[0-9]+\\]")
  expect_match(res$RQ1$prompt, "r\\(38\\) = -?\\.[0-9]{2}")
})

test_that("table cells: p by its rules, bounded values without a zero, blanks for missing", {
  x <- data.frame(term = c("a", NA, "b"), t = c(2.345, 10, 1),
                  p = c(.004, .00001, 1), r = c(.53, -.2, NA), n = c(10L, 20L, 30L),
                  stringsAsFactors = FALSE)
  out <- sframe_apa_cells(x)
  # p = 1 is >.999 as APA 7 writes it, "1.000" until then.
  expect_identical(out$p, c(".004", "<.001", ">.999"))
  expect_identical(out$r, c(".53", "-.20", ""))
  expect_identical(out$t, c("2.35", "10.00", "1.00"))
  expect_identical(out$n, c("10", "20", "30"))
  expect_identical(out$term, c("a", "", "b"))
  expect_identical(sframe_p_cell(c(.032, NA)), c(".032", ""))
})

test_that("every report engine shows a p of .004 as .004", {
  tbl <- data.frame(term = "x", t = 3.1, p = 0.004)
  expect_match(surveyframe:::.render_report_table(tbl, "T"), "<td class=\"num\">.004</td>", fixed = TRUE)
  tpl <- strsplit(report_template_text(), "\n")[[1]]
  kables <- grep("kable\\(.*(r\\$table|sup\\$table|r\\[\\[\"table\"\\]\\])", tpl, value = TRUE)
  expect_true(length(kables) >= 2)
  expect_true(all(grepl("sframe_apa_cells(", kables, fixed = TRUE)))
})

test_that("result text in HTML: italic Latin symbols, subscripts, Greek letters", {
  expect_identical(
    sframe_apa_html("t(57.30) = 2.10, p = .040, d = 0.55, 95% CI [0.10, 1.00], higher in A"),
    "<em>t</em>(57.30) = 2.10, <em>p</em> = .040, <em>d</em> = 0.55, 95% CI [0.10, 1.00], higher in A")
  expect_identical(sframe_apa_html("r_s(28) = .55, p < .001"),
                   "<em>r</em><sub>s</sub>(28) = .55, <em>p</em> &lt; .001")
  expect_identical(sframe_apa_html("t(29) = 2.00, p = .050, d_z = 0.40"),
                   "<em>t</em>(29) = 2.00, <em>p</em> = .050, <em>d</em><sub>z</sub> = 0.40")
  expect_identical(sframe_apa_html("tau = .39, p = .002, N = 30"),
                   "\u03c4 = .39, <em>p</em> = .002, <em>N</em> = 30")
  expect_identical(sframe_apa_html("McNemar's chi-square(1) = 4.00, p = .046"),
                   "McNemar's \u03c7\u00b2(1) = 4.00, <em>p</em> = .046")
  expect_identical(sframe_apa_html("R\u00b2 = .362, F(2, 57) = 16.20"),
                   "<em>R</em>\u00b2 = .362, <em>F</em>(2, 57) = 16.20")
  expect_identical(sframe_apa_html("Cramer's V = .24"), "Cram\u00e9r's <em>V</em> = .24")
  expect_identical(sframe_apa_html("Hodges-Lehmann shift = 2.00, pseudomedian = 1.00"),
                   "Hodges-Lehmann shift = 2.00, pseudomedian = 1.00")
  expect_identical(sframe_apa_html("a <b> & c"), "a &lt;b&gt; &amp; c")
})

test_that("each HTML renderer marks up the result text", {
  set.seed(3)
  d <- data.frame(a = 1:40, b = 1:40 + stats::rnorm(40, sd = 15))
  instr <- sframe_instrument("APA", components = list(
    sframe_item("a", "A", type = "numeric"), sframe_item("b", "B", type = "numeric")))
  sframe_plan(instr) <- list(list(id = "RQ1", research_question = "Is a related to b?",
    family = "relationship", method = "correlation_pearson",
    roles = list(x = "a", y = "b")))
  res <- run_analysis_plan(d, instr)
  one <- sframe_format_result(res$RQ1, d, instr)$html
  expect_match(one, "<em>r</em>(38) = ", fixed = TRUE)
  built_in <- surveyframe:::.render_report_analysis_section(instr, d, show_code = FALSE)
  expect_match(built_in, "<em>r</em>(38) = ", fixed = TRUE)
  out <- render_results(res, instr, output_file = tempfile(fileext = ".html"))
  expect_true(any(grepl("<em>r</em>(38) = ", readLines(out), fixed = TRUE)))
})

test_that("table headings set symbols as APA 7 does and read as words", {
  expect_identical(
    sframe_apa_headings(c("p", "t", "df", "missing_prop", "r_s", "research_question",
                          "Pr(>|z|)", "SD", "std.error", "n_items")),
    c("<em>p</em>", "<em>t</em>", "<em>df</em>", "Missing proportion",
      "<em>r</em><sub>s</sub>", "Research question", "<em>p</em>", "<em>SD</em>",
      "<em>SE</em>", "Items"))
  expect_identical(sframe_apa_headings("a<b"), "A&lt;b")
  html <- surveyframe:::.render_report_table(data.frame(t = 2, p = .5, missing_prop = .25), "T")
  expect_match(html, "<th scope=\"col\" class=\"num\"><em>p</em></th>", fixed = TRUE)
  expect_no_match(html, ">P<", fixed = TRUE)
  expect_match(html, "<td class=\"num\">.25</td>", fixed = TRUE)
})

test_that("result text and notes count with real plurals, never (s)", {
  fns <- c("sframe_run_descriptives_result", "sframe_resolve_decision_inputs",
           "sframe_resolve_pairwise_matrix", "sframe_run_anp",
           "sframe_resolve_dematel_matrix")
  for (fn in fns) {
    src <- paste(deparse(get(fn, envir = asNamespace("surveyframe"))), collapse = "\n")
    expect_false(grepl("[a-z]\\(s\\)", src), label = fn)
  }
})

test_that("tables and figures are numbered in order with titles and alt text", {
  html <- paste0(
    "<table><caption class=\"sf-apa-caption\">First</caption></table>",
    "<figure class=\"sf-figure\"><figcaption class=\"sf-apa-caption\">Chart</figcaption><img alt=\"x\"></figure>",
    "<table><caption class=\"sf-apa-caption\">Second</caption></table>")
  out <- sframe_apa_number_floats(html)
  expect_match(out, "<strong>Table 1</strong><br><em>First</em>", fixed = TRUE)
  expect_match(out, "<strong>Figure 1</strong><br><em>Chart</em>", fixed = TRUE)
  expect_match(out, "<strong>Table 2</strong><br><em>Second</em>", fixed = TRUE)

  set.seed(4)
  d <- data.frame(a = 1:40, b = 1:40 + stats::rnorm(40, sd = 15))
  instr <- sframe_instrument("APA", components = list(
    sframe_item("a", "A", type = "numeric"), sframe_item("b", "B", type = "numeric")))
  sframe_plan(instr) <- list(list(id = "RQ1", research_question = "Is a related to b?",
    family = "relationship", method = "correlation_pearson",
    roles = list(x = "a", y = "b")))
  res <- run_analysis_plan(d, instr, plots = requireNamespace("ggplot2", quietly = TRUE))

  # The built-in engine: the whole report numbers every table and figure.
  f <- tempfile(fileext = ".html")
  surveyframe:::.render_report_html(instr, d, output_path = f, include_analysis = TRUE)
  doc <- paste(readLines(f), collapse = "\n")
  expect_no_match(doc, "Results table", fixed = TRUE)
  expect_no_match(doc, "alt=\"distribution\"", fixed = TRUE)
  n_tab <- lengths(regmatches(doc, gregexpr("<strong>Table [0-9]+</strong>", doc)))
  expect_true(n_tab >= 2)
  nums <- as.integer(sub(".*Table ([0-9]+).*", "\\1",
    regmatches(doc, gregexpr("<strong>Table [0-9]+</strong>", doc))[[1]]))
  expect_identical(nums, seq_len(n_tab))
  expect_match(doc, "<em>RQ 1: Is a related to b?</em>", fixed = TRUE)
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    expect_match(doc, "<strong>Figure 1</strong>", fixed = TRUE)
    expect_match(doc, "<figure class=\"sf-figure\">", fixed = TRUE)
  }

  # render_results() and sframe_format_result() number theirs too.
  out <- readLines(render_results(res, instr, output_file = tempfile(fileext = ".html")))
  expect_true(any(grepl("<strong>Table 1</strong>", out, fixed = TRUE)))
  one <- sframe_format_result(res$RQ1, d, instr)$html
  expect_match(one, "<strong>Table 1</strong><br><em>RQ1: Is a related to b?</em>", fixed = TRUE)
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    expect_match(one, "<strong>Figure 1</strong>", fixed = TRUE)
    expect_match(one, "alt=\"Chart of the result for RQ1: Is a related to b?\"", fixed = TRUE)
  }
})

# The Quarto report printed plain captions, no figure titles and
# images with no alt text, so its tables and figures went unnumbered while the
# built-in engine's were numbered.
test_that("Quarto's captions and marked figures are numbered, with alt text", {
  html <- paste0(
    "<table>\n<caption>\nItem-wise missingness\n</caption>\n</table>",
    "<figure class=\"sf-figure figure\" data-alt=\"Bars of q1\"><figcaption class=\"sf-apa-caption\">\nDistribution of q1\n</figcaption>\n",
    "<div class=\"quarto-figure\"><figure class=\"figure\"><p><img role=\"img\" src=\"a.png\" class=\"img-fluid\"></p></figure></div></figure>",
    "<table><caption>RQ1: Is a &amp; b related?</caption></table>",
    "<figure class=\"sf-figure\" data-alt=\"Kept\"><figcaption class=\"sf-apa-caption\">Second</figcaption><img alt=\"own\" src=\"b.png\"></figure>")
  out <- sframe_quarto_apa_floats(html)
  expect_match(out, "<strong>Table 1</strong><br><em>Item-wise missingness</em>", fixed = TRUE)
  expect_match(out, "<strong>Table 2</strong><br><em>RQ1: Is a &amp; b related?</em>", fixed = TRUE)
  expect_match(out, "<strong>Figure 1</strong><br><em>Distribution of q1</em>", fixed = TRUE)
  expect_match(out, "<strong>Figure 2</strong><br><em>Second</em>", fixed = TRUE)
  expect_match(out, "<img alt=\"Bars of q1\" role=\"img\" src=\"a.png\"", fixed = TRUE)
  expect_match(out, "<img alt=\"own\" src=\"b.png\">", fixed = TRUE)
  expect_no_match(out, "alt=\"Kept\" alt=", fixed = TRUE)
})

test_that("the Quarto report numbers its tables and figures as the built-in one does", {
  skip_on_cran()
  skip_if_not_slow()
  skip_if(!nzchar(Sys.which("quarto")), "Quarto is not installed")
  skip_if_not_installed("ggplot2")
  old <- options(surveyframe.use_quarto = TRUE)
  on.exit(options(old), add = TRUE)
  set.seed(4)
  d <- data.frame(a = 1:40, b = 1:40 + stats::rnorm(40, sd = 15))
  instr <- sframe_instrument("APA", components = list(
    sframe_item("a", "A", type = "numeric"), sframe_item("b", "B", type = "numeric")))
  sframe_plan(instr) <- list(list(id = "RQ1", research_question = "Is a related to b?",
    family = "relationship", method = "correlation_pearson",
    roles = list(x = "a", y = "b")))
  out <- tempfile(fileext = ".html")
  res <- render_report(instr, data = d, output_file = out, sections = "full", open = FALSE)
  doc <- paste(readLines(out, warn = FALSE), collapse = "\n")
  expect_match(doc, "Rendering engine:</strong> Quarto", fixed = TRUE)
  tabs <- regmatches(doc, gregexpr("<strong>Table [0-9]+</strong>", doc))[[1]]
  expect_true(length(tabs) >= 3)
  expect_identical(as.integer(gsub("\\D", "", tabs)), seq_along(tabs))
  expect_match(doc, "<em>Survey items</em>", fixed = TRUE)
  expect_match(doc, "<em>Descriptive statistics: centre and spread</em>", fixed = TRUE)
  expect_match(doc, "<em>RQ 1: Is a related to b?</em>", fixed = TRUE)
  figs <- regmatches(doc, gregexpr("<strong>Figure [0-9]+</strong>", doc))[[1]]
  expect_true(length(figs) >= 2)
  expect_identical(as.integer(gsub("\\D", "", figs)), seq_along(figs))
  expect_match(doc, "<em>Answers to: A</em>", fixed = TRUE)
  expect_match(doc, "alt=\"Chart of the result for RQ 1: Is a related to b?\"", fixed = TRUE)
  # Every image carries alt text.
  imgs <- regmatches(doc, gregexpr("<img [^>]*>", doc))[[1]]
  expect_true(length(imgs) >= 2)
  expect_true(all(grepl("alt=\"[^\"]+\"", imgs)))

  # A reliability result shows its own table alone, as in the built-in
  # engine, so no 2 tables share a title.
  lk <- sframe_demo("likert_scale")
  out2 <- tempfile(fileext = ".html")
  render_report(lk$instrument, data = lk$responses, output_file = out2, sections = "full", open = FALSE)
  doc2 <- paste(readLines(out2, warn = FALSE), collapse = "\n")
  titles <- regmatches(doc2, gregexpr("<strong>Table [0-9]+</strong><br><em>[^<]*", doc2))[[1]]
  titles <- sub(".*<em>", "", titles)
  expect_true(length(titles) >= 5)
  expect_identical(titles[duplicated(titles)], character(0))
})
