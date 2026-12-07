# APA 7 in the slow tier: the Quarto report's tables and figures, the 2
# engines printing the same headings, the rules and alignment Chrome draws,
# and the regression table's columns in Word, OpenDocument and PDF. Ported
# from section B and C of the APA 7 benchmark script 16_apa7.R.

apa7_skip_slow <- function() {
  apa7_skip()
  skip_if_not_slow()
  skip_if(!nzchar(Sys.which("quarto")), "Quarto is not installed")
}

APA7_QUARTO_DEMOS <- c("two_group", "correlation_regression", "factor_structure", "mcdm_choice", "paired")

test_that("Quarto report tables meet the spec and the format rules", {
  apa7_skip_slow()
  methods <- unique(unlist(lapply(APA7_QUARTO_DEMOS, function(nm) vapply(apa7_results(nm), function(r) r$test %||% "", ""))))
  methods <- intersect(methods, names(APA7_TABLES))
  problems <- character(0)
  for (m in methods) {
    res <- apa7_find(m, APA7_QUARTO_DEMOS)
    for (r in res) {
      t <- apa7_report_table(apa7_tables(apa7_quarto(r$.demo)), r)
      if (is.null(t)) next
      where <- sprintf("quarto %s %s:%s", m, r$.demo, r$block_id)
      miss <- apa7_missing_columns(t$heads, APA7_TABLES[[m]]$columns)
      if (length(miss)) problems <- c(problems, sprintf("%s: lacks %s in %s", where, paste(miss, collapse = ", "), paste(t$heads, collapse = " | ")))
      problems <- c(problems, apa7_format_problems(t, where))
    }
  }
  for (nm in APA7_QUARTO_DEMOS) problems <- c(problems, apa7_doc_table_problems(apa7_quarto(nm), paste("quarto", nm)))
  expect_apa7_clean(unique(problems))
})

test_that("Quarto report figures are numbered, titled and have alt text", {
  apa7_skip_slow()
  problems <- character(0)
  for (nm in APA7_QUARTO_DEMOS) problems <- c(problems, apa7_doc_figure_problems(apa7_quarto(nm), paste("quarto", nm)))
  expect_apa7_clean(problems)
})

test_that("the 2 report engines print the same headings for each result", {
  apa7_skip_slow()
  problems <- character(0)
  norm <- function(h) gsub("^95% CI ", "", h)
  for (nm in APA7_QUARTO_DEMOS) {
    a <- apa7_tables(apa7_builtin(nm)); q <- apa7_tables(apa7_quarto(nm))
    for (r in apa7_results(nm)) {
      if (!is.null(r$error)) next
      ta <- apa7_report_table(a, r); tq <- apa7_report_table(q, r)
      if (is.null(ta) || is.null(tq)) next
      if (!identical(norm(ta$heads), norm(tq$heads)))
        problems <- c(problems, sprintf("%s %s: built-in %s / Quarto %s", nm, r$block_id,
                                        paste(ta$heads, collapse = " | "), paste(tq$heads, collapse = " | ")))
    }
  }
  expect_apa7_clean(problems)
})

test_that("tables have no vertical rules and right-aligned numbers in Chrome", {
  apa7_skip_slow()
  skip_if_not_installed("chromote")
  probe <- "(function(){ var out = {vrule: [], left: []};
    document.querySelectorAll('table').forEach(function(t, ti){
      if (t.querySelector('pre')) return;
      t.querySelectorAll('th, td').forEach(function(c){
        var s = getComputedStyle(c);
        var v = (parseFloat(s.borderLeftWidth) > 0 && s.borderLeftStyle !== 'none') || (parseFloat(s.borderRightWidth) > 0 && s.borderRightStyle !== 'none');
        if (v && out.vrule.length < 20) out.vrule.push('table ' + (ti+1) + ': ' + c.innerText.trim().slice(0, 30));
      });
      // A column of numbers, every filled cell a number, is not set flush
      // left. A Field / Value table, where a count or a seed sits among
      // words, is a column of text.
      var num = /^[-\\u2212]?\\d*\\.?\\d+$/, cols = {};
      t.querySelectorAll('tbody tr').forEach(function(tr){
        Array.prototype.forEach.call(tr.children, function(c, j){
          var x = c.innerText.trim();
          if (c.tagName !== 'TD' || c.colSpan > 1 || !x) return;
          (cols[j] = cols[j] || []).push(c);
        }); });
      Object.keys(cols).forEach(function(j){
        if (!cols[j].every(function(c){ return num.test(c.innerText.trim()); })) return;
        cols[j].forEach(function(c){
          var s = getComputedStyle(c);
          if ((s.textAlign === 'left' || s.textAlign === 'start') && out.left.length < 20)
            out.left.push('table ' + (ti+1) + ': ' + c.innerText.trim());
        }); });
    });
    return JSON.stringify(out); })()"
  problems <- character(0)
  b <- sframe_chrome_session()
  on.exit(b$close(), add = TRUE)
  for (nm in c("two_group", "correlation_regression")) {
    docs <- c(builtin = apa7_builtin(nm), quarto = apa7_quarto(nm), render_results = apa7_results_doc(nm))
    for (eng in names(docs)) {
      b$Page$navigate(paste0("file://", normalizePath(docs[[eng]])), wait_ = TRUE)
      Sys.sleep(1)
      res <- jsonlite::fromJSON(b$Runtime$evaluate(probe, returnByValue = TRUE)$result$value)
      problems <- c(problems, sprintf("%s %s vertical rule: %s", eng, nm, res$vrule),
                    sprintf("%s %s left-aligned number: %s", eng, nm, res$left))
    }
  }
  expect_apa7_clean(problems)
})

# The regression table's headings in a converted document, in order, read
# from the table's caption on: correlation_regression's RQ5 is the linear
# regression, and its question also stands in the contents and the plan.
apa7_regression_caption <- "together explain? (demonstration data)"
apa7_regression_columns <- c("Predictor", "B", "SE", "LL", "UL", "β", "t", "p")

apa7_in_order <- function(txt, words) {
  pos <- 1
  for (w in words) {
    hit <- regexpr(w, substring(txt, pos), fixed = TRUE)
    if (hit < 0) return(w)
    pos <- pos + hit + nchar(w) - 1
  }
  character(0)
}

apa7_render_format <- function(format) {
  d <- apa7_demo("correlation_regression")
  out <- tempfile("apa7-fmt-", fileext = paste0(".", format))
  old <- options(surveyframe.use_quarto = TRUE)
  on.exit(options(old), add = TRUE)
  suppressWarnings(suppressMessages(render_report(d$instrument, d$responses, output_file = out,
                                                  format = format, open = FALSE)))
  out
}

apa7_zip_text <- function(path, member) {
  dir <- tempfile("unz-")
  utils::unzip(path, files = member, exdir = dir)
  x <- paste(readLines(file.path(dir, member), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  gsub("\\s+", " ", gsub("<[^>]+>", " ", x))
}

test_that("Word prints the regression table's APA columns in order", {
  apa7_skip_slow()
  txt <- apa7_zip_text(apa7_render_format("docx"), "word/document.xml")
  at <- regexpr(apa7_regression_caption, txt, fixed = TRUE)
  expect_true(at > 0)
  expect_identical(apa7_in_order(substring(txt, at), apa7_regression_columns), character(0))
})

test_that("OpenDocument prints the regression table's APA columns in order", {
  apa7_skip_slow()
  txt <- apa7_zip_text(apa7_render_format("odt"), "content.xml")
  at <- regexpr(apa7_regression_caption, txt, fixed = TRUE)
  expect_true(at > 0)
  expect_identical(apa7_in_order(substring(txt, at), apa7_regression_columns), character(0))
})

test_that("PDF prints the regression table's APA columns in order", {
  apa7_skip_slow()
  skip_if(!nzchar(Sys.which("pdftotext")), "pdftotext is not installed")
  out <- apa7_render_format("pdf")
  txt <- paste(suppressWarnings(system2("pdftotext", c("-enc", "UTF-8", shQuote(out), "-"), stdout = TRUE)), collapse = " ")
  Encoding(txt) <- "UTF-8"
  txt <- gsub("\\s+", " ", txt)
  at <- regexpr(apa7_regression_caption, txt, fixed = TRUE)
  expect_true(at > 0)
  expect_identical(apa7_in_order(substring(txt, at), apa7_regression_columns), character(0))
  # The Kendall chart's subtitle draws tau. R's pdf() device has no tau in
  # its font encoding and printed a dot, so the PDF figures use cairo_pdf().
  tau <- "\u03c4 = .39, 95% CI [.25, .52]"
  # On GitHub's Windows runner, pdftotext finds the result line and not the
  # figure's subtitle, so the figure is checked by eye in the Windows test
  # pass instead.
  want <- if (identical(.Platform$OS.type, "windows")) 1L else 2L
  expect_gte(lengths(regmatches(txt, gregexpr(tau, txt, fixed = TRUE))), want)
})
