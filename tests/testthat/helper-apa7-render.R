# Shared rendering for the test-apa7-*.R files. Each demo's plan is run once
# per test session, with its charts in the print palette, and each document
# (the built-in report, sframe_format_result(), render_results(), and in the
# slow tier the Quarto report) is rendered once and parsed with xml2.

# 6 demos cover every method a demo uses (input_types, mcdm_choice,
# open_text, multi_response, paired, small_sample). The other 3 hold the
# headline tables.
APA7_DEMOS <- c("input_types", "mcdm_choice", "open_text", "multi_response",
                "paired", "small_sample", "correlation_regression",
                "two_group", "factor_structure")

.apa7 <- new.env(parent = emptyenv())

apa7_skip <- function() {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("xml2")
}

apa7_demo <- function(name) {
  key <- paste0("demo:", name)
  if (is.null(.apa7[[key]])) .apa7[[key]] <- sframe_demo(name)
  .apa7[[key]]
}

apa7_results <- function(name) {
  key <- paste0("res:", name)
  if (is.null(.apa7[[key]])) {
    d <- apa7_demo(name)
    .apa7[[key]] <- suppressWarnings(suppressMessages(
      run_analysis_plan(d$responses, d$instrument, plots = TRUE, plot_palette = "print")))
  }
  .apa7[[key]]
}

# Every result of the given methods across the demos, with its demo name.
apa7_find <- function(methods, demos = APA7_DEMOS) {
  out <- list()
  for (nm in demos) for (r in apa7_results(nm)) {
    if ((r$test %||% "") %in% methods && is.null(r$error)) {
      r$.demo <- nm
      out[[length(out) + 1]] <- r
    }
  }
  out
}

apa7_html <- function(x) {
  xml2::read_html(if (length(x) == 1 && file.exists(x)) x else
    paste0("<html><body>", paste(x, collapse = ""), "</body></html>"), encoding = "UTF-8")
}

apa7_txt <- function(node) {
  if (inherits(node, "xml_missing") || length(node) == 0) return("")
  trimws(gsub("\\s+", " ", xml2::xml_text(node)))
}

# The built-in report of a demo, rendered once. sections = "full" prints every
# table the report can hold, so each is checked: the standard report leaves
# out Missing Data, Quality, the codebook and others (2587ac1f).
apa7_builtin <- function(name) {
  key <- paste0("builtin:", name)
  if (is.null(.apa7[[key]])) {
    d <- apa7_demo(name)
    p <- tempfile(paste0("apa7-builtin-", name, "-"), fileext = ".html")
    old <- options(surveyframe.use_quarto = FALSE)
    on.exit(options(old), add = TRUE)
    suppressWarnings(suppressMessages(
      render_report(d$instrument, d$responses, output_file = p, sections = "full", open = FALSE)))
    .apa7[[key]] <- p
  }
  .apa7[[key]]
}

# The Quarto report of a demo, rendered once (slow tier).
apa7_quarto <- function(name) {
  key <- paste0("quarto:", name)
  if (is.null(.apa7[[key]])) {
    d <- apa7_demo(name)
    p <- tempfile(paste0("apa7-quarto-", name, "-"), fileext = ".html")
    old <- options(surveyframe.use_quarto = TRUE)
    on.exit(options(old), add = TRUE)
    suppressWarnings(suppressMessages(
      render_report(d$instrument, d$responses, output_file = p, sections = "full", open = FALSE)))
    .apa7[[key]] <- p
  }
  .apa7[[key]]
}

apa7_results_doc <- function(name) {
  key <- paste0("results:", name)
  if (is.null(.apa7[[key]])) {
    d <- apa7_demo(name)
    p <- tempfile(paste0("apa7-results-", name, "-"), fileext = ".html")
    suppressWarnings(suppressMessages(render_results(apa7_results(name), d$instrument, output_file = p)))
    .apa7[[key]] <- p
  }
  .apa7[[key]]
}

# One result printed by sframe_format_result(), as HTML text.
apa7_format_result <- function(r) {
  d <- apa7_demo(r$.demo)
  out <- suppressWarnings(suppressMessages(sframe_format_result(r, d$responses, d$instrument)))
  out$html
}

# A parsed table: its caption (or the paragraph above it), the text of its
# leaf headings in order (a spanning heading's children replace it), which
# headings are in italics, the cells by row, and the paragraph after it.
apa7_table_info <- function(tb) {
  cap <- apa7_txt(xml2::xml_find_first(tb, "./caption"))
  prev <- apa7_txt(xml2::xml_find_first(tb, "preceding-sibling::*[1]"))
  rows <- xml2::xml_find_all(tb, ".//thead/tr")
  ths <- if (length(rows)) xml2::xml_find_all(rows[[length(rows)]], "./th|./td") else
    xml2::xml_find_all(xml2::xml_find_first(tb, ".//tr"), "./th|./td")
  # A 2-row head: the leaf row holds the spanned columns' sub-headings, the
  # top row the others (rowspan = 2) and the spanning heading.
  heads <- vapply(ths, apa7_txt, "")
  italic <- vapply(ths, function(h) length(xml2::xml_find_all(h, ".//em|.//i")) > 0, TRUE)
  if (length(rows) == 2) {
    top <- xml2::xml_find_all(rows[[1]], "./th|./td")
    leaf <- heads; leaf_it <- italic; heads <- character(0); italic <- logical(0); k <- 0
    for (h in top) {
      span <- as.integer(xml2::xml_attr(h, "colspan", default = "1"))
      if (span > 1) {
        pre <- apa7_txt(h)
        heads <- c(heads, paste(pre, leaf[k + seq_len(span)]))
        italic <- c(italic, leaf_it[k + seq_len(span)])
        k <- k + span
      } else {
        heads <- c(heads, apa7_txt(h))
        italic <- c(italic, length(xml2::xml_find_all(h, ".//em|.//i")) > 0)
      }
    }
  }
  body <- xml2::xml_find_all(tb, ".//tbody/tr")
  cells <- lapply(body, function(r) vapply(xml2::xml_find_all(r, "./td|./th"), apa7_txt, ""))
  nxt <- xml2::xml_find_first(tb, "following-sibling::*[1]")
  list(caption = cap, prev = prev, heads = heads, italic = italic, cells = cells,
       note = apa7_txt(nxt), note_html = if (inherits(nxt, "xml_missing")) "" else as.character(nxt))
}

apa7_tables <- function(doc) {
  lapply(xml2::xml_find_all(apa7_html(doc), "//table[not(ancestor::table)][not(.//pre)]"), apa7_table_info)
}

# Whether `heads` contain the spec's columns in order (others may sit
# between). Returns the regexes not found, in order, so a failure names them.
apa7_missing_columns <- function(heads, columns) {
  if (!length(columns)) return(character(0))
  i <- 1
  missing <- character(0)
  for (re in columns) {
    hit <- which(grepl(re, heads[seq_along(heads) >= i], perl = TRUE))
    if (length(hit)) i <- i + hit[1] else missing <- c(missing, re)
  }
  missing
}

# Format checks on one parsed table, as 16_apa7.R ran them. Returns a
# character vector of violations.
apa7_format_problems <- function(t, where) {
  out <- character(0)
  num_re <- "^[-−]?\\d*\\.?\\d+$"
  if (any(!nzchar(t$heads))) out <- c(out, sprintf("%s: an empty heading in %s", where, paste(t$heads, collapse = " | ")))
  for (k in seq_along(t$heads)) {
    h <- sub("^95% CI ", "", t$heads[k])
    if (h %in% ITALIC_SYMBOLS && !isTRUE(t$italic[k])) out <- c(out, sprintf("%s: heading \"%s\" not in italics", where, h))
    # The text of a typeset df with its subscript, <em>df</em><sub>1</sub>,
    # also reads "df1": only the plain column name is spelt out.
    typeset_df <- grepl("^df[12]$", h) && isTRUE(t$italic[k])
    if (grepl(SPELT_HEADINGS, h, ignore.case = TRUE) && !typeset_df)
      out <- c(out, sprintf("%s: heading \"%s\" spelt out", where, h))
  }
  flat <- unlist(t$cells)
  bad <- flat[flat %in% c("NA", "NaN", "Inf", "-Inf", "NULL", "NA%")]
  if (length(bad)) out <- c(out, sprintf("%s: cells %s", where, paste(unique(bad), collapse = ", ")))
  ncol <- max(c(0, lengths(t$cells)))
  for (j in seq_len(ncol)) {
    col <- vapply(t$cells, function(r) if (length(r) >= j) r[j] else "", "")
    hj <- if (j <= length(t$heads)) t$heads[j] else ""
    isnum <- grepl(num_re, col)
    if (sum(isnum) >= 2) {
      dec <- nchar(sub("^[^.]*\\.?", "", col[isnum])); dec[!grepl("\\.", col[isnum])] <- 0
      if (any(dec > 0) && length(unique(dec)) > 1)
        out <- c(out, sprintf("%s: column \"%s\" mixes decimals: %s", where, hj, paste(utils::head(col[isnum], 6), collapse = ", ")))
    }
    if (grepl(BOUNDED_HEADERS, hj, ignore.case = TRUE, perl = TRUE) && any(grepl("^-?0\\.\\d", col)))
      out <- c(out, sprintf("%s: column \"%s\" has a leading zero", where, hj))
    if (identical(hj, "p") && any(grepl("^[=]|^< |^> ", col)))
      out <- c(out, sprintf("%s: p column holds %s", where, paste(utils::head(unique(col[grepl("^[=<>] ", col)]), 3), collapse = ", ")))
  }
  if (grepl("^Note\\.", t$note) && !grepl("^<(em|i)>Note\\.</(em|i)>", sub("^\\s*<p[^>]*>\\s*", "", t$note_html)))
    out <- c(out, sprintf("%s: the note's Note. is not in italics", where))
  out
}

# The report table of a result: the first table whose caption names the
# result's research question.
apa7_report_table <- function(tables, r) {
  rq <- r$research_question %||% ""
  if (!nzchar(rq)) return(NULL)
  for (t in tables) if (grepl(rq, paste(t$caption, t$prev), fixed = TRUE)) return(t)
  NULL
}

# Every problem with one method's tables, against APA7_TABLES: the columns
# the spec asks for, and the format rules, in sframe_format_result() and
# the built-in report. Returns a character vector, empty when all is well.
apa7_method_problems <- function(method, engines = c("format_result", "builtin")) {
  spec <- APA7_TABLES[[method]]
  res <- apa7_find(method)
  if (!length(res)) return(sprintf("%s: no demo result to check", method))
  out <- character(0)
  for (r in res) {
    where0 <- sprintf("%s %s:%s", method, r$.demo, r$block_id)
    found <- list()
    if ("format_result" %in% engines) {
      tabs <- apa7_tables(apa7_format_result(r))
      if (length(tabs)) found$format_result <- tabs[[1]]
    }
    if ("builtin" %in% engines) found$builtin <- apa7_report_table(apa7_tables(apa7_builtin(r$.demo)), r)
    if ("quarto" %in% engines) found$quarto <- apa7_report_table(apa7_tables(apa7_quarto(r$.demo)), r)
    for (eng in names(found)) {
      t <- found[[eng]]
      if (is.null(t)) next
      where <- paste(where0, eng)
      # A descriptives block on choice items prints a frequency table.
      cols <- if (identical(method, "descriptives") && any(t$heads %in% c("Frequency", "n")) && !"M" %in% t$heads)
        APA7_TABLES$frequency$columns else spec$columns
      miss <- apa7_missing_columns(t$heads, cols)
      if (length(miss)) out <- c(out, sprintf("%s: lacks %s in %s", where, paste(miss, collapse = ", "), paste(t$heads, collapse = " | ")))
      out <- c(out, apa7_format_problems(t, where))
    }
  }
  unique(out)
}

# The same for a report-level table, found by its caption.
apa7_report_level_problems <- function(key, demos = APA7_DEMOS, engine = apa7_builtin) {
  spec <- APA7_REPORT_TABLES[[key]]
  out <- character(0); n <- 0
  for (nm in demos) for (t in apa7_tables(engine(nm))) {
    if (!grepl(spec$caption, sub("^Table \\d+\\.? ?", "", t$caption))) next
    n <- n + 1
    where <- sprintf("%s %s", key, nm)
    miss <- apa7_missing_columns(t$heads, spec$columns)
    if (length(miss)) out <- c(out, sprintf("%s: lacks %s in %s", where, paste(miss, collapse = ", "), paste(t$heads, collapse = " | ")))
    out <- c(out, apa7_format_problems(t, where))
  }
  if (!n) out <- sprintf("%s: no table found", key)
  unique(out)
}

# expect_identical on a problem list prints every problem when it fails.
expect_apa7_clean <- function(problems) {
  testthat::expect(length(problems) == 0,
                   paste(c(sprintf("%d APA 7 problems:", length(problems)), utils::head(problems, 25)), collapse = "\n"))
  invisible(problems)
}

# Document-level problems: numbering, titles, notes, alt text.
apa7_doc_table_problems <- function(path, where) {
  out <- character(0); numbers <- integer(0)
  for (t in apa7_tables(path)) {
    lab <- if (nzchar(t$caption)) t$caption else t$prev
    if (!grepl("^Table \\d+", lab)) { out <- c(out, sprintf("%s: a table without a number (\"%s\")", where, substr(lab, 1, 60))); next }
    numbers <- c(numbers, as.integer(sub("^Table (\\d+).*", "\\1", lab)))
    title <- tolower(trimws(sub("^Table \\d+\\.?", "", lab)))
    if (title %in% GENERIC_TITLES) out <- c(out, sprintf("%s: Table %d has no title", where, utils::tail(numbers, 1)))
    out <- c(out, apa7_format_problems(t, sprintf("%s Table %d", where, utils::tail(numbers, 1))))
  }
  if (length(numbers) && !identical(numbers, seq_along(numbers)))
    out <- c(out, sprintf("%s: tables numbered %s", where, paste(numbers, collapse = ", ")))
  out
}

apa7_doc_figure_problems <- function(path, where) {
  out <- character(0); n <- 0
  for (im in xml2::xml_find_all(apa7_html(path), "//img[starts-with(@src,'data:image') or contains(@src,'.png') or contains(@src,'.svg')]")) {
    n <- n + 1
    fc <- apa7_txt(xml2::xml_find_first(im, "ancestor::figure[figcaption][1]/figcaption"))
    prev <- apa7_txt(xml2::xml_find_first(im, "preceding-sibling::*[1]"))
    lab <- if (nzchar(fc)) fc else prev
    if (!grepl("^Figure \\d+", lab)) out <- c(out, sprintf("%s figure %d: no number (\"%s\")", where, n, substr(lab, 1, 60)))
    else if (!grepl("^Figure \\d+\\.?\\s*\\S", lab)) out <- c(out, sprintf("%s figure %d: no title", where, n))
    a <- xml2::xml_attr(im, "alt")
    if (is.na(a) || !nzchar(trimws(a))) out <- c(out, sprintf("%s figure %d: no alt text", where, n))
  }
  out
}
