# APA 7 result lines: what each method reports (JARS-Quant, APA_METHOD in
# helper-apa7-spec.R), the formatting rules every line follows (APA_FORMAT),
# labels instead of ids, and statistics in italics once rendered. Ported from
# section A of the APA 7 benchmark script 16_apa7.R.

apa7_lines <- function() {
  out <- list()
  for (nm in APA7_DEMOS) for (r in apa7_results(nm)) {
    if (!is.null(r$error)) next
    out[[length(out) + 1]] <- data.frame(demo = nm, block = r$block_id %||% "", test = r$test %||% "",
      apa = paste(r$apa %||% "", collapse = " "), stringsAsFactors = FALSE)
  }
  do.call(rbind, out)
}

test_that("every inferential result line reports what JARS asks", {
  apa7_skip()
  L <- apa7_lines()
  problems <- character(0)
  for (m in names(APA_METHOD)) {
    ln <- L[L$test == m, , drop = FALSE]
    for (i in seq_len(nrow(ln))) {
      need <- c(APA_METHOD[[m]]$req, APA_METHOD[[m]]$rec)
      miss <- need[!vapply(need, function(e) grepl(APA_EL[[e]], ln$apa[i], perl = TRUE), TRUE)]
      if (length(miss)) problems <- c(problems, sprintf("%s %s:%s lacks %s: \"%s\"", m, ln$demo[i], ln$block[i],
                                                        paste(miss, collapse = ", "), ln$apa[i]))
    }
  }
  expect_apa7_clean(problems)
})

test_that("every result line follows the APA 7 formatting rules", {
  apa7_skip()
  L <- apa7_lines()
  problems <- character(0)
  # Subscripts are markup in the result string (d_z, r_s) that every
  # renderer typesets, so that rule reads the line as a report prints it.
  shown <- vapply(L$apa, function(a) apa7_txt(xml2::xml_find_first(apa7_html(sframe_apa_html(a)), "//body")), "")
  for (f in APA_FORMAT) for (i in seq_len(nrow(L))) {
    txt <- if (identical(f$id, "underscore-subscript")) shown[i] else L$apa[i]
    hit <- regmatches(txt, gregexpr(f$re, txt, perl = TRUE))[[1]]
    if (length(hit)) problems <- c(problems, sprintf("%s %s:%s (%s): '%s' in \"%s\"", f$id, L$demo[i], L$block[i],
                                                     L$test[i], paste(unique(hit), collapse = "', '"), L$apa[i]))
  }
  expect_apa7_clean(problems)
})

test_that("result lines name variables by label and every block has one", {
  apa7_skip()
  L <- apa7_lines()
  problems <- character(0)
  for (i in seq_len(nrow(L))) {
    ins <- apa7_demo(L$demo[i])$instrument
    ids <- c(vapply(ins$items, function(x) x$id, ""), vapply(ins$scales, function(x) x$id, ""))
    ids <- ids[grepl("[_0-9]", ids)]
    hit <- ids[vapply(ids, function(id) grepl(paste0("(?<![\\w])", id, "(?![\\w])"), L$apa[i], perl = TRUE), TRUE)]
    if (length(hit)) problems <- c(problems, sprintf("%s:%s names id '%s'", L$demo[i], L$block[i], paste(hit, collapse = "', '")))
    if (!nzchar(trimws(L$apa[i]))) problems <- c(problems, sprintf("%s:%s (%s) has no result line", L$demo[i], L$block[i], L$test[i]))
  }
  expect_apa7_clean(problems)
})

test_that("statistics are in italics in the rendered result line", {
  apa7_skip()
  problems <- character(0)
  check <- function(nodes, where) {
    for (p in nodes) {
      t <- apa7_txt(p)
      if (!grepl("\\bp\\s*[=<>]", t)) next
      it <- vapply(xml2::xml_find_all(p, ".//em|.//i"), apa7_txt, "")
      if (!"p" %in% it) problems <<- c(problems, sprintf("%s: p not in italics in \"%s\"", where, t))
    }
  }
  for (nm in c("correlation_regression", "two_group", "paired")) {
    check(xml2::xml_find_all(apa7_html(apa7_builtin(nm)), "//p[contains(@class,'apa')]"), paste("builtin", nm))
    check(xml2::xml_find_all(apa7_html(apa7_results_doc(nm)), "//div[contains(@class,'apa-string')]"), paste("render_results", nm))
    for (r in apa7_find(c("t_test_ind", "t_test_pair", "regression_linear"), nm))
      check(xml2::xml_find_all(apa7_html(apa7_format_result(r)), "//p[contains(@class,'sf-apa')]"), paste("format_result", nm, r$block_id))
  }
  expect_apa7_clean(problems)
})
