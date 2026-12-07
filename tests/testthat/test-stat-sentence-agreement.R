# Every number a result sentence prints is a value
# the result holds, at the precision printed, across every shipped demo.
# Numbers that are part of the wording (95% CI, p < .001, a year, a count
# in a question's label) are set apart by sa_literal().

sa_nums <- function(x, depth = 0) {
  if (depth > 4) return(numeric(0))
  if (is.numeric(x)) return(as.numeric(x[is.finite(x)]))
  if (is.list(x)) return(unlist(lapply(x, sa_nums, depth + 1), use.names = FALSE))
  numeric(0)
}

# The tokens that are wording, not results: the confidence level, the p
# floor and ceiling, and any number inside quotation marks (a question's
# own wording) or before a word such as "responses" or "items" that counts
# rows of a table the result holds.
sa_sentence_numbers <- function(s) {
  s <- gsub("\\(demonstration data\\)", "", s)
  s <- gsub("\u201c[^\u201d]*\u201d|\"[^\"]*\"", "", s)
  s <- gsub("\u2212", "-", s)
  s <- gsub("95% (bootstrap )?CI", "", s)
  s <- gsub("p [<>] \\.(001|999)", "", s)
  s <- gsub("\\(([A-Z][a-z]+( & [A-Z][a-z]+)?|[A-Z][a-z]+ et al\\.), [0-9]{4}\\)", "", s)
  s <- gsub("[A-Z][a-z]+ \\([0-9]{4}\\)", "", s)
  regmatches(s, gregexpr("(?<![A-Za-z0-9_])-?[0-9]*\\.?[0-9]+(?![0-9])", s, perl = TRUE))[[1]]
}

test_that("every number in a demo's result sentences is a value the result holds", {
  ids <- as.data.frame(sframe_list_demos())[[1]]
  misses <- character(0)
  for (id in ids) {
    dm <- sframe_demo(id, preview = FALSE)
    res <- suppressWarnings(suppressMessages(run_analysis_plan(dm$responses, dm$instrument)))
    for (i in seq_along(res)) {
      r <- res[[i]]
      if (!is.character(r$apa) || !length(r$apa)) next
      pool <- sa_nums(r[setdiff(names(r), c("apa", "prompt", "plot", "extra_plots", "citations"))])
      # Counts of rows the result holds (pairs, terms, matches, variables).
      pool <- c(pool, unlist(lapply(r, function(z) if (is.data.frame(z)) c(nrow(z), ncol(z)))),
                length(r$vars %||% character(0)))
      for (tok in sa_sentence_numbers(r$apa)) {
        val <- as.numeric(tok)
        dec <- if (grepl(".", tok, fixed = TRUE)) nchar(sub(".*\\.", "", tok)) else 0
        tol <- 0.5 * 10^-dec + 1e-9
        ok <- any(abs(abs(pool) - abs(val)) <= tol) || any(abs(100 * pool - val) <= tol)
        if (!ok) misses <- c(misses, sprintf("%s RQ%d %s: %s in \"%s\"", id, i, r$test, tok, r$apa))
      }
    }
  }
  expect_identical(misses, character(0))
})

test_that("the network sentence's modularity is the modularity of its clusters", {
  skip_if_not_installed("igraph")
  dm <- sframe_demo("open_text", preview = FALSE)
  res <- suppressWarnings(run_analysis_plan(dm$responses, dm$instrument))
  r <- Filter(function(z) identical(z$test, "co_occurrence_network"), res)[[1]]
  g <- igraph::graph_from_data_frame(r$edges[c("term_a", "term_b")], directed = FALSE,
                                     vertices = r$table["term"])
  memb <- r$table$cluster[match(igraph::V(g)$name, r$table$term)]
  expect_equal(r$modularity, igraph::modularity(g, memb, weights = r$edges$n), tolerance = 1e-8)
  expect_identical(r$n_clusters, length(unique(r$table$cluster)))
  expect_match(r$apa, sprintf("%d clusters, modularity = %.2f", r$n_clusters, r$modularity), fixed = TRUE)
})
