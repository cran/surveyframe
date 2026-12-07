# The method chooser tree, inst/extdata/method_tree.json, draws the
# flowcharts on the website and in the README and names each test's page. A
# method renamed or added in the plan, the run dispatch or SurveyBuilder must
# be renamed or added in the tree too, or a chart would send a reader to a
# method that does not run.

method_tree <- function() {
  path <- system.file("extdata", "method_tree.json", package = "surveyframe")
  expect_true(nzchar(path))
  jsonlite::fromJSON(path, simplifyVector = FALSE)
}

# Every run node of every chart, as a data frame of id and slug.
method_tree_leaves <- function(tree) {
  out <- list()
  walk <- function(node) {
    if (identical(node$k, "run")) out[[length(out) + 1]] <<- c(id = node$id %||% NA_character_, slug = node$slug %||% NA_character_)
    for (child in node$c %||% list()) walk(child)
  }
  for (chart in tree$charts) walk(chart$root)
  as.data.frame(do.call(rbind, out), stringsAsFactors = FALSE)
}

test_that("every method in the tree is a plan method, and every plan method is in the tree", {
  leaves <- method_tree_leaves(method_tree())
  dispatch <- sframe_dispatch_methods()
  expect_equal(setdiff(leaves$id, dispatch), character(0))
  # pls_sem is seminr_syntax's other name, and runs the same code.
  expect_equal(setdiff(dispatch, c(leaves$id, "pls_sem")), character(0))
})

test_that("each method has 1 page slug, and no 2 methods share one", {
  leaves <- unique(method_tree_leaves(method_tree()))
  expect_false(anyNA(leaves$slug))
  expect_true(all(grepl("^[a-z0-9]+(-[a-z0-9]+)*$", leaves$slug)))
  per_id <- tapply(leaves$slug, leaves$id, function(s) length(unique(s)))
  expect_true(all(per_id == 1))
  per_slug <- tapply(leaves$id, leaves$slug, function(s) length(unique(s)))
  expect_true(all(per_slug == 1))
})

test_that("every method in the tree is offered by SurveyBuilder's plan dialog", {
  html <- readLines(system.file("builder", "survey_builder.html", package = "surveyframe"),
                    warn = FALSE, encoding = "UTF-8")
  start <- grep("^var ANALYSIS_REGISTRY=\\{", html)
  expect_length(start, 1)
  keys <- sub(":.*$", "", grep("^[a-z_]+:\\{family:", html[start:length(html)], value = TRUE))
  leaves <- method_tree_leaves(method_tree())
  expect_equal(setdiff(leaves$id, keys), character(0))
})

test_that("the tree's nodes are well formed", {
  tree <- method_tree()
  expect_gte(length(tree$charts), 8)
  kinds <- c("root", "kind", "design", "ask", "run")
  bad <- character(0)
  walk <- function(node, path) {
    if (!(is.character(node$t) && nzchar(node$t))) bad <<- c(bad, paste(path, "has no label"))
    if (!isTRUE(node$k %in% kinds)) bad <<- c(bad, paste(path, "has an unknown kind"))
    if (identical(node$k, "run") && length(node$c %||% list())) {
      # A method may lead on to another (2 groups, then k >= 3), never to a question.
      kids <- vapply(node$c, function(x) x$k %||% "", "")
      if (any(kids != "run")) bad <<- c(bad, paste(path, "leads from a method to a non-method"))
    }
    for (child in node$c %||% list()) walk(child, paste(path, ">", child$t))
  }
  for (chart in tree$charts) {
    expect_true(nzchar(chart$id) && nzchar(chart$title) && nzchar(chart$desc))
    walk(chart$root, chart$id)
    keys <- character(0)
    collect <- function(node) { if (!is.null(node$key)) keys <<- c(keys, node$key); for (ch in node$c %||% list()) collect(ch) }
    collect(chart$root)
    for (link in chart$links %||% list()) expect_true(all(unlist(link[1:2]) %in% keys))
  }
  expect_equal(bad, character(0))
})

test_that("SurveyBuilder's Help me choose step walks the same tree as the file", {
  html <- readLines(system.file("builder", "survey_builder.html", package = "surveyframe"),
                    warn = FALSE, encoding = "UTF-8")
  line <- grep("^var METHOD_TREE=", html, value = TRUE)
  expect_length(line, 1)
  inlined <- jsonlite::fromJSON(sub(";$", "", sub("^var METHOD_TREE=", "", line)), simplifyVector = FALSE)
  # data-raw/inline_method_tree.R writes the file's tree into the builder.
  expect_identical(inlined, method_tree())
})
