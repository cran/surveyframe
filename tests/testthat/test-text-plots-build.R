# Text answers, stage 6: what each text chart
# draws, read back with ggplot_build(). Bar lengths equal the table's
# counts, the chart reads in the table's order (ties included), and the
# title names the question by its wording.

tp_corpus <- function() {
  txt <- c("The coffee was great, and the staff were great!", "Great coffee; slow service.",
           "Service was slow. The coffee was cold.", "I don't like cold coffee at 8am.",
           "Caf\u00e9 staff: friendly and great.", "", NA, "Coffee",
           "The STAFF were friendly, the coffee great.", "Slow slow slow service",
           "Friendly staff, great music.", "The music was too loud.",
           "Loud music and cold coffee.", "Great value and friendly staff.")
  list(data = data.frame(id = seq_along(txt), fb = txt, stringsAsFactors = FALSE),
       instrument = sframe_instrument("t", components = list(
         sframe_item("fb", "Your feedback", "textarea"))))
}

tp_run <- function(method, options = list()) {
  cp <- tp_corpus()
  sframe_run_one_block(list(id = "b", method = method, roles = list(item = "fb"), options = options),
                       cp$data, cp$instrument, plots = TRUE)
}

# The bars of a flipped bar chart, top of the chart first.
tp_bars <- function(p) {
  b <- ggplot2::ggplot_build(p)
  labs <- b$layout$panel_params[[1]]$y$get_labels()
  d <- b$data[[1]]
  d <- d[order(-d$x), ]
  data.frame(label = labs[d$x], n = d$ymax - d$ymin, stringsAsFactors = FALSE)
}

test_that("the term chart draws each term's count, in the table's order, titled by the question", {
  r <- tp_run("term_freq", list(top_n = 100))
  expect_s3_class(r$plot, "ggplot")
  expect_identical(r$plot$labels$title, "Top terms for Your feedback")
  bars <- tp_bars(r$plot)
  expect_identical(bars$label, r$table$term)
  expect_equal(bars$n, r$table$n)
  # coffee and great tie at 7: the table lists coffee first, and so does the chart.
  expect_identical(bars$label[1:2], c("coffee", "great"))
})

test_that("the n-gram chart draws each phrase's count in the table's order", {
  r <- tp_run("ngram_freq", list(n = 2, top_n = 100))
  expect_identical(r$plot$labels$title, "Top n-grams for Your feedback")
  bars <- tp_bars(r$plot)
  top <- utils::head(r$table, 20)
  expect_identical(bars$label, top$term)
  expect_equal(bars$n, top$n)
})

test_that("the co-occurrence tile chart fills each pair with its count", {
  r <- tp_run("co_occurrence", list(top_n = 100))
  expect_identical(r$plot$labels$title, "Term co-occurrence for Your feedback")
  b <- ggplot2::ggplot_build(r$plot)
  d <- b$data[[1]]
  xl <- b$layout$panel_params[[1]]$x$get_labels()
  yl <- b$layout$panel_params[[1]]$y$get_labels()
  drawn <- paste(xl[d$x], yl[d$y])
  want <- paste(r$table$term_a, r$table$term_b)
  want_rev <- paste(r$table$term_b, r$table$term_a)
  expect_true(all(drawn %in% c(want, want_rev)))
  great_staff <- r$table$n[r$table$term_a == "great" & r$table$term_b == "staff"]
  # Every printed count equals the table's count for that pair.
  layer_text <- Filter(function(z) "label" %in% names(z), b$data)
  expect_length(layer_text, 1)
  lab <- layer_text[[1]]
  key <- c(stats::setNames(r$table$n, want), stats::setNames(r$table$n, want_rev))
  expect_identical(as.character(lab$label), as.character(key[paste(xl[lab$x], yl[lab$y])]))
  hit <- paste(xl[lab$x], yl[lab$y]) %in% c("great staff", "staff great")
  # The matrix is drawn both ways, so the pair has 2 cells.
  expect_identical(as.character(lab$label[hit]), rep(as.character(great_staff), 2))
})

test_that("the sentiment chart draws the positive and negative counts", {
  skip_if_not_installed("tidytext")
  r <- tp_run("tidy_sentiment")
  expect_identical(r$plot$labels$title, "Sentiment for Your feedback")
  d <- ggplot2::ggplot_build(r$plot)$data[[1]]
  expect_equal(sort(d$ymax[d$ymax > 0]), r$table$n[1])
  expect_equal(sort(-d$ymin[d$ymin < 0]), r$table$n[2])
})

test_that("the network chart is titled by the question", {
  r <- tp_run("co_occurrence_network")
  expect_identical(r$plot$labels$title, "Term co-occurrence network for Your feedback")
})

test_that("a question without a label falls back to its id", {
  cp <- tp_corpus()
  cp$instrument$items[[1]]$label <- ""
  r <- sframe_run_one_block(list(id = "b", method = "term_freq", roles = list(item = "fb"),
                                 options = list()), cp$data, cp$instrument, plots = TRUE)
  expect_identical(r$plot$labels$title, "Top terms for fb")
})
