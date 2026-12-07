# The 9 text runners on a corpus small enough to
# count by hand, against tidytext, quanteda, topicmodels and stm called
# directly with the same settings. The corpus has a missing and an empty
# response, a one-word response, upper case, punctuation, a number joined
# to letters and a non-ASCII letter.

sv_corpus <- function() {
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

sv_text_run <- function(method, options = list()) {
  cp <- sv_corpus()
  sframe_run_one_block(list(id = "b", method = method, roles = list(item = "fb"), options = options),
                       cp$data, cp$instrument)
}

# The tokens a reader would count: lower case, punctuation removed, an
# internal apostrophe kept, the package's stop words removed.
sv_hand_tokens <- function(stop = surveyframe:::.sframe_text_stopwords_en) {
  txt <- sv_corpus()$data$fb
  txt <- txt[!is.na(txt) & nzchar(txt)]
  toks <- lapply(txt, function(s) {
    s <- gsub("[.,;:!]", " ", tolower(s))
    w <- strsplit(trimws(s), "\\s+")[[1]]
    w[!w %in% stop]
  })
  toks
}

test_that("term frequencies equal a hand count and tidytext's", {
  r <- sv_text_run("term_freq", list(top_n = 100))
  hand <- sort(table(unlist(sv_hand_tokens())), decreasing = TRUE)
  expect_identical(r$n, 12L)
  got <- stats::setNames(r$table$n, r$table$term)
  expect_identical(sort(names(got)), sort(names(hand)))
  expect_identical(as.integer(got[names(hand)]), as.integer(hand))
  expect_identical(unname(got[c("coffee", "great", "slow", "staff", "8am", "caf\u00e9")]),
                   c(7L, 7L, 5L, 5L, 1L, 1L))
  # Case folded, punctuation gone, stop words gone, numbers kept.
  expect_false(any(c("the", "STAFF", "great,", "and") %in% r$table$term))
  expect_equal(r$table$pct, round(100 * r$table$n / sum(hand), 1))
  skip_if_not_installed("tidytext")
  cp <- sv_corpus()
  d <- cp$data[!is.na(cp$data$fb) & nzchar(cp$data$fb), ]
  tt <- tidytext::unnest_tokens(d, word, fb)
  tt <- tt[!tt$word %in% surveyframe:::.sframe_text_stopwords_en, ]
  ref <- table(tt$word)
  expect_identical(as.integer(got[names(ref)]), as.integer(ref))
})

test_that("the stop_words option replaces the list, and character(0) keeps every word", {
  all_words <- sv_text_run("term_freq", list(top_n = 100, stop_words = character(0)))
  expect_identical(all_words$table$n[all_words$table$term == "the"], 6L)
  custom <- sv_text_run("term_freq", list(top_n = 100, stop_words = c("coffee", "great")))
  expect_false(any(c("coffee", "great") %in% custom$table$term))
  expect_true("the" %in% custom$table$term)
})

test_that("bigrams equal a hand count and never bridge a removed stop word", {
  r <- sv_text_run("ngram_freq", list(n = 2, top_n = 100))
  got <- stats::setNames(r$table$n, r$table$term)
  expect_identical(unname(got[c("slow slow", "cold coffee", "friendly staff", "slow service")]),
                   c(2L, 2L, 2L, 2L))
  # "coffee was cold": "was" is a stop word, so coffee and cold were never
  # next to each other.
  expect_false("coffee cold" %in% names(got))
  expect_identical(sum(got), 18L)
})

test_that("keyword in context gives the window of words around each match", {
  r <- sv_text_run("term_context", list(term = "coffee", window = 2))
  expect_identical(nrow(r$table), 7L)
  expect_identical(r$table$respondent, c(1L, 2L, 3L, 4L, 8L, 9L, 13L))
  expect_identical(r$table$before[3], "slow the")
  expect_identical(r$table$after[4], "at 8am")
  expect_identical(r$table$after[5], "")
})

test_that("co-occurrence counts the responses that hold both words", {
  r <- sv_text_run("co_occurrence", list(top_n = 100))
  sets <- lapply(sv_hand_tokens(), unique)
  both <- function(a, b) sum(vapply(sets, function(s) all(c(a, b) %in% s), logical(1)))
  for (i in seq_len(nrow(r$table))) {
    expect_identical(as.integer(r$table$n[i]), both(r$table$term_a[i], r$table$term_b[i]),
                     info = paste(r$table$term_a[i], r$table$term_b[i]))
  }
  expect_identical(r$table$n[r$table$term_a == "great" & r$table$term_b == "staff"], 5L)
  net <- sv_text_run("co_occurrence_network")
  e <- net$edges
  for (i in seq_len(nrow(e))) {
    expect_identical(as.integer(e$n[i]), both(e$term_a[i], e$term_b[i]))
  }
})

test_that("sentiment scores each response by the Bing lexicon and names it", {
  skip_if_not_installed("tidytext")
  r <- sv_text_run("tidy_sentiment")
  bing <- tidytext::get_sentiments("bing")
  toks <- lapply(sv_hand_tokens(character(0)), function(w) bing$sentiment[match(w, bing$word)])
  score <- vapply(toks, function(s) sum(s == "positive", na.rm = TRUE) - sum(s == "negative", na.rm = TRUE), 0)
  expect_identical(as.numeric(r$scores$score), score)
  expect_identical(r$table$n, c(sum(score > 0), sum(score < 0), sum(score == 0)))
  expect_identical(r$table$n, c(5L, 4L, 3L))
  expect_identical(r$lexicon, "bing")
  expect_match(r$table_note, "Bing lexicon \\(Hu & Liu, 2004\\)")
  expect_true(any(grepl("Hu, M., & Liu, B. (2004)", unlist(r$citations), fixed = TRUE)))
})

test_that("the document-feature matrix holds the words term_freq counts", {
  skip_if_not_installed("quanteda")
  r <- sv_text_run("quanteda_dfm")
  tf <- sv_text_run("term_freq", list(top_n = 100))
  expect_identical(r$table$n_features, nrow(tf$table))
  got <- stats::setNames(r$top_features$n, r$top_features$term)
  ref <- stats::setNames(tf$table$n, tf$table$term)
  expect_identical(got[names(ref)], ref)
  keep <- sv_text_run("quanteda_dfm", list(stop_words = character(0)))
  expect_true("the" %in% keep$top_features$term)
})

test_that("LDA equals topicmodels::LDA() on the same matrix and seed, and the seed reproduces it", {
  skip_if_not_installed("topicmodels")
  skip_if_not_installed("tidytext")
  r1 <- sv_text_run("topic_model_lda", list(k = 2, seed = 7))
  r2 <- sv_text_run("topic_model_lda", list(k = 2, seed = 7))
  expect_identical(r1$table, r2$table)
  toks <- sv_hand_tokens()
  long <- as.data.frame(table(doc = rep(seq_along(toks), lengths(toks)), term = unlist(toks)),
                        stringsAsFactors = FALSE)
  long <- long[long$Freq > 0, ]
  long$doc <- as.integer(long$doc)
  dtm <- tidytext::cast_dtm(long, doc, term, Freq)
  fit <- topicmodels::LDA(dtm, k = 2, control = list(seed = 7))
  beta <- tidytext::tidy(fit, matrix = "beta")
  for (i in seq_len(nrow(r1$table))) {
    hit <- beta$topic == r1$table$topic[i] & beta$term == r1$table$term[i]
    expect_equal(beta$beta[hit], r1$table$beta[i], tolerance = 1e-6)
  }
})

test_that("STM equals stm::stm() on the same documents and seed, and the seed reproduces it", {
  skip_if_not_installed("stm")
  skip_if_not_installed("tidytext")
  r1 <- suppressWarnings(sv_text_run("stm_topics", list(k = 3, seed = 11)))
  r2 <- suppressWarnings(sv_text_run("stm_topics", list(k = 3, seed = 11)))
  expect_identical(r1$table, r2$table)
  toks <- sv_hand_tokens()
  counts <- as.data.frame(table(doc = rep(seq_along(toks), lengths(toks)), term = unlist(toks)),
                          stringsAsFactors = FALSE)
  counts <- counts[counts$Freq > 0, ]
  counts$doc <- as.integer(counts$doc)
  dtm <- tidytext::cast_dtm(counts, doc, term, Freq)
  corp <- stm::readCorpus(dtm, type = "slam")
  prep <- stm::prepDocuments(corp$documents, corp$vocab, verbose = FALSE)
  set.seed(11)
  fit <- suppressWarnings(stm::stm(prep$documents, prep$vocab, K = 3, verbose = FALSE))
  beta <- exp(fit$beta$logbeta[[1]])
  colnames(beta) <- prep$vocab
  prob_col <- intersect(c("beta", "prob", "probability"), names(r1$table))[1]
  for (i in seq_len(nrow(r1$table))) {
    expect_equal(unname(beta[r1$table$topic[i], r1$table$term[i]]), r1$table[[prob_col]][i], tolerance = 1e-6)
  }
})
