# R/text_analysis.R
# Text and open-ended response analysis: cleaning, base-R term/n-gram
# frequency, keyword-in-context, and co-occurrence, followed by the
# sentiment, document-feature matrix and co-occurrence network runners.

# The 9 text-family method ids.
.sframe_text_method_ids <- c(
  "term_freq", "ngram_freq", "term_context", "co_occurrence",
  "co_occurrence_network", "tidy_sentiment", "quanteda_dfm",
  "topic_model_lda", "stm_topics"
)

# Which of each text id's $table columns hold a respondent's own words
# (free text) rather than a coded value, keyed by test id. Passed to
# sframe_humanize_table()'s `exclude_cols` in sframe_run_one_block() so
# those columns are not relabelled: a free-text word can otherwise collide
# with an unrelated item's choice CODE anywhere in the instrument and get
# silently swapped for that item's choice LABEL (a comment containing
# "pool" read back as "Pool area" because some other
# item happened to code a choice "pool" -- confirmed with a mutation
# check). Ids not listed here (tidy_sentiment, quanteda_dfm) have no
# free-text column in $table and so need no exclusion; a genuinely coded
# column on the SAME table, such as term_freq's `group`, is deliberately
# left off every list below so it keeps humanising normally.
# The methods whose table quotes respondents' answers word for word, and the
# sentence their table note carries about it.
.sframe_text_quoting_methods <- "term_context"
.sframe_text_quote_caution <- paste(
  "The table quotes answers word for word, and an answer may name or identify a",
  "person. Read the quotes before the report is shared.")

.sframe_text_free_text_cols <- list(
  term_freq              = "term",
  ngram_freq             = "term",
  term_context           = c("before", "match", "after"),
  co_occurrence          = c("term_a", "term_b"),
  co_occurrence_network  = "term",
  topic_model_lda        = "term",
  stm_topics             = "term"
)

# A small built-in English stop-word list so the base path (no tidytext
# installed) has sensible defaults. Based on the Snowball project's English
# stop word list (Porter, M., snowballstem.org/algorithms/english/stop.txt),
# which the project states is in the public domain; trimmed to single-word,
# non-contraction-fragment entries (the Snowball list also includes phrases
# like "she'd've", which .sframe_tokenise's own tokeniser never produces).
.sframe_text_stopwords_en <- c(
  "a", "about", "above", "after", "again", "against", "all", "am", "an",
  "and", "any", "are", "aren't", "as", "at", "be", "because", "been",
  "before", "being", "below", "between", "both", "but", "by", "can't",
  "cannot", "could", "couldn't", "did", "didn't", "do", "does", "doesn't",
  "doing", "don't", "down", "during", "each", "few", "for", "from",
  "further", "had", "hadn't", "has", "hasn't", "have", "haven't", "having",
  "he", "he'd", "he'll", "he's", "her", "here", "here's", "hers",
  "herself", "him", "himself", "his", "how", "how's", "i", "i'd", "i'll",
  "i'm", "i've", "if", "in", "into", "is", "isn't", "it", "it's", "its",
  "itself", "let's", "me", "more", "most", "mustn't", "my", "myself",
  "no", "nor", "not", "of", "off", "on", "once", "only", "or", "other",
  "ought", "our", "ours", "ourselves", "out", "over", "own", "same",
  "shan't", "she", "she'd", "she'll", "she's", "should", "shouldn't",
  "so", "some", "such", "than", "that", "that's", "the", "their",
  "theirs", "them", "themselves", "then", "there", "there's", "these",
  "they", "they'd", "they'll", "they're", "they've", "this", "those",
  "through", "to", "too", "under", "until", "up", "very", "was", "wasn't",
  "we", "we'd", "we'll", "we're", "we've", "were", "weren't", "what",
  "what's", "when", "when's", "where", "where's", "which", "while",
  "who", "who's", "whom", "why", "why's", "with", "won't", "would",
  "wouldn't", "you", "you'd", "you'll", "you're", "you've", "your",
  "yours", "yourself", "yourselves"
)

# Shared tokeniser for sframe_term_frequency() and sframe_ngram_frequency(), so the two
# can't drift on cleaning rules. Self-contained: lower-cases and strips
# punctuation itself (keeping internal apostrophes so "don't" survives as
# one token) rather than assuming the caller already ran
# sframe_clean_text(), since sframe_term_frequency()/sframe_ngram_frequency() are
# usable standalone on any character vector. `stop_words = NULL` uses the
# built-in list above; `stop_words = character(0)` disables filtering.
#
# @return A list, one character vector of tokens per element of `text`.
.sframe_tokenise <- function(text, stop_words = NULL, keep_gaps = FALSE) {
  if (is.null(stop_words)) stop_words <- .sframe_text_stopwords_en
  text <- as.character(text)
  lapply(text, function(one) {
    if (is.na(one) || !nzchar(trimws(one))) return(character(0))
    one <- tolower(one)
    # (*UCP) makes PCRE read [:alnum:] as every Unicode letter and digit. The
    # old class was [^a-z0-9' ], which deleted every non-ASCII letter:
    # "cafe" with an acute e became "caf", "naive" with a diaeresis became 2
    # fragments, and a response in another script could come out empty. Without (*UCP) the POSIX class
    # stays ASCII-only even under perl = TRUE.
    # Combining marks (\\p{M}) are kept as well: Thaana writes its vowels
    # as combining marks, and so do Arabic diacritics and the vowel signs of
    # Indic scripts, so [:alnum:] alone cut every Dhivehi word into single
    # consonants.
    one <- gsub("[^\\p{L}\\p{M}\\p{N}' ]+", " ", one, perl = TRUE)
    toks <- strsplit(one, "\\s+")[[1]]
    toks <- toks[nzchar(toks)]
    # Strip stray leading/trailing apostrophes left by quoting punctuation
    # ("'great'" -> "great") without touching an internal one ("don't").
    toks <- gsub("^'+|'+$", "", toks)
    toks <- toks[nzchar(toks)]
    if (length(stop_words) > 0) {
      dropped <- toks %in% stop_words
      if (isTRUE(keep_gaps)) {
        # NA marks where a word was removed, so a caller building phrases can
        # tell that 2 kept words were never next to each other.
        toks[dropped] <- NA_character_
      } else {
        toks <- toks[!dropped]
      }
    }
    toks
  })
}

#' Clean open-ended text responses for analysis
#'
#' Extracts one text/textarea item's responses from a response data frame and
#' applies light, configurable cleaning: lower-casing, punctuation removal
#' and optional number stripping. Blank and missing responses are dropped,
#' since they carry no term-frequency
#' signal and would otherwise inflate downstream response counts.
#'
#' @param data A data.frame of responses.
#' @param item_id Character. The text/textarea item's column name.
#' @param lowercase Logical. Lower-case the text. Defaults to `TRUE`.
#' @param remove_punct Logical. Strip punctuation. Defaults to `TRUE`.
#' @param strip_numbers Logical. Strip digits. Defaults to `FALSE`.
#' @param instrument Optional `sframe` instrument. When supplied, `item_id`
#'   is validated as a `"text"` or `"textarea"` item before cleaning.
#'
#' @return A character vector of cleaned responses, with an integer
#'   `"respondent"` attribute giving each entry's original row index in
#'   `data`, so quotes extracted later can cite a respondent.
#' @export
#' @examples
#' demo <- sframe_demo("open_text")
#' cleaned <- sframe_clean_text(demo$responses, "what_worked")
#' head(cleaned)
#' attr(cleaned, "respondent")[1:5]
#' @family Text analysis functions
sframe_clean_text <- function(data, item_id, lowercase = TRUE,
                                  remove_punct = TRUE, strip_numbers = FALSE,
                                  instrument = NULL) {
  if (!is.null(instrument)) {
    sframe_check_instrument(instrument)
    item <- Find(function(i) identical(i$id, item_id), instrument$items %||% list())
    # The text typed for "Other, please specify" (<id>__other_text) is free
    # text from a choice item, and is analysed as a text item is.
    if (is.null(item) && item_id %in% sframe_other_text_columns(instrument)) {
      item <- list(id = item_id, type = "text")
    }
    if (is.null(item)) {
      rlang::abort(paste0("No item '", item_id, "' found in the instrument."),
                   class = "sframe_error")
    }
    if (!item$type %in% c("text", "textarea")) {
      rlang::abort(
        paste0("Item '", item_id, "' is type '", item$type,
               "', not 'text' or 'textarea'."),
        class = "sframe_error"
      )
    }
  }
  if (!item_id %in% colnames(data)) {
    rlang::abort(paste0("Column '", item_id, "' not found in data."),
                 class = "sframe_error")
  }
  raw <- as.character(data[[item_id]])
  keep <- !is.na(raw) & nzchar(trimws(raw))
  respondent <- which(keep)
  txt <- raw[keep]
  if (isTRUE(lowercase)) txt <- tolower(txt)
  if (isTRUE(strip_numbers)) txt <- gsub("[0-9]+", "", txt)
  # Letters, combining marks and digits in every script, as the tokeniser
  # keeps them.
  if (isTRUE(remove_punct)) {
    txt <- gsub("[^\\p{L}\\p{M}\\p{N}\\s']+", " ", txt, perl = TRUE)
  }
  txt <- trimws(gsub("\\s+", " ", txt))
  # Rows were chosen before cleaning, so a response of punctuation alone
  # survived as an empty string: it counted towards the usable total and, in
  # sentiment, scored as a neutral observation. Cleaning decides what is left.
  still <- nzchar(txt)
  txt <- txt[still]
  respondent <- respondent[still]
  structure(txt, respondent = respondent)
}

#' Term frequency for open-ended text
#'
#' Tokenises `text` (splitting on whitespace, lower-casing and stripping
#' punctuation), removes stop words and counts term frequency. Ships a
#' small built-in English stop-word list so this works with zero optional
#' packages. Pass `stop_words = character(0)` to disable filtering, or a
#' custom vector to override it.
#'
#' @param text Character vector of responses (raw or already cleaned by
#'   [sframe_clean_text()]).
#' @param stop_words Character vector of words to exclude, or `NULL` to use
#'   the built-in English list, or `character(0)` for no filtering.
#' @param top_n Integer. Maximum number of terms to return, most frequent
#'   first. Defaults to 30.
#'
#' @return A data.frame with columns `term`, `n` and `pct`.
#' @export
#' @examples
#' demo <- sframe_demo("open_text")
#' cleaned <- sframe_clean_text(demo$responses, "what_worked")
#' head(sframe_term_frequency(cleaned, top_n = 10))
#' @family Text analysis functions
sframe_term_frequency <- function(text, stop_words = NULL, top_n = 30L) {
  toks <- unlist(.sframe_tokenise(text, stop_words), use.names = FALSE)
  if (!length(toks)) {
    return(data.frame(term = character(0), n = integer(0), pct = numeric(0),
                       stringsAsFactors = FALSE))
  }
  tbl <- sort(table(toks), decreasing = TRUE)
  total <- sum(tbl)
  out <- data.frame(
    term = names(tbl),
    n    = as.integer(tbl),
    pct  = round(as.numeric(tbl) / total * 100, 1),
    stringsAsFactors = FALSE, row.names = NULL
  )
  utils::head(out, top_n)
}

# Minimum usable responses below which text runners refuse to compute rather
# than produce a garbage "trend" from a handful of free-text answers.
.sframe_text_min_responses <- 10L

# Runner contract wrapper around sframe_term_frequency(): $table, apa (n_responses
# and the top term), prompt. `roles$item` names the text/textarea item;
# `options$group` (see sframe_run_one_block()'s group-role resolution)
# optionally splits by a nominal/ordinal covariate, one block of table rows
# per level, guarded per group as well as overall.
# The text methods' settings when a plan declares none: 1 table, so the
# methods agree and each result can state what it used. The top-n differed
# (20 or 30) and the 2 topic models took different numbers of topics (3 or 4).
sframe_text_defaults <- list(
  term_freq = list(top_n = 30L),
  co_occurrence = list(top_n = 30L),
  co_occurrence_network = list(top_n = 30L, seed = 42L),
  ngram_freq = list(n = 2L, top_n = 30L),
  term_context = list(window = 6L, max_matches = 20L),
  topic_model_lda = list(k = 4L, seed = 42L),
  stm_topics = list(k = 4L, seed = 42L),
  quanteda_dfm = list(top_n = 30L)
)
sframe_text_opt <- function(options, method, name) {
  options[[name]] %||% sframe_text_defaults[[method]][[name]]
}
# "Settings: top_n = 30 (default); seed = 42 (declared)." for a text result.
sframe_text_settings_note <- function(options, method) {
  d <- sframe_text_defaults[[method]]
  if (is.null(d)) return(NULL)
  parts <- vapply(names(d), function(nm) sprintf("%s = %s (%s)", nm, format(sframe_text_opt(options, method, nm)),
                                                if (is.null(options[[nm]])) "default" else "declared"), "")
  paste0("Settings: ", paste(parts, collapse = "; "), ". Declare them in the plan's options to change them.")
}

# The note under every text result's table: how many answers were
# analysed and how many were blank, the stop words removed (named, with
# their source and size), how the text was prepared, and the settings.
sframe_text_table_note <- function(data, item_id, options, method, n_used) {
  n_total <- nrow(data)
  n_blank <- n_total - n_used
  stop_words <- options$stop_words
  stop_text <- if (method %in% c("term_context", "tidy_sentiment")) {
    "Stop words are kept."
  } else if (is.null(stop_words)) {
    sprintf("The %d words of the Snowball English stop-word list (Porter, as tidytext lists it) are removed.",
            length(.sframe_text_stopwords_en))
  } else if (!length(stop_words)) {
    "No stop words are removed."
  } else {
    sprintf("%s declared in the plan %s removed.", sframe_count_noun(length(stop_words), "stop word"),
            if (length(stop_words) == 1) "is" else "are")
  }
  parts <- c(
    sprintf("%d of %d answers analysed. %s blank (empty, only spaces or only punctuation).",
            n_used, n_total,
            if (n_blank == 0) "None was" else if (n_blank == 1) "1 was" else sprintf("%d were", n_blank)),
    paste("Text is lower-cased, and everything but letters, combining marks, digits and",
          "apostrophes inside words is removed. Words are split at spaces, so Chinese,",
          "Japanese and Thai text, written without spaces, is not divided into words, and",
          "emoji are dropped."),
    stop_text,
    if (method %in% .sframe_text_quoting_methods) .sframe_text_quote_caution else "",
    sframe_text_settings_note(options, method) %||% "")
  paste(parts[nzchar(parts)], collapse = " ")
}

sframe_run_term_freq <- function(data, roles, options, instrument) {
  item_id <- sframe_role_values(roles, "item", "")[1]
  err <- sframe_require_columns(data, item_id, "Term frequency")
  if (!is.null(err)) return(list(test = "term_freq", error = err))
  top_n <- sframe_text_opt(options, "term_freq", "top_n")
  group_id <- options$group %||% NULL

  build_one <- function(cleaned) {
    n_resp <- length(cleaned)
    if (n_resp < .sframe_text_min_responses) {
      return(list(
        table = NULL,
        error = sprintf(
          "Term frequency needs at least %d usable responses (found %d).",
          .sframe_text_min_responses, n_resp
        )
      ))
    }
    list(table = sframe_term_frequency(cleaned, stop_words = options$stop_words,
                                 top_n = top_n), error = NULL)
  }

  cleaned_all <- sframe_clean_text(data, item_id, instrument = instrument)

  if (is.null(group_id) || !nzchar(group_id) || !group_id %in% colnames(data)) {
    built <- build_one(cleaned_all)
    if (!is.null(built$error)) return(list(test = "term_freq", error = built$error))
    return(list(
      test = "term_freq", variable = item_id,
      n = length(cleaned_all), table = built$table,
      apa = sprintf("Term frequency for %s (N = %d responses, top term \"%s\").",
                    sframe_text_var(item_id), length(cleaned_all),
                    if (nrow(built$table) > 0) built$table$term[1] else "none"),
      prompt = "Review the leading terms for coherence with the research question."
    ))
  }

  # Grouped path: split the *original* row set by group level, then clean
  # each subset the same way, so the respondent attribute (row index) stays
  # correct within each group's cleaned vector.
  group_vals <- as.character(data[[group_id]])
  respondent_of_cleaned <- attr(cleaned_all, "respondent")
  levels_present <- sort(unique(stats::na.omit(group_vals[respondent_of_cleaned])))
  blocks <- lapply(levels_present, function(lv) {
    # A respondent with no group value gives NA from the comparison, and
    # subsetting by NA returns an NA element, so the row map came out longer
    # than the text it labels and the two could no longer be paired. The
    # selection drops a missing group before either is built.
    in_group <- !is.na(group_vals[respondent_of_cleaned]) &
      group_vals[respondent_of_cleaned] == lv
    idx <- respondent_of_cleaned[in_group]
    subset_txt <- structure(cleaned_all[in_group], respondent = idx)
    built <- build_one(subset_txt)
    if (!is.null(built$error)) {
      return(data.frame(group = lv, term = NA_character_, n = NA_integer_,
                         pct = NA_real_, note = built$error,
                         stringsAsFactors = FALSE))
    }
    tbl <- built$table
    if (nrow(tbl) == 0) return(NULL)
    tbl$group <- lv
    tbl$note <- NA_character_
    tbl[c("group", "term", "n", "pct", "note")]
  })
  blocks <- Filter(Negate(is.null), blocks)
  combined <- if (length(blocks)) do.call(rbind, blocks) else
    data.frame(group = character(0), term = character(0), n = integer(0),
               pct = numeric(0), note = character(0), stringsAsFactors = FALSE)
  # Overall counts, taken over every response before any per-group cutoff.
  # A word cloud built by summing the group tables sums rows that were already
  # truncated to top_n, so a term ranked just below the cutoff in every group
  # vanished even where it led the corpus, and a term that survived lost the
  # counts from groups where it fell short.
  overall <- build_one(cleaned_all)
  list(
    test = "term_freq", variable = item_id, group = group_id,
    n = length(cleaned_all), table = combined,
    overall_table = if (is.null(overall$error)) overall$table else NULL,
    apa = sprintf("Term frequency for %s by %s (N = %d responses, %d groups).",
                  sframe_text_var(item_id), sframe_text_var(group_id), length(cleaned_all), length(levels_present)),
    prompt = "Compare the leading terms across groups for coherence with the research question."
  )
}

# Pairwise within-response term co-occurrence on the top `top_n` terms
# (ranked the same way sframe_term_frequency() ranks them, so the 2 outputs agree
# on which terms matter). For every response, every unordered pair of
# distinct top terms both present in that response's token set counts once,
# regardless of how many times either token repeats within the response.
#
# @return A data.frame with columns `term_a`, `term_b`, `n`, one row per
#   pair with n > 0, sorted by n descending, term_a < term_b alphabetically.
.sframe_cooccurrence <- function(text, top_n = 20L, stop_words = NULL) {
  toks_by_resp <- .sframe_tokenise(text, stop_words)
  top <- sframe_term_frequency(text, stop_words = stop_words, top_n = top_n)
  if (nrow(top) < 2) {
    return(data.frame(term_a = character(0), term_b = character(0),
                       n = integer(0), stringsAsFactors = FALSE))
  }
  top_terms <- top$term
  pair_counts <- new.env(parent = emptyenv())
  for (toks in toks_by_resp) {
    present <- unique(toks[toks %in% top_terms])
    if (length(present) < 2) next
    pairs <- utils::combn(sort(present), 2, simplify = FALSE)
    for (p in pairs) {
      key <- paste(p[1], p[2], sep = "")
      pair_counts[[key]] <- (pair_counts[[key]] %||% 0L) + 1L
    }
  }
  keys <- ls(pair_counts)
  if (!length(keys)) {
    return(data.frame(term_a = character(0), term_b = character(0),
                       n = integer(0), stringsAsFactors = FALSE))
  }
  parts <- strsplit(keys, "", fixed = TRUE)
  out <- data.frame(
    term_a = vapply(parts, `[[`, character(1), 1),
    term_b = vapply(parts, `[[`, character(1), 2),
    n = as.integer(unlist(mget(keys, envir = pair_counts), use.names = FALSE)),
    stringsAsFactors = FALSE, row.names = NULL
  )
  out <- out[order(-out$n, out$term_a, out$term_b), ]
  row.names(out) <- NULL
  out
}

# Runner contract wrapper around .sframe_cooccurrence(): $table, apa
# (n_responses and n_pairs), prompt. `roles$item` names the text/textarea
# item; `options$top_n` (default 30, from sframe_text_defaults) sets how many top terms co-occurrence
# is computed over. No group role for this id.
sframe_run_co_occurrence <- function(data, roles, options, instrument) {
  item_id <- sframe_role_values(roles, "item", "")[1]
  err <- sframe_require_columns(data, item_id, "Co-occurrence")
  if (!is.null(err)) return(list(test = "co_occurrence", error = err))
  top_n <- sframe_text_opt(options, "co_occurrence", "top_n")

  cleaned <- sframe_clean_text(data, item_id, instrument = instrument)
  n_resp <- length(cleaned)
  if (n_resp < .sframe_text_min_responses) {
    return(list(
      test = "co_occurrence",
      error = sprintf(
        "Co-occurrence needs at least %d usable responses (found %d).",
        .sframe_text_min_responses, n_resp
      )
    ))
  }

  edges <- .sframe_cooccurrence(cleaned, top_n = top_n, stop_words = options$stop_words)
  if (nrow(edges) == 0) {
    return(list(test = "co_occurrence", error = "No co-occurring term pairs found."))
  }

  list(
    test = "co_occurrence", variable = item_id,
    n = n_resp, table = edges,
    apa = sprintf("Term co-occurrence for %s (N = %d responses, %d co-occurring pairs).",
                  sframe_text_var(item_id), n_resp, nrow(edges)),
    prompt = "Review the strongest co-occurring term pairs for coherence with the research question."
  )
}


# ---------------------------------------------------------------------------
# Topic models: LDA (topicmodels) and STM (stm)
# ---------------------------------------------------------------------------
#
# Both runners emit a $table with the same 4 core columns (topic, term, beta,
# rank), even though the 2 packages compute "beta" differently (LDA's is
# tidytext::tidy()'s per-topic word probability; STM's is exp() of the
# fitted content-covariate-free log word-topic distribution, fit$beta$logbeta,
# which is a probability over the vocabulary in exactly the same sense). This
# is deliberate: sframe_plot_topics() below reads that shared shape and needs
# no result$test dispatch to serve both. STM's table additionally carries a
# `proportion` column (mean per-document topic weight from fit$theta) since
# that is part of the STM table, but it is not needed by
# the shared plot.
#
# The fitted model object is runtime-only, exactly like every
# other run_analysis_plan() result (see R/read_write_sframe.R's
# sframe_restore_analysis_block(): only block *definitions* are persisted to
# a .sframe file, never computed results). It is kept in the result's
# runtime attribute (sframe_set_runtime()) only so sframe_extract_quotes() can read
# it back in the same R session. An attribute is left out of
# jsonlite::toJSON(), so the result list serialises as it stands, and callers
# must not assume the model survives a save/reload round trip.

# Guard shared by both topic-model runners: package plus minimum-response
# checks, returning either NULL (fine to proceed) or an error string.
.sframe_topic_model_guard <- function(cleaned, k, test) {
  n_resp <- length(cleaned)
  if (n_resp < .sframe_text_min_responses) {
    return(sprintf(
      "%s needs at least %d usable responses (found %d).",
      test, .sframe_text_min_responses, n_resp
    ))
  }
  NULL
}

#' Fit an LDA topic model on open-ended text
#'
#' Cleans the text item via [sframe_clean_text()], tokenises with the
#' tokeniser that [sframe_term_frequency()] uses, so both apply the same
#' cleaning and stop-word rules, casts the token counts to a
#' document-term matrix with `tidytext::cast_dtm()`, and fits
#' `topicmodels::LDA()`.
#'
#' @param data A data.frame of responses.
#' @param roles A list with `item`, the text/textarea item id.
#' @param options A list with `k` (topic count, default `4L`, which is a demonstration
#'   value to tune for real data: see `vignette("text-analysis")`'s topic-
#'   modelling section for `topicmodels::perplexity()`-based selection),
#'   `seed` (default `42L`), `stop_words` (passed through to the tokeniser).
#' @param instrument Optional `sframe` instrument, passed to
#'   [sframe_clean_text()] for item-type validation.
#'
#' @return A runner-contract result list: `test = "topic_model_lda"`,
#'   `table` (topic/term/beta/rank, top 10 terms per topic), `fit` (a
#'   runtime-only list holding the LDA model object and the document-row-to-
#'   respondent mapping needed by [sframe_extract_quotes()]), `apa`, `prompt`. On
#'   failure: `list(test = "topic_model_lda", error = <message>)`.
#' @keywords internal
sframe_run_topic_model_lda <- function(data, roles, options, instrument) {
  item_id <- sframe_role_values(roles, "item", "")[1]
  err <- sframe_require_columns(data, item_id, "LDA topic model")
  if (!is.null(err)) return(list(test = "topic_model_lda", error = err))

  install_err <- tryCatch({
    sframe_require_tidytext(reason = "to build the document-term matrix for LDA.")
    sframe_require_topicmodels(reason = "to fit LDA topic models.")
    NULL
  }, error = function(e) conditionMessage(e))
  if (!is.null(install_err)) return(list(test = "topic_model_lda", error = install_err))

  k <- sframe_text_opt(options, "topic_model_lda", "k")
  seed <- sframe_text_opt(options, "topic_model_lda", "seed")

  cleaned <- sframe_clean_text(data, item_id, instrument = instrument)
  guard_err <- .sframe_topic_model_guard(cleaned, k, "LDA topic modelling")
  if (!is.null(guard_err)) return(list(test = "topic_model_lda", error = guard_err))

  toks <- .sframe_tokenise(cleaned, options$stop_words)
  doc_ids <- rep(seq_along(toks), lengths(toks))
  terms <- unlist(toks, use.names = FALSE)
  if (!length(terms)) {
    return(list(test = "topic_model_lda",
                error = "No usable tokens remain after cleaning and stop-word removal."))
  }
  long <- as.data.frame(table(doc = doc_ids, term = terms), stringsAsFactors = FALSE)
  names(long) <- c("doc", "term", "n")
  long <- long[long$n > 0, , drop = FALSE]
  long$doc <- as.integer(as.character(long$doc))

  dtm <- tidytext::cast_dtm(long, "doc", "term", "n")
  if (nrow(dtm) < k) {
    return(list(test = "topic_model_lda", error = sprintf(
      "LDA needs at least k = %d documents with usable tokens (found %d).",
      k, nrow(dtm)
    )))
  }

  fit <- topicmodels::LDA(dtm, k = k, control = list(seed = seed))

  beta_tbl <- tidytext::tidy(fit, matrix = "beta")
  top_terms <- do.call(rbind, lapply(split(beta_tbl, beta_tbl$topic), function(d) {
    d <- d[order(-d$beta), , drop = FALSE]
    d <- utils::head(d, 10)
    d$rank <- seq_len(nrow(d))
    d
  }))
  top_terms <- top_terms[order(top_terms$topic, top_terms$rank),
                          c("topic", "term", "beta", "rank")]
  rownames(top_terms) <- NULL

  # Row-to-respondent mapping: dtm rownames are the "doc" ids that survived
  # tokenising/stop-word removal (as characters, so re-parsed to integer
  # rather than trusted to sort numerically), indexing into
  # sframe_clean_text()'s own "respondent" attribute.
  respondent_attr <- attr(cleaned, "respondent")
  dtm_respondent <- respondent_attr[as.integer(rownames(dtm))]

  topic1 <- top_terms[top_terms$topic == 1, , drop = FALSE]
  topic1_terms <- utils::head(topic1$term, 5)

  sframe_set_runtime(list(
    test = "topic_model_lda",
    variable = item_id,
    n = nrow(dtm),
    table = top_terms,
    fit = list(dtm_respondent = dtm_respondent),
    apa = sprintf(
      "LDA topic model (k = %d, N = %d documents). Topic 1 top terms: %s.",
      k, nrow(dtm), paste(topic1_terms, collapse = ", ")
    ),
    prompt = "Review topic coherence and label each topic from its top terms."
  ), "model", fit)  # runtime-only, see file header note
}

#' Fit a structural topic model (STM) on open-ended text
#'
#' Cleans the text item via [sframe_clean_text()], tokenises with
#' `tidytext::unnest_tokens()`, casts to a document-term matrix, converts it
#' to `stm`'s corpus
#' format with `stm::readCorpus(type = "slam")` and `stm::prepDocuments()`,
#' and fits `stm::stm()` after a fixed `set.seed()` (stm's own fit is not
#' otherwise seed-stable).
#'
#' @inheritParams sframe_run_topic_model_lda
#'
#' @return A runner-contract result list: `test = "stm_topics"`, `table`
#'   (topic/proportion/term/beta/rank, where proportion is the topic's mean
#'   document weight, beta its per-term probability, both from the fitted
#'   `stm` object), `fit` (a runtime-only list holding the `stm` model
#'   object and the document-to-respondent mapping needed by
#'   [sframe_extract_quotes()]), `apa`, `prompt`. On failure:
#'   `list(test = "stm_topics", error = <message>)`.
#' @keywords internal
sframe_run_stm_topics <- function(data, roles, options, instrument) {
  item_id <- sframe_role_values(roles, "item", "")[1]
  err <- sframe_require_columns(data, item_id, "STM topic model")
  if (!is.null(err)) return(list(test = "stm_topics", error = err))

  install_err <- tryCatch({
    sframe_require_stm(reason = "to fit structural topic models.")
    sframe_require_tidytext(reason = "to tokenise text for STM.")
    NULL
  }, error = function(e) conditionMessage(e))
  if (!is.null(install_err)) return(list(test = "stm_topics", error = install_err))

  k <- sframe_text_opt(options, "stm_topics", "k")
  seed <- sframe_text_opt(options, "stm_topics", "seed")

  cleaned <- sframe_clean_text(data, item_id, instrument = instrument)
  guard_err <- .sframe_topic_model_guard(cleaned, k, "STM topic modelling")
  if (!is.null(guard_err)) return(list(test = "stm_topics", error = guard_err))

  # The tokeniser every other text method uses, so STM's words are the
  # words term_freq counts. tidytext::unnest_tokens() split text at ICU word
  # boundaries, which differ from it (Chinese, for one, was divided into
  # words here and nowhere else).
  toks <- .sframe_tokenise(cleaned, options$stop_words)
  tokenised <- data.frame(.doc = rep(seq_along(toks), lengths(toks)),
                          .word = unlist(toks, use.names = FALSE), stringsAsFactors = FALSE)
  if (nrow(tokenised) == 0) {
    return(list(test = "stm_topics",
                error = "No usable tokens remain after cleaning and stop-word removal."))
  }

  counts <- as.data.frame(table(doc = tokenised$.doc, term = tokenised$.word),
                           stringsAsFactors = FALSE)
  names(counts) <- c("doc", "term", "n")
  counts <- counts[counts$n > 0, , drop = FALSE]
  counts$doc <- as.integer(as.character(counts$doc))

  dtm <- tidytext::cast_dtm(counts, "doc", "term", "n")
  respondent_attr <- attr(cleaned, "respondent")
  dtm_respondent <- respondent_attr[as.integer(rownames(dtm))]

  corp <- stm::readCorpus(dtm, type = "slam")
  prepped <- stm::prepDocuments(corp$documents, corp$vocab, verbose = FALSE)
  # prepDocuments() can drop documents left empty after its own vocabulary
  # trimming; drop the same rows from the respondent map so it stays
  # aligned 1:1 with prepped$documents (and, in turn, with the fitted
  # model's per-document rows).
  if (!is.null(prepped$docs.removed) && length(prepped$docs.removed) > 0) {
    dtm_respondent <- dtm_respondent[-prepped$docs.removed]
  }

  if (length(prepped$documents) < k) {
    return(list(test = "stm_topics", error = sprintf(
      "STM needs at least k = %d documents with usable tokens (found %d).",
      k, length(prepped$documents)
    )))
  }

  # The seed is set for the fit and the caller's random stream restored after.
  fit <- sframe_with_seed(seed,
    stm::stm(prepped$documents, prepped$vocab, K = k, verbose = FALSE))

  proportions <- colMeans(fit$theta)
  beta_mat <- exp(fit$beta$logbeta[[1]])  # K x V probabilities, no content covariate
  vocab <- prepped$vocab
  top_terms <- do.call(rbind, lapply(seq_len(k), function(topic_i) {
    ord <- order(-beta_mat[topic_i, ])
    top <- utils::head(ord, 10)
    data.frame(
      topic = topic_i,
      proportion = round(proportions[topic_i], 4),
      term = vocab[top],
      beta = beta_mat[topic_i, top],
      rank = seq_along(top),
      stringsAsFactors = FALSE
    )
  }))
  rownames(top_terms) <- NULL

  sframe_set_runtime(list(
    test = "stm_topics",
    variable = item_id,
    n = length(prepped$documents),
    table = top_terms,
    fit = list(respondent = dtm_respondent),
    apa = sprintf("STM topic model (k = %d, N = %d documents).",
                  k, length(prepped$documents)),
    prompt = "Review topic coherence and proportions, and label each topic from its top terms."
  ), "model", fit)  # runtime-only, see file header note
}

#' Extract representative quotes for each STM topic
#'
#' Takes an `stm_topics` result from [run_analysis_plan()] (not a raw `stm`
#' model object) and, for each topic, pulls the top `n_quotes` documents by
#' topic-document probability using `stm::findThoughts()`. Each quote is
#' mapped back to its original respondent row through the mapping the
#' result stores on `result$fit`.
#'
#' @param model An `stm_topics` result from [run_analysis_plan()], the whole
#'   result list, which holds the fitted model in `result$fit`.
#' @param text The response vector the topic model was fitted on: either the
#'   raw vector, 1 entry per original data row, or the vector
#'   [sframe_clean_text()] returns. The cleaned vector drops blank and missing
#'   rows, so it can be shorter than the data. Both forms work: when `text`
#'   carries the `respondent` attribute that [sframe_clean_text()] sets, that
#'   mapping finds each quote's row, and otherwise `text` is taken to be the
#'   raw vector.
#' @param n_quotes Integer. Quotes to return per topic. Defaults to 3.
#'
#' @return A data.frame with columns `topic`, `rank`, `respondent` (the
#'   original row index in the data the model's `text` argument came from,
#'   not a document-matrix or corpus row index) and `quote`.
#' @section Personal data:
#' The quotes are respondents' answers word for word, and an answer may name
#' or identify a person. Read them before a report that prints them is
#' shared.
#' @export
#' @examples
#' \donttest{
#' if (requireNamespace("stm", quietly = TRUE) &&
#'     requireNamespace("tidytext", quietly = TRUE)) {
#'   demo <- sframe_demo("open_text")
#'   sframe_plan(demo$instrument) <- list(list(
#'     id = "RQ1", research_question = "What themes appear in what worked?",
#'     family = "text_analysis", method = "stm_topics",
#'     roles = list(item = "what_worked"), options = list(k = 3, seed = 42)
#'   ))
#'   res <- run_analysis_plan(demo$responses, demo$instrument)
#'   quotes <- sframe_extract_quotes(res$RQ1, demo$responses$what_worked, n_quotes = 2)
#'   quotes
#' }
#' }
#' @family Text analysis functions
sframe_extract_quotes <- function(model, text, n_quotes = 3L) {
  sframe_require_stm(reason = "to extract representative quotes.")
  # The fitted model sits in the result's runtime attribute since 0.4.3. A
  # result made earlier in the session carried it as $fit$model.
  fit <- if (is.list(model)) sframe_runtime(model, "model") %||% model$fit$model
  if (!is.list(model) || is.null(fit) || is.null(model$fit$respondent)) {
    rlang::abort(
      paste0("`model` must be a stm_topics result list from sframe_run_stm_topics(), ",
             "carrying its fitted model and $fit$respondent."),
      class = "sframe_error"
    )
  }
  respondent_map <- model$fit$respondent
  k <- fit$settings$dim$K

  # findThoughts() takes `texts` aligned 1:1 with the model's own document rows
  # (fit-document order), which is exactly what respondent_map indexes into;
  # `text` is indexed by original row. A sframe_clean_text() vector drops
  # blank/missing rows, so its positions do NOT equal original row numbers once
  # any earlier row was dropped (passing it as though it did silently attributed
  # a quote to the wrong respondent). Its `respondent` attribute gives the true
  # row-to-position map; a raw vector has none, so it is assumed to already be
  # indexed 1:1 by row.
  text_respondent <- attr(text, "respondent")
  text <- as.character(text)
  if (!is.null(text_respondent)) {
    pos_of_row <- stats::setNames(seq_along(text_respondent), text_respondent)
    doc_texts <- text[pos_of_row[as.character(respondent_map)]]
  } else {
    doc_texts <- text[respondent_map]
  }

  ft <- stm::findThoughts(fit, texts = doc_texts, topics = seq_len(k), n = n_quotes)

  rows <- lapply(seq_len(k), function(topic_i) {
    idx <- ft$index[[topic_i]]
    if (!length(idx)) return(NULL)
    data.frame(
      topic = topic_i,
      rank = seq_along(idx),
      respondent = respondent_map[idx],
      quote = doc_texts[idx],
      stringsAsFactors = FALSE
    )
  })
  rows <- Filter(Negate(is.null), rows)
  out <- if (length(rows)) do.call(rbind, rows) else {
    data.frame(topic = integer(0), rank = integer(0),
               respondent = integer(0), quote = character(0),
               stringsAsFactors = FALSE)
  }
  rownames(out) <- NULL
  out
}

#' N-gram frequency for open-ended text
#'
#' Tokenises `text` via the same tokeniser as [sframe_term_frequency()] (whitespace
#' splitting, lower-casing, punctuation stripping and stop-word removal),
#' then slides a window of `n` tokens across each response's token vector
#' and counts how often each resulting n-gram occurs. `n = 2` (the default)
#' gives bigrams, and `n = 3` gives trigrams.
#'
#' An n-gram never straddles a removed stop word. Where "but" and "not" are
#' filtered, "clean but not comfortable" yields no bigram at all, because
#' "clean" and "comfortable" were never next to each other. This is what makes
#' the output phrases respondents actually wrote.
#'
#' @param text Character vector of responses (raw or already cleaned by
#'   [sframe_clean_text()]).
#' @param n Integer. N-gram size. Defaults to 2 (bigrams).
#' @param stop_words Character vector of words to exclude, or `NULL` to use
#'   the built-in English list, or `character(0)` for no filtering.
#' @param top_n Integer. Maximum number of n-grams to return, most frequent
#'   first. Defaults to 30.
#'
#' @return A data.frame with columns `term` (the space-joined n-gram), `n`
#'   and `pct`.
#' @export
#' @examples
#' demo <- sframe_demo("open_text")
#' cleaned <- sframe_clean_text(demo$responses, "what_worked")
#' head(sframe_ngram_frequency(cleaned, n = 2, top_n = 10))
#' @family Text analysis functions
sframe_ngram_frequency <- function(text, n = 2L, stop_words = NULL, top_n = 30L) {
  n <- as.integer(n)
  if (length(n) != 1L || is.na(n) || n < 2L) {
    rlang::abort(
      paste0("`n` must be 2 or more. An n-gram of 1 word is a term, which ",
             "sframe_term_frequency() counts."),
      class = "sframe_error")
  }
  # keep_gaps marks a removed stop word with NA, so a window spanning one is
  # dropped. Sliding over the survivors alone produced "clean comfortable"
  # from "clean but not comfortable", a phrase nobody wrote.
  toks_list <- .sframe_tokenise(text, stop_words, keep_gaps = TRUE)
  grams <- unlist(lapply(toks_list, function(toks) {
    len <- length(toks)
    if (len < n) return(character(0))
    starts <- seq_len(len - n + 1L)
    out <- vapply(starts, function(i) {
      window <- toks[i:(i + n - 1L)]
      if (anyNA(window)) return(NA_character_)
      paste(window, collapse = " ")
    }, character(1))
    out[!is.na(out)]
  }), use.names = FALSE)
  if (!length(grams)) {
    return(data.frame(term = character(0), n = integer(0), pct = numeric(0),
                       stringsAsFactors = FALSE))
  }
  tbl <- sort(table(grams), decreasing = TRUE)
  total <- sum(tbl)
  out <- data.frame(
    term = names(tbl),
    n    = as.integer(tbl),
    pct  = round(as.numeric(tbl) / total * 100, 1),
    stringsAsFactors = FALSE, row.names = NULL
  )
  utils::head(out, top_n)
}

# Who wrote each quoted answer, as the reader can find them in the responses
# file: the respondent_id column when there is one. Without it, the row in
# the responses as read, which a plan's exclusions would otherwise shift
# (the screened rows keep their original row names).
sframe_text_respondent_ids <- function(data, rows) {
  if ("respondent_id" %in% names(data)) return(as.character(data$respondent_id[rows]))
  rn <- suppressWarnings(as.integer(rownames(data)))
  if (length(rn) == nrow(data) && !anyNA(rn)) return(rn[rows])
  as.integer(rows)
}

#' Keyword-in-context concordance for open-ended text
#'
#' Finds every case-insensitive, whole-word match of `term` in `text` and
#' returns the words immediately before and after each match, so a reader
#' can judge how a term is used in context. Matching is on whole words only, so searching for
#' "room" does not match "roomy". `text` is expected to already have been
#' run through [sframe_clean_text()] (its `respondent` attribute is used
#' to cite the original row index for each match, and when absent, positions
#' `seq_along(text)` are used instead). Tokenisation here is a plain
#' whitespace split that keeps stop words, because they are part of a
#' match's context.
#'
#' @param text Character vector of responses, ideally already cleaned by
#'   [sframe_clean_text()].
#' @param term Character. A single keyword to search for.
#' @param window Integer. Maximum number of words of context to keep before
#'   and after each match. Defaults to 6.
#' @param max_matches Integer. Maximum number of matches to return, counted
#'   across all responses. Defaults to 20.
#'
#' @return A data.frame with columns `respondent`, `before`, `match` and
#'   `after`.
#' @section Personal data:
#' The quotes are respondents' answers word for word, and an answer may name
#' or identify a person. Read them before a report that prints them is
#' shared.
#' @export
#' @examples
#' demo <- sframe_demo("open_text")
#' cleaned <- sframe_clean_text(demo$responses, "what_worked")
#' sframe_term_context(cleaned, "speakers", window = 4)
#' @family Text analysis functions
sframe_term_context <- function(text, term, window = 6L, max_matches = 20L) {
  if (!is.character(term) || length(term) != 1L || is.na(term) || !nzchar(term)) {
    rlang::abort("`term` must be a single non-empty string.", class = "sframe_error")
  }
  respondent <- attr(text, "respondent")
  if (is.null(respondent)) respondent <- seq_along(text)
  window <- as.integer(window)
  if (length(window) != 1L || is.na(window) || window < 0L) {
    rlang::abort("`window` must be 0 or more words.", class = "sframe_error")
  }
  max_matches <- as.integer(max_matches)
  if (length(max_matches) != 1L || is.na(max_matches) || max_matches < 1L) {
    rlang::abort("`max_matches` must be 1 or more.", class = "sframe_error")
  }
  term_lower <- tolower(term)

  out_resp <- integer(0)
  out_before <- character(0)
  out_match <- character(0)
  out_after <- character(0)

  for (i in seq_along(text)) {
    if (length(out_resp) >= max_matches) break
    one <- text[i]
    if (is.na(one) || !nzchar(trimws(one))) next
    toks <- strsplit(one, "\\s+")[[1]]
    toks <- toks[nzchar(toks)]
    hits <- which(tolower(toks) == term_lower)
    if (!length(hits)) next
    for (h in hits) {
      if (length(out_resp) >= max_matches) break
      # seq() counts down when its start passes its end, so a window of 0
      # produced c(h, h - 1) and copied the match into its own context.
      before_idx <- if (window > 0L && h > 1L) {
        seq(max(1L, h - window), h - 1L)
      } else integer(0)
      after_idx <- if (window > 0L && h < length(toks)) {
        seq(h + 1L, min(length(toks), h + window))
      } else integer(0)
      out_resp   <- c(out_resp, respondent[i])
      out_before <- c(out_before, if (length(before_idx)) paste(toks[before_idx], collapse = " ") else "")
      out_match  <- c(out_match, toks[h])
      out_after  <- c(out_after, if (length(after_idx)) paste(toks[after_idx], collapse = " ") else "")
    }
  }
  data.frame(respondent = out_resp, before = out_before, match = out_match,
             after = out_after, stringsAsFactors = FALSE)
}



# Runner contract wrapper around sframe_ngram_frequency(): $table, apa, prompt.
# `roles$item` names the text/textarea item; `options$n` controls n-gram
# size (default 2, bigrams); `options$top_n`. No group role for this id.
sframe_run_ngram_freq <- function(data, roles, options, instrument) {
  item_id <- sframe_role_values(roles, "item", "")[1]
  err <- sframe_require_columns(data, item_id, "N-gram frequency")
  if (!is.null(err)) return(list(test = "ngram_freq", error = err))
  n <- as.integer(sframe_text_opt(options, "ngram_freq", "n"))
  top_n <- sframe_text_opt(options, "ngram_freq", "top_n")

  cleaned <- sframe_clean_text(data, item_id, instrument = instrument)
  n_resp <- length(cleaned)
  if (n_resp < .sframe_text_min_responses) {
    return(list(
      test = "ngram_freq",
      error = sprintf(
        "N-gram frequency needs at least %d usable responses (found %d).",
        .sframe_text_min_responses, n_resp
      )
    ))
  }
  tbl <- sframe_ngram_frequency(cleaned, n = n, stop_words = options$stop_words, top_n = top_n)
  list(
    test = "ngram_freq", variable = item_id, n = n_resp, ngram_n = n, table = tbl,
    apa = sprintf("%d-gram frequency for %s (N = %d responses, top n-gram \"%s\").",
                  n, sframe_text_var(item_id), n_resp,
                  if (nrow(tbl) > 0) tbl$term[1] else "none"),
    prompt = "Review the leading n-grams for coherence with the research question."
  )
}

# Runner contract wrapper around sframe_term_context(): $table, apa, prompt. No
# plot for this id (keyword-in-context is a table only). `roles$item` names
# the text/textarea item; `roles$term` (or `options$term`) is the keyword
# to search, required; `options$window`, `options$max_matches`.
sframe_run_term_context <- function(data, roles, options, instrument) {
  item_id <- sframe_role_values(roles, "item", "")[1]
  err <- sframe_require_columns(data, item_id, "Term context")
  if (!is.null(err)) return(list(test = "term_context", error = err))
  term <- sframe_role_values(roles, "term", "")[1]
  if (!nzchar(term)) term <- as.character(options$term %||% "")[1]
  if (is.na(term) || !nzchar(term)) {
    return(list(
      test = "term_context",
      error = "Term context needs a keyword: set roles$term or options$term."
    ))
  }
  window <- sframe_text_opt(options, "term_context", "window")
  max_matches <- sframe_text_opt(options, "term_context", "max_matches")

  cleaned <- sframe_clean_text(data, item_id, instrument = instrument)
  n_resp <- length(cleaned)
  if (n_resp < .sframe_text_min_responses) {
    return(list(
      test = "term_context",
      error = sprintf(
        "Term context needs at least %d usable responses (found %d).",
        .sframe_text_min_responses, n_resp
      )
    ))
  }
  tbl <- sframe_term_context(cleaned, term = term, window = window, max_matches = max_matches)
  tbl$respondent <- sframe_text_respondent_ids(data, tbl$respondent)
  list(
    test = "term_context", variable = item_id, term = term, table = tbl,
    apa = sprintf("Keyword-in-context for \"%s\" in %s (N = %d responses, %d matches).",
                  term, sframe_text_var(item_id), n_resp, nrow(tbl)),
    prompt = "Read the surrounding context of each match for coherence with the research question."
  )
}


# ---------------------------------------------------------------------------
# Co-occurrence network (method id `co_occurrence_network`)
# ---------------------------------------------------------------------------

# Pairwise within-response co-occurrence edge list over the top-N terms by
# frequency. Shaped like the result of `.sframe_cooccurrence(text, top_n,
# stop_words)` (long data.frame term_a, term_b, n; term_a < term_b; n > 0
# only). This copy is self-contained and additionally returns the
# sframe_term_frequency() table it computed the top terms from, so the runner below
# does not have to tokenise/rank twice.
#
# For every response, for every unordered pair of distinct top-terms both
# present in that response, the pair count is incremented exactly once per
# qualifying response, regardless of how many times either term repeats
# within that response.
.sframe_cooccurrence_edges <- function(text, top_n = 20L, stop_words = NULL) {
  freq <- sframe_term_frequency(text, stop_words = stop_words, top_n = top_n)
  empty_edges <- data.frame(term_a = character(0), term_b = character(0),
                             n = integer(0), stringsAsFactors = FALSE)
  top_terms <- freq$term
  if (!length(top_terms)) return(list(edges = empty_edges, freq = freq))

  toks_list <- .sframe_tokenise(text, stop_words = stop_words)
  pair_counts <- new.env(parent = emptyenv())
  for (toks in toks_list) {
    present <- unique(toks[toks %in% top_terms])
    n_present <- length(present)
    if (n_present < 2) next
    present <- sort(present)
    for (i in seq_len(n_present - 1L)) {
      for (j in seq.int(i + 1L, n_present)) {
        key <- paste(present[i], present[j], sep = "\001")
        pair_counts[[key]] <- (pair_counts[[key]] %||% 0L) + 1L
      }
    }
  }

  keys <- ls(pair_counts)
  if (!length(keys)) return(list(edges = empty_edges, freq = freq))
  parts <- strsplit(keys, "\001", fixed = TRUE)
  edges <- data.frame(
    term_a = vapply(parts, `[[`, character(1), 1),
    term_b = vapply(parts, `[[`, character(1), 2),
    n = as.integer(unlist(mget(keys, envir = pair_counts), use.names = FALSE)),
    stringsAsFactors = FALSE
  )
  edges <- edges[edges$n > 0, , drop = FALSE]
  edges <- edges[order(edges$term_a, edges$term_b), ]
  rownames(edges) <- NULL
  list(edges = edges, freq = freq)
}

# Minimum edge-content guard for the co-occurrence network: below this the
# network has too little structure to interpret (a handful of isolated
# points, or one giant undifferentiated blob). Separate from, and applied
# in addition to, .sframe_text_min_responses above, which guards the raw
# response count rather than the resulting graph's content.
.sframe_cooccurrence_min_terms <- 5L

# Runner contract wrapper around the co-occurrence network build: $table
# (one row per node: term, frequency, cluster, x, y), $edges (term_a,
# term_b, n), apa, prompt. `roles$item` names the text/textarea item;
# `options$top_n` (default 30) and `options$seed` (default 42), from sframe_text_defaults, and
# `options$stop_words` as in sframe_term_frequency(). Requires the optional
# igraph package (sframe_require_igraph()).
#
# Edges are detected via igraph::cluster_louvain() and the layout is
# computed with the Fruchterman-Reingold force-directed algorithm
# (igraph::layout_with_fr()). Both clustering and layout draw on R's
# random number stream, so both are re-seeded from `options$seed`
# immediately before each call, independently, rather than once at the
# top of the function: this keeps the result reproducible across
# repeated calls even if a future change alters how many other random
# draws happen in between. The igraph graph object is not kept anywhere
# in the return value; the result carries only plain data.frames.
sframe_run_cooccurrence_network <- function(data, roles, options, instrument) {
  sframe_require_igraph("to build the term co-occurrence network for `co_occurrence_network`.")

  item_id <- sframe_role_values(roles, "item", "")[1]
  err <- sframe_require_columns(data, item_id, "Co-occurrence network")
  if (!is.null(err)) return(list(test = "co_occurrence_network", error = err))

  top_n <- sframe_text_opt(options, "co_occurrence_network", "top_n")
  seed  <- sframe_text_opt(options, "co_occurrence_network", "seed")

  cleaned <- sframe_clean_text(data, item_id, instrument = instrument)
  n_resp <- length(cleaned)
  if (n_resp < .sframe_text_min_responses) {
    return(list(
      test = "co_occurrence_network",
      error = sprintf(
        "Co-occurrence network needs at least %d usable responses (found %d).",
        .sframe_text_min_responses, n_resp
      )
    ))
  }

  built <- .sframe_cooccurrence_edges(cleaned, top_n = top_n, stop_words = options$stop_words)
  edges <- built$edges
  freq  <- built$freq

  terms_with_edges <- if (nrow(edges) > 0) unique(c(edges$term_a, edges$term_b)) else character(0)
  if (length(terms_with_edges) < .sframe_cooccurrence_min_terms || nrow(edges) < 1L) {
    return(list(
      test = "co_occurrence_network",
      error = sprintf(
        paste0(
          "Co-occurrence network needs at least %d distinct terms with at ",
          "least 1 co-occurrence edge between them (found %d terms, %d edges)."
        ),
        .sframe_cooccurrence_min_terms, length(terms_with_edges), nrow(edges)
      )
    ))
  }

  g <- igraph::graph_from_data_frame(edges[c("term_a", "term_b", "n")], directed = FALSE)
  igraph::E(g)$weight <- edges$n

  # Reseed immediately before each RNG-drawing call, not once at the top:
  # see the roxygen note above. The caller's random stream is restored after.
  comm <- sframe_with_seed(seed,
    igraph::cluster_louvain(g, weights = igraph::E(g)$weight))

  layout <- sframe_with_seed(seed,
    igraph::layout_with_fr(g, weights = igraph::E(g)$weight))

  node_names  <- igraph::V(g)$name
  membership  <- igraph::membership(comm)
  freq_lookup <- stats::setNames(freq$n, freq$term)

  table <- data.frame(
    term      = node_names,
    frequency = as.integer(freq_lookup[node_names]),
    cluster   = as.integer(membership[node_names]),
    x         = layout[, 1],
    y         = layout[, 2],
    stringsAsFactors = FALSE
  )

  modularity <- igraph::modularity(comm)
  n_clusters <- length(unique(table$cluster))

  # The igraph graph object `g` and community object `comm` are deliberately
  # not attached to the result at all (unlike the LDA/STM runners elsewhere
  # in this release, which keep a model object): only plain data.frames
  # (`table`, `edges`) leave this function.
  list(
    test = "co_occurrence_network",
    variable = item_id,
    n = n_resp,
    table = table,
    edges = edges,
    n_clusters = n_clusters,
    modularity = modularity,
    apa = sprintf(
      paste0(
        "Term co-occurrence network for %s (N = %d responses, %d terms, ",
        "%d edges, %d clusters, modularity = %.2f)."
      ),
      sframe_text_var(item_id), n_resp, nrow(table), nrow(edges), n_clusters, modularity
    ),
    prompt = paste(
      "Inspect each cluster for thematic coherence and note any",
      "high-frequency terms that bridge two clusters."
    )
  )
}


# ---------------------------------------------------------------------------
# tidy_sentiment: tidytext + the bundled "bing"
# lexicon. quanteda_dfm below uses quanteda. Both guard via the
# sframe_require_*() helpers in R/conditions.R.

# Runner contract wrapper: $table (sentiment counts plus proportion
# positive, one block per group level when options$group is set, same
# shape convention as sframe_run_term_freq()'s grouped table), $scores (a
# per-response data.frame for the plot), apa, prompt. `roles$item` names
# the text/textarea item; `options$group` is resolved by
# sframe_run_one_block() exactly as for term_freq.
sframe_run_tidy_sentiment <- function(data, roles, options, instrument) {
  sframe_require_tidytext(reason = "to run tidy sentiment analysis.")
  item_id <- sframe_role_values(roles, "item", "")[1]
  err <- sframe_require_columns(data, item_id, "Tidy sentiment")
  if (!is.null(err)) return(list(test = "tidy_sentiment", error = err))
  group_id <- options$group %||% NULL

  lexicon <- tidytext::get_sentiments("bing")

  # Reuses .sframe_tokenise() rather than tidytext::unnest_tokens(), so this
  # runner tokenises identically to term_freq/ngram_frequency (same
  # lower-casing, punctuation stripping, and stop-word list) and the two
  # analyses can't drift on what counts as a "word" for the same text item.
  # A tidytext-native unnest_tokens() would only earn its keep here if this
  # runner needed tidytext's own tokenisation rules (e.g. n-grams with
  # sentence boundaries), which bing-lexicon word matching does not.
  score_one <- function(cleaned) {
    respondent <- attr(cleaned, "respondent")
    toks <- .sframe_tokenise(cleaned, stop_words = character(0))
    per_resp <- lapply(toks, function(one) {
      if (length(one) == 0) return(c(positive = 0L, negative = 0L))
      sent <- lexicon$sentiment[match(one, lexicon$word)]
      c(positive = sum(sent == "positive", na.rm = TRUE),
        negative = sum(sent == "negative", na.rm = TRUE))
    })
    scores <- do.call(rbind, per_resp)
    data.frame(
      respondent = respondent,
      positive   = as.integer(scores[, "positive"]),
      negative   = as.integer(scores[, "negative"]),
      score      = as.integer(scores[, "positive"]) - as.integer(scores[, "negative"]),
      stringsAsFactors = FALSE
    )
  }

  build_one <- function(cleaned) {
    n_resp <- length(cleaned)
    if (n_resp < .sframe_text_min_responses) {
      return(list(
        table = NULL, scores = NULL,
        error = sprintf(
          "Tidy sentiment needs at least %d usable responses (found %d).",
          .sframe_text_min_responses, n_resp
        )
      ))
    }
    scores <- score_one(cleaned)
    n_pos <- sum(scores$score > 0)
    n_neg <- sum(scores$score < 0)
    n_neu <- sum(scores$score == 0)
    tbl <- data.frame(
      sentiment = c("positive", "negative", "neutral"),
      n = c(n_pos, n_neg, n_neu),
      prop = round(c(n_pos, n_neg, n_neu) / n_resp, 3),
      stringsAsFactors = FALSE
    )
    list(table = tbl, scores = scores, error = NULL)
  }

  # Word x sentiment counts across ALL cleaned responses, not per group
  # even when the `group` role is set: the comparison cloud
  # sframe_plot_sentiment() builds when options$wordcloud = TRUE needs
  # one word list, not one per group, since a faceted pair of comparison
  # clouds is a lot of chart for a plot whose whole point is a single
  # at-a-glance positive/negative read. Mirrors the classic tidytext
  # count(word, sentiment, sort = TRUE) pattern (see
  # bookdown.org/jdholster1/idsr/text-analysis.html section 8.4), built
  # on the same tokeniser every other text-family runner uses so this
  # can't drift from sframe_term_frequency()'s own counts.
  word_sentiment_counts <- function(cleaned) {
    toks <- unlist(.sframe_tokenise(cleaned, stop_words = character(0)), use.names = FALSE)
    empty <- data.frame(word = character(0), sentiment = character(0),
                        n = integer(0), stringsAsFactors = FALSE)
    if (!length(toks)) return(empty)
    sent <- lexicon$sentiment[match(toks, lexicon$word)]
    keep <- !is.na(sent)
    if (!any(keep)) return(empty)
    tbl <- table(word = toks[keep], sentiment = sent[keep])
    df <- as.data.frame(tbl, stringsAsFactors = FALSE)
    names(df) <- c("word", "sentiment", "n")
    df <- df[df$n > 0, , drop = FALSE]
    df[order(-df$n), , drop = FALSE]
  }

  cleaned_all <- sframe_clean_text(data, item_id, instrument = instrument)
  word_sentiment <- word_sentiment_counts(cleaned_all)
  # How each response was scored, for the table note: the lexicon is named,
  # since sentiment depends on it.
  sentiment_note <- paste(
    "Each response is scored with the Bing lexicon (Hu & Liu, 2004), as tidytext supplies it:",
    "the number of its positive words minus the number of its negative words.",
    "A response scoring above 0 is positive, below 0 negative, and 0 neutral.",
    "Negation (\u201cnot good\u201d) is not taken into account.")

  if (is.null(group_id) || !nzchar(group_id) || !group_id %in% colnames(data)) {
    built <- build_one(cleaned_all)
    if (!is.null(built$error)) return(list(test = "tidy_sentiment", error = built$error))
    prop_pos <- built$table$prop[built$table$sentiment == "positive"]
    return(list(
      test = "tidy_sentiment", variable = item_id,
      n = length(cleaned_all), table = built$table, scores = built$scores,
      word_sentiment = word_sentiment, lexicon = "bing", table_note = sentiment_note,
      apa = sprintf("Sentiment for %s (N = %d responses, %.1f%% positive).",
                    sframe_text_var(item_id), length(cleaned_all), prop_pos * 100),
      prompt = "Review the balance of positive and negative sentiment for coherence with the research question."
    ))
  }

  # Grouped path: mirrors sframe_run_term_freq()'s grouped branch exactly,
  # splitting the *original* row set by group level before cleaning each
  # subset, so the respondent attribute stays correct within each group.
  group_vals <- as.character(data[[group_id]])
  respondent_of_cleaned <- attr(cleaned_all, "respondent")
  levels_present <- sort(unique(stats::na.omit(group_vals[respondent_of_cleaned])))
  blocks <- lapply(levels_present, function(lv) {
    # A respondent with no group value gives NA from the comparison, and
    # subsetting by NA returns an NA element, so the row map came out longer
    # than the text it labels and the two could no longer be paired. The
    # selection drops a missing group before either is built.
    in_group <- !is.na(group_vals[respondent_of_cleaned]) &
      group_vals[respondent_of_cleaned] == lv
    idx <- respondent_of_cleaned[in_group]
    subset_txt <- structure(cleaned_all[in_group], respondent = idx)
    built <- build_one(subset_txt)
    if (!is.null(built$error)) {
      return(list(
        table = data.frame(group = lv, sentiment = NA_character_, n = NA_integer_,
                            prop = NA_real_, note = built$error,
                            stringsAsFactors = FALSE),
        scores = NULL
      ))
    }
    tbl <- built$table
    tbl$group <- lv
    tbl$note <- NA_character_
    list(table = tbl[c("group", "sentiment", "n", "prop", "note")],
         scores = built$scores)
  })
  table_blocks <- lapply(blocks, `[[`, "table")
  combined_table <- if (length(table_blocks)) do.call(rbind, table_blocks) else
    data.frame(group = character(0), sentiment = character(0), n = integer(0),
               prop = numeric(0), note = character(0), stringsAsFactors = FALSE)
  score_blocks <- Filter(Negate(is.null), lapply(blocks, `[[`, "scores"))
  combined_scores <- if (length(score_blocks)) do.call(rbind, score_blocks) else NULL

  list(
    test = "tidy_sentiment", variable = item_id, group = group_id,
    n = length(cleaned_all), table = combined_table, scores = combined_scores,
    word_sentiment = word_sentiment, lexicon = "bing", table_note = sentiment_note,
    apa = sprintf("Sentiment for %s by %s (N = %d responses, %d groups).",
                  sframe_text_var(item_id), sframe_text_var(group_id), length(cleaned_all), length(levels_present)),
    prompt = "Compare the balance of positive and negative sentiment across groups for coherence with the research question."
  )
}

# ---------------------------------------------------------------------------
# quanteda_dfm: a descriptive document-feature
# matrix summary. Table-only (no plot, no group role for this method id).

# Runner contract wrapper: $table with feature count, sparsity, and the top
# features by frequency; apa; prompt. `roles$item` names the text/textarea
# item.
sframe_run_quanteda_dfm <- function(data, roles, options, instrument) {
  sframe_require_quanteda(reason = "to build a document-feature matrix.")
  item_id <- sframe_role_values(roles, "item", "")[1]
  err <- sframe_require_columns(data, item_id, "Quanteda DFM")
  if (!is.null(err)) return(list(test = "quanteda_dfm", error = err))

  cleaned <- sframe_clean_text(data, item_id, instrument = instrument)
  n_resp <- length(cleaned)
  if (n_resp < .sframe_text_min_responses) {
    return(list(
      test = "quanteda_dfm",
      error = sprintf(
        "Quanteda DFM needs at least %d usable responses (found %d).",
        .sframe_text_min_responses, n_resp
      )
    ))
  }

  dfm <- quanteda::dfm(quanteda::tokens(as.character(cleaned)))
  # The stop words every other text method removes, so the features are the
  # same words term_freq counts; options$stop_words replaces the list, and
  # character(0) keeps every word.
  stop_words <- options$stop_words
  if (is.null(stop_words)) stop_words <- .sframe_text_stopwords_en
  if (length(stop_words) > 0) dfm <- quanteda::dfm_remove(dfm, stop_words)
  n_features <- quanteda::nfeat(dfm)
  sparsity <- round(quanteda::sparsity(dfm), 4)
  freq <- sort(quanteda::colSums(dfm), decreasing = TRUE)
  top_n <- sframe_text_opt(options, "quanteda_dfm", "top_n")
  top_tbl <- utils::head(
    data.frame(term = names(freq), n = as.integer(freq),
               stringsAsFactors = FALSE, row.names = NULL),
    top_n
  )

  # $table is the descriptive summary row (feature count, sparsity, N),
  # kept as a single-row data.frame so the generic report path
  # (is.data.frame(result[["table"]]), see R/reporting.R) renders it like any
  # other runner's table; $top_features carries the term/frequency table
  # separately, the same way $scores sits alongside $table for
  # tidy_sentiment above.
  summary_tbl <- data.frame(
    n_responses = n_resp,
    n_features  = n_features,
    sparsity    = sparsity,
    stringsAsFactors = FALSE
  )

  list(
    test = "quanteda_dfm", variable = item_id,
    n = n_resp,
    table = summary_tbl,
    top_features = top_tbl,
    apa = sprintf(
      "Document-feature matrix for %s (N = %d responses, %d features, sparsity = %.3f).",
      sframe_text_var(item_id), n_resp, n_features, sparsity
    ),
    prompt = "Review the leading features and matrix sparsity for coherence with the research question."
  )
}
