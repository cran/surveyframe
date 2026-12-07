# R/plan_document.R
# The pre-analysis plan: render_report(instrument) with no data writes a plan a
# student can submit to OSF, Zenodo or an ethics committee, not a results
# page. 1 document, built here as a list of blocks, written as Markdown for
# Quarto (HTML, PDF, Word, OpenDocument) and as HTML for the built-in
# fallback, so both engines say the same thing:
#   1 title page: title, authors, version, date, the hash and how to verify
#   2 study  3 participant information  4 the questionnaire, branching in
#   words  5 scales and scoring  6 the pre-declared analyses  7 models and
#   amendments  8 references  9 to complete before submission.

sframe_verify_url <- "https://surveyframe.org/verify"

# Item types in words.
sframe_type_words <- c(
  likert = "Rating scale", single_choice = "Single choice",
  multiple_choice = "Multiple choice", numeric = "Number",
  text = "Short text", textarea = "Long text", date = "Date",
  matrix = "Grid of rating scales", slider = "Slider", ranking = "Ranking",
  rating = "Star rating", pairwise_comparison = "Pairwise comparison",
  criteria_weight = "Criteria weights")

# Methods in plain words, for a reader who does not know the codes.
sframe_method_words <- function(method) {
  words <- c(
    frequency = "Frequencies and percentages", descriptives = "Descriptive statistics",
    missing_data = "Missing-data summary", quality = "Response quality checks",
    scale_descriptives = "Scale score descriptive statistics",
    reliability_alpha = "Cronbach's alpha (internal consistency)",
    reliability_omega = "McDonald's omega (internal consistency)",
    item_diagnostics = "Item diagnostics", crosstab = "Cross-tabulation",
    t_test_ind = "Independent samples t-test", mann_whitney = "Mann-Whitney U test",
    t_test_pair = "Paired samples t-test", wilcoxon_pair = "Wilcoxon signed-rank test",
    mcnemar = "McNemar test", anova_one = "One-way ANOVA",
    kruskal_wallis = "Kruskal-Wallis test", anova_two = "Two-way ANOVA",
    ancova = "Analysis of covariance (ANCOVA)", repeated_anova = "Repeated measures ANOVA",
    friedman = "Friedman test", chi_square = "Chi-square test of association",
    fisher_exact = "Fisher's exact test", correlation_pearson = "Pearson correlation",
    correlation_spearman = "Spearman rank correlation",
    correlation_kendall = "Kendall rank correlation", partial_correlation = "Partial correlation",
    regression_linear = "Linear regression", regression_logistic_binary = "Binary logistic regression",
    regression_logistic_ordinal = "Ordinal logistic regression",
    regression_logistic_multinomial = "Multinomial logistic regression",
    firth_logistic = "Firth logistic regression", cochran_q = "Cochran's Q test",
    efa_readiness = "Factorability checks (KMO and Bartlett's test)",
    efa_solution = "Exploratory factor analysis", cfa_lavaan_syntax = "Confirmatory factor analysis (lavaan syntax)",
    sem_lavaan_syntax = "Structural equation model (lavaan syntax)",
    seminr_syntax = "PLS structural equation model (seminr syntax)",
    pls_sem = "PLS structural equation model (seminr syntax)", mediation = "Mediation analysis",
    moderation = "Moderation analysis", term_freq = "Word frequencies",
    ngram_freq = "Phrase frequencies", term_context = "Words in context",
    co_occurrence = "Word co-occurrence", co_occurrence_network = "Word co-occurrence network",
    tidy_sentiment = "Sentiment analysis", quanteda_dfm = "Document-feature matrix",
    topic_model_lda = "Topic model (LDA)", stm_topics = "Structural topic model",
    ahp = "Analytic hierarchy process (AHP)", anp = "Analytic network process (ANP)",
    dematel = "DEMATEL", topsis = "TOPSIS", vikor = "VIKOR", moora = "MOORA",
    smart = "SMART", waspas = "WASPAS", promethee = "PROMETHEE", electre = "ELECTRE")
  if (method %in% names(words)) words[[method]] else sframe_method_label(method)
}

# --- blocks -----------------------------------------------------------------
# Each block is a list with a type. Text from the instrument is plain text and
# is escaped by each writer. md = TRUE marks text already in Markdown (the
# method references), which the HTML writer converts.
sframe_pb <- function(type, ...) list(type = type, ...)

sframe_plan_blocks <- function(instrument, title = NULL, authors = NULL,
                               references = NULL) {
  meta <- instrument$meta %||% list()
  out <- list()
  # The instrument's references, the caller's, and each planned method's,
  # so a [@key] in any text resolves to (Author, Year) and the list at the
  # end holds every work the plan relies on.
  ref_index <- sframe_reference_index(instrument, references)
  for (k in c(sframe_plan_method_keys(instrument), "r_core", "surveyframe")) {
    if (is.null(ref_index[[k]])) ref_index[[k]] <- sframe_builtin_reference(k)
  }
  # The instrument's references a part of it cites: "study", "model:<id>",
  # "plan:<block id>", as cited_by records them, written as [@a; @b].
  cites <- function(target) {
    keys <- vapply(Filter(function(r) target %in% (r$cited_by %||% character(0)),
                          instrument$references %||% list()),
                   function(r) as.character(r$id), character(1))
    if (length(keys)) paste0("[", paste0("@", keys, collapse = "; "), "]") else ""
  }
  # The resolver writes HTML entities, turned back into text here so each
  # writer escapes once.
  cite <- function(x) {
    if (!length(x) || !length(ref_index)) return(x)
    out <- sframe_resolve_citations(x, ref_index)
    ifelse(out == x, x, sframe_html_unescape(out))
  }
  add <- function(...) {
    b <- sframe_pb(...)
    if (!isTRUE(b$md)) {
      if (!is.null(b$text)) b$text <- cite(b$text)
      if (!is.null(b$items)) b$items <- cite(b$items)
    }
    out[[length(out) + 1L]] <<- b
  }
  hash <- sframe_hash_value(instrument)
  authors_raw <- authors %||% meta$authors
  authors <- sframe_author_lines(authors_raw)

  # 1 Title page
  add("title", text = title %||% sframe_plan_title(instrument))
  add("kv", label = "Questionnaire", text = meta$title %||% "Untitled")
  if (length(authors)) add("kv", label = if (length(authors) == 1) "Author" else "Authors",
                              text = paste(authors, collapse = "; "))
  add("kv", label = "Version", text = as.character(meta$version %||% instrument$version %||% ""))
  add("kv", label = "Date", text = sframe_plan_date())
  # On its own line, as code, so a PDF neither hyphenates it nor runs it
  # past the margin.
  add("kv", label = "Questionnaire hash (SHA-256)", text = "")
  add("p", text = paste0("`", hash, "`"), md = TRUE)
  add("p", text = paste0(sframe_written_by(authors_raw, "This plan"),
                         " using surveyframe [@surveyframe] in R [@r_core]. It describes the questionnaire file ",
                         "with the SHA-256 hash above: a .sframe file with this hash holds exactly these ",
                         "questions, scales and planned analyses, and can be checked at ",
                         sframe_verify_url, " or with read_sframe() in R."))

  # 2 Study
  add("h2", text = "Study")
  st <- instrument$study %||% list()
  if (nzchar(meta$description %||% "")) add("kv", label = "Purpose", text = meta$description)
  if (nzchar(st$problem %||% "")) add("kv", label = "Research problem", text = st$problem)
  objs <- st$objectives %||% list()
  trace <- sframe_report_study(instrument)$trace
  if (length(objs) && !(is.data.frame(trace) && nrow(trace))) {
    add("kv", label = "Objectives", text = "")
    add("list", items = vapply(objs, function(o) {
      paste0(o$id %||% "", if (nzchar(o$id %||% "")) ": ", o$text %||% o$objective %||% "")
    }, character(1)))
  }
  if (is.data.frame(trace) && nrow(trace)) {
    add("table", caption = "Objectives and the research questions that serve them", df = trace)
  }
  if (nzchar(cites("study"))) add("kv", label = "The study draws on", text = cites("study"))
  smp <- st$sampling %||% list()
  if (length(smp)) {
    method <- smp$method %||% ""
    if (identical(method, "other")) method <- smp$method_other %||% "other"
    if (nzchar(smp$population %||% "")) add("kv", label = "Population", text = smp$population)
    if (nzchar(method)) add("kv", label = "Sampling method", text = gsub("_", " ", method))
    if (length(smp$planned_n) == 1 && !is.na(smp$planned_n)) {
      add("kv", label = "Planned sample size", text = as.character(smp$planned_n))
    }
  }
  if (!nzchar(meta$description %||% "") && !length(st)) {
    add("p", text = "The questionnaire records no study description.")
  }

  # 3 Participant information
  add("h2", text = "Participant information")
  rd <- instrument$render %||% list()
  wl <- rd$welcome %||% list()
  if (nzchar(wl$title %||% "")) add("kv", label = "Welcome title", text = wl$title)
  if (nzchar(wl$intro_text %||% "")) add("kv", label = "Introduction", text = wl$intro_text)
  if (nzchar(wl$consent_text %||% "")) {
    add("kv", label = if (isTRUE(wl$consent_required)) "Consent (required to start)" else "Consent",
        text = wl$consent_text)
  }
  if (nzchar(rd$thankyou$message %||% "")) add("kv", label = "Thank-you message", text = rd$thankyou$message)
  if (!length(wl) && is.null(rd$thankyou$message)) {
    add("p", text = "The questionnaire holds no welcome, consent or thank-you text.")
  }

  # 4 The questionnaire
  add("h2", text = "The questionnaire")
  add("p", text = "The questions in the order respondents see them.")
  choices <- instrument$choices %||% list()
  names(choices) <- vapply(choices, function(cs) cs$id %||% "", character(1))
  items <- instrument$items %||% list()
  labels <- stats::setNames(vapply(items, function(it) it$label %||% it$id, character(1)),
                            vapply(items, function(it) it$id, character(1)))
  n <- 0L
  qs <- character(0)
  flush <- function() if (length(qs)) { add("olist", items = qs, start = n - length(qs) + 1L); qs <<- character(0) }
  for (it in items) {
    if (identical(it$type, "section_break")) {
      flush(); add("h3", text = it$label %||% "Section")
      if (nzchar(it$section_intro %||% "")) add("p", text = it$section_intro)
      next
    }
    if (identical(it$type, "text_block")) { flush(); add("p", text = it$label %||% ""); next }
    n <- n + 1L
    cs <- choices[[it$choice_set %||% ""]]
    opts <- if (!is.null(cs)) paste0(" Options: ", paste(cs$labels %||% cs$values, collapse = ", "), ".") else ""
    range_txt <- sframe_item_range_text(it)
    if (nzchar(range_txt)) opts <- paste0(opts, " Accepted values ", range_txt, ".")
    rules <- Filter(function(b) identical(b$item_id, it$id), instrument$branching %||% list())
    rule_txt <- paste(vapply(rules, sframe_branch_words, character(1), labels = labels, choices = choices,
                             items = items), collapse = " ")
    qs <- c(qs, paste0(it$label %||% it$id, " (", sframe_type_words[[it$type]] %||% it$type,
                       if (isTRUE(it$required)) ", required" else "", ").", opts,
                       if (nzchar(rule_txt)) paste0(" ", rule_txt)))
  }
  flush()

  # 5 Scales and scoring
  add("h2", text = "Scales and scoring")
  scales <- instrument$scales %||% list()
  if (length(scales)) {
    add("table", caption = "Scales and how they are scored", df = data.frame(
      Scale = vapply(scales, function(s) paste0(s$label %||% s$id, " (", s$id, ")"), character(1)),
      Items = vapply(scales, function(s) paste(unlist(s$items), collapse = ", "), character(1)),
      Reversed = vapply(scales, function(s) {
        r <- unlist(s$reverse_items %||% character(0)); if (length(r)) paste(r, collapse = ", ") else "none"
      }, character(1)),
      Score = vapply(scales, function(s) if (identical(s$method, "sum")) "sum" else "mean", character(1)),
      `Missing answers` = vapply(scales, function(s) {
        k <- s$min_valid %||% length(s$items)
        if (k >= length(s$items)) paste("all", length(s$items), "items needed")
        else paste("at least", k, "of", length(s$items), "items")
      }, character(1)),
      check.names = FALSE, stringsAsFactors = FALSE))
  } else {
    add("p", text = "The questionnaire has no scales.")
  }

  # 6 Pre-declared analyses
  add("h2", text = "Pre-declared analysis plan")
  plan <- instrument$analysis_plan %||% list()
  if (!length(plan)) add("p", text = "The questionnaire plans no analyses yet.")
  for (i in seq_along(plan)) {
    b <- plan[[i]]
    m <- sframe_analysis_method(b)
    add("h3", text = paste0("RQ ", i, ": ",
                            b$research_question %||% paste("Research question", i)))
    d <- sframe_plan_declaration(b)
    for (l in names(d)) add("kv", label = l, text = d[[l]])
    add("kv", label = "Method", text = sframe_method_words(m))
    vars <- sframe_analysis_vars(b)
    model_ids <- vapply(instrument$models %||% list(), function(md) md$id %||% "", character(1))
    for (v in intersect(vars, model_ids)) {
      add("kv", label = "Model", text = sframe_model_words(instrument$models[[match(v, model_ids)]]))
    }
    vars <- setdiff(vars, model_ids)
    # Each variable by its label, with its id for matching the data's
    # columns, where the line listed bare ids such as sat_1, sat_2.
    if (length(vars)) {
      labs <- sframe_label_lookup(instrument)[vars]
      shown <- ifelse(is.na(labs) | labs == vars, vars, paste0(labs, " (", vars, ")"))
      add("kv", label = "Variables", text = sframe_join_labels(shown))
    }
    if (identical(m, "ahp")) {
      n_crit <- sframe_plan_ahp_criteria(instrument, b)
      if (!is.na(n_crit)) add("kv", label = "Note", text = sframe_ahp_plan_note(n_crit))
    }
    alpha <- b$options$alpha
    if (sframe_method_uses_alpha(m)) {
      add("kv", label = "Significance level", text = if (is.numeric(alpha) && length(alpha) == 1) {
        paste0("alpha = ", alpha)
      } else "alpha = .05, the package default")
    }
    # An AHP block past 10 criteria, said before the survey is deployed.
    ahp_warn <- if (identical(m, "ahp")) sframe_ahp_limit_notes(list(analysis_plan = list(b), items = items)) else character(0)
    if (length(ahp_warn)) add("kv", label = "Warning", text = ahp_warn[1])
    # The method's references and the block's own in one citation, as APA
    # writes it, "(Cohen, 1988; Field, 2018)", where each key was cited on
    # its own and printed "(Field, 2018) (Cohen, 1988)".
    keys <- setdiff(sframe_method_citation_keys(m), c("r_core", "surveyframe"))
    own <- vapply(Filter(function(r) paste0("plan:", b$id %||% "") %in% (r$cited_by %||% character(0)),
                         instrument$references %||% list()),
                  function(r) as.character(r$id), character(1))
    keys <- unique(c(keys, own))
    if (length(keys)) {
      add("kv", label = if (length(keys) > 1) "Method references" else "Method reference",
          text = paste0("[", paste0("@", keys, collapse = "; "), "]"))
    }
  }

  # 6b The preregistration fields the study declares.
  pr <- instrument$study$preregistration %||% list()
  filled <- Filter(function(f) nzchar(trimws(as.character(pr[[f]] %||% "")[1])), sframe_preregistration_fields)
  alphas <- unique(unlist(lapply(plan, function(b) b$options$alpha)))
  if (length(filled) || length(alphas)) {
    add("h2", text = "Preregistration")
    for (f in filled) add("kv", label = sframe_prereg_labels[[f]], text = as.character(pr[[f]])[1])
    if (length(alphas)) add("kv", label = "Significance level", text = paste0("alpha = ", paste(alphas, collapse = ", ")))
  }
  # 7 Models and amendments
  models <- instrument$models %||% list()
  if (length(models)) {
    add("h2", text = "Models")
    add("list", items = vapply(models, function(md) {
      own <- cites(paste0("model:", md$id %||% ""))
      paste0(sframe_model_words(md), if (nzchar(own)) paste0(" It draws on ", own, "."))
    }, character(1)))
  }
  add("h2", text = "Amendments")
  am <- sframe_report_amendments(instrument)
  if (!is.null(am)) {
    add("table", caption = "Amendments, in the order they were recorded",
        df = am[, c("Date", "Kind", "Reason", "What changed", "Author"), drop = FALSE])
    for (k in seq_len(nrow(am))) {
      if (nzchar(am$`Deviation report`[k])) {
        add("kv", label = sprintf("Deviation report, amendment %d", k), text = am$`Deviation report`[k])
      }
    }
  } else {
    add("p", text = "None. This is the questionnaire as first planned.")
  }

  # 8 References, with R and surveyframe, which every plan relies on
  for (k in c("r_core", "surveyframe")) ref_index[[k]] <- ref_index[[k]] %||% sframe_builtin_reference(k)
  ref_html <- vapply(ref_index, function(r) {
    sframe_format_reference_html(r) %||% sprintf(
      "Reference '%s' (type %s) could not be formatted. Add its details, or cite it as written.",
      htmltools_escape(r$id), htmltools_escape(r$type %||% "unknown"))
  }, character(1))
  ref_md <- vapply(ref_html, sframe_html_to_md, character(1))
  keep <- !duplicated(ref_md) & nzchar(ref_md)
  ord <- order(tolower(ref_md[keep]))
  add("h2", text = "References")
  add("refs", md = TRUE, items = unname(ref_md[keep][ord]), html = unname(ref_html[keep][ord]))

  out
}

# "This plan was written by A and B", or "This plan was written" when the
# instrument names no author. `authors` as meta$authors holds them.
sframe_written_by <- function(authors, what, verb = "was") {
  names <- vapply(sframe_author_list(authors), function(a) as.character(a$name %||% "")[1], character(1))
  names <- names[!is.na(names) & nzchar(trimws(names))]
  if (!length(names)) return(paste(what, verb, "written"))
  who <- if (length(names) == 1) names else
    paste(paste(names[-length(names)], collapse = ", "), "and", names[length(names)])
  paste(what, verb, "written by", who)
}

# What a preregistration also asks for that the instrument does not yet
# say: each empty preregistration field, the significance level when no
# block sets one, and the decision rule of a block with hypotheses and none.
# SurveyStudio lists them beside its plan buttons and render_report() names
# them in a message, so the plan itself states only what was planned.
sframe_plan_todo <- function(instrument) {
  plan <- instrument$analysis_plan %||% list()
  pr <- instrument$study$preregistration %||% list()
  filled <- Filter(function(f) nzchar(trimws(as.character(pr[[f]] %||% "")[1])), sframe_preregistration_fields)
  todo <- unname(unlist(sframe_prereg_labels[setdiff(sframe_preregistration_fields, filled)]))
  if (!length(unlist(lapply(plan, function(b) b$options$alpha)))) todo <- c(todo, "Significance level")
  no_rule <- which(vapply(plan, function(b) {
    d <- sframe_plan_declaration(b)
    any(grepl("hypothesis", names(d))) && !"Planned decision rule" %in% names(d)
  }, logical(1)))
  n_crit <- vapply(plan, function(b) {
    if (identical(sframe_analysis_method(b), "ahp")) sframe_plan_ahp_criteria(instrument, b) else NA_integer_
  }, integer(1))
  over <- which(!is.na(n_crit) & n_crit > sframe_comparison_max)
  c(todo, if (length(no_rule)) paste0("Decision rule, RQ ", no_rule),
    if (length(over)) paste0("Criteria, RQ ", over, ": ", n_crit[over],
                             " is more than AHP's limit of ", sframe_comparison_max))
}

# The number of criteria an AHP block's pairwise item compares, or NA.
sframe_plan_ahp_criteria <- function(instrument, block) {
  ref <- as.character(unlist(block$roles[["pairwise"]] %||% character(0)))[1]
  if (is.na(ref) || !nzchar(ref)) return(NA_integer_)
  hit <- Filter(function(it) identical(it$id, ref), instrument$items %||% list())
  if (!length(hit)) return(NA_integer_)
  length(hit[[1]]$comparison_items %||% character(0))
}

# Studio's Check screen: 1 sentence per AHP block, naming its item, how
# many criteria it compares and the limit of 10, with the reason.
sframe_ahp_check_sentences <- function(instrument) {
  plan <- instrument$analysis_plan %||% list()
  out <- character(0)
  for (b in plan) {
    if (!identical(sframe_analysis_method(b), "ahp")) next
    n <- sframe_plan_ahp_criteria(instrument, b)
    if (is.na(n)) next
    ref <- as.character(unlist(b$roles[["pairwise"]]))[1]
    out <- c(out, paste0(
      "AHP, ", b$id %||% "", ": item ", ref, " compares ", n, " criteria",
      if (n > sframe_comparison_max) paste0(", more than the limit of ", sframe_comparison_max) else
        paste0(", within the limit of ", sframe_comparison_max),
      ". ", sframe_ahp_limit_reason()))
  }
  out
}

# The plan document's note on an AHP block: how many criteria it compares,
# and why the limit is 10 (sframe_ahp_limit_reason(), with pandoc citations).
sframe_ahp_plan_note <- function(n) {
  paste0("The pairwise item compares ", n, " criteria. ",
         if (n > sframe_comparison_max) paste0("That is more than the limit of ", sframe_comparison_max, ". ") else "",
         "A consistency ratio can be computed for up to 10 criteria, where the ",
         "random index table ends [@saaty_1987, p. 171], and Saaty advises comparing ",
         "fewer than 10 elements, so that each priority stays above about 10% and ",
         "small errors in the judgements do not change the order [@saaty_1987, p. 172].")
}

# The built-in reference keys a method cites, and every planned method's.
sframe_method_citation_keys <- function(method) {
  keys <- vapply(Filter(function(cit) method %in% cit$use, .sframe_citations),
                 function(cit) cit$key, character(1))
  unname(keys[keys %in% names(.sframe_citation_csl)])
}

sframe_plan_method_keys <- function(instrument) {
  unique(unlist(lapply(instrument$analysis_plan %||% list(), function(b) {
    sframe_method_citation_keys(sframe_analysis_method(b))
  })))
}

# The works every report cites without being added: surveyframe and R, then
# each planned method's reference, with what cites it. SurveyStudio's
# References screen lists them beside the instrument's own, so the user
# sees every work the report will list. A data frame: key, apa (Markdown,
# APA 7) and cited_for.
sframe_auto_references <- function(instrument) {
  keys <- c("surveyframe", "r_core")
  cited_for <- c(surveyframe = "Every report and plan", r_core = "Every report and plan")
  for (b in instrument$analysis_plan %||% list()) {
    m <- sframe_analysis_method(b)
    for (k in sframe_method_citation_keys(m)) {
      what <- sframe_method_words(m)
      cited_for[[k]] <- if (k %in% names(cited_for)) paste(unique(c(strsplit(cited_for[[k]], "; ")[[1]], what)), collapse = "; ") else what
      keys <- c(keys, k)
    }
  }
  keys <- unique(keys)
  # Each work's APA text, with the version and years filled in as
  # sframe_citations_for_test() fills them.
  fill <- c("{version}" = tryCatch(as.character(utils::packageVersion("surveyframe")), error = function(e) ""),
            "{year}" = .sframe_release_year(), "{r_year}" = R.version$year)
  text_of <- function(k) {
    a <- as.character(.sframe_citations[[k]]$apa %||% k)[1]
    for (f in names(fill)) a <- gsub(f, fill[[f]], a, fixed = TRUE)
    a
  }
  data.frame(key = keys, apa = vapply(keys, text_of, character(1)),
             cited_for = unname(cited_for[keys]), stringsAsFactors = FALSE, row.names = NULL)
}

# The plan's date in words, 14 November 2026, as plan.qmd's title shows it.
sframe_plan_date <- function(date = Sys.Date()) {
  sub("^0", "", format(as.Date(date), "%d %B %Y"))
}

sframe_plan_title <- function(instrument) {
  paste0("Pre-analysis plan: ", instrument$meta$title %||% "Untitled")
}

# A branching rule in words, for the questionnaire section.
sframe_branch_words <- function(b, labels, choices, items) {
  dep <- b$depends_on %||% ""
  dep_item <- Filter(function(it) identical(it$id, dep), items)
  cs <- if (length(dep_item)) choices[[dep_item[[1]]$choice_set %||% ""]] else NULL
  vals <- as.character(unlist(b$value))
  # A list of values may be stored as 1 comma-separated text.
  if (length(vals) == 1 && identical(b$operator, "%in%")) vals <- trimws(strsplit(vals, ",", fixed = TRUE)[[1]])
  if (!is.null(cs)) {
    lab <- stats::setNames(as.character(cs$labels %||% cs$values), as.character(cs$values))
    vals <- ifelse(vals %in% names(lab), lab[vals], vals)
  }
  op <- switch(b$operator %||% "==", "==" = "is", "!=" = "is not", "%in%" = "is one of",
               ">" = "is more than", "<" = "is less than", ">=" = "is at least",
               "<=" = "is at most", b$operator)
  what <- if (identical(b$action, "hide")) "Hidden when" else "Shown only when"
  paste0(what, " '", labels[[dep]] %||% dep, "' ", op, " ",
         paste(vals, collapse = if (length(vals) > 2) ", " else " or "), ".")
}

sframe_html_to_md <- function(h) {
  h <- gsub("</?(em|i)>", "*", h)
  sframe_html_unescape(gsub("<[^>]+>", "", h))
}

sframe_html_unescape <- function(h) {
  for (e in list(c("&ndash;", "\u2013"), c("&mdash;", "\u2014"), c("&nbsp;", " "),
                 c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&#39;", "'"),
                 c("&amp;", "&"))) {
    h <- gsub(e[1], e[2], h, fixed = TRUE)
  }
  h
}

# --- writers ------------------------------------------------------------------
sframe_md_escape <- function(x) gsub("([\\\\`*_\\[\\]<>#|$])", "\\\\\\1", x, perl = TRUE)

sframe_plan_md <- function(blocks) {
  txt <- function(b) if (isTRUE(b$md)) b$text else sframe_md_escape(b$text)
  unlist(lapply(blocks, function(b) switch(b$type,
    title = character(0),
    h2 = c(paste("##", sframe_md_escape(b$text)), ""),
    h3 = c(paste("###", sframe_md_escape(b$text)), ""),
    p = c(txt(b), ""),
    kv = c(paste0("**", b$label, ":** ", txt(b)), ""),
    list = c(paste0("- ", if (isTRUE(b$md)) b$items else sframe_md_escape(b$items)), ""),
    refs = c(paste0("- ", b$items), ""),
    olist = c(paste0(seq(b$start, length.out = length(b$items)), ". ", sframe_md_escape(b$items)), ""),
    table = c(sframe_md_pipe_table(b$df), "", paste0(": ", b$caption), ""),
    fill = c(paste0("**", b$label, ":** ", sframe_md_escape(b$text)), "",
             if (is.null(b$value)) "\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_\\_"
             else paste0("Stated in the questionnaire file: ", sframe_md_escape(b$value)), ""))))
}

# A pipe table, escaped, with no knitr needed.
sframe_md_pipe_table <- function(df) {
  esc <- function(x) gsub("|", "\\|", sframe_md_escape(as.character(x)), fixed = TRUE)
  c(paste0("| ", paste(esc(names(df)), collapse = " | "), " |"),
    paste0("|", paste(rep("---", ncol(df)), collapse = "|"), "|"),
    apply(df, 1, function(r) paste0("| ", paste(esc(r), collapse = " | "), " |")))
}

sframe_plan_html <- function(blocks) {
  e <- htmltools_escape
  md_html <- function(x) {
    x <- gsub("`([^`]+)`", "<code>\\1</code>", e(x))
    gsub("\\*([^*]+)\\*", "<em>\\1</em>", x)
  }
  txt <- function(b) if (isTRUE(b$md)) md_html(b$text) else e(b$text)
  paste(unlist(lapply(blocks, function(b) switch(b$type,
    title = character(0),
    h2 = sprintf("<h2>%s</h2>", e(b$text)),
    h3 = sprintf("<h3>%s</h3>", e(b$text)),
    p = sprintf("<p>%s</p>", txt(b)),
    kv = sprintf("<p><strong>%s:</strong> %s</p>", e(b$label), txt(b)),
    list = sprintf("<ul>%s</ul>", paste(sprintf("<li>%s</li>",
                   if (isTRUE(b$md)) md_html(b$items) else e(b$items)), collapse = "")),
    refs = sprintf("<div class=\"references\">%s</div>",
                   paste(sprintf("<div class=\"csl-entry\">%s</div>", b$html), collapse = "\n")),
    olist = sprintf("<ol start=\"%d\">%s</ol>", b$start, paste(sprintf("<li>%s</li>", e(b$items)), collapse = "")),
    table = .render_report_table(b$df, b$caption),
    fill = sprintf("<p><strong>%s:</strong> %s</p>%s", e(b$label), e(b$text),
                   if (is.null(b$value)) "<p class=\"sf-fill\">&nbsp;</p>"
                   else sprintf("<p>Stated in the questionnaire file: %s</p>", e(b$value)))))),
    collapse = "\n")
}
