# response_problems.R
#
# Response values against the codebook. read_responses() checked structure
# only, so 7 and 99 on a 1 to 5 item, a code the choice set does not declare,
# a label typed in place of its code and a value outside a numeric item's
# limits all read without a word, and the item-level analyses used them as
# data while score_scales() treated them as missing. Here every coded value
# is checked once, at intake, and the same rule decides what every analysis
# treats as missing (sframe_clean_column()).

# The problems the intake check names, in the order its table lists them.
# All but trimmed spaces stop a read under values = "error".
.sframe_problem_kinds <- c(
  undeclared  = "a code the choice set does not declare",
  label       = "a label in place of its code",
  fraction    = "not a whole number on a scale of whole numbers",
  limits      = "outside the declared limits",
  spaces      = "leading or trailing spaces, trimmed",
  duplicate   = "a respondent id given more than once",
  time        = "a time that could not be read",
  order       = "submitted before it was started"
)
.sframe_problem_stops <- c("undeclared", "label", "fraction", "limits")
# Every problem but trimmed spaces, which read_responses() stops on under
# values = "error". The coded ones above are what the analyses set aside.
.sframe_problem_hard_stops <- setdiff(names(.sframe_problem_kinds), "spaces")

# The rule each coded response column answers by: the codes of a choice set
# (with their labels), or a numeric range, and whether only whole numbers
# are accepted. Columns with no rule (text, dates, decision items, Other
# text) are not checked.
sframe_column_rules <- function(instrument) {
  rules <- list()
  for (item in instrument$items %||% list()) {
    type <- as.character(item$type %||% "")[1]
    id <- as.character(item$id %||% "")[1]
    if (type %in% c("likert", "single_choice", "matrix")) {
      cs <- sframe_item_choice_set(instrument, item)
      if (is.null(cs)) next
      codes <- as.character(cs$values %||% character(0))
      labels <- as.character(cs$labels %||% character(0))
      if (length(labels) != length(codes)) labels <- codes
      if (identical(type, "single_choice") && sframe_item_allows_other(instrument, item)) {
        codes <- c(codes, "other")
        labels <- c(labels, "Other")
      }
      rule <- list(kind = "codes", codes = codes, labels = labels,
                   whole = sframe_codes_are_numbers(codes) &&
                     all(suppressWarnings(as.numeric(codes)) %% 1 == 0))
      cols <- if (identical(type, "matrix")) {
        sframe_item_expansion_columns(instrument, list(item))
      } else id
      for (col in cols) rules[[col]] <- rule
    } else if (identical(type, "multiple_choice")) {
      cols <- setdiff(sframe_item_expansion_columns(instrument, list(item)),
                      sframe_other_text_columns(instrument, list(item)))
      for (col in cols) {
        rules[[col]] <- list(kind = "codes", codes = c("0", "1"), labels = c("0", "1"), whole = TRUE)
      }
    } else if (identical(type, "ranking")) {
      cols <- sframe_item_expansion_columns(instrument, list(item))
      for (col in cols) rules[[col]] <- list(kind = "range", lo = 1, hi = length(cols), whole = TRUE)
    } else if (type %in% c("numeric", "slider")) {
      lo <- sframe_limit_value(item$slider_min)
      hi <- sframe_limit_value(item$slider_max)
      if (!is.null(lo) || !is.null(hi)) {
        rules[[id]] <- list(kind = "range", lo = lo %||% -Inf, hi = hi %||% Inf, whole = FALSE)
      }
    } else if (identical(type, "rating")) {
      rules[[id]] <- list(kind = "range", lo = 1, hi = as.numeric(item$rating_max %||% 5), whole = TRUE)
    }
  }
  rules
}

# For each value of a column, which problem it has under its rule: one of
# the names of .sframe_problem_kinds, or NA when the value is valid or
# missing.
sframe_value_problems <- function(x, rule) {
  out <- rep(NA_character_, length(x))
  if (is.null(rule)) return(out)
  if (is.factor(x)) x <- as.character(x)
  present <- !is.na(x) & !sframe_is_blank(x)
  if (identical(rule$kind, "codes")) {
    codes <- rule$codes
    num_codes <- suppressWarnings(as.numeric(codes))
    # Codes such as "01" are text, by the reader's test, so "1" is not one.
    numeric_set <- sframe_codes_are_numbers(codes)
    if (numeric_set) {
      v <- suppressWarnings(as.numeric(as.character(x)))
      ok <- present & !is.na(v) & v %in% num_codes
    } else {
      ok <- present & as.character(x) %in% codes
    }
    bad <- present & !ok
    if (!any(bad)) return(out)
    text <- trimws(as.character(x))
    is_label <- tolower(text) %in% tolower(rule$labels) | tolower(text) %in% tolower(codes)
    v <- suppressWarnings(as.numeric(text))
    is_fraction <- isTRUE(rule$whole) & !is.na(v) & v %% 1 != 0
    out[bad] <- "undeclared"
    out[bad & is_fraction] <- "fraction"
    out[bad & is_label] <- "label"
  } else {
    v <- suppressWarnings(as.numeric(as.character(x)))
    # A value that is not a number at all is reported by the reader's own
    # conversion warning, and treated as missing by the cleaning helper.
    num <- present & !is.na(v)
    out[num & (v < rule$lo | v > rule$hi)] <- "limits"
    out[num & is.na(out) & isTRUE(rule$whole) & v %% 1 != 0] <- "fraction"
    out[present & is.na(v)] <- "undeclared"
  }
  out
}

# The rows of a problem, for the table: up to 10 row numbers, then a count.
sframe_problem_rows <- function(rows) {
  shown <- paste(utils::head(rows, 10), collapse = ", ")
  if (length(rows) > 10) shown <- paste0(shown, " and ", length(rows) - 10, " more")
  shown
}

# Leading or trailing spaces in the coded columns, trimmed. Text answers
# are left as typed. Returns the data and a problems table for the trims.
sframe_trim_coded_columns <- function(data, instrument) {
  rules <- sframe_column_rules(instrument)
  found <- list()
  for (col in intersect(names(rules), names(data))) {
    x <- data[[col]]
    if (is.factor(x)) x <- as.character(x)
    if (!is.character(x)) next
    padded <- !is.na(x) & !sframe_is_blank(x) & x != trimws(x)
    if (!any(padded)) next
    for (val in unique(x[padded])) {
      rows <- which(!is.na(x) & x == val)
      found[[length(found) + 1]] <- data.frame(
        column = col, problem = "spaces", value = val, count = length(rows),
        rows = sframe_problem_rows(rows), stringsAsFactors = FALSE)
    }
    x[padded] <- trimws(x[padded])
    data[[col]] <- x
  }
  list(data = data, problems = sframe_bind_problems(found))
}

sframe_bind_problems <- function(found) {
  if (!length(found)) {
    return(data.frame(column = character(0), problem = character(0), value = character(0),
                      count = integer(0), rows = character(0), stringsAsFactors = FALSE))
  }
  do.call(rbind, found)
}

#' Check response values against the codebook
#'
#' Lists every value in a set of responses that the instrument does not
#' accept: a code its choice set does not declare, a label typed in place of
#' its code, a fraction on a scale of whole numbers, and a value outside a
#' numeric, slider or rating item's limits. It also lists a respondent id
#' given more than once, a start or submission time that cannot be read, and
#' a response submitted before it was started. [read_responses()] runs it on
#' every read and keeps the table in `attr(responses, "sframe_problems")`.
#'
#' Nothing is recoded here. Every analysis treats a value this check names
#' as missing, as [score_scales()] does, and says how many it set aside in
#' its table note.
#'
#' @param data A data frame of responses, as [read_responses()] returns.
#' @param instrument An `sframe` object.
#' @param respondent_id,started_at,submitted_at Column names. They default to
#'   the columns surveyframe's collectors write, and a column absent from
#'   `data` is skipped.
#' @return A data frame with one row per column, problem and value:
#'   `column`, `problem` (a short code), `description`, `value` (as text),
#'   `count` and `rows` (up to 10 row numbers).
#' @seealso [read_responses()], [sframe_quality_results()]
#' @family Responses functions
#' @export
#' @examples
#' ins <- sframe_instrument("Check", components = list(
#'   sframe_choice_set("agree", 1:5, c("Strongly disagree", "Disagree", "Neutral",
#'                                     "Agree", "Strongly agree")),
#'   sframe_item("q1", "The course was useful.", "likert", choice_set = "agree")))
#' sframe_response_problems(data.frame(q1 = c(1, 4, 7, 99, 2.5)), ins)
sframe_response_problems <- function(data, instrument,
                                     respondent_id = "respondent_id",
                                     started_at = "started_at",
                                     submitted_at = "submitted_at") {
  sframe_check_instrument(instrument)
  rules <- sframe_column_rules(instrument)
  found <- list()
  add <- function(col, kind, values, rows) {
    for (val in unique(values)) {
      r <- rows[values == val]
      found[[length(found) + 1]] <<- data.frame(
        column = col, problem = kind, value = as.character(val), count = length(r),
        rows = sframe_problem_rows(r), stringsAsFactors = FALSE)
    }
  }
  for (col in intersect(names(rules), names(data))) {
    kinds <- sframe_value_problems(data[[col]], rules[[col]])
    for (k in intersect(names(.sframe_problem_kinds), unique(stats::na.omit(kinds)))) {
      rows <- which(kinds == k)
      add(col, k, as.character(data[[col]][rows]), rows)
    }
  }
  if (!is.null(respondent_id) && respondent_id %in% names(data)) {
    ids <- as.character(data[[respondent_id]])
    keep <- !is.na(ids) & nzchar(trimws(ids))
    twice <- keep & ids %in% ids[keep & duplicated(ids)]
    if (any(twice)) add(respondent_id, "duplicate", ids[twice], which(twice))
  }
  times <- list()
  for (col in c(started_at, submitted_at)) {
    if (is.null(col) || !col %in% names(data)) next
    raw <- data[[col]]
    parsed <- sframe_parse_time(raw)
    given <- !is.na(raw) & !sframe_is_blank(raw)
    bad <- given & is.na(parsed)
    if (any(bad)) add(col, "time", as.character(raw[bad]), which(bad))
    times[[col]] <- parsed
  }
  if (length(times) == 2) {
    early <- which(!is.na(times[[1]]) & !is.na(times[[2]]) & times[[2]] < times[[1]])
    if (length(early)) add(submitted_at, "order", as.character(data[[submitted_at]][early]), early)
  }
  out <- sframe_bind_problems(found)
  out$description <- unname(.sframe_problem_kinds[out$problem])
  out <- out[order(match(out$column, names(data)), match(out$problem, names(.sframe_problem_kinds))),
             c("column", "problem", "description", "value", "count", "rows"), drop = FALSE]
  rownames(out) <- NULL
  out$count <- as.integer(out$count)
  out
}

# The one-line summary read_responses() warns with, or NULL for none.
sframe_problems_summary <- function(problems) {
  if (is.null(problems) || !nrow(problems)) return(NULL)
  by_kind <- tapply(problems$count, factor(problems$problem, names(.sframe_problem_kinds)), sum)
  by_kind <- by_kind[!is.na(by_kind) & by_kind > 0]
  parts <- vapply(names(by_kind), function(k) {
    sprintf("%d %s", by_kind[[k]], .sframe_problem_kinds[[k]])
  }, character(1))
  cols <- unique(problems$column)
  paste0(
    "The responses hold values the instrument does not accept, in ",
    sframe_count_noun(length(cols), "column"), " (",
    paste(utils::head(cols, 5), collapse = ", "),
    if (length(cols) > 5) sprintf(" and %d more", length(cols) - 5) else "", "): ",
    sframe_and_list(parts), ". ",
    "Analyses treat each value outside the codebook as missing. ",
    "See attr(responses, \"sframe_problems\") for the values and rows.")
}

# The shared cleaning rule: every value the codebook does not
# accept is missing, for scoring, descriptives, frequency, crosstab,
# Fisher, every test and export alike. Returns the cleaned column, with the
# number of values set aside in attr "n_invalid". A column with no rule is
# returned as it came. A coded column left as text by a stray value (a
# label typed among numeric codes) becomes numbers once that value is gone.
sframe_clean_column <- function(x, column, instrument = .sframe_text_label_env$instrument,
                                rule = NULL) {
  if (is.null(rule)) {
    if (is.null(instrument) || !inherits(instrument, "sframe")) return(x)
    rule <- sframe_column_rules(instrument)[[as.character(column)[1]]]
  }
  if (is.null(rule)) return(x)
  if (is.factor(x)) x <- as.character(x)
  if (is.character(x)) x[!is.na(x)] <- trimws(x[!is.na(x)])
  kinds <- sframe_value_problems(x, rule)
  bad <- !is.na(kinds)
  if (any(bad)) x[bad] <- NA
  numeric_rule <- identical(rule$kind, "range") || sframe_codes_are_numbers(rule$codes)
  if (is.character(x) && numeric_rule) {
    x[!is.na(x) & (x == "NA" | sframe_is_blank(x))] <- NA
    num <- suppressWarnings(as.numeric(x))
    if (!any(!is.na(x) & is.na(num))) x <- num
  }
  attr(x, "n_invalid") <- sum(bad)
  x
}

# Every coded column of a data frame cleaned by sframe_clean_column(), with
# the count per column in attr "n_invalid" (a named integer vector, columns
# with none left out).
sframe_clean_data <- function(data, instrument = .sframe_text_label_env$instrument,
                              columns = names(data)) {
  if (!is.data.frame(data) || is.null(instrument) || !inherits(instrument, "sframe")) return(data)
  rules <- sframe_column_rules(instrument)
  counts <- integer(0)
  keep_attrs <- attributes(data)[setdiff(names(attributes(data)), c("names", "row.names", "class"))]
  for (col in intersect(intersect(columns, names(rules)), names(data))) {
    cleaned <- sframe_clean_column(data[[col]], col, rule = rules[[col]])
    n <- attr(cleaned, "n_invalid") %||% 0L
    attr(cleaned, "n_invalid") <- NULL
    data[[col]] <- cleaned
    if (n > 0) counts[[col]] <- n
  }
  for (a in names(keep_attrs)) attr(data, a) <- keep_attrs[[a]]
  attr(data, "n_invalid") <- counts
  data
}

# The table-note sentence for values set aside by the cleaning rule, or ""
# when there were none.
sframe_invalid_note <- function(n) {
  n <- sum(n %||% 0L)
  if (n <= 0) return("")
  sprintf("%s outside the declared codes or limits %s treated as missing.",
          sframe_count_noun(n, "value"), if (n == 1) "was" else "were")
}

# The quality question's second table: each value the codebook does not
# accept, with its rows, or NULL when there is none.
sframe_problems_supplement <- function(result) {
  qr <- sframe_runtime(result, "report")
  pr <- if (!is.null(qr)) qr$problems else NULL
  if (!is.data.frame(pr) || !nrow(pr)) return(NULL)
  out <- data.frame(Column = pr$column, Value = pr$value, Problem = pr$description,
                    n = pr$count, Rows = pr$rows, stringsAsFactors = FALSE)
  attr(out, "sframe_format") <- list(verbatim = c("Column", "Value", "Rows"))
  list(
    table = out,
    caption = "Values the instrument does not accept",
    note = paste("Spaces around a code were trimmed when the responses were read. Every other",
                 "value listed is treated as missing in every analysis, as score_scales() treats it."))
}
