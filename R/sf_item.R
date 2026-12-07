# sf_item.R

# The 15 item types, named once so the constructor and validate_sframe()
# agree. The enum used to live in the constructor's formals alone, so a type
# replaced after construction revalidated clean.
sframe_item_types <- c(
  "likert", "single_choice", "multiple_choice",
  "numeric", "text", "textarea", "date",
  "matrix", "slider", "ranking", "rating",
  "pairwise_comparison", "criteria_weight",
  "section_break", "text_block"
)

# Item types that answer from a declared choice set.
sframe_choice_item_types <- c("likert", "single_choice", "multiple_choice",
                              "ranking", "matrix")

# What each type has to carry beyond its id, label and type. The constructor
# checks some of this on the way in; this runs again at validation, where a
# mutated item used to pass with reversed slider bounds or no rows at all.
sframe_item_config_problems <- function(item) {
  out <- character(0)
  keep <- function(...) out <<- c(out, paste0(...))
  id <- as.character(item$id %||% "(unnamed)")[1]
  type <- as.character(item$type %||% "")[1]
  if (!type %in% sframe_item_types) {
    keep("Item '", id, "' has the unknown type '", type, "'. The types are: ",
         paste(sframe_item_types, collapse = ", "), ".")
    return(out)
  }
  for (flag in c("required", "reverse")) {
    value <- item[[flag]]
    if (!is.null(value) && !is.logical(value)) {
      keep("Item '", id, "'s `", flag, "` is ", class(value)[1],
           ", and has to be TRUE or FALSE. A string there reads as FALSE.")
    }
  }
  if (type %in% sframe_choice_item_types) {
    cs <- as.character(item$choice_set %||% "")[1]
    if (!nzchar(cs) || is.na(cs)) {
      keep("Item '", id, "' is of type '", type,
           "', which answers from a choice set, and names none.")
    }
  }
  if (identical(type, "matrix")) {
    rows <- as.character(item$matrix_items %||% character(0))
    rows <- rows[!is.na(rows) & nzchar(trimws(rows))]
    if (length(rows) == 0) {
      keep("Item '", id, "' is a matrix with no rows in `matrix_items`.")
    } else if (anyDuplicated(rows) > 0) {
      keep("Item '", id, "' repeats a matrix row: ",
           paste(unique(rows[duplicated(rows)]), collapse = ", "), ".")
    }
  }
  # Slider and rating settings are optional, and each renderer supplies its
  # own default. What is declared has to make sense. On a numeric question
  # slider_min and slider_max are the lowest and highest accepted answer.
  if (type %in% c("slider", "numeric")) {
    out <- c(out, sframe_value_limit_problems(item$slider_min, item$slider_max,
                                              id, type))
  }
  if (identical(type, "slider")) {
    if (!is.null(item$slider_step)) {
      step <- suppressWarnings(as.numeric(item$slider_step)[1])
      if (is.na(step) || step <= 0) {
        keep("Item '", id, "'s slider step is ", step,
             ", and has to be above 0.")
      }
    }
  }
  if (identical(type, "rating") && !is.null(item$rating_max)) {
    max_rating <- suppressWarnings(as.numeric(item$rating_max)[1])
    if (is.na(max_rating) || max_rating < 1 ||
        max_rating != round(max_rating)) {
      keep("Item '", id, "'s rating maximum is ", max_rating,
           ", and has to be a whole number of 1 or more.")
    }
  }
  if (identical(type, "date")) {
    lo <- item$date_min
    hi <- item$date_max
    if (!is.null(lo) && !is.null(hi)) {
      lo <- suppressWarnings(as.Date(lo))
      hi <- suppressWarnings(as.Date(hi))
      if (is.na(lo) || is.na(hi)) {
        keep("Item '", id, "' has a date bound that is no date.")
      } else if (lo > hi) {
        keep("Item '", id, "'s earliest date ", lo, " is after its latest ",
             hi, ".")
      }
    }
  }
  if (type %in% c("pairwise_comparison", "criteria_weight")) {
    items <- as.character(item$comparison_items %||% character(0))
    blank <- items[is.na(items) | !nzchar(trimws(items))]
    if (length(blank) > 0) {
      keep("Item '", id, "' has a blank entry in `comparison_items`.")
    }
  }
  out
}

# The accepted range of a slider or numeric question. Each limit is optional,
# and a given limit has to be 1 finite number. With both given, the lowest
# has to be below the highest.
sframe_value_limit_problems <- function(lo, hi, id, type) {
  out <- character(0)
  what <- if (identical(type, "slider")) "slider" else "numeric question"
  read_limit <- function(value, name) {
    if (is.null(value)) return(NULL)
    num <- if (is.numeric(value) || is.character(value)) {
      suppressWarnings(as.numeric(value))
    } else NA_real_
    if (length(num) != 1 || !is.finite(num)) {
      out <<- c(out, paste0("Item '", id, "'s `", name, "` is ",
                            paste(format(value), collapse = ", "),
                            ", and has to be 1 number."))
      return(NULL)
    }
    num
  }
  lo_num <- read_limit(lo, "slider_min")
  hi_num <- read_limit(hi, "slider_max")
  if (!is.null(lo_num) && !is.null(hi_num) && lo_num >= hi_num) {
    out <- c(out, paste0("Item '", id, "'s ", what, " runs from ", lo_num,
                         " to ", hi_num,
                         ". The minimum has to be below the maximum."))
  }
  out
}

# A numeric or slider question's accepted range in words: "18 to 99",
# "0 or more", "99 or less", or "" when it declares no limit.
sframe_item_range_text <- function(item) {
  if (!as.character(item$type %||% "")[1] %in% c("numeric", "slider")) return("")
  lo <- sframe_limit_value(item$slider_min)
  hi <- sframe_limit_value(item$slider_max)
  if (!is.null(lo) && !is.null(hi)) return(paste(format(lo), "to", format(hi)))
  if (!is.null(lo)) return(paste(format(lo), "or more"))
  if (!is.null(hi)) return(paste(format(hi), "or less"))
  ""
}

#' Define a survey item
#'
#' Creates a single survey item object for inclusion in an `sframe` instrument.
#' Items are the atomic units of a survey instrument. Every item must have a
#' unique `id` within the instrument it is added to.
#'
#' @param id Character. A unique identifier for this item. Used as the column
#'   name in response data. Must contain only letters, numbers and `_` characters.
#' @param label Character. The question text or content displayed to the
#'   respondent.
#' @param type Character. The response type. One of `"likert"`,
#'   `"single_choice"`, `"multiple_choice"`, `"numeric"`, `"text"`,
#'   `"textarea"`, `"date"`, `"matrix"`, `"slider"`, `"ranking"`, `"rating"`,
#'   `"pairwise_comparison"`, `"criteria_weight"`, `"section_break"` or
#'   `"text_block"`.
#' @param required Logical. Whether the respondent must answer this item.
#'   Defaults to `FALSE`. A `text` or `textarea` answer of only spaces or line
#'   breaks counts as unanswered, on the survey page and in the Shiny module,
#'   and an answer with text in it is stored as typed, spaces included. A
#'   `text` or `textarea` answer, and the text typed for "Other, please
#'   specify", is capped at 50,000 characters on the survey page and in the
#'   Shiny module, because a Google Sheets cell holds no more. A longer paste
#'   is cut in the form, where the respondent sees it, rather than later in
#'   the Sheet.
#' @param choice_set Character or NULL. The `id` of a choice set defined with
#'   [sframe_choice_set()].
#' @param scale_id Character or NULL. The `id` of the scale this item belongs to.
#' @param reverse Logical. Whether this item is reverse-coded within its scale.
#'   Defaults to `FALSE`.
#' @param help Character or NULL. Help text displayed beneath the question.
#' @param placeholder Character or NULL. Placeholder text for text inputs.
#' @param matrix_items Character vector or NULL. Row labels for `"matrix"` type.
#' @param comparison_items Character vector or NULL. The things being compared
#'   or weighted, for `"pairwise_comparison"` and `"criteria_weight"` types.
#'   At least 2 entries, all distinct. A `"saaty"` pairwise item renders
#'   `n(n-1)/2` unordered pair rows, an `"influence"` item renders `n(n-1)`
#'   ordered rows, and a `"criteria_weight"` item renders one numeric input
#'   per entry. An advisory warning is raised above 7 items (`"saaty"`) or 6
#'   (`"influence"`), and above 10 the item is rejected. For a `"saaty"`
#'   item the reason is the consistency ratio: the random index table ends
#'   at 10 criteria (R. W. Saaty, 1987, p. 171), and R. W. Saaty (1987,
#'   p. 172) advises comparing fewer than 10 elements, so that each priority stays
#'   above about 10% and small errors do not change the order.
#' @param comparison_scale Character or NULL. For `"pairwise_comparison"`
#'   only. `"saaty"` (the default) gives the bipolar 1-9 importance scale used
#'   by AHP and ANP, while `"influence"` gives the unipolar 0-4 directed
#'   influence scale used by DEMATEL.
#' @param slider_min Numeric or NULL. The lowest accepted value for a
#'   `"slider"` or `"numeric"` question. A slider starts at this value. On a
#'   numeric question the respondent page refuses a lower answer, and
#'   [sframe_quality_results()] flags one that arrives anyway, for example in
#'   responses collected elsewhere. Either limit may be given alone. The
#'   names keep the slider_ prefix for both types, so files written earlier
#'   read the same.
#' @param slider_max Numeric or NULL. The highest accepted value for a
#'   `"slider"` or `"numeric"` question, enforced in the same way. When both
#'   limits are given, `slider_min` has to be below `slider_max`.
#' @param slider_step Numeric or NULL. Step size for `"slider"` type.
#' @param rating_max Integer or NULL. Maximum rating for `"rating"` type.
#' @param rating_icon Character or NULL. Icon type: `"star"` or `"heart"`.
#' @param date_min Character or Date or NULL. Earliest selectable date for
#'   `"date"` type, as `"YYYY-MM-DD"`.
#' @param date_max Character or Date or NULL. Latest selectable date for
#'   `"date"` type, as `"YYYY-MM-DD"`.
#' @param section_intro Character or NULL. Intro text for `"section_break"` type.
#' @param page Integer or NULL. Page number for multi-page surveys.
#'
#' @return An object of class `sf_item` (a named list).
#' @usage
#' sframe_item(
#'   id,
#'   label,
#'   type = c("likert", "single_choice", "multiple_choice", "numeric",
#'     "text", "textarea", "date", "matrix", "slider", "ranking", "rating",
#'     "pairwise_comparison", "criteria_weight", "section_break",
#'     "text_block"),
#'   required = FALSE,
#'   choice_set = NULL,
#'   scale_id = NULL,
#'   reverse = FALSE,
#'   help = NULL,
#'   placeholder = NULL,
#'   matrix_items = NULL,
#'   comparison_items = NULL,
#'   comparison_scale = NULL,
#'   slider_min = NULL,
#'   slider_max = NULL,
#'   slider_step = NULL,
#'   rating_max = NULL,
#'   rating_icon = NULL,
#'   date_min = NULL,
#'   date_max = NULL,
#'   section_intro = NULL,
#'   page = NULL
#' )
#' @export
#' @seealso [sframe_instrument()], [sframe_choice_set()], [sframe_scale()]
#'
#' @examples
#' item <- sframe_item(
#'   id = "sat_overall", label = "Overall, how satisfied are you?",
#'   type = "likert", required = TRUE, choice_set = "agree5",
#'   scale_id = "satisfaction"
#' )
#'
#' sec <- sframe_item("sec_1", "Demographic Information", type = "section_break",
#'                    section_intro = "Please answer the following questions.")
#' item
#' sec
#' @family Design functions
sframe_item <- function(
    id,
    label,
    type          = c("likert", "single_choice", "multiple_choice",
                      "numeric", "text", "textarea", "date",
                      "matrix", "slider", "ranking", "rating",
                      "pairwise_comparison", "criteria_weight",
                      "section_break", "text_block"),
    required      = FALSE,
    choice_set    = NULL,
    scale_id      = NULL,
    reverse       = FALSE,
    help          = NULL,
    placeholder   = NULL,
    matrix_items  = NULL,
    comparison_items  = NULL,
    comparison_scale  = NULL,
    slider_min    = NULL,
    slider_max    = NULL,
    slider_step   = NULL,
    rating_max    = NULL,
    rating_icon   = NULL,
    date_min      = NULL,
    date_max      = NULL,
    section_intro = NULL,
    page          = NULL
) {
  type <- rlang::arg_match(type)
  date_min <- sframe_check_date_bound(date_min, "date_min")
  date_max <- sframe_check_date_bound(date_max, "date_max")
  if (!is.null(date_min) && !is.null(date_max) &&
      as.Date(date_min, format = "%Y-%m-%d") >
      as.Date(date_max, format = "%Y-%m-%d")) {
    rlang::abort("`date_min` must not be later than `date_max`.",
                 class = c("sframe_validation_error", "sframe_error"))
  }
  if (type %in% c("slider", "numeric")) {
    problems <- sframe_value_limit_problems(slider_min, slider_max, id, type)
    if (length(problems)) {
      rlang::abort(problems[1],
                   class = c("sframe_validation_error", "sframe_error"))
    }
  }
  comparison_scale <- sframe_check_comparison_scale(comparison_scale, type)
  comparison_items <- sframe_check_comparison_items(
    comparison_items, comparison_scale, type, id
  )

  structure(
    list(
      id = id,
      label = label,
      type = type,
      required = required,
      choice_set = choice_set,
      scale_id = scale_id,
      reverse = reverse,
      help = help,
      placeholder = placeholder,
      matrix_items = matrix_items,
      comparison_items = comparison_items,
      comparison_scale = comparison_scale,
      slider_min = slider_min,
      slider_max = slider_max,
      slider_step = slider_step,
      rating_max = rating_max,
      rating_icon = rating_icon,
      date_min = date_min,
      date_max = date_max,
      section_intro = section_intro,
      page = page
    ),
    class = "sf_item"
  )
}

# Normalise a date bound to a "YYYY-MM-DD" string, or abort with a typed
# validation error when the value cannot be read as a date.
sframe_check_date_bound <- function(value, arg) {
  if (is.null(value)) return(NULL)
  # A bare as.Date(value) guesses the format and silently misparses an
  # ambiguous or wrong-order string (e.g. "01/02/2024" becomes the year-1
  # date "1-02-20" rather than an error), so the bound is only ever accepted
  # if it matches "YYYY-MM-DD" exactly.
  parsed <- tryCatch(as.Date(as.character(value), format = "%Y-%m-%d"),
                     error = function(e) NA)
  if (length(parsed) != 1 || is.na(parsed)) {
    rlang::abort(
      sprintf("`%s` must be a single date in YYYY-MM-DD form.", arg),
      class = c("sframe_validation_error", "sframe_error")
    )
  }
  as.character(parsed)
}

# The comparison scale only means something for a pairwise item. It is
# defaulted rather than declared through arg_match() in the signature so that
# every other item type keeps a NULL field instead of inheriting "saaty".
sframe_check_comparison_scale <- function(value, type) {
  if (!identical(type, "pairwise_comparison")) {
    if (!is.null(value)) {
      rlang::abort(
        "`comparison_scale` applies only to `type = \"pairwise_comparison\"`.",
        class = c("sframe_validation_error", "sframe_error")
      )
    }
    return(NULL)
  }
  if (is.null(value)) return("saaty")
  value <- as.character(value)
  if (length(value) != 1 || !value %in% c("saaty", "influence")) {
    rlang::abort(
      "`comparison_scale` must be either \"saaty\" or \"influence\".",
      class = c("sframe_validation_error", "sframe_error")
    )
  }
  value
}

# Size limits come from respondent burden, not from the maths: a saaty item
# renders n(n-1)/2 rows and an influence item n(n-1), so 10 items is 45 or 90
# comparison rows. The Saaty random index also stops at n = 10, past which no
# consistency ratio can be computed at all.
# The most comparison items a pairwise or criteria-weight item may declare,
# and why. The random index ends at 10 criteria (R. W. Saaty, 1987, p. 171),
# so a consistency ratio cannot be computed past 10, and R. W. Saaty (1987, p. 172)
# advises comparing fewer than 10 elements so that each priority stays above
# about 10% and small errors do not change the order. The same text is in
# SurveyBuilder (CRIT_MAX_WHY), Studio's Check screen and the plan document.
sframe_comparison_max <- 10L

sframe_ahp_limit_reason <- function() {
  paste0("The consistency ratio cannot be computed past 10 criteria, because ",
         "the random index table ends at 10 (R. W. Saaty, 1987, p. 171), and ",
         "R. W. Saaty (1987, p. 172) advises comparing fewer than 10 elements, so ",
         "that each priority stays above about 10% and small errors in the ",
         "judgements do not change the order.")
}

sframe_comparison_limit_message <- function(id, n, type, scale = NULL) {
  saaty <- identical(type, "pairwise_comparison") &&
    !identical(scale %||% "saaty", "influence")
  paste0("Item '", id, "' declares ", n, " `comparison_items`. The maximum is ",
         sframe_comparison_max, ".",
         if (saaty) paste0(" ", sframe_ahp_limit_reason(),
                           " Group the criteria under fewer headings, or drop some.")
         else " Each added item lengthens the comparison for every respondent.")
}

sframe_check_comparison_items <- function(items, scale, type, id = "") {
  comparison_types <- c("pairwise_comparison", "criteria_weight")
  if (!type %in% comparison_types) {
    if (!is.null(items)) {
      rlang::abort(
        paste0("`comparison_items` applies only to items of type ",
               "\"pairwise_comparison\" or \"criteria_weight\"."),
        class = c("sframe_validation_error", "sframe_error")
      )
    }
    return(NULL)
  }
  items <- as.character(items %||% character(0))
  if (length(items) < 2) {
    rlang::abort(
      sprintf("Item '%s' of type \"%s\" needs at least 2 `comparison_items`.",
              id, type),
      class = c("sframe_validation_error", "sframe_error")
    )
  }
  if (anyDuplicated(items) > 0) {
    rlang::abort(
      sprintf("Item '%s' has duplicated `comparison_items`: %s.", id,
              paste(unique(items[duplicated(items)]), collapse = ", ")),
      class = c("sframe_validation_error", "sframe_error")
    )
  }
  if (any(!nzchar(trimws(items)))) {
    rlang::abort(
      sprintf("Item '%s' has an empty `comparison_items` entry.", id),
      class = c("sframe_validation_error", "sframe_error")
    )
  }
  if (length(items) > 10) {
    rlang::abort(
      sframe_comparison_limit_message(id, length(items), type, scale),
      class = c("sframe_validation_error", "sframe_error")
    )
  }
  limit <- if (identical(scale, "influence")) 6L else 7L
  if (identical(type, "pairwise_comparison") && length(items) > limit) {
    rows <- if (identical(scale, "influence")) {
      length(items) * (length(items) - 1)
    } else {
      length(items) * (length(items) - 1) / 2
    }
    sframe_warn_design(
      sprintf(paste0("Item '%s' declares %d `comparison_items`, which renders ",
                     "%d comparison rows. Above %d items respondent fatigue ",
                     "and inconsistent judgements rise sharply."),
              id, length(items), rows, limit),
      item_id = id
    )
  }
  items
}
