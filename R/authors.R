# R/authors.R
#
# An instrument's authors: names, as before, or entries with a name, an
# optional ORCID iD and an optional affiliation. A plain name stays a plain
# text, so a file written before ORCID iDs existed reads and hashes as it
# did. The iD is checked by its pattern and its check digit (ISO 7064 MOD
# 11-2, as ORCID describes it), never by looking it up.

#' An author with an optional ORCID iD
#'
#' An entry for `sframe_instrument(authors = )` or `instrument$meta$authors`
#' that carries an author's ORCID iD and affiliation beside the name. The
#' pre-analysis plan, the registration answers and the report print the iD
#' as a link. Plain names still work: a list may mix the 2.
#'
#' @param name Character. The author's name as it should be printed.
#' @param orcid Character or `NULL`. The ORCID iD, as `0000-0002-1825-0097`
#'   or as its `https://orcid.org/` link. It is checked by its check digit.
#' @param affiliation Character or `NULL`. The author's institution.
#' @return A named list with `name` and, when given, `orcid` and
#'   `affiliation`.
#' @export
#' @family Design functions
#' @examples
#' sframe_author("Josiah Carberry", orcid = "0000-0002-1825-0097",
#'               affiliation = "Brown University")
#' ins <- sframe_instrument("Demo", authors = list(
#'   sframe_author("Josiah Carberry", orcid = "0000-0002-1825-0097"),
#'   "Second Author"))
sframe_author <- function(name, orcid = NULL, affiliation = NULL) {
  if (!is.character(name) || length(name) != 1 || is.na(name) || !nzchar(trimws(name))) {
    rlang::abort("`name` must be 1 text, the author's name.")
  }
  out <- list(name = trimws(name))
  if (!is.null(orcid)) {
    id <- sframe_orcid_id(orcid)
    if (is.na(id)) {
      rlang::abort(sprintf(paste("`orcid` '%s' is not an ORCID iD. An iD is 16 digits in 4 groups,",
                                 "such as 0000-0002-1825-0097, and its last character is a check digit."),
                           paste(orcid, collapse = " ")))
    }
    out$orcid <- id
  }
  if (!is.null(affiliation)) {
    if (!is.character(affiliation) || length(affiliation) != 1 || !nzchar(trimws(affiliation))) {
      rlang::abort("`affiliation` must be 1 text.")
    }
    out$affiliation <- trimws(affiliation)
  }
  out
}

# The 16-character iD from an iD or its link, or NA when it is not one.
sframe_orcid_id <- function(x) {
  if (!is.character(x) || length(x) != 1 || is.na(x)) return(NA_character_)
  x <- sub("^https?://(www\\.)?orcid\\.org/", "", trimws(x))
  if (!grepl("^[0-9]{4}-[0-9]{4}-[0-9]{4}-[0-9]{3}[0-9X]$", x)) return(NA_character_)
  d <- strsplit(gsub("-", "", x), "")[[1]]
  total <- 0
  for (ch in d[1:15]) total <- (total + as.integer(ch)) * 2
  check <- (12 - total %% 11) %% 11
  want <- if (check == 10) "X" else as.character(check)
  if (identical(d[16], want)) x else NA_character_
}

# Each author as list(name, orcid, affiliation), from a text, a character
# vector or a list mixing names and entries. Blank names are dropped.
sframe_author_list <- function(authors) {
  if (is.null(authors) || !length(authors)) return(list())
  if (is.character(authors)) authors <- as.list(authors)
  if (is.list(authors) && "name" %in% names(authors)) authors <- list(authors)
  out <- lapply(authors, function(a) {
    if (is.character(a) && length(a) == 1) return(list(name = a, orcid = NULL, affiliation = NULL))
    if (is.list(a)) {
      return(list(name = as.character(a$name %||% "")[1],
                  orcid = if (!is.null(a$orcid)) as.character(a$orcid)[1],
                  affiliation = if (!is.null(a$affiliation)) as.character(a$affiliation)[1]))
    }
    list(name = paste(as.character(unlist(a)), collapse = " "), orcid = NULL, affiliation = NULL)
  })
  Filter(function(a) !is.na(a$name) && nzchar(trimws(a$name)), out)
}

# The authors' names only, as every place that printed them before wants.
sframe_author_names <- function(authors) {
  vapply(sframe_author_list(authors), function(a) a$name, character(1))
}

# Names with the iD as a link, for the plan and the registration answers:
# "Name (https://orcid.org/0000-...)", or the name alone.
sframe_author_lines <- function(authors) {
  vapply(sframe_author_list(authors), function(a) {
    paste0(a$name,
           if (!is.null(a$affiliation)) paste0(", ", a$affiliation),
           if (!is.null(a$orcid)) paste0(" (ORCID: https://orcid.org/", a$orcid, ")"))
  }, character(1))
}

# The authors as read from JSON: a list of names stays a character vector,
# as before; a list holding an entry keeps each entry as a list.
sframe_restore_authors <- function(authors) {
  if (is.null(authors)) return(NULL)
  if (!is.list(authors) || all(vapply(authors, function(a) !is.list(a), logical(1)))) {
    return(sframe_as_vector(authors, "character"))
  }
  lapply(authors, function(a) {
    if (!is.list(a)) return(as.character(a))
    lapply(a, function(v) as.character(unlist(v))[1])
  })
}

# What validate_sframe() says of the authors.
sframe_author_problems <- function(authors) {
  if (is.null(authors) || is.character(authors)) return(character(0))
  if (!is.list(authors)) return("`meta$authors` must be names, or a list of names and sframe_author() entries.")
  problems <- character(0)
  for (k in seq_along(authors)) {
    a <- authors[[k]]
    if (is.character(a) && length(a) == 1) next
    if (!is.list(a) || is.null(names(a))) {
      problems <- c(problems, sprintf("Author %d must be a name or an sframe_author() entry.", k)); next
    }
    extra <- setdiff(names(a), c("name", "orcid", "affiliation"))
    if (length(extra)) {
      problems <- c(problems, sprintf("Author %d has unknown %s: %s. An entry holds name, orcid and affiliation.",
                                      k, sframe_plural(length(extra), "field"), paste(extra, collapse = ", ")))
    }
    nm <- a$name
    if (!is.character(nm) || length(nm) != 1 || is.na(nm) || !nzchar(trimws(nm))) {
      problems <- c(problems, sprintf("Author %d needs a name.", k))
    }
    if (!is.null(a$orcid) && (!is.character(a$orcid) || length(a$orcid) != 1 ||
                              !identical(sframe_orcid_id(a$orcid), a$orcid))) {
      problems <- c(problems, sprintf(paste("Author %d's ORCID iD '%s' is not valid. Write the 16 digits",
                                            "in 4 groups, such as 0000-0002-1825-0097; the last is a check digit."),
                                      k, paste(a$orcid, collapse = " ")))
    }
    if (!is.null(a$affiliation) && (!is.character(a$affiliation) || length(a$affiliation) != 1 ||
                                    !nzchar(trimws(a$affiliation)))) {
      problems <- c(problems, sprintf("Author %d's affiliation must be 1 text.", k))
    }
  }
  problems
}
