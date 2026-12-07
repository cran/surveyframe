# R/results_record.R
#
# The results record, the manifest and the provenance block. A report in any
# format is a presentation of the plan results, and a Word or Quarto copy is
# meant to be edited. What a reviewer verifies is the results, so every
# render_report() writes beside its output:
#   <name>_results.json   the plan results as canonical JSON, with no
#                         timestamp, so the same instrument and responses give
#                         the same bytes and the same sha256
#   <name>_manifest.json  the sha256 of the instrument content, the responses,
#                         the results record and the output as generated, with
#                         the surveyframe version and the time. The field names
#                         follow the SSR 6.0 hash manifest (Table 2), so the
#                         0.6 bundle functions can read it unchanged.
# The provenance block states the same hashes inside the report.

# Fields of a result that hold a drawing for this session only, never numbers.
sframe_record_drop <- c("plot", "plots", "diagnostic_plots")

sframe_record_plain <- function(x) {
  if (inherits(x, c("gg", "ggplot", "ggplot2::ggplot", "grob", "gtable", "recordedplot"))) {
    return(NULL)
  }
  if (is.data.frame(x)) {
    x[] <- lapply(x, function(col) if (is.factor(col)) as.character(col) else col)
    return(x)
  }
  if (is.factor(x)) return(as.character(x))
  if (is.list(x)) {
    x <- sframe_plain(x)
    if (!is.null(names(x))) x <- x[!names(x) %in% sframe_record_drop]
    x <- lapply(x, sframe_record_plain)
    x <- x[!vapply(x, is.null, logical(1))]
  }
  x
}

# The results record as a JSON string: canonical (keys sorted, compact,
# full precision), so its sha256 is a fingerprint of the numbers.
sframe_results_record_json <- function(results, instrument, seed, style = NULL, data = NULL) {
  # Each block with whether it is exploratory.
  blocks <- if (is.list(results)) {
    lapply(unclass(results), function(r) {
      b <- sframe_record_plain(r)
      if (is.list(b)) b$exploratory <- sframe_result_exploratory(r)
      b
    })
  } else list()
  names(blocks) <- NULL
  record <- list(
    record = "surveyframe results record",
    record_version = 1L,
    instrument_hash = sframe_hex(sframe_hash_value(instrument)),
    instrument_version = as.character(instrument$meta$version %||% ""),
    analysis_seed = as.character(seed),
    results = blocks
  )
  # The citation style the report formats its references in: its name and
  # the sha256 of the file used.
  if (!is.null(style)) record$citation_style <- list(name = style$name, sha256 = style$sha256)
  # The report's other numbers (data quality, missing data, descriptives and
  # reliability), so a changed response is caught there too, not only in the
  # plan's results. Absent without data, and in records written before.
  if (!is.null(data)) record$report_numbers <- sframe_report_numbers(data, instrument)
  # An empty list would serialise as {} after canonicalisation, so the result
  # list is kept an array.
  payload <- sframe_canonical_payload(record[setdiff(names(record), "results")])
  payload$results <- lapply(blocks, sframe_canonical_payload)
  payload <- payload[sframe_key_order(names(payload))]
  json <- jsonlite::toJSON(payload, auto_unbox = TRUE, pretty = FALSE, null = "null",
                           na = "null", digits = NA)
  sub("\"results\":\\{\\}", "\"results\":[]", as.character(json))
}

# A digest as a plain 64-character string: openssl keeps its hash class on
# as.character(), which jsonlite cannot write.
sframe_hex <- function(h) {
  h <- unclass(h)
  if (is.raw(h)) paste(as.character(h), collapse = "") else as.vector(as.character(h))
}

sframe_sha256_text <- function(text) {
  sframe_hex(openssl::sha256(charToRaw(enc2utf8(text))))
}

# Text written byte for byte, with no newline added, so the file's sha256 is
# the sha256 of the text.
sframe_write_text <- function(text, path) {
  writeBin(charToRaw(enc2utf8(text)), path)
  invisible(path)
}

sframe_sha256_file <- function(path) {
  con <- file(path, open = "rb")
  on.exit(close(con), add = TRUE)
  sframe_hex(openssl::sha256(con))
}

# The sha256 of responses held in memory. A data frame has no file to hash, so
# each column is written with its name, its type and every value in a form
# that keeps the type and full precision: a double as the 17
# significant digits that read back to it, NA, NaN, Inf and -Inf by name, a
# date as ISO 8601, a POSIXct as its seconds since 1970 in UTC, so the same
# instant hashes alike in any time zone, and a factor with its levels. JSON's
# 15 digits hashed 0.3 and 0.1 + 0.2 alike, null stood for NA, NaN and Inf,
# and a time was written in the session's zone.
sframe_responses_sha256 <- function(data) {
  if (is.null(data)) return(NA_character_)
  # The responses as supplied, with any respondents the plan excludes: the
  # hash names the data a reader holds, not the screened rows.
  data <- sframe_unscreened(data)
  df <- as.data.frame(data, stringsAsFactors = FALSE)
  num <- function(x) {
    out <- sprintf("%.17g", x)
    out[is.na(x)] <- "NA"
    out[is.nan(x)] <- "NaN"
    out[x %in% Inf] <- "Inf"
    out[x %in% -Inf] <- "-Inf"
    out
  }
  cols <- lapply(names(df), function(nm) {
    x <- df[[nm]]
    if (inherits(x, "POSIXlt")) x <- as.POSIXct(x)
    type <- class(x)[1]
    values <- if (inherits(x, "POSIXct")) {
      num(as.numeric(x))
    } else if (inherits(x, "Date")) {
      ifelse(is.na(x), NA_character_, format(x, "%Y-%m-%d"))
    } else if (is.factor(x)) {
      as.character(x)
    } else if (is.double(x)) {
      num(x)
    } else if (is.integer(x) || is.logical(x)) {
      ifelse(is.na(x), "NA", as.character(x))
    } else if (is.character(x)) {
      x
    } else {
      vapply(x, function(v) paste(format(v), collapse = " "), "")
    }
    col <- list(name = nm, type = type, values = I(unname(values)))
    if (is.factor(x)) col$levels <- I(levels(x))
    col
  })
  json <- jsonlite::toJSON(cols, auto_unbox = TRUE, na = "null", null = "null")
  sframe_sha256_text(as.character(json))
}

# The file names beside a report: report.html gives report_results.json and
# report_manifest.json.
sframe_record_paths <- function(dest) {
  stem <- sub("\\.[^./\\\\]+$", "", dest)
  list(results = paste0(stem, "_results.json"),
       manifest = paste0(stem, "_manifest.json"))
}

# How the instrument's hash was checked, in words.
sframe_instrument_verification <- function(instrument) {
  v <- attr(instrument, "sframe_verified")
  if (isTRUE(v)) return("verified by read_sframe()")
  if (identical(v, FALSE)) return("not verified: read with verify = FALSE")
  "not read from a .sframe file in this session"
}

# The provenance block, 1 table for both engines.
sframe_report_provenance <- function(instrument, data, record_sha) {
  n_amend <- length(instrument$amendments %||% list())
  data.frame(
    Field = c("Questionnaire hash", "Questionnaire check", "Amendments recorded",
              "Responses sha256", "Results record sha256", "surveyframe"),
    Value = c(
      sframe_hex(sframe_hash_value(instrument)),
      sframe_instrument_verification(instrument),
      as.character(n_amend),
      if (is.null(data)) "no responses supplied" else sframe_responses_sha256(data),
      record_sha,
      as.character(utils::packageVersion("surveyframe"))
    ),
    stringsAsFactors = FALSE
  )
}

# Write the manifest for an output file, its results record beside it.
sframe_write_manifest <- function(dest, instrument, data, record_path, extra = list(),
                                  rendering = NULL) {
  if (!file.exists(dest) || !file.exists(record_path)) return(invisible(NULL))
  # The source file's record sits on the responses as supplied.
  data <- sframe_unscreened(data)
  paths <- sframe_record_paths(dest)
  obj <- function(id, type, file, hash, ...) {
    c(list(object_id = id, object_type = type, file_name = file,
           hash_algorithm = "SHA-256", hash_value = hash), list(...))
  }
  objects <- list(
    obj("instrument", "sframe_instrument", "", sframe_hex(sframe_hash_value(instrument)),
        hash_of = "the instrument content, as read_sframe() verifies it",
        version = as.character(instrument$meta$version %||% ""))
  )
  if (!is.null(data)) {
    objects <- c(objects, list(obj("responses", "responses", "",
                                   sframe_responses_sha256(data),
                                   hash_of = "the responses by column, each with its type and every value in full")))
    # The raw export the responses were read from, when read_responses()
    # read them from a file: a reader can check the file they hold.
    src <- attr(data, "sframe_source_file")
    if (is.list(src) && length(src$sha256) == 1 && nzchar(src$sha256)) {
      objects <- c(objects, list(obj("responses_file", "responses_export", as.character(src$file %||% ""),
                                     src$sha256, hash_of = "the response file as exported, byte for byte")))
    }
  }
  objects <- c(objects, list(
    obj("results", "results_record", basename(record_path), sframe_sha256_file(record_path)),
    obj("report", paste0("report_", tolower(tools::file_ext(dest))), basename(dest),
        sframe_sha256_file(dest), hash_of = "the output as surveyframe generated it")
  ), extra)
  manifest <- list(
    manifest_version = 1L,
    study_id = as.character(instrument$meta$id %||% instrument$meta$title %||% ""),
    created_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    software = paste0("R ", getRversion(), " and surveyframe ",
                      utils::packageVersion("surveyframe")),
    objects = objects
  )
  # Which engine wrote the report and what converted it, kept out of the
  # results record so the record is the same whichever engine ran.
  if (!is.null(rendering)) manifest$rendering <- Filter(Negate(is.null), rendering)
  writeLines(jsonlite::toJSON(manifest, auto_unbox = TRUE, pretty = TRUE, null = "null",
                              digits = NA),
             paths$manifest, useBytes = TRUE)
  invisible(paths$manifest)
}

# The citation styles bundled in inst/csl, by the name render_report(csl = )
# takes.
sframe_csl_styles <- c(
  apa = "apa.csl",
  "chicago-author-date" = "chicago-author-date.csl",
  harvard = "harvard-cite-them-right.csl",
  ieee = "ieee.csl",
  mla = "modern-language-association.csl"
)

# A style name or a path to a .csl file, as a list of name, path and sha256.
# Unknown names stop with the list of the 5. A style is never fetched.
sframe_resolve_csl <- function(csl = NULL) {
  csl <- csl %||% "apa"
  if (!is.character(csl) || length(csl) != 1 || is.na(csl) || !nzchar(csl)) {
    rlang::abort("`csl` must be a style name or the path to a .csl file.", class = "sframe_error")
  }
  names_list <- paste0("\"", names(sframe_csl_styles), "\"", collapse = ", ")
  if (csl %in% names(sframe_csl_styles)) {
    path <- system.file("csl", sframe_csl_styles[[csl]], package = "surveyframe")
    name <- csl
  } else if (file.exists(csl) && !dir.exists(csl)) {
    path <- normalizePath(csl)
    name <- sub("\\.csl$", "", basename(path), ignore.case = TRUE)
  } else {
    rlang::abort(paste0("The citation style '", csl, "' is neither a bundled style nor a ",
                        ".csl file that exists. Use one of ", names_list,
                        ", or the path to a .csl file."), class = "sframe_error")
  }
  list(name = name, path = path, sha256 = sframe_sha256_file(path))
}

sframe_style_manifest_object <- function(style, file_name = "") {
  list(object_id = "citation_style", object_type = "csl_style", file_name = file_name,
       hash_algorithm = "SHA-256", hash_value = style$sha256, name = style$name)
}



# The numbers a report prints outside the plan's results, as plain lists.
sframe_report_numbers <- function(data, instrument) {
  plain_table <- function(df, drop = character(0)) {
    if (!is.data.frame(df)) return(NULL)
    df <- df[setdiff(names(df), drop)]
    lapply(df, function(v) if (is.factor(v)) as.character(v) else v)
  }
  q <- tryCatch(sframe_report_quality(data, instrument), error = function(e) NULL)
  m <- tryCatch(sframe_missing_data_results(data, instrument), error = function(e) NULL)
  ids <- intersect(vapply(instrument$items %||% list(), function(i) as.character(i$id), character(1)),
                   colnames(data))
  d <- tryCatch(sframe_descriptives_results(data, variables = ids)$table, error = function(e) NULL)
  r <- if (length(instrument$scales %||% list())) {
    tryCatch(sframe_reliability_results(data, instrument), error = function(e) NULL)
  }
  list(
    quality = if (!is.null(q)) q$summary[intersect(c("n_respondents", "n_items", "n_flagged", "flag_rate"),
                                                  names(q$summary))],
    missing = if (!is.null(m)) plain_table(m$item_missing, "missing_pct"),
    descriptives = plain_table(d),
    reliability = if (length(r)) lapply(unname(r), function(s)
      list(scale = s$scale_id, n = s$n, alpha = s$alpha, omega = s$omega_t)))
}
