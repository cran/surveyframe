# R/registration.R
#
# Registration answers: the instrument's study, plan and preregistration
# fields written as answers to 1 registry's questions, ready to paste into
# its form. The .sframe stays registry-neutral; each registry is a profile in
# inst/extdata/registries.json, mapping its questions onto neutral concepts:
# the preregistration fields (R/study.R) and concepts derived from the file
# (measured variables, indices, models, inference criteria, exclusions,
# missing-data rules). A profile records the template version and the date
# it was checked against the live form.

#' Answers for a registry's preregistration form
#'
#' Writes the instrument's study, analysis plan and preregistration fields
#' as answers to a registry's questions, in the registry's own order, so
#' each can be pasted into the form. The `.sframe` file stays the same
#' whichever registry is chosen: the registry is only a way of arranging
#' the answers.
#'
#' * `"generic"`: every field, under surveyframe's own headings, for any
#'   registry or an ethics application.
#' * `"osf"`: the 29 questions of the OSF Preregistration template (6 of them
#'   metadata), in its sections. Questions OSF answers with a choice (study type, foreknowledge
#'   of the data, causal interpretation, blinding) show the instrument's text
#'   to choose by.
#' * `"aspredicted"`: AsPredicted's 8 questions and its title.
#'
#' Answers the file can give are built from it: the hypotheses from the plan
#' research questions, the measured variables from the items, the indices from the
#' scales, the statistical models from the plan and the models, the
#' inference criteria from each research question's significance level and decision
#' rule, and exclusions from the attention checks. A question the file
#' cannot answer reads "Not specified", with where to add it. The
#' instrument's SHA-256 hash is at the top, and surveyframe and R are cited
#' with a reference list at the end.
#'
#' @param instrument An `sframe_instrument` object.
#' @param registry `"generic"` (the default), `"osf"` or `"aspredicted"`.
#' @param output_file Character or `NULL`. Where to write the answers. With
#'   `NULL` nothing is written and the answers are returned.
#' @param format `"docx"` (the default), `"md"`, `"html"` or `"pdf"`, used
#'   when `output_file` is given. Word and PDF need Quarto.
#' @return With `output_file = NULL`, a data frame with 1 row per question:
#'   `section`, `question`, `asks` and `answer`. Otherwise the path to the
#'   file written, invisibly.
#' @export
#' @family Report functions
#' @examples
#' ins <- sframe_demo("first_survey")$instrument
#' ans <- sframe_registration_answers(ins, "aspredicted")
#' ans[, c("question", "answer")]
#' out <- sframe_registration_answers(ins, "osf",
#'                                    output_file = tempfile(fileext = ".md"),
#'                                    format = "md")
sframe_registration_answers <- function(instrument,
                                        registry = c("generic", "osf", "aspredicted"),
                                        output_file = NULL,
                                        format = c("docx", "md", "html", "pdf")) {
  sframe_check_instrument(instrument)
  registry <- rlang::arg_match(registry)
  format <- rlang::arg_match(format)
  prof <- sframe_registry_profiles()[[registry]]
  concepts <- sframe_registration_concepts(instrument)
  rows <- lapply(prof$questions, function(q) {
    keys <- unlist(q$answer %||% list())
    vals <- concepts[keys]
    filled <- Filter(function(v) length(v) && any(nzchar(v)), vals)
    answer <- if (!length(keys)) {
      q$hint %||% "Optional."
    } else if (!length(filled)) {
      sframe_registration_missing(keys[1])
    } else if (length(filled) == 1) {
      paste(filled[[1]], collapse = "\n\n")
    } else {
      paste(vapply(names(filled), function(k) {
        paste0(sframe_registration_concept_label(k), ": ", paste(filled[[k]], collapse = "\n\n"))
      }, character(1)), collapse = "\n\n")
    }
    if (isTRUE(q$choose) && length(filled)) {
      answer <- paste0("The questionnaire says: ", answer)
    }
    data.frame(section = q$section %||% "", question = q$title, asks = q$asks %||% "",
               answer = answer, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  attr(out, "registry") <- prof
  if (is.null(output_file)) return(out)
  res <- sframe_write_registration(instrument, out, prof, output_file, format)
  sframe_next_stage(
    "The registration answers are written.",
    paste("paste each answer into the matching question on the registry's form,",
          "choosing the option that fits where the form offers options, and write",
          "any answer that reads Not specified. Attach the .sframe file and the",
          "pre-analysis plan, so a reader can check the hash."),
    caller = parent.frame())
  res
}

# The registry profiles, read once from registries.json.
sframe_registry_profiles <- function() {
  path <- system.file("extdata", "registries.json", package = "surveyframe")
  if (!nzchar(path)) rlang::abort("registries.json is missing from the surveyframe installation.")
  jsonlite::fromJSON(path, simplifyVector = FALSE)
}

# What a question the file cannot answer says. Where to add it is
# SurveyStudio's and the console message's to say, not the document's.
sframe_registration_missing <- function(key) {
  if (identical(key, "indices")) return("None: the questionnaire has no scales.")
  key <- c(exclusion = "exclusion_rules", missing = "missing_data")[key] %|NA|% key
  "Not specified."
}

sframe_registration_concept_label <- function(key) {
  derived <- c(title = "Title", description = "Description", authors = "Authors",
               hypotheses = "Research questions and hypotheses", sample_size = "Sample size",
               measured_variables = "Measured variables", indices = "Indices",
               models = "Statistical models", inference = "Inference criteria",
               exclusion = "Exclusions", missing = "Missing data",
               instrument_file = "Questionnaire file")
  if (key %in% names(derived)) derived[[key]]
  else if (key %in% names(sframe_prereg_labels)) sframe_prereg_labels[[key]]
  else key
}

# Every neutral concept the profiles can ask for, each a character vector of
# paragraphs, empty when the instrument does not say.
sframe_registration_concepts <- function(instrument) {
  meta <- instrument$meta %||% list()
  st <- instrument$study %||% list()
  pr <- st$preregistration %||% list()
  txt <- function(x) { x <- trimws(as.character(x %||% "")[1]); if (is.na(x)) "" else x }
  items <- Filter(function(it) !(it$type %in% c("section_break", "text_block")), instrument$items %||% list())
  labels <- stats::setNames(vapply(items, function(it) it$label %||% it$id, character(1)),
                            vapply(items, function(it) it$id, character(1)))
  plan <- instrument$analysis_plan %||% list()
  out <- list()
  out$title <- txt(meta$title)
  out$description <- Filter(nzchar, c(txt(meta$description), txt(st$problem)))
  out$authors <- sframe_author_lines(meta$authors)
  out$hypotheses <- unlist(lapply(seq_along(plan), function(i) {
    b <- plan[[i]]
    d <- sframe_plan_declaration(b)
    c(paste0("RQ ", i, ": ", b$research_question %||% paste("Research question", i)),
      if (length(d)) paste0(names(d)[names(d) != "Planned decision rule"], ": ",
                            d[names(d) != "Planned decision rule"]))
  }))
  out$hypotheses <- out$hypotheses[!grepl(": $", out$hypotheses)]
  for (f in sframe_preregistration_fields) out[[f]] <- txt(pr[[f]])
  sp <- st$sampling %||% list()
  method <- if (identical(sp$method, "other")) txt(sp$method_other) else gsub("_", " ", txt(sp$method))
  out$data_collection <- Filter(nzchar, c(
    out$data_collection,
    if (nzchar(txt(sp$population))) paste0("Population: ", txt(sp$population), "."),
    if (nzchar(method)) paste0("Sampling method: ", method, ".")))
  out$sample_size <- if (!is.null(sp$planned_n)) {
    paste0("Planned sample size: ", sp$planned_n, " respondents",
           if (nzchar(method)) paste0(", by ", method, " sampling"), ".")
  } else ""
  out$measured_variables <- if (length(items)) {
    vapply(items, function(it) paste0(it$id, ": ", it$label %||% it$id, " (",
                                      tolower(sframe_type_words[[it$type]] %||% it$type), ")"),
           character(1))
  } else "None: the questionnaire has no questions yet."
  scales <- instrument$scales %||% list()
  out$indices <- if (length(scales)) vapply(scales, function(s) {
    its <- unlist(s$items); rev <- unlist(s$reverse_items %||% character(0))
    k <- s$min_valid %||% length(its)
    paste0(s$label %||% s$id, " (", s$id, "): the ", if (identical(s$method, "sum")) "sum" else "mean",
           " of ", paste(its, collapse = ", "),
           if (length(rev)) paste0(", with ", paste(rev, collapse = ", "), " reverse-scored") else "",
           if (k >= length(its)) "; all items must be answered." else paste0("; at least ", k, " of ", length(its), " items must be answered."))
  }, character(1)) else character(0)
  models <- instrument$models %||% list()
  out$models <- c(
    vapply(seq_along(plan), function(i) {
      b <- plan[[i]]
      roles <- Filter(length, sframe_analysis_roles(b))
      rl <- vapply(names(roles), function(r) {
        v <- as.character(unlist(roles[[r]]))
        paste0(gsub("_", " ", r), ": ", paste(ifelse(v %in% names(labels) & labels[v] != v,
                                                    paste0(v, " (", labels[v], ")"), v), collapse = ", "))
      }, character(1))
      paste0("RQ ", i, ": ", sframe_method_words(sframe_analysis_method(b)),
             if (length(rl)) paste0("; ", paste(rl, collapse = "; ")), ".")
    }, character(1)),
    vapply(models, function(md) paste0("Model ", sframe_model_words(md)), character(1)))
  out$inference <- unlist(lapply(seq_along(plan), function(i) {
    b <- plan[[i]]
    m <- sframe_analysis_method(b)
    rule <- sframe_written_text(b$decision_rule)
    alpha <- b$options$alpha
    a <- if (sframe_method_uses_alpha(m)) {
      paste0("alpha = ", if (is.numeric(alpha) && length(alpha) == 1) alpha else ".05")
    } else ""
    if (!nzchar(rule) && !nzchar(a)) return(character(0))
    paste0("RQ ", i, ": ", paste(Filter(nzchar, c(a, rule)), collapse = ". "),
           if (!grepl("[.!?]$", rule) || !nzchar(rule)) "." else "")
  }))
  checks <- instrument$checks %||% list()
  out$exclusion <- c(out$exclusion_rules[nzchar(out$exclusion_rules)], vapply(checks, function(ch) {
    paste0("Attention check ", ch$id, " on ", ch$item_id, ": a respondent who fails it is ",
           if (identical(ch$fail_action, "exclude")) "excluded." else "flagged, and kept.")
  }, character(1)))
  out$missing <- c(out$missing_data[nzchar(out$missing_data)],
                   if (length(scales)) "Each scale score follows its own rule for missing answers, listed under Indices.")
  out$instrument_file <- paste0("The questionnaire is the attached .sframe file, version ",
                                meta$version %||% "", ", SHA-256 ", sframe_hash_value(instrument),
                                ". Anyone can check that a file is this one at ", sframe_verify_url,
                                " or with read_sframe() in R.")
  out
}

# A model in words: its label, constructs and paths.
sframe_model_words <- function(md) {
  cons <- md$measurement$constructs %||% list()
  paths <- md$structural$paths %||% list()
  cl <- vapply(cons, function(cn) {
    nm <- if (!is.null(cn$label) && !identical(cn$label, cn$id)) paste0(cn$label, " (", cn$id, ")") else cn$id
    paste0(nm, ": ", paste(unlist(cn$items), collapse = ", "))
  }, character(1))
  pl <- vapply(paths, function(p) paste(p$from, "->", p$to), character(1))
  type <- c(cb_sem = "covariance-based SEM", pls_sem = "PLS-SEM", cfa = "confirmatory factor analysis")
  tw <- type[md$type %||% ""] %|NA|% gsub("_", " ", md$type %||% "model")
  paste0(md$label %||% md$id, " (", tw, ")",
         if (length(cl)) paste0(". Constructs: ", paste(cl, collapse = "; ")),
         if (length(pl)) paste0(". Paths: ", paste(pl, collapse = ", ")), ".")
}

# The answers as a document: the hash first, the questions in the
# registry's order, and the references.
sframe_write_registration <- function(instrument, ans, prof, output_file, format) {
  refs <- sframe_reference_index(instrument, NULL)
  for (k in c("r_core", "surveyframe")) refs[[k]] <- refs[[k]] %||% sframe_builtin_reference(k)
  cite <- function(x) sframe_html_unescape(sframe_resolve_citations(x, refs))
  title <- paste0("Registration answers: ", instrument$meta$title %||% "Untitled")
  blocks <- Filter(Negate(is.null), list(
    sframe_pb("kv", label = "Registry", text = paste0(prof$name, " (", prof$url, ")")),
    if (!is.null(prof$template_doi) || !identical(prof$url, "https://surveyframe.org")) {
      sframe_pb("kv", label = "Questions checked against the live form", text = paste0(
        prof$checked, if (nzchar(prof$version %||% "")) paste0(", ", prof$version)))
    },
    sframe_pb("kv", label = "Questionnaire hash (SHA-256)", text = ""),
    sframe_pb("p", text = paste0("`", sframe_hash_value(instrument), "`"), md = TRUE),
    sframe_pb("p", text = cite(paste0(
      sframe_written_by(instrument$meta$authors, "These answers", "were"),
      " using surveyframe [@surveyframe] in R [@r_core] from the questionnaire ",
      "file, version ", instrument$meta$version %||% "", ", whose hash is given above.")))))
  sec <- ""
  for (i in seq_len(nrow(ans))) {
    if (nzchar(ans$section[i]) && !identical(ans$section[i], sec)) {
      sec <- ans$section[i]
      blocks[[length(blocks) + 1L]] <- sframe_pb("h2", text = sec)
    }
    blocks[[length(blocks) + 1L]] <- sframe_pb("h3", text = ans$question[i])
    if (nzchar(ans$asks[i])) blocks[[length(blocks) + 1L]] <- sframe_pb("p", text = paste0("Asks: ", ans$asks[i]))
    for (para in strsplit(ans$answer[i], "\n\n", fixed = TRUE)[[1]]) {
      blocks[[length(blocks) + 1L]] <- sframe_pb("p", text = cite(para))
    }
  }
  used <- unique(c("surveyframe", "r_core", unlist(regmatches(
    ans$answer, gregexpr("(?<=@)[A-Za-z0-9_][A-Za-z0-9_:.#$%&+?<>~/-]*[A-Za-z0-9_]|(?<=@)[A-Za-z0-9_]", ans$answer, perl = TRUE)))))
  used <- intersect(used, names(refs))
  ref_html <- vapply(refs[used], function(r) sframe_format_reference_html(r) %||% "", character(1))
  ref_md <- vapply(ref_html, sframe_html_to_md, character(1))
  keep <- nzchar(ref_md) & !duplicated(ref_md)
  ord <- order(tolower(ref_md[keep]))
  blocks[[length(blocks) + 1L]] <- sframe_pb("h2", text = "References")
  blocks[[length(blocks) + 1L]] <- sframe_pb("refs", md = TRUE, items = unname(ref_md[keep][ord]),
                                             html = unname(ref_html[keep][ord]))
  output_file <- normalizePath(output_file, mustWork = FALSE)
  md <- c(paste0("# ", sframe_md_escape(title)), "", sframe_plan_md(blocks))
  if (format == "md") {
    writeLines(md, output_file, useBytes = TRUE)
  } else if (format == "html") {
    writeLines(c("<!doctype html>", "<html lang=\"en\"><head><meta charset=\"utf-8\">",
                 sprintf("<title>%s</title>", htmltools_escape(title)),
                 "<style>body{font-family:system-ui,sans-serif;max-width:46rem;margin:2rem auto;padding:0 1rem;line-height:1.5}code{word-break:break-all}</style>",
                 "</head><body>", sprintf("<h1>%s</h1>", htmltools_escape(title)),
                 sframe_plan_html(blocks), "</body></html>"), output_file, useBytes = TRUE)
  } else {
    quarto <- sframe_quarto_find()$path
    if (is.na(quarto)) {
      rlang::abort(sprintf(paste("Writing the answers as %s needs Quarto, which was not found.",
                                 "Use format = \"md\" or \"html\", or install Quarto from https://quarto.org."),
                           if (format == "docx") "Word" else "PDF"))
    }
    dir <- tempfile("sf-registration-")
    dir.create(dir)
    on.exit(unlink(dir, recursive = TRUE), add = TRUE)
    qmd <- file.path(dir, "answers.qmd")
    fm <- c("---", paste0("title: ", as.character(jsonlite::toJSON(title, auto_unbox = TRUE))),
            if (format == "docx") c("format:", "  docx:", "    reference-doc: apa-reference.docx")
            else c("format:", "  typst:", "    papersize: a4"),
            "---", "")
    if (format == "docx") {
      file.copy(system.file("templates", "apa-reference.docx", package = "surveyframe"), dir)
    }
    # No words broken at line ends in Typst, as in the report and the plan:
    # its line-end hyphen shares a glyph with a typed one, so a break made
    # every hyphen in that face copy as a space.
    typst_nohyph <- if (format == "pdf") c("```{=typst}", "#set text(hyphenate: false)", "```", "")
    writeLines(c(fm, typst_nohyph, md[-1]), qmd, useBytes = TRUE)
    res <- suppressWarnings(system2(quarto, c("render", shQuote(qmd), "--quiet"), stdout = TRUE, stderr = TRUE))
    built <- file.path(dir, paste0("answers.", if (format == "docx") "docx" else "pdf"))
    if (!file.exists(built)) {
      rlang::abort(c("Quarto could not write the registration answers.", i = paste(utils::tail(res, 5), collapse = "\n")))
    }
    file.copy(built, output_file, overwrite = TRUE)
  }
  invisible(output_file)
}

`%|NA|%` <- function(x, y) if (length(x) != 1 || is.na(x)) y else unname(x)
