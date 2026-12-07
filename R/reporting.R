#' Choosing a report
#'
#' The 12 report functions split into 2 shapes, and the split is what tells
#' them apart.
#'
#' # Data in, object out
#'
#' These compute and return an object you can read, coerce with
#' [as.data.frame()] and often plot.
#'
#' | Function | Answers |
#' | --- | --- |
#' | [sframe_codebook()] | what the instrument declares, as tables |
#' | [sframe_descriptives_results()] | the distribution of each variable |
#' | [sframe_missing_data_results()] | what is missing, and in what pattern |
#' | [sframe_quality_results()] | which responses the declared checks flagged |
#' | [sframe_reliability_results()] | alpha and omega per scale |
#' | [sframe_item_results()] | how each item behaves inside its scale |
#' | [sframe_efa_readiness_results()] | whether the data suit a factor analysis |
#' | [sframe_validity_results()] | convergent and discriminant validity |
#' | [sframe_assumption_results()] | whether a planned test's assumptions hold |
#' | [sframe_posthoc_results()] | which pairs differ after an omnibus test |
#'
#' Each returns its primary table through [as.data.frame()], with the rest
#' reachable through the accessors in [sframe_accessors]. A failure is carried in
#' the object as an error field, so a report keeps rendering around it.
#'
#' # Object or data in, file out
#'
#' | Function | Writes |
#' | --- | --- |
#' | [render_report()] | a whole document, computing its sections from the data |
#' | [render_results()] | a document from analysis results you already have |
#'
#' Reach for [render_results()] where [run_analysis_plan()] has already run,
#' and [render_report()] to go from responses to a document in one call.
#'
#' @name sframe_reports
#' @seealso [run_analysis_plan()], [sframe_plots]
#' @family Report functions
NULL

# codebook_report.R

# Removes a folder Chrome wrote in. Chrome's SingletonSocket reads as a
# directory to file.info(), so unlink(recursive = TRUE) tried rmdir() on it,
# failed, and kept the folder. Files go first through file.remove().
sframe_remove_dir <- function(dir) {
  files <- list.files(dir, recursive = TRUE, all.files = TRUE, full.names = TRUE,
                      include.dirs = FALSE, no.. = TRUE)
  if (length(files)) suppressWarnings(file.remove(files))
  unlink(dir, recursive = TRUE, force = TRUE)
  invisible(!dir.exists(dir))
}

# Runs `code`, which starts Chrome, with TMPDIR (and TMP and TEMP, which
# Chrome reads on Windows) set to a new folder of its own, then removes that
# folder. Chrome writes its com.google.Chrome.* and scoped_dir* folders in
# TMPDIR, not in tempdir(), and left them there after each PDF. Chrome's
# socket path must stay under the Unix limit (104 bytes on macOS), so a long
# tempdir() gives way to a folder under /tmp.
sframe_with_chrome_tmp <- function(code) {
  base <- if (nchar(tempdir()) + 60L < 100L || .Platform$OS.type == "windows" ||
              !dir.exists("/tmp")) tempdir() else "/tmp"
  dir <- tempfile("sfc", tmpdir = base)
  dir.create(dir, showWarnings = FALSE)
  vars <- c("TMPDIR", "TMP", "TEMP")
  old <- Sys.getenv(vars, unset = NA, names = TRUE)
  on.exit({
    for (v in vars) if (is.na(old[[v]])) Sys.unsetenv(v) else do.call(Sys.setenv, as.list(old[v]))
    sframe_remove_dir(dir)
  }, add = TRUE)
  do.call(Sys.setenv, stats::setNames(as.list(rep(dir, length(vars))), vars))
  .sframe_figure_env$chrome_tmp <- dir
  force(code)
}

#' Generate a survey codebook from an instrument object
#'
#' Produces a structured codebook listing all items, their types, choice sets,
#' scale membership and reverse-coding status. The codebook can be rendered
#' as HTML or Markdown.
#'
#' @param instrument An `sframe` object.
#' @param format Character. Output format. Either `"html"` or `"md"`.
#'   With `"md"`, the codebook also carries itself as Markdown text, in
#'   `markdown`, and `print()` writes that text.
#'
#' @return An object of class `sframe_codebook`, a list with elements
#'   `instrument_meta`, `items_table` (1 row per item: `id`, `label`,
#'   `type`, `choice_set`, `scale_id`, `reverse`, `required`, `help` and
#'   `accepted_range`, the accepted values of a numeric or slider question
#'   such as `"18 to 99"`),
#'   `choices_table`, `scales_table`,
#'   `plan_table`, `models_table` and `format`, and with `format = "md"`,
#'   `markdown`: one character string holding the whole codebook as Markdown,
#'   with a pipe table per component. Save it with
#'   `writeLines(cb$markdown, "codebook.md")`. With `"html"`, `print()`
#'   shows a compact summary, and `render_report()` includes the codebook in a
#'   full report.
#' @export
#' @seealso [render_report()]
#'
#' @examples
#' cs <- sframe_choice_set("ag5", 1:5,
#'                         c("Strongly disagree", "Disagree", "Neutral",
#'                           "Agree", "Strongly agree"))
#' i1 <- sframe_item("sat_1", "Item 1", type = "likert",
#'                   choice_set = "ag5", scale_id = "sat")
#' i2 <- sframe_item("sat_2", "Item 2", type = "likert",
#'                   choice_set = "ag5", scale_id = "sat")
#' scale <- sframe_scale("sat", "Satisfaction", items = c("sat_1", "sat_2"))
#' instr <- sframe_instrument("Demo Survey", components = list(cs, i1, i2, scale))
#'
#' cb <- sframe_codebook(instr)
#' print(cb)
#' md <- sframe_codebook(instr, format = "md")
#' cat(substr(md$markdown, 1, 200))
#' nrow(sframe_get_items(cb))
#' nrow(sframe_get_scales(cb))
#' @family Report functions
sframe_codebook <- function(instrument, format = c("html", "md")) {
  sframe_check_instrument(instrument)
  format <- rlang::arg_match(format)

  item_ids <- vapply(instrument$items, function(i) i$id, character(1))

  # Build reverse map
  reverse_map <- stats::setNames(
    vapply(instrument$items, function(i) isTRUE(i$reverse), logical(1)),
    item_ids
  )
  scale_map <- stats::setNames(
    vapply(instrument$items, function(i) i$scale_id %||% "", character(1)),
    item_ids
  )

  # The 5 tables come from the shared builders in as_data_frame.R, so the
  # codebook and as.data.frame() on the instrument cannot drift apart.
  items_table <- sframe_items_table(instrument)

  choices_table <- sframe_choices_table(instrument)

  scales_table <- sframe_scales_table(instrument)

  # The pre-declared analysis plan and the measurement models belong in the
  # codebook, so one document fully records the instrument a study used.
  plan_table <- sframe_plan_table(instrument)

  models_table <- sframe_models_table(instrument)

  out <- structure(
    list(
      instrument_meta = instrument$meta,
      items_table     = items_table,
      choices_table   = choices_table,
      scales_table    = scales_table,
      plan_table      = plan_table,
      models_table    = models_table,
      format          = format
    ),
    class = "sframe_codebook"
  )
  # format = "md" used to change nothing, so a host asking for Markdown got
  # the printed text table.
  if (identical(format, "md")) out$markdown <- sframe_codebook_markdown(out)
  out
}

# A data frame as a Markdown pipe table, cells escaped.
sframe_md_table <- function(df) {
  if (!is.data.frame(df) || nrow(df) == 0) return("None.")
  cell <- function(v) {
    v <- vapply(v, function(e) paste(as.character(unlist(e)), collapse = ", "), character(1))
    v[is.na(v)] <- ""
    gsub("\\|", "\\\\|", gsub("[\r\n]+", " ", v))
  }
  body <- vapply(seq_len(nrow(df)), function(r) {
    paste0("| ", paste(vapply(df, function(col) cell(col[r]), character(1)), collapse = " | "), " |")
  }, character(1))
  c(paste0("| ", paste(cell(names(df)), collapse = " | "), " |"),
    paste0("|", paste(rep("---", ncol(df)), collapse = "|"), "|"),
    body)
}

sframe_codebook_markdown <- function(cb) {
  m <- cb$instrument_meta %||% list()
  meta_line <- function(label, value) {
    value <- paste(as.character(unlist(value)), collapse = ", ")
    if (length(value) && nzchar(value)) paste0("- **", label, ":** ", value)
  }
  lines <- c(
    paste0("# Codebook: ", m$title %||% "Untitled"), "",
    meta_line("Version", m$version), meta_line("Authors", sframe_author_lines(m$authors)),
    meta_line("Languages", m$languages), meta_line("Description", m$description), "",
    "## Items", "", sframe_md_table(cb$items_table), "",
    "## Choice sets", "", sframe_md_table(cb$choices_table), "",
    "## Scales", "", sframe_md_table(cb$scales_table), "",
    "## Analysis plan", "", sframe_md_table(cb$plan_table), "",
    "## Models", "", sframe_md_table(cb$models_table)
  )
  paste(lines, collapse = "\n")
}

#' Enrich a codebook's items table for display
#'
#' Replaces `items_table`'s `choice_set` id with the choice set's actual
#' response options ("1 = Strongly disagree; 2 = Disagree; ...") and its
#' `scale_id` with the scale's label, so each row of the printed codebook is
#' self-contained. [sframe_codebook()] itself keeps the raw ids, for joining
#' `items_table` to `choices_table`/`scales_table` programmatically. This
#' enrichment is for the rendered document, where a reader should not need
#' to cross-reference a separate table just to see what "1" means on a
#' scale shared by many items.
#'
#' @param cb An `sframe_codebook` object from [sframe_codebook()].
#' @return A data.frame, `cb$items_table` with `choice_set` and `scale_id`
#'   replaced by display text, and a numeric question's accepted range given
#'   as its response options.
#' @noRd
#' @seealso [sframe_codebook()]
#' @examples
#' demo <- sframe_demo("two_group")
#' cb <- sframe_codebook(demo$instrument)
#' head(sframe_codebook_items_display(cb))
#' @family SurveyStudio helpers
sframe_codebook_items_display <- function(cb) {
  stopifnot(inherits(cb, "sframe_codebook"))
  items_d <- cb$items_table
  scale_label_of <- function(id) {
    if (is.null(id) || !nzchar(id)) return("")
    hit <- cb$scales_table$label[cb$scales_table$id == id]
    if (length(hit)) hit[1] else id
  }
  options_of <- function(cs_id) {
    if (is.null(cs_id) || !nzchar(cs_id)) return("")
    rows <- cb$choices_table[cb$choices_table$choice_set_id == cs_id, , drop = FALSE]
    if (nrow(rows) == 0) return(cs_id)
    paste(sprintf("%s = %s", rows$value, rows$label), collapse = "; ")
  }
  items_d$scale_id <- vapply(items_d$scale_id, scale_label_of, character(1))
  items_d$choice_set <- vapply(items_d$choice_set, options_of, character(1))
  # A numeric question has no options, and its accepted range goes there.
  rng <- items_d$accepted_range %||% rep("", nrow(items_d))
  has_rng <- nzchar(rng)
  items_d$choice_set[has_rng] <- paste("Accepted values", rng[has_rng])
  items_d$accepted_range <- NULL
  items_d
}

#' @exportS3Method print sframe_codebook
print.sframe_codebook <- function(x, ...) {
  if (!is.null(x$markdown)) {
    cat(x$markdown, "\n", sep = "")
    return(invisible(x))
  }
  cat(sprintf("Codebook: %s v%s\n", x$instrument_meta$title,
              x$instrument_meta$version))
  cat(sprintf("  %d items  |  %d choice sets  |  %d scales\n",
              nrow(x$items_table), nrow(unique(x$choices_table["choice_set_id"])),
              nrow(x$scales_table)))
  cat("\nItems:\n")
  print(x$items_table[, c("id", "label", "type", "scale_id", "reverse")])
  invisible(x)
}


# render_report.R

#' Render a reproducible survey report
#'
#' Writes the study's report as HTML, Word, PDF or OpenDocument: the study,
#' data quality, descriptives, reliability and validity, the result of each
#' research question, the codebook and the references, with a record of the
#' files it was made from. Quarto is the report engine. Where Quarto is not
#' installed yet, surveyframe still writes a plain results page with the
#' numbers, tables, charts and APA result lines, under a banner that links to
#' the Quarto installation page; the full report needs Quarto.
#'
#' @section Which Quarto:
#' The first copy of Quarto that runs `quarto --version` is used, searched in
#' this order: the executable named by the `QUARTO_PATH` environment
#' variable, `quarto` on the PATH, `RSTUDIO_QUARTO` (set inside RStudio), the
#' copy bundled with RStudio, then the copy bundled with Positron. RStudio and
#' Positron do not put their copies on the PATH, so a report rendered outside
#' them found none before 0.4.3. `QUARTO_PATH` takes the path of the
#' executable itself, as in the quarto package. The Quarto report gives the
#' version used and where it was found, and the returned path carries the
#' executable as its `"quarto"` attribute. `options(surveyframe.use_quarto =
#' FALSE)` uses the built-in engine whatever is installed.
#' Quarto 1.7.0 or later supplies Typst 0.12 or later, which keeps a long
#' table's number and title together at a page break. An older Quarto copy
#' continues to render and reports that this caption may split across pages.
#'
#' @param instrument An `sframe` object.
#' @param data A `tibble` or `data.frame` of responses, or `NULL` for the
#'   pre-analysis plan: a document to submit to OSF, Zenodo or an ethics
#'   committee before collecting data. It holds a title page with the
#'   instrument's hash and how to verify it, the study, the participant
#'   information, the questionnaire in order with its branching in words,
#'   the scales and their scoring, each research question with its
#'   hypotheses, method in words, reference, variables, significance level
#'   and decision rule, the models and amendments, and the references. It
#'   states only what was planned: what a preregistration also asks for and
#'   the instrument does not hold is named in a message, and listed on
#'   SurveyStudio's Report screen under Before you register. Quarto writes it
#'   in every format, and the built-in engine writes a plain HTML version.
#' @param output_file Character or NULL. The output file path. When NULL, a
#'   temporary file is written and its path returned.
#' @param output_path Character or NULL. Alias for `output_file`. If both are
#'   supplied, `output_file` takes precedence.
#' @param format Character. Output format: `"html"` (default), `"pdf"`,
#'   `"docx"` (Word), `"odt"` (OpenDocument) or `"qmd"` (the Quarto source). Word and OpenDocument go
#'   through Quarto, styled by bundled APA 7 reference documents (Times New
#'   Roman 12, double spacing, APA headings), and stop with a message when
#'   Quarto is not found. PDF goes through Quarto and LaTeX when a LaTeX
#'   engine is found (TinyTeX, or xelatex or lualatex on the PATH),
#'   through the Typst Quarto bundles otherwise, and without Quarto prints the
#'   built-in HTML page through [pagedown::chrome_print()], which needs the
#'   pagedown package (in Suggests) and a local Chrome or Chromium. The
#'   returned path's `"converter"` attribute names the route:
#'   `"quarto-latex"`, `"quarto-typst"`, `"pagedown"` or `"quarto"` for
#'   Word and OpenDocument. Every route renders offline.
#'   `"qmd"` writes the Quarto source of the report as a folder, named by
#'   `output_file` (a trailing `.qmd` is dropped), which must be new or empty:
#'   `report.qmd`, the `.sframe`, `responses.csv`, the bibliography and its
#'   style, the results record and `manifest.json`, and no `_quarto.yml`. Open
#'   `report.qmd` in RStudio or Positron and render it. It recomputes every
#'   number from the folder's files and checks them, through
#'   [sframe_report_source()]. Writing the folder needs no Quarto.
#' @param sections `"standard"` (default) or `"full"`: which sections a
#'   report has when their `include_*` argument is left `NULL`. Standard is
#'   the report a student writes: the study, descriptives, reliability and
#'   validity, the results and the references. Full adds the quality and
#'   missing-data reports, the response distributions, the codebook, the
#'   saved models, and the provenance and reproducibility appendices. An
#'   `include_*` argument set to `TRUE` or `FALSE` overrides either. The
#'   option `surveyframe.report_sections` sets the default for a session.
#' @param include_quality Logical or NULL. Whether to include the data
#'   quality report. Requires `data`. `NULL` (default) follows `sections`:
#'   off in standard, on in full.
#' @param include_reliability Logical or NULL. Whether to include
#'   reliability diagnostics. Requires `data`. `NULL` (default): on.
#' @param include_codebook Logical or NULL. Whether to include the
#'   instrument codebook. `NULL` (default) follows `sections`.
#' @param include_missing Logical or NULL. Whether to include the
#'   missing-data report. Requires `data`. `NULL` (default) follows
#'   `sections`.
#' @param include_descriptives Logical or NULL. Whether to include
#'   descriptive statistics. Requires `data`. `NULL` (default): on. In
#'   standard, the table leaves out the items a descriptive or frequency
#'   research question already reports, and names those research
#'   questions; when nothing is left the section is left out.
#' @param include_analysis Logical or NULL. Whether to include
#'   analysis-plan results when `data` are supplied and the instrument has
#'   an `analysis_plan`. `NULL` (default): on.
#' @param include_models Logical or NULL. Whether to include saved model
#'   JSON and generated syntax. `NULL` (default) follows `sections`.
#' @param include_study Logical or NULL. Whether to open the report with the
#'   study: its problem, the sample, and its objectives with the research
#'   questions that serve them. `NULL` (default) follows `include_analysis`
#'   when that is set, and is on otherwise.
#' @param include_distributions Logical or NULL. Whether to include the
#'   response distribution charts. Requires `data`. `NULL` (default)
#'   follows `sections`, and is off when `include_descriptives` is `FALSE`.
#' @param include_references Logical or NULL. Whether to list the references
#'   cited at the end of the main text. Citations in the text stay. `NULL`
#'   (default): on.
#' @param include_provenance Logical or NULL. Whether to include the
#'   provenance appendix: the hashes of the instrument, the responses and
#'   the results record. `NULL` (default) follows `sections`, except for
#'   `format = "qmd"`: a report source folder always has it, since it says
#'   there whether the numbers still match. The top of every report gives
#'   the instrument's short hash either way.
#' @param include_reproducibility Logical or NULL. Whether to include the
#'   reproducibility appendix: the instrument version and hash, the engine,
#'   the analysis seed and the amendments. `NULL` (default) follows
#'   `sections`.
#' @param plot_palette One of `"web"` (brand colours, for on-screen reading)
#'   or `"print"` (black, grey and white, for a journal-ready or
#'   print-friendly report). Applied to every chart the report embeds.
#'   See [theme_surveyframe()].
#' @param show_code Logical. Whether each result carries a folded "Show R code"
#'   section with the statistical call that produced it, built by
#'   [sframe_syntax_result()] from the same resolved specification the analysis ran.
#'   Defaults to `TRUE`. A method [sframe_syntax_result()] does not cover shows no
#'   such section.
#' @param references Optional further [sframe_reference()] records, for example
#'   the works a host cites in the written interpretations, which are cited
#'   in text as `[@id]`. The instrument's own references
#'   ([sframe_add_references()]) and the methods' references are always included.
#' @param title Character or `NULL`. The report's title. Defaults to the
#'   instrument's title.
#' @param authors Character vector or `NULL`. The report's authors, shown under
#'   the title. Defaults to the instrument's authors, and is left out when
#'   there are none.
#' @param figures List or `NULL`. Size, resolution and format for every figure
#'   in the report: any of `width` and `height` in inches, `dpi` and `format`,
#'   `"png"` or `"svg"` inside the report. For example
#'   `list(width = 6.5, height = 4, dpi = 300)`. Absent entries keep each
#'   engine's own default. Defaults to the `surveyframe.figures` option, so a
#'   host can set it once with `options(surveyframe.figures = list(dpi = 300))`.
#' @param figure_dir Character or `NULL`. A directory to write each analysis
#'   plan chart into as its own file, through [sframe_save_figures()], at the
#'   size, resolution and format in `figures`, where `format` may also be
#'   `"tiff"`, `"jpeg"` or `"pdf"`. Needs `data`. Defaults to 300 dpi at
#'   6.5 by 4 inches where `figures` names none.
#' @param open Logical. Whether to show the finished report: in the viewer
#'   pane of RStudio, Positron or VS Code, and in the web browser otherwise.
#'   Defaults to `TRUE` in an interactive session and `FALSE` in a script.
#'   Nothing opens during a knitr or Quarto render.
#' @param csl The citation style of the references: a bundled style name,
#'   `"apa"` (APA 7, the default), `"chicago-author-date"`, `"harvard"`
#'   (Cite Them Right), `"ieee"` or `"mla"`, or the path to a Citation
#'   Style Language (`.csl`) file, such as one saved from
#'   https://www.zotero.org/styles. Styles are never fetched from the network.
#'   The style's name and sha256 go into the results record and the
#'   manifest, and a `.qmd` report folder holds a copy named for it, so a
#'   rerun uses that copy. The built-in engine formats APA 7 only and says so
#'   when another style is asked for. An unknown name stops with a message
#'   listing the 5 bundled names.
#'
#' @section Markdown in text fields:
#' A research question, H0, H1, decision rule, interpretation, study problem
#' or deviation report may hold Markdown: bold, italic, bulleted and numbered
#' lists, links, `[@key]` citations, `~sub~`, `^sup^`, footnotes `^[...]` and
#' equations, `$...$` inline and `$$...$$` display (an opening `$` needs a
#' non-space on its right and a closing `$` a non-space on its left and no
#' digit after it, so "costs $5 and $10" stays prose). The `.sframe` keeps
#' the text as typed. The Quarto report renders it, with equations as
#' MathML, which needs no script or network. The built-in page renders it
#' with commonmark and prints each equation's TeX in monospace. Shortcodes,
#' raw blocks, `:::` fences, heading lines, a `---` line and HTML tags print
#' as typed, R code in a field is never run, and `@word` is a citation only
#' when `word` is the key of a reference the report holds.
#'
#' @section Results record, manifest and provenance:
#' Beside every report `render_report()` writes 2 files named after it. For
#' `report.html` they are `report_results.json`, the plan results as
#' canonical JSON (sorted keys, full precision, no timestamp, so the same
#' instrument and responses give the same file), and `report_manifest.json`,
#' the sha256 of the instrument content, the responses, the results record and
#' the report as generated, with the surveyframe and R versions and the time.
#' A report edited later, as a Word copy is meant to be, no longer matches
#' its recorded hash, while the results record still does. The Provenance
#' section at the top of the report gives the instrument hash and whether
#' [read_sframe()] verified it, the number of amendments, the responses sha256
#' and the results record's sha256. The responses are hashed as JSON by
#' column, so the same values give the same hash in any file format.
#'
#' @section References:
#' The Quarto report cites in text, author and year, and lists every work it
#' cites once, in a References section at the end, formatted by pandoc's
#' citation processor in the chosen style. That covers the methods' own
#' references, the sources the instrument cites for its items, scales, research
#' questions and models, and `references`. The built-in HTML engine, used when
#' Quarto is unavailable, lists the methods' references the same way.
#' @param interpretations Named list or NULL. Written interpretations keyed
#'   by research question id, added after the results are known. Each
#'   research question's section prints the hypotheses and planned decision rule it
#'   declared before its result, with or without an entry. An entry prints
#'   after the result and its chart, as a paragraph with no label, in place
#'   of any interpretation the research question holds. Interpretations are
#'   report content only and are never written into the instrument.
#'
#' @return The output file path, invisibly.
#' @export
#' @seealso [sframe_codebook()], [sframe_quality_results()], [sframe_reliability_results()]
#'
#' @examples
#' instr <- read_sframe(
#'   system.file("extdata", "demos", "two_group.sframe",
#'               package = "surveyframe")
#' )
#' responses <- read_responses(
#'   system.file("extdata", "demos", "two_group_responses.csv",
#'               package = "surveyframe"),
#'   instr,
#'   respondent_id = "respondent_id",
#'   submitted_at = "submitted_at",
#'   meta_cols = "started_at"
#' )
#' \donttest{
#' old <- options(surveyframe.use_quarto = FALSE)
#' out <- tryCatch(
#'   render_report(
#'     instr,
#'     data = responses,
#'     output_file = tempfile(fileext = ".html"),
#'     include_reliability = FALSE,
#'     include_analysis = FALSE
#'   ),
#'   finally = options(old)
#' )
#' sframe_show(out)
#' }
#' @family Report functions
render_report <- function(
    instrument,
    data              = NULL,
    output_file       = NULL,
    output_path       = NULL,
    format            = c("html", "pdf", "docx", "odt", "qmd"),
    include_quality   = NULL,
    include_reliability = NULL,
    include_codebook  = NULL,
    include_missing   = NULL,
    include_descriptives = NULL,
    include_analysis  = NULL,
    include_models    = NULL,
    include_study     = NULL,
    include_distributions = NULL,
    include_references = NULL,
    include_provenance = NULL,
    include_reproducibility = NULL,
    plot_palette      = c("web", "print"),
    interpretations   = NULL,
    show_code         = TRUE,
    references        = NULL,
    csl               = NULL,
    title             = NULL,
    authors           = NULL,
    figures           = getOption("surveyframe.figures"),
    figure_dir        = NULL,
    open              = interactive(),
    sections          = getOption("surveyframe.report_sections", "standard")
) {
  sframe_check_instrument(instrument)
  # Each section left NULL follows the preset: standard, the report a student
  # writes, or full, every section.
  sections <- match.arg(sections, c("standard", "full"))
  preset <- sframe_report_section_defaults(sections)
  pick <- function(x, name) if (is.null(x)) preset[[name]] else isTRUE(x)
  include_study <- if (is.null(include_study)) {
    if (is.null(include_analysis)) preset[["study"]] else isTRUE(include_analysis)
  } else isTRUE(include_study)
  include_distributions <- if (is.null(include_distributions)) {
    preset[["distributions"]] && !isFALSE(include_descriptives)
  } else isTRUE(include_distributions)
  include_quality <- pick(include_quality, "quality")
  include_reliability <- pick(include_reliability, "reliability")
  include_codebook <- pick(include_codebook, "codebook")
  include_missing <- pick(include_missing, "missing")
  include_descriptives <- pick(include_descriptives, "descriptives")
  include_analysis <- pick(include_analysis, "analysis")
  include_models <- pick(include_models, "models")
  include_references <- pick(include_references, "references")
  # A report source folder checks its own numbers, and says so in
  # Provenance, so the folder keeps that section in either preset.
  include_provenance <- if (is.null(include_provenance) && identical(format[1], "qmd")) TRUE
                        else pick(include_provenance, "provenance")
  include_reproducibility <- pick(include_reproducibility, "reproducibility")
  # Standard leaves out of Descriptives what a research question in Results
  # already reports; with Results left out there is nothing to leave out.
  descriptives_scope <- if (identical(sections, "standard") && include_analysis) "standard" else "full"
  # Every part of the report describes the respondents the analyses use: the
  # plan's exclusion rule applies first, and the quality section still
  # reports on everyone.
  data <- sframe_screen_data(data, instrument)
  # Figure size, resolution and format. The built-in engine
  # reads them from .sframe_figure_env, the Quarto template from its params.
  figures <- sframe_figure_settings(figures)
  old_figures <- .sframe_figure_env$settings
  .sframe_figure_env$settings <- figures
  on.exit(.sframe_figure_env$settings <- old_figures, add = TRUE)
  # The study's own title and authors, where every report read "Survey
  # Research Report" whatever the study.
  report_title <- as.character(title %||% (if (is.null(data)) sframe_plan_title(instrument)) %||%
                                 instrument$meta$title %||% "Survey report")[1]
  # The plan states only what was planned; what a preregistration also asks
  # for is said here, to the researcher, and never printed in the plan.
  if (is.null(data)) {
    todo <- sframe_plan_todo(instrument)
    if (length(todo)) {
      rlang::inform(c(
        paste0("A preregistration also asks for ", length(todo), " thing",
               if (length(todo) > 1) "s", " this plan does not state yet:"),
        stats::setNames(todo, rep("*", length(todo))),
        i = paste("Add them on SurveyStudio's Study tab, or in R in",
                  "instrument$study$preregistration and each research question's decision_rule.")),
        class = "sframe_plan_todo")
    }
  }
  # Demonstration data stamps the title, and every table and figure title
  # through the captions both engines build.
  demo_data <- sframe_is_demo_data(data)
  old_demo <- .sframe_demo_env$on
  .sframe_demo_env$on <- demo_data
  on.exit(.sframe_demo_env$on <- old_demo, add = TRUE)
  report_title <- sframe_demo_stamp(report_title, on = demo_data)
  # Each author as list(name, orcid, affiliation); an ORCID iD reaches the
  # front matter, and the built-in engine prints the names.
  report_authors <- sframe_author_list(authors %||% instrument$meta$authors)
  plot_palette <- rlang::arg_match(plot_palette)
  interpretations <- sframe_clean_interpretations(interpretations)

  # Each plan chart as its own file, for a journal submission.
  if (!is.null(figure_dir)) {
    if (is.null(data)) {
      rlang::abort("`figure_dir` needs `data`, since the charts are drawn from the responses.",
                   class = "sframe_error")
    }
    chart_results <- run_analysis_plan(data, instrument, plots = TRUE,
                                       plot_palette = plot_palette)
    saved <- sframe_save_figures(chart_results, figure_dir,
                        width = figures$width %||% 6.5, height = figures$height %||% 4,
                        dpi = figures$dpi %||% 300, format = figures$format %||% "png")
    rlang::inform(paste0("Saved ", length(saved), " chart file",
                         if (length(saved) == 1) "" else "s", " in:\n",
                         sframe_show_path(figure_dir)),
                  class = "sframe_report_progress")
  }

  format <- rlang::arg_match(format)
  dest <- output_file %||% output_path %||%
    tempfile(fileext = paste0(".", format))
  dest <- path.expand(dest)
  # The citation style: a bundled name or a .csl file, never fetched.
  csl_style <- sframe_resolve_csl(csl)
  style_obj <- list(sframe_style_manifest_object(csl_style))

  # QUARTO_PATH, the PATH, then RStudio's and Positron's bundled copies.
  use_quarto <- isTRUE(getOption("surveyframe.use_quarto", TRUE))
  quarto <- if (use_quarto) sframe_quarto_find() else list(path = NA_character_)
  quarto_bin <- quarto$path
  # With no data the report is the pre-analysis plan, from its own template.
  template <- system.file("templates", if (is.null(data)) "plan.qmd" else "report.qmd",
                          package = "surveyframe")
  has_quarto <- use_quarto && !is.na(quarto_bin) && file.exists(template)
  # Word and OpenDocument are written by pandoc inside Quarto, so they need it.
  if (format %in% c("docx", "odt") && !has_quarto) {
    rlang::abort(
      paste0(if (identical(format, "docx")) "A Word" else "An OpenDocument",
             " report needs Quarto, which was not found. Install it from ",
             "https://quarto.org/docs/get-started/ or use format = 'html'."),
      class = c("sframe_missing_quarto", "sframe_error"))
  }
  # PDF: Quarto through LaTeX when
  # a LaTeX engine is found, else through the Typst Quarto bundles, and
  # without Quarto the built-in page printed by pagedown.
  quarto_to <- format
  latex_args <- character(0)
  converter <- if (format %in% c("docx", "odt")) "quarto" else NULL
  if (identical(format, "pdf") && has_quarto) {
    latex_engine <- sframe_latex_engine()
    if (nzchar(latex_engine)) {
      converter <- "quarto-latex"
      latex_args <- c("-M", paste0("pdf-engine:", latex_engine))
    } else {
      quarto_to <- "typst"
      converter <- "quarto-typst"
      sframe_quarto_typst_note(quarto$version)
      # The body in a Times face, and the title too, which Quarto's Typst
      # template sets in Libertinus Serif unless a brand names a heading font.
      serif <- sframe_typst_serif(quarto$path)
      if (nzchar(serif)) {
        font_meta <- tempfile("sframe-typst-font-", fileext = ".yml")
        on.exit(unlink(font_meta), add = TRUE)
        writeLines(c(sprintf("mainfont: \"%s\"", serif),
                     "brand:", "  typography:", "    headings:",
                     sprintf("      family: '\"%s\"'", serif)), font_meta)
        latex_args <- c("--metadata-file", shQuote(font_meta))
      }
    }
  }

  # Without Quarto, PDF builds the built-in HTML page exactly as the html
  # path does, then prints it through Chrome. Requires pagedown (Suggests)
  # and a local Chrome or Chromium.
  if (identical(format, "pdf") && !has_quarto) {
    if (!requireNamespace("pagedown", quietly = TRUE)) {
      rlang::abort(
        "Package 'pagedown' is needed for PDF output. Install it, or use format = 'html'.",
        class = c("sframe_missing_package", "sframe_error")
      )
    }
    html_tmp <- tempfile(fileext = ".html")
    on.exit(unlink(c(html_tmp, unlist(sframe_record_paths(html_tmp))), force = TRUE), add = TRUE)
    # The HTML render's return carries which engine built the content, and it
    # used to be discarded, so a PDF said nothing about how it was produced.
    # Its own message named the intermediate HTML file too, which is a path the
    # caller never asked for and which is deleted on the way out.
    html_res <- withCallingHandlers(
      render_report(
        instrument, data = data, output_file = html_tmp, format = "html",
        include_quality = include_quality,
        include_reliability = include_reliability,
        include_codebook = include_codebook,
        include_missing = include_missing,
        include_descriptives = include_descriptives,
        include_analysis = include_analysis, open = FALSE,
        include_models = include_models,
        include_study = include_study,
        include_distributions = include_distributions,
        include_references = include_references,
        include_provenance = include_provenance,
        include_reproducibility = include_reproducibility,
        plot_palette = plot_palette,
        interpretations = interpretations,
        show_code = show_code,
        references = references, csl = csl,
        title = title, authors = authors, figures = figures,
        sections = sections
      ),
      sframe_report_engine = function(m) invokeRestart("muffleMessage"),
      sframe_plan_todo = function(m) invokeRestart("muffleMessage")
    )
    content_engine <- attr(html_res, "engine") %||% "html"
    # Chrome writes its scratch folders in TMPDIR and leaves them, so it runs
    # with a TMPDIR of its own that goes when it is done.
    printed <- tryCatch(
      sframe_with_chrome_tmp(pagedown::chrome_print(input = html_tmp, output = dest)),
      error = function(e) {
        rlang::abort(
          paste0("PDF printing failed: ", conditionMessage(e),
                 ". pagedown::chrome_print() needs a local Chrome or Chromium; use format = 'html' if none is available."),
          class = "sframe_error"
        )
      }
    )
    # The results record the HTML render wrote goes beside the PDF, and the
    # manifest records the PDF as generated.
    record_paths <- sframe_record_paths(dest)
    file.copy(sframe_record_paths(html_tmp)$results, record_paths$results, overwrite = TRUE)
    sframe_write_manifest(dest, instrument, data, record_paths$results, extra = style_obj,
                          rendering = list(engine = content_engine, converter = "pagedown"))
    attr(dest, "engine") <- content_engine
    attr(dest, "converter") <- "pagedown"
    rlang::inform(
      paste0("Report rendered with the ",
             if (identical(content_engine, "quarto")) "Quarto" else "built-in HTML",
             " engine and printed to PDF with pagedown:\n",
             sframe_show_path(dest)),
      class = "sframe_report_engine"
    )
    return(invisible(dest))
  }

  output_dir <- dirname(dest)
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  }
  output_dir <- normalizePath(output_dir, mustWork = FALSE)
  output_name <- basename(dest)

  # The plan results, computed once for both engines and the results record
  # The record holds the numbers a reviewer
  # verifies, and the provenance block in the report gives its sha256. The
  # report source computes its record from the files it writes, read back.
  plan_results <- NULL
  if (!identical(format, "qmd") && !is.null(data) && isTRUE(include_analysis) &&
      length(instrument$analysis_plan %||% list()) > 0) {
    plan_results <- tryCatch(
      run_analysis_plan(data, instrument,
                        plots = requireNamespace("ggplot2", quietly = TRUE),
                        plot_palette = plot_palette),
      error = function(e) e)
  }
  record_json <- sframe_results_record_json(
    if (is.list(plan_results) && !inherits(plan_results, "error")) plan_results else list(),
    instrument, sframe_report_seed(data, instrument, include_analysis), style = csl_style,
    data = data)
  style <- csl_style$path
  bibliography_extra <- c(sframe_flatten_references(list(references %||% list())),
                          Filter(Negate(is.null), lapply(names(.sframe_citation_csl),
                                                         sframe_builtin_reference)))

  # The Quarto source: a folder that renders the report
  # again from its own .sframe and responses, and checks its numbers.
  if (identical(format, "qmd")) {
    folder <- sub("\\.qmd$", "", dest)
    sframe_write_report_source(
      folder, instrument, data,
      front = sframe_report_front(report_title, report_authors, use_citations = TRUE,
                                  include_references = include_references,
                                  csl_file = paste0(csl_style$name, ".csl")),
      params = list(
        include_quality = include_quality && !is.null(data),
        include_reliability = include_reliability && !is.null(data),
        include_codebook = include_codebook,
        include_missing = include_missing && !is.null(data),
        include_descriptives = include_descriptives && !is.null(data),
        include_analysis = include_analysis, include_models = include_models,
        include_study = include_study,
        include_distributions = include_distributions && !is.null(data),
        include_references = include_references,
        include_provenance = include_provenance,
        include_reproducibility = include_reproducibility,
        descriptives_scope = descriptives_scope,
        show_code = show_code, plot_palette = plot_palette, use_citations = TRUE,
        fig_width = as.character(figures$width %||% ""),
        fig_height = as.character(figures$height %||% ""),
        fig_dpi = as.character(figures$dpi %||% ""),
        fig_format = if (identical(figures$format, "svg")) "svg" else ""),
      style = csl_style, bibliography_extra = bibliography_extra,
      interpretations = interpretations)
    folder <- normalizePath(folder, mustWork = FALSE)
    rlang::inform(paste0(sframe_path_line("Report source written", folder),
                         "\nOpen report.qmd in RStudio or Positron and render it."),
                  class = "sframe_report_engine")
    attr(folder, "engine") <- "qmd"
    return(invisible(folder))
  }

  record_paths <- sframe_record_paths(dest)
  sframe_write_text(record_json, record_paths$results)
  provenance <- sframe_report_provenance(instrument, data,
                                         sframe_sha256_file(record_paths$results))

  if (has_quarto) {
    render_dir <- tempfile("surveyframe-report-")
    dir.create(render_dir, recursive = TRUE, showWarnings = FALSE)
    on.exit(unlink(render_dir, recursive = TRUE, force = TRUE), add = TRUE)
    render_input <- file.path(render_dir, "report.qmd")
    # report.scss turns off the theme's web font, so the render fetches
    # nothing from the network.
    theme_scss <- file.path(dirname(template), "report.scss")
    # The APA 7 reference documents style the Word and OpenDocument reports.
    ref_docs <- file.path(dirname(template), c("apa-reference.docx", "apa-reference.odt",
                                               "report-tables.lua"))
    if (!file.copy(template, render_input, overwrite = TRUE) ||
        !file.copy(theme_scss, file.path(render_dir, "report.scss"), overwrite = TRUE) ||
        !all(file.copy(ref_docs, render_dir, overwrite = TRUE))) {
      rlang::abort(
        "Could not prepare the Quarto report template for rendering.",
        class = "sframe_error"
      )
    }

    # Write instrument and data to temp RDS for the template to read
    tmp_instr <- tempfile(fileext = ".rds")
    tmp_data  <- tempfile(fileext = ".rds")
    tmp_interp <- tempfile(fileext = ".rds")
    temp_rds <- tmp_instr
    saveRDS(instrument, tmp_instr)
    if (!is.null(data)) {
      saveRDS(data, tmp_data)
      temp_rds <- c(temp_rds, tmp_data)
    } else {
      tmp_data <- ""
    }
    if (length(interpretations) > 0) {
      saveRDS(interpretations, tmp_interp)
      temp_rds <- c(temp_rds, tmp_interp)
    } else {
      tmp_interp <- ""
    }
    # What each block declared, and its written interpretation, computed here
    # Quarto renders against the installed package, so the template
    # calls exported functions only and reads these as data.
    tmp_decl <- tempfile(fileext = ".rds")
    saveRDS(sframe_plan_declarations(instrument, interpretations,
                                     sframe_md_keys(instrument, references)), tmp_decl)
    temp_rds <- c(temp_rds, tmp_decl)
    # The codebook table, charts and plan results, computed once here so the
    # template only prints them (naming decision 6).
    tmp_content <- tempfile(fileext = ".rds")
    saveRDS(sframe_report_content(instrument, data, plot_palette,
                                  include_analysis = include_analysis,
                                  results = plan_results, references = references), tmp_content)
    temp_rds <- c(temp_rds, tmp_content)
    # Normalised here, as sframe_quarto_param_args() normalises the other
    # paths, so a Windows path reaches Quarto with forward slashes.
    tmp_prov <- normalizePath(tempfile(fileext = ".rds"), winslash = "/", mustWork = FALSE)
    saveRDS(provenance, tmp_prov)
    temp_rds <- c(temp_rds, tmp_prov)
    on.exit(unlink(temp_rds, force = TRUE), add = TRUE)

    params <- list(
      instrument_path     = tmp_instr,
      data_path           = tmp_data,
      interpretations_path = tmp_interp,
      declarations_path   = tmp_decl,
      content_path        = tmp_content,
      provenance_path     = tmp_prov,
      include_quality     = include_quality && !is.null(data),
      include_reliability = include_reliability && !is.null(data),
      include_codebook    = include_codebook,
      include_missing     = include_missing && !is.null(data),
      include_descriptives = include_descriptives && !is.null(data),
      include_analysis    = include_analysis,
      include_models      = include_models,
      include_study       = include_study,
      include_distributions = include_distributions && !is.null(data),
      include_references  = include_references,
      include_provenance  = include_provenance,
      include_reproducibility = include_reproducibility,
      descriptives_scope  = descriptives_scope,
      show_code           = show_code,
      plot_palette        = plot_palette,
      instrument_hash     = sframe_hash_value(instrument),
      # Passed rather than looked up inside the template: Quarto renders in a
      # separate R session against the installed package, which is not
      # necessarily the build doing the rendering.
      analysis_seed       = as.character(
        sframe_report_seed(data, instrument, include_analysis)),
      # Empty means the template's own default.
      fig_width           = as.character(figures$width %||% ""),
      fig_height          = as.character(figures$height %||% ""),
      fig_dpi             = as.character(figures$dpi %||% ""),
      fig_format          = if (identical(figures$format, "svg")) "svg" else "",
      # Which Quarto rendered the report, and where it was found.
      quarto_found        = sframe_quarto_label(quarto)
    )

    # Quarto's Typst route draws SVG figures by default, as does an SVG
    # request. knitr draws them with R's own svg(), which on a Mac without
    # XQuartz opens nothing, so the PDF came out of Typst with no figures.
    # Where svg() fails, svglite draws them when installed, else PNG.
    fig_args <- character(0)
    if (identical(quarto_to, "typst") || identical(figures$format, "svg")) {
      fig_device <- sframe_report_svg_device()
      if (!identical(fig_device, "svg")) {
        params$fig_format <- if (identical(fig_device, "svglite")) "svg" else ""
        if (identical(fig_device, "png")) fig_args <- c("-M", "fig-format:png")
        rlang::inform(paste0(
          "R's svg() device cannot open here (on macOS it needs XQuartz), so the ",
          "report's figures are drawn with ",
          if (identical(fig_device, "svglite")) "svglite." else
            "PNG. install.packages(\"svglite\") gives SVG figures."),
          class = "sframe_report_progress")
      }
    }

    # The bibliography (0.4.3): every reference the instrument carries, the
    # host's, and all built-in method references. pandoc lists only those
    # actually cited, so carrying the full method set costs nothing.
    if (nzchar(style) && file.exists(style)) {
      sframe_bibliography(instrument, extra = bibliography_extra,
                          file = file.path(render_dir, "references.json"))
      file.copy(style, file.path(render_dir, "style.csl"), overwrite = TRUE)
      params$use_citations <- TRUE
    }

    param_args <- sframe_quarto_param_args(params)
    # Title, authors and the date label go in the front matter of the render
    # copy, as the bibliography does: Quarto 1.8 ignores a bibliography given
    # as -M metadata on the command line. Quarto labels the date "Published"
    # by default, which a report that has not been published should not say.
    # JSON strings are valid YAML, so toJSON() quotes each value safely.
    front <- sframe_report_front(report_title, report_authors, isTRUE(params$use_citations),
                                 include_references = include_references)
    qmd <- readLines(render_input, warn = FALSE)
    qmd <- qmd[!grepl("^title:", qmd) | seq_along(qmd) > grep("^---", qmd)[2]]
    qmd <- append(qmd, front, after = 1L)
    writeLines(qmd, render_input)
    # Render with the working directory set to the render dir so Quarto creates
    # its intermediate `*_files/libs` there and can inline them for
    # embed-resources. Output next to the input, then copy to the destination.
    # Using --output-dir elsewhere makes the self-contained bundling fail to
    # find quarto.js (it is created relative to the working directory).
    out_ext <- if (identical(format, "html")) "html" else format
    rendered <- file.path(render_dir, paste0("report.", out_ext))
    # Quarto prints nothing while it works, which for a minute looks like a hang.
    # Names the version, which decides what the report can do.
    q_version <- quarto$version %||% NA_character_
    rlang::inform(paste0("Rendering the report with Quarto",
                         if (!is.na(q_version) && nzchar(q_version)) paste0(" ", q_version) else "",
                         ". This usually takes under a minute."),
                  class = "sframe_report_progress")
    quarto_log <- character(0)
    quarto_ok <- tryCatch({
      old_wd <- getwd()
      on.exit(setwd(old_wd), add = TRUE)
      setwd(render_dir)
      status <- suppressWarnings(system2(
        quarto_bin,
        args = c(
          "render", "report.qmd",
          "--to", quarto_to,
          "--output", basename(rendered),
          param_args, fig_args, latex_args
        ),
        env = sframe_utf8_locale_env(),
        stdout = TRUE,
        stderr = TRUE
      ))
      setwd(old_wd)
      quarto_log <- status
      (is.null(attr(status, "status")) || identical(attr(status, "status"), 0L)) &&
        file.exists(rendered)
    }, error = function(e) FALSE)

    if (isTRUE(quarto_ok)) {
      # Numbered tables and figures with titles and alt text, as the
      # built-in engine writes them.
      if (identical(format, "html")) {
        html <- readLines(rendered, warn = FALSE, encoding = "UTF-8")
        writeLines(sframe_quarto_apa_floats(html), rendered, useBytes = TRUE)
      }
      if (identical(format, "docx")) tryCatch(sframe_docx_keep_rows(rendered), error = function(e) NULL)
      if (identical(format, "odt")) tryCatch(sframe_odt_fit(rendered), error = function(e) NULL)
      if (file.copy(rendered, dest, overwrite = TRUE)) {
        sframe_write_manifest(dest, instrument, data, record_paths$results, extra = style_obj,
                              rendering = list(engine = "quarto", converter = converter,
                                               quarto = quarto$version))
        res <- sframe_report_result(dest, "quarto", open)
        attr(res, "quarto") <- quarto_bin
        if (!is.null(converter)) attr(res, "converter") <- converter
        return(invisible(res))
      }
    }
    # The built-in engine writes HTML only, so a failed Word, OpenDocument or
    # PDF render stops with what Quarto said.
    if (!identical(format, "html")) {
      tail_log <- utils::tail(as.character(quarto_log), 40)
      rlang::abort(
        c(paste0("Quarto could not render the ", format, " report."),
          i = paste(tail_log, collapse = "\n")),
        class = c("sframe_quarto_failed", "sframe_error"))
    }
  }

  .render_report_html(
    instrument          = instrument,
    data                = data,
    output_path         = dest,
    include_quality     = include_quality && !is.null(data),
    include_reliability = include_reliability && !is.null(data),
    include_codebook    = include_codebook,
    include_missing     = include_missing && !is.null(data),
    include_descriptives = include_descriptives && !is.null(data),
    include_analysis    = include_analysis,
    include_models      = include_models,
    include_study       = include_study,
    include_distributions = include_distributions && !is.null(data),
    include_references  = include_references,
    include_provenance  = include_provenance,
    include_reproducibility = include_reproducibility,
    plot_palette        = plot_palette,
    interpretations     = interpretations,
    show_code           = show_code,
    title               = report_title,
    authors             = report_authors,
    descriptives_scope  = descriptives_scope,
    references          = references,
    csl                 = csl_style$path,
    plan_results        = plan_results,
    provenance          = provenance
  )
  sframe_write_manifest(dest, instrument, data, record_paths$results, extra = style_obj,
                        rendering = list(engine = "html", converter = NULL))

  sframe_report_result(dest, "html", open)
}

# The sources of the scales in a table, under it, or "" when none cites any.
sframe_scale_sources_html <- function(instrument, scale_ids) {
  scales <- instrument$scales %||% list()
  parts <- vapply(scale_ids, function(id) {
    sc <- Filter(function(s) identical(s$id, id), scales)
    cite <- sframe_cite_text(sframe_cited_keys(instrument, paste0("scale:", id)))
    if (!nzchar(cite)) return("")
    label <- if (length(sc)) sc[[1]]$label %||% id else id
    paste0(htmltools_escape(label), " ", cite)
  }, character(1))
  parts <- parts[nzchar(parts)]
  if (!length(parts)) return("")
  sprintf("<p class=\"tbl-note\"><em>Sources.</em> %s.</p>", paste(parts, collapse = "; "))
}

# The banner at the top of a built-in report. Quarto is the
# report engine, and the built-in engine writes a short plain results page
# with no parity promise, so the page says so and where to get Quarto.
sframe_builtin_banner <- function(plan = FALSE) {
  if (isTRUE(plan)) {
    return(paste0("<div class=\"sf-banner\" role=\"note\">This is the plain version of the plan, ",
                  "written without Quarto. ",
                  "<a href=\"https://quarto.org/docs/get-started/\" target=\"_blank\" rel=\"noopener\">",
                  "Install Quarto for the formatted PDF and Word versions</a>.</div>"))
  }
  paste0("<div class=\"sf-banner\" role=\"note\">This is the short results page ",
         "surveyframe writes without Quarto. ",
         "<a href=\"https://quarto.org/docs/get-started/\" target=\"_blank\" rel=\"noopener\">",
         "Install Quarto for the full formatted report</a>.</div>")
}

# The front matter render_report() adds to a report.qmd: title, authors, the
# date label and the bibliography. Quarto 1.8 ignores a bibliography given as
# -M metadata on the command line, so it goes here. Quarto labels the date
# "Published" by default, which a report that has not been published should
# not say. JSON strings are valid YAML, so toJSON() quotes each value safely,
# and a title holding a quote, a colon, a hash or a newline then --- stays a
# single string and leaves the front matter whole.
# The first 8 characters of the questionnaire's hash, as the top of a report
# gives it. The Provenance appendix has the full hashes.
sframe_short_hash <- function(instrument) {
  substr(sframe_hex(sframe_hash_value(instrument)), 1L, 8L)
}

# The questionnaire's amendments in one sentence, under the short hash at the
# top of a report, so the standard report, which leaves out Reproducibility,
# still says the questionnaire changed after it was first saved. NULL when there are none. `listed` is TRUE when the
# report's Reproducibility section lists them.
sframe_report_amendment_sentence <- function(instrument, listed = FALSE) {
  n <- tryCatch(nrow(sframe_get_amendments(instrument)), error = function(e) 0L)
  if (!length(n) || is.na(n) || n < 1L) return(NULL)
  noun <- if (n == 1L) "amendment" else "amendments"
  if (isTRUE(listed)) {
    return(sprintf("The questionnaire has %d %s, listed under Reproducibility.", n, noun))
  }
  sprintf("The questionnaire has %d %s. The full report, from render_report(sections = \"full\"), lists them.",
          n, noun)
}

# The sample in one sentence, as a student's report gives it: how many
# responses came in, how many the plan excluded and why, and how many the
# analyses use. With the quality report left out of the standard report,
# this is where the exclusions are reported.
sframe_report_sample_sentence <- function(data, instrument) {
  if (is.null(data) || !is.data.frame(data)) return(NULL)
  n_all <- nrow(sframe_unscreened(data))
  ex <- attr(data, "sframe_exclusions")
  if (is.null(ex) || !nrow(ex)) {
    off <- isTRUE(attr(data, "sframe_no_exclusions"))
    return(paste0("The analyses use all ", sframe_count_noun(n_all, "response"),
                  if (off) ", with the plan's exclusions switched off", "."))
  }
  qr <- tryCatch(sframe_report_quality(data, instrument), error = function(e) NULL)
  flags <- qr$flags
  why <- character(0)
  if (is.data.frame(flags) && nrow(flags)) {
    flags <- flags[flags$excluded, , drop = FALSE]
    phrase <- c("Attention check" = "failed an attention check",
                "Too fast" = "answered too fast",
                "Straight-lining" = "gave the same answer throughout",
                "Missing answers" = "left too many questions unanswered",
                "Duplicate" = "duplicated another response",
                "Outside the accepted range" = "gave an answer outside the accepted range")
    for (chk in intersect(names(phrase), unique(flags$check))) {
      k <- length(unique(flags$row[flags$check == chk]))
      why <- c(why, paste(k, phrase[[chk]]))
    }
  }
  paste0("Of ", sframe_count_noun(n_all, "response"), ", the plan excludes ",
         nrow(ex), if (length(why)) paste0(" (", sframe_and_list(why), ")"),
         ", so the analyses use the remaining ", nrow(data), ".")
}

# Which sections a report has when their include_* argument is NULL.
# Standard is the report a student writes; full is every section. Studio's
# Sections choice offers the same two, with Custom for any other mix.
sframe_report_section_defaults <- function(sections = c("standard", "full")) {
  full <- identical(match.arg(sections), "full")
  c(study = TRUE, quality = full, missing = full, descriptives = TRUE,
    distributions = full, reliability = TRUE, analysis = TRUE,
    references = TRUE, codebook = full, models = full, provenance = full,
    reproducibility = full)
}

sframe_report_front <- function(title, authors, use_citations, csl_file = "style.csl",
                                include_references = TRUE) {
  yaml_str <- function(s) as.character(jsonlite::toJSON(s, auto_unbox = TRUE))
  c(
    paste0("title: ", yaml_str(title)),
    if (length(authors)) c("author:", unlist(lapply(sframe_author_list(authors), function(a) {
      c(paste0("  - name: ", yaml_str(a$name)),
        if (!is.null(a$orcid)) paste0("    orcid: ", yaml_str(a$orcid)),
        if (!is.null(a$affiliation)) paste0("    affiliations: [", yaml_str(a$affiliation), "]"))
    }))),
    "language:", "  title-block-published: \"Rendered\"",
    if (isTRUE(use_citations)) c("bibliography: references.json", paste0("csl: ", yaml_str(csl_file)),
                                 "link-citations: true",
                                 # Citations stay in the text; the list goes.
                                 if (!isTRUE(include_references)) "suppress-bibliography: true")
  )
}

# The "-P name:value" arguments for a Quarto render.
#
# system2() joins its args into one command line, so a value containing a space
# used to split into several shell arguments. Each value is quoted here, which
# keeps it whole whatever it holds.
#
# Only the parameters that name a file are normalised. normalizePath() used to
# run over every character value, so the seed text "not applicable, no analysis
# plan run" was rewritten as an absolute path under the working directory.
sframe_quarto_param_names_path <- c("instrument_path", "data_path",
                                    "interpretations_path", "declarations_path",
                                    "content_path")

sframe_quarto_param_args <- function(params) {
  unlist(lapply(names(params), function(name) {
    value <- params[[name]]
    if (is.logical(value)) {
      value <- tolower(as.character(value))
    }
    if (is.character(value) && name %in% sframe_quarto_param_names_path &&
        nzchar(value)) {
      value <- normalizePath(value, winslash = "/", mustWork = FALSE)
    }
    c("-P", shQuote(paste0(name, ":", value)))
  }), use.names = FALSE)
}

# The 2 engines produce different documents from identical inputs, so a caller
# needs to know which one ran. It is announced 3 ways: a message for the
# console, an attribute for a script, and a line in the report for whoever
# opens the file later.
# The seed a report's numbers were produced under. run_analysis_plan() records
# it on its result; when there is no plan to run there is nothing random to
# reproduce, so the field says so rather than printing a seed that governed
# nothing.
# The seed the report's analysis ran under, or a statement that none did.
# Asking only whether data and a plan existed meant a report rendered with
# include_analysis = FALSE printed a seed beside the instrument hash, which
# reads as provenance for an analysis that never ran.
sframe_report_seed <- function(data, instrument, include_analysis = TRUE) {
  if (!isTRUE(include_analysis) || is.null(data) ||
      length(instrument$analysis_plan %||% list()) == 0) {
    return("not applicable, no analysis plan run")
  }
  formals(run_analysis_plan)$seed %||% "unseeded"
}

sframe_report_result <- function(dest, engine, open = FALSE,
                                 caller = parent.frame(2)) {
  # The full path: a relative output_file named only its basename, and a
  # reader could not tell where the report had gone.
  rlang::inform(
    paste0("Report rendered with the ",
           if (identical(engine, "quarto")) "Quarto" else "built-in HTML",
           " engine:\n", sframe_show_path(dest)),
    class = "sframe_report_engine"
  )
  if (isTRUE(open)) sframe_show(dest, quiet = TRUE)
  sframe_next_stage(
    "The report is written.",
    "share it with the .sframe file, whose hash lets a reader check the questionnaire.",
    caller = caller)
  attr(dest, "engine") <- engine
  invisible(dest)
}

# Drop entries that cannot be rendered: unnamed values, non-character
# values, and empty strings. Returns a named list of single strings, or an
# empty list, so downstream code can index it without further checks.
sframe_clean_interpretations <- function(interpretations) {
  if (is.null(interpretations)) return(list())
  if (!is.list(interpretations) && !is.character(interpretations)) {
    rlang::abort(
      "`interpretations` must be a named list or named character vector, named by research question id.",
      class = "sframe_error"
    )
  }
  interpretations <- as.list(interpretations)
  keys <- names(interpretations) %||% character(0)
  out <- list()
  for (i in seq_along(interpretations)) {
    key <- if (i <= length(keys)) keys[[i]] else ""
    value <- interpretations[[i]]
    if (!nzchar(key %||% "")) next
    if (!is.character(value) || length(value) != 1 || is.na(value)) next
    value <- trimws(value)
    if (!nzchar(value)) next
    out[[key]] <- value
  }
  out
}

.render_report_html <- function(
    instrument,
    data = NULL,
    output_path,
    include_quality = TRUE,
    include_reliability = TRUE,
    include_codebook = TRUE,
    include_missing = TRUE,
    include_descriptives = TRUE,
    include_analysis = TRUE,
    include_models = TRUE,
    include_study = include_analysis,
    include_distributions = include_descriptives,
    include_references = TRUE,
    include_provenance = TRUE,
    include_reproducibility = TRUE,
    plot_palette = "web",
    interpretations = list(),
    show_code = TRUE,
    title = NULL,
    authors = character(0),
    descriptives_scope = "full",
    references = NULL,
    csl = NULL,
    plan_results = NULL,
    provenance = NULL
) {
  meta <- instrument$meta %||% list()
  sections <- character(0)
  # Sections by name, assembled at the end in the order a reader needs: the
  # study, the data checks, the results, the references, then the appendices.
  sec <- list()

  # What the report was built from, first.
  # With no data the report is the pre-analysis plan, built by
  # sframe_plan_blocks() as the Quarto template builds it, with no results rows.
  # Demonstration data says so first.
  demo_lead <- if (sframe_is_demo_data(data)) {
    sprintf("<p class=\"sf-banner\" role=\"note\"><strong>%s.</strong> Every number, table and figure here was computed from it.</p>",
            sframe_demo_data_status)
  }
  if (is.null(data)) {
    ref_index <- sframe_reference_index(instrument, references)
    sections <- sframe_plan_html(sframe_plan_blocks(instrument, title = title, authors = authors,
                                                    references = references))
    if (!is.null(csl) && nzchar(csl) && !identical(basename(csl), "apa.csl")) {
      rlang::inform("The built-in HTML engine formats references in APA 7 only. Use Quarto for another citation style.",
                    class = "sframe_report_progress")
    }
  } else {
    if (!is.null(provenance) && isTRUE(include_provenance)) {
      sec$provenance <- sprintf("<section><h2>Provenance</h2>%s</section>",
                                .render_report_table(provenance, "Provenance"))
    }

    if (isTRUE(include_codebook)) {
      cb <- sframe_codebook(instrument)
      codebook_parts <- c(
        "<h2>Codebook</h2>",
        .render_report_table(sframe_codebook_items_display(cb), "Survey items",
          col.names = c("ID", "Label", "Type", "Response options", "Scale",
                        "Reverse", "Required", "Help text"))
      )
      if (nrow(cb$scales_table) > 0) {
        codebook_parts <- c(
          codebook_parts,
          .render_report_table(cb$scales_table, "Scale definitions",
            col.names = c("ID", "Label", "Method", "Items (n)", "Item IDs"))
        )
      }
      if (!is.null(cb$plan_table) && nrow(cb$plan_table) > 0) {
        codebook_parts <- c(
          codebook_parts,
          .render_report_table(cb$plan_table, "Pre-declared analysis plan",
            col.names = c("ID", "Research question", "Method", "Variables",
                          "Decision rule"))
        )
      }
      if (!is.null(cb$models_table) && nrow(cb$models_table) > 0) {
        codebook_parts <- c(
          codebook_parts,
          .render_report_table(cb$models_table, "Measurement and structural models",
            col.names = c("ID", "Label", "Type", "Engine", "Constructs", "Paths"))
        )
      }
      # Where each scale and item comes from, cited in text, as the Quarto
      # report lists them.
      sources <- c(
        vapply(instrument$scales %||% list(), function(sc) {
          cite <- sframe_cite_text(sframe_cited_keys(instrument, paste0("scale:", sc$id)))
          if (nzchar(cite)) sprintf("<li>Scale <em>%s</em>: %s</li>",
                                    htmltools_escape(sc$label %||% sc$id), cite) else ""
        }, character(1)),
        vapply(instrument$items %||% list(), function(it) {
          cite <- sframe_cite_text(sframe_cited_keys(instrument, paste0("item:", it$id)))
          if (nzchar(cite)) sprintf("<li>Item <code>%s</code>: %s</li>",
                                    htmltools_escape(it$id), cite) else ""
        }, character(1)))
      sources <- sources[nzchar(sources)]
      if (length(sources)) {
        codebook_parts <- c(codebook_parts, "<p><strong>Sources</strong></p>",
                            paste0("<ul>", paste(sources, collapse = ""), "</ul>"))
      }
      sec$codebook <- sprintf("<section>%s</section>", paste(codebook_parts, collapse = "\n"))
    }

    if (isTRUE(include_quality)) {
      qr <- tryCatch(sframe_report_quality(data, instrument), error = function(e) e)
      quality_html <- if (inherits(qr, "error")) {
        sprintf("<p>%s</p>", htmltools_escape(conditionMessage(qr)))
      } else {
        summary_tbl <- sframe_quality_summary_table(qr, sframe_exclusions_on(data))
        excl <- sframe_quality_exclusion_table(qr, sframe_exclusions_on(data))
        # When there is no straight-lining chart, say why rather than leaving a
        # gap. An absent chart otherwise reads as "nothing was flagged" when it
        # can equally mean "no scale was long enough to check".
        # A study with no scales has nothing to check for straight-lining,
        # and a note saying so is noise for its reader.
        note <- if (length(instrument$scales %||% list())) sframe_quality_plot_note(qr)
        paste(
          "<h2>Data Quality</h2>",
          .render_report_table(summary_tbl, "Quality summary"),
          if (!is.null(note)) sprintf("<p class=\"sf-note\">%s</p>",
                                      htmltools_escape(note)) else NULL,
          if (!is.null(excl)) paste0(
            .render_report_table(excl$table, "Respondents excluded under the plan"),
            sprintf("<p>%s</p>", htmltools_escape(excl$sentence))) else NULL,
          collapse = "\n"
        )
      }
      sec$quality <- sprintf("<section>%s</section>", quality_html)
    }

    if (isTRUE(include_missing)) {
      mr <- tryCatch(sframe_missing_data_results(data, instrument), error = function(e) e)
      missing_html <- if (inherits(mr, "error")) {
        sprintf("<h2>Missing Data</h2><p>%s</p>", htmltools_escape(conditionMessage(mr)))
      } else {
        patterns_display <- mr$patterns[, intersect(c("description", "n", "percent"), names(mr$patterns)), drop = FALSE]
        paste(
          "<h2>Missing Data</h2>",
          .render_report_table(sframe_report_labels(mr$item_missing, instrument), "Item-wise missingness"),
          .render_report_table(mr$respondent_missing, "Respondent-wise missingness"),
          .render_report_table(patterns_display, "Missing-data patterns"),
          .render_report_table(sframe_report_labels(mr$scale_missing_rules, instrument), "Scale missing rules"),
          collapse = "\n"
        )
      }
      sec$missing <- sprintf("<section>%s</section>", missing_html)
    }

    # The standard report leaves out the items a descriptive or frequency
    # research question reports, and the section when none is left.
    reported <- if (identical(descriptives_scope, "standard") && isTRUE(include_analysis))
      sframe_descriptives_reported(instrument) else list()
    dr <- if (isTRUE(include_descriptives))
      tryCatch(sframe_report_descriptives(instrument, data, skip = names(reported)),
               error = function(e) e)
    if (isTRUE(include_descriptives) && !is.null(dr)) {
      not_repeated <- sframe_descriptives_not_repeated(instrument, reported)
      descriptives_html <- if (inherits(dr, "error")) {
        sprintf("<h2>Descriptives</h2><p>%s</p>", htmltools_escape(conditionMessage(dr)))
      } else {
        paste(
          "<h2>Descriptives</h2>",
          if (!is.null(dr$centre)) .render_report_table(dr$centre, sframe_descriptives_titles[["centre"]], note = dr$note),
          if (!is.null(dr$shape)) .render_report_table(dr$shape, sframe_descriptives_titles[["shape"]], note = dr$note_shape %||% dr$note),
          if (!is.null(dr$categorical)) .render_report_table(dr$categorical, sframe_descriptives_titles[["categorical"]],
                                                             note = dr$note_categorical),
          if (!is.null(not_repeated)) sprintf("<p class=\"sf-not-repeated\">%s</p>", htmltools_escape(not_repeated)),
          collapse = "\n"
        )
      }
      sec$descriptives <- sprintf("<section>%s</section>", descriptives_html)
    }
    if (isTRUE(include_distributions)) {
      dist_html <- tryCatch(
        .render_report_distributions(instrument, data, plot_palette = plot_palette),
        error = function(e) ""
      )
      if (nzchar(dist_html)) sec$distributions <- dist_html
    }

    # Reliability is about scales, so a study without one has no section.
    if (isTRUE(include_reliability) && length(instrument$scales %||% list()) > 0) {
      rr <- tryCatch(sframe_reliability_results(data, instrument), error = function(e) e)
      reliability_html <- if (inherits(rr, "error")) {
        sprintf(
          "<h2>Reliability and validity</h2><p>%s</p>",
          htmltools_escape(conditionMessage(rr))
        )
      } else if (length(rr) == 0) {
        "<h2>Reliability and validity</h2><p>No scales with enough data were available for reliability analysis.</p>"
      } else {
        rel_tbl <- do.call(
          rbind,
          lapply(rr, function(scale) {
            data.frame(
              Scale = scale$label %||% scale$scale_id,
              Items = scale$n_items,
              N = scale$n,
              Alpha = if (!is.null(scale$alpha)) sframe_apa_number(scale$alpha, 2, bounded = TRUE) else sframe_not_applicable_cell,
              Omega = if (!is.null(scale$omega_t)) sframe_apa_number(scale$omega_t, 2, bounded = TRUE) else sframe_not_applicable_cell,
              stringsAsFactors = FALSE
            )
          })
        )
        paste(
          "<h2>Reliability and validity</h2>",
          "<p>Cronbach's alpha and McDonald's omega total by scale. Omega above alpha means the items load unequally on their scale.</p>",
          .render_report_table(rel_tbl, "Scale reliability"),
          if (any(rel_tbl$Omega == sframe_not_applicable_cell))
            sprintf("<p class=\"tbl-note\"><em>Note.</em> %s</p>", htmltools_escape(sframe_omega_dash_note)),
          sframe_scale_sources_html(instrument, vapply(rr, function(s) s$scale_id, character(1))),
          sframe_validity_html(tryCatch(sframe_scale_validity(data, instrument), error = function(e) NULL)),
          collapse = "\n"
        )
      }
      sec$reliability <- sprintf("<section>%s</section>", reliability_html)
    }

    if (isTRUE(include_analysis) && length(instrument$analysis_plan %||% list()) > 0) {
      analysis_html <- .render_report_analysis_section(instrument, data,
                                                       plot_palette = plot_palette,
                                                       interpretations = interpretations,
                                                       show_code = show_code,
                                                       results = plan_results,
                                                       keys = sframe_md_keys(instrument, references))
      sec$analysis <- sprintf("<section>%s</section>", analysis_html)
    }
    # The study the plan serves opens the report, before the data checks.
    # The sample sentence sits in the study, or opens Results when the report
    # has no study section.
    sample <- sframe_report_sample_sentence(data, instrument)
    if (isTRUE(include_study)) {
      study_html <- sframe_study_html(instrument, sframe_md_keys(instrument, references), sample)
      if (nzchar(study_html)) sec$study <- sprintf("<section>%s</section>", study_html)
    }
    if (!is.null(sample) && is.null(sec$study) && !is.null(sec$analysis)) {
      sec$analysis <- sub("<h2>Results</h2>", paste0("<h2>Results</h2>\n<p class=\"sf-sample\">",
                                                    htmltools_escape(sample), "</p>"),
                          sec$analysis, fixed = TRUE)
    }

    if (isTRUE(include_models) && length(instrument$models %||% list()) > 0) {
      sec$models <- sprintf("<section>%s</section>", .render_report_model_section(instrument))
    }

    # The engine and the analysis seed sit next to the hash deliberately. The
    # hash says which instrument this report describes. The engine says which of
    # the 2 renderers produced it, since they produce different documents. The
    # seed says what would be needed to get the same numbers again, because
    # every bootstrap interval in the report depends on it.
    repro_tbl <- data.frame(
      Field = c("Questionnaire version", "Questionnaire hash", "Rendering engine", "Analysis seed", "Generated"),
      Value = c(
        instrument$meta$version %||% "",
        sframe_hash_value(instrument),
        "built-in HTML",
        as.character(sframe_report_seed(data, instrument, include_analysis)),
        format(Sys.time(), "%Y-%m-%d %H:%M %Z")
      ),
      stringsAsFactors = FALSE
    )
    if (isTRUE(include_reproducibility)) sec$repro <- sprintf(
      "<section><h2>Reproducibility</h2>%s%s</section>",
      .render_report_table(repro_tbl, "Reproducibility details"),
      .render_report_amendments(instrument, sframe_md_keys(instrument, references))
    )

    # The order: the study, the data checks and the results, then the
    # References, then the appendices. The built-in engine has no citation
    # processor, so [@key] is resolved here and the list is APA 7.
    main_order <- c("study", "quality", "missing", "descriptives", "distributions",
                    "reliability", "analysis")
    appendix_order <- c("codebook", "models", "provenance", "repro")
    main <- paste(c(sprintf("<p class=\"sf-software\">%s</p>", htmltools_escape(sframe_software_sentence)),
                    unlist(sec[intersect(main_order, names(sec))], use.names = FALSE)), collapse = "\n")
    appendix <- paste(unlist(sec[intersect(appendix_order, names(sec))], use.names = FALSE), collapse = "\n")
    ref_index <- sframe_reference_index(instrument, references)
    body_text <- paste(main, appendix, sep = "\n")
    refs_html <- sframe_references_section_html(ref_index, body_text)
    sections <- c(sframe_resolve_citations_html(main, ref_index),
                  if (nzchar(refs_html) && isTRUE(include_references)) refs_html,
                  if (nzchar(appendix)) sframe_resolve_citations_html(appendix, ref_index))
  }
  if (!is.null(csl) && nzchar(csl) && !identical(basename(csl), "apa.csl")) {
    rlang::inform("The built-in HTML engine formats references in APA 7 only. Use Quarto for another citation style.",
                  class = "sframe_report_progress")
  }

  title <- htmltools_escape(title %||% meta$title %||% "Survey report")
  subtitle <- paste(c(
    if (length(authors)) htmltools_escape(paste(sframe_author_names(authors), collapse = ", ")),
    sprintf("Version %s", htmltools_escape(meta$version %||% "")),
    # The questionnaire's short hash at the top of every report, so the hash
    # shows with the Provenance appendix left out.
    sprintf("Questionnaire hash <code>%s</code>", sframe_short_hash(instrument))
  ), collapse = " &middot; ")
  amend <- sframe_report_amendment_sentence(instrument, listed = isTRUE(include_reproducibility))
  if (!is.null(amend)) {
    call <- htmltools_escape('render_report(sections = "full")')
    subtitle <- paste0(subtitle, "</p>\n<p class=\"meta sf-amendments\">",
                       sub(call, paste0("<code>", call, "</code>"), htmltools_escape(amend), fixed = TRUE))
  }

  html <- sprintf(
    paste(
      "<!DOCTYPE html>",
      "<html lang=\"en\">",
      "<head>",
      "<meta charset=\"UTF-8\">",
      "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1.0\">",
      "<title>%s</title>",
      "<style>",
      "/* Brand palette as CSS variables: a theme is a one-line change here.",
      "   --sf-accent is the AA-safe teal (>= 4.5:1 on white). */",
      ":root {",
      "  --sf-ink: #1a1a2e;",
      "  --sf-accent: #0e7c7a;",
      "  --sf-muted: #52606d;",
      "  --sf-faint: #5b6b80;",
      "  --sf-line: #d9e2ec;",
      "  --sf-panel: #f8fafc;",
      "  --sf-rule: #000;",
      "}",
      "body { font-family: system-ui, -apple-system, 'Segoe UI', Roboto, sans-serif; max-width: 900px; margin: 0 auto; padding: 32px 20px; color: var(--sf-ink); line-height: 1.6; }",
      "h1, h2, h3 { color: var(--sf-ink); }",
      "a { color: var(--sf-accent); }",
      "section { margin: 0 0 28px; padding-bottom: 12px; border-bottom: 1px solid var(--sf-line); }",
      "table { display: block; overflow-x: auto; max-width: 100%%; border-collapse: collapse; margin: 16px 0 2px; font-size: .93em; }",
      "caption { text-align: left; font-size: .95em; margin-bottom: 4px; }",
      "figure { margin: 16px 0; } figcaption { font-size: .95em; margin-bottom: 4px; }",
      "thead tr { border-top: 2px solid var(--sf-rule); border-bottom: 1px solid var(--sf-rule); }",
      "tbody tr:last-child td { border-bottom: 2px solid var(--sf-rule); }",
      "th, td { border: none; padding: 5px 12px; text-align: left; vertical-align: top; }",
      "th { font-weight: 700; background: none; }",
      "th.num, td.num { text-align: right; font-variant-numeric: tabular-nums; }",
      "th[colspan] { text-align: center; border-bottom: 1px solid var(--sf-rule); }",
      "thead tr + tr { border-top: none; }",
      ".tbl-note { font-size: .85em; font-style: italic; color: #333; margin-top: 3px; margin-bottom: 16px; }",
      ".meta { color: var(--sf-muted); margin-bottom: 24px; }",
      "/* Each research question set apart by space alone, no box or rule. */",
      ".rq-block { margin: 2.75rem 0 0; }",
      ".apa { color: var(--sf-ink); }",
      ".references .csl-entry { padding-left: 2em; text-indent: -2em; margin-bottom: 8px; }",
      ".csl-entry.sf-note { color: var(--sf-muted); font-style: italic; }",
      ".sf-banner { margin: 0 0 24px; padding: 10px 14px; border: 1px solid var(--sf-line); border-left: 4px solid var(--sf-accent); background: var(--sf-panel); }",
      ".sf-foot { text-align: center; font-size: 12px; color: var(--sf-faint); margin-top: 48px; padding-top: 16px; border-top: 1px solid #eee; }",
      ".sf-foot a { color: var(--sf-accent); font-weight: 600; text-decoration: none; }",
      "/* Print (and PDF via pagedown): paginate cleanly, keep a result",
      "   block and a table's header with its rows, drop the panel tint. */",
      "@media print {",
      "  body { max-width: none; padding: 0; }",
      "  section { border-bottom: none; }",
      "  .rq-block { break-inside: avoid; }",
      "  table { display: table; overflow-x: visible; }",
      "  thead { display: table-header-group; }",
      "  tr, img { break-inside: avoid; }",
      "  h2, h3 { break-after: avoid; }",
      "  a { color: var(--sf-ink); text-decoration: none; }",
      "}",
      "</style>",
      "</head>",
      "<body>",
      "<h1>%s</h1>",
      "<p class=\"meta\">%s</p>",
      "%s",
      "%s",
      "<div class=\"sf-foot\">Built with <a href=\"https://cran.r-project.org/package=surveyframe\" target=\"_blank\" rel=\"noopener\">surveyframe</a></div>",
      "</body>",
      "</html>",
      sep = "\n"
    ),
    title,
    title,
    subtitle,
    paste0(sframe_resolve_citations(
      sframe_sources_html(instrument, "instrument", "Draws on") |>
        sub(pattern = "^<p>", replacement = "<p class=\"meta\">"), ref_index),
      sframe_builtin_banner(plan = is.null(data))),
    paste(c(demo_lead, sections), collapse = "\n")
  )

  # Every table and figure numbered in reading order.
  writeLines(sframe_apa_number_floats(html), output_path)
  invisible(output_path)
}

.render_report_analysis_section <- function(instrument, data = NULL,
                                            plot_palette = "web",
                                            interpretations = list(),
                                            show_code = TRUE,
                                            results = NULL,
                                            keys = sframe_md_keys(instrument)) {
  plan <- instrument$analysis_plan %||% list()
  if (length(plan) == 0) {
    return("")
  }

  # What the block declared before the data prints above its result, and
  # the interpretation below it, as a plain paragraph after the result and
  # its chart. An interpretation never stands in for an empty decision rule.
  # The sources of the hypotheses beside them, then the block's own.
  declaration_html <- function(b) {
    id <- as.character(b$block_id %||% b$id %||% "")[1]
    paste0(sframe_declaration_html(b, keys),
           sframe_sources_html(instrument, paste0("hypothesis:", id), "Sources for the hypotheses"),
           sframe_sources_html(instrument, paste0("plan:", id)))
  }
  interp_html <- function(block) {
    sframe_field_html(sframe_written_interpretation(block, interpretations), keys)
  }
  rq_html <- function(q, i) {
    sframe_field_html(gsub("\\s*\n\\s*", " ", q %||% paste("Research Question", i)), keys,
                      inline = TRUE)
  }

  blocks <- if (is.null(data)) {
    vapply(seq_along(plan), function(i) {
      rq <- plan[[i]]
      declared <- declaration_html(rq)
      extra <- interp_html(rq)
      paste(
        c(
          "<div class=\"rq-block\">",
          sprintf("<h3>RQ %d: %s</h3>", i,
                  rq_html(rq$research_question, i)),
          sprintf("<p><strong>Planned test:</strong> %s</p>",
                  htmltools_escape(sframe_analysis_method(rq))),
          sprintf("<p><strong>Variables:</strong> %s</p>",
                  htmltools_escape(paste(sframe_analysis_vars(rq), collapse = ", "))),
          if (nzchar(declared)) declared,
          if (nzchar(extra)) extra,
          "</div>"
        ),
        collapse = "\n"
      )
    }, character(1))
  } else {
    # render_report() passes the results it computed once for both engines.
    if (is.null(results)) {
      results <- tryCatch(
        run_analysis_plan(data, instrument,
                          plots = requireNamespace("ggplot2", quietly = TRUE),
                          plot_palette = plot_palette),
        error = function(e) e
      )
    }
    if (inherits(results, "error")) {
      return(sprintf(
        "<h2>Results</h2><p>%s</p>",
        htmltools_escape(conditionMessage(results))
      ))
    }

    vapply(seq_along(results), function(i) {
      result <- results[[i]]
      # The table and chart are titled by the block and its question, as
      # sframe_format_result() titles them, not by a generic "Results table".
      rq_label <- sframe_result_float_title(result, i)
      table_html <- ""
      if (is.data.frame(result[["table"]])) {
        table_html <- .render_report_table(sframe_report_result_table(result[["table"]]), rq_label,
                                           note = sframe_result_table_note(result))
      }
      # The chart for this result renders directly under its table, as one
      # unit per research question, rather than in a separate section.
      plot_html <- ""
      if (!is.null(result$plot)) {
        img <- tryCatch(
          .render_report_ggplot_png(sframe_figure_plot(result$plot),
                                    alt = paste("Chart of the result for", rq_label)),
          error = function(e) NULL
        )
        if (!is.null(img)) plot_html <- sframe_apa_figure(img, rq_label, note = result$figure_note)
      }
      # Regression diagnostics are four separate panels, not one plot, so
      # they render as four stacked images beneath the main chart rather
      # than forcing a combined-grob dependency just to arrange them.
      if (is.list(result$diagnostic_plots)) {
        diag_imgs <- vapply(seq_along(result$diagnostic_plots), function(di) {
          # The panel's own title ("Residuals vs fitted") names it in the
          # caption, where "Regression diagnostic panel 1" could not.
          panel <- result$diagnostic_plots[[di]]
          what <- sframe_plot_title(panel)
          cap <- if (nzchar(what)) sprintf("%s for %s", what, rq_label)
                 else sprintf("Regression diagnostic panel %d for %s", di, rq_label)
          img <- tryCatch(
            .render_report_ggplot_png(sframe_figure_plot(panel), alt = cap),
            error = function(e) NULL
          )
          sframe_apa_figure(img, cap) %||% ""
        }, character(1))
        plot_html <- paste(c(plot_html, diag_imgs[diag_imgs != ""]), collapse = "\n")
      }
      # A second chart beside the first (first contact section 4a).
      for (ep in result$extra_plots %||% list()) {
        ep_title <- paste0(rq_label, ": ", ep$title)
        img <- tryCatch(.render_report_ggplot_png(sframe_figure_plot(ep$plot), alt = ep_title), error = function(e) NULL)
        if (!is.null(img)) plot_html <- paste(c(plot_html, sframe_apa_figure(img, ep_title)), collapse = "\n")
      }
      declared <- declaration_html(result)
      extra <- interp_html(result)
      # A CFA/SEM/PLS-SEM syntax block has no table or chart to show: its
      # entire output is the generated syntax text, so that goes where a
      # table or chart normally would rather than leaving the block blank.
      syntax_html <- if (!is.null(result$syntax)) {
        sprintf("<pre><code>%s</code></pre>", htmltools_escape(result$syntax))
      } else ""
      # sframe_extract_quotes() attaches $quotes (topic, rank, respondent, quote) to
      # a topic-model result: a second, separate table alongside the main
      # $table rather than a substitute for it, so it renders through the
      # same generic table builder under its own heading, mirroring the
      # $syntax pattern instead of a separate render_text_section().
      quotes_html <- if (is.data.frame(result$quotes) && nrow(result$quotes) > 0) {
        .render_report_table(result$quotes, "Representative quotes")
      } else ""
      # A second table the result carries: the quanteda runner's leading
      # features, or a moderation's conditional slopes at the moderator's own
      # values. Both were retained by their runner, asked for by its prompt,
      # and rendered by neither engine. Same pattern as $quotes and $syntax.
      supplement <- sframe_result_supplement(result)
      features_html <- if (!is.null(supplement)) {
        .render_report_table(supplement$table, supplement$caption, note = supplement$note)
      } else ""
      # The statistical call behind the numbers, folded away so it is there for
      # a reader who wants it and out of the way for one who does not. Showing
      # the run_analysis_plan() wrapper instead would say nothing about which
      # test ran with which options.
      code_html <- if (isTRUE(show_code)) {
        code <- sframe_report_result_code(result)
        if (is.null(code)) "" else sprintf(
          "<details class=\"sf-code\"><summary>Show R code</summary><pre><code>%s</code></pre></details>",
          htmltools_escape(paste(code, collapse = "\n")))
      } else ""
      paste(
        c(
          "<div class=\"rq-block\">",
          sprintf("<h3>RQ %d: %s</h3>", i,
                  rq_html(result$research_question, i)),
          if (nzchar(declared)) declared,
          if (sframe_result_exploratory(result))
            sprintf("<p class=\"sf-exploratory\"><strong>%s</strong></p>", sframe_exploratory_label),
          sprintf("<p class=\"apa\"><strong>Result:</strong> %s</p>",
                  if (!is.null(result$apa)) sframe_apa_html(result$apa)
                  else htmltools_escape(result$error %||% "")),
          if (!is.null(result$advisory) && is.null(result$error))
            sprintf("<p class=\"sf-advisory\"><strong>Note:</strong> %s</p>",
                    sframe_apa_html(result$advisory)),
          table_html,
          plot_html,
          syntax_html,
          features_html,
          quotes_html,
          code_html,
          if (nzchar(extra)) extra,
          "</div>"
        ),
        collapse = "\n"
      )
    }, character(1))
  }

  setup <- if (isTRUE(show_code)) sprintf(
    "<details class=\"sf-code\"><summary>R setup for the code under each result</summary><pre><code>%s</code></pre></details>",
    htmltools_escape(paste(sframe_report_code_setup, collapse = "\n")))
  paste(c("<h2>Results</h2>", setup, blocks), collapse = "\n")
}

# The study at the head of the plan section: the
# problem, its sources, and the trace from objectives to research questions.
sframe_study_html <- function(instrument, keys = sframe_md_keys(instrument), sample = NULL) {
  s <- sframe_report_study(instrument)
  if (is.null(s)) return("")
  paste(c(
    "<div class=\"sf-study\">", "<h2>Study</h2>",
    if (length(s$problem)) sframe_labelled_html("Problem", s$problem, keys),
    sframe_sources_html(instrument, "study"),
    if (!is.null(sample)) sprintf("<p class=\"sf-sample\">%s</p>", htmltools_escape(sample)),
    if (!is.null(s$trace)) .render_report_table(s$trace, "Objectives and the research questions that serve them"),
    if (length(s$unlinked)) sprintf("<p class=\"tbl-note\">Research questions that name no objective: %s.</p>",
                                    htmltools_escape(s$unlinked)),
    "</div>"), collapse = "\n")
}

.render_report_model_section <- function(instrument) {
  models <- instrument$models %||% list()
  blocks <- vapply(models, function(model) {
    json <- htmltools_escape(sframe_model_json(model, pretty = TRUE))
    syntax <- tryCatch(
      switch(
        model$type,
        cfa = sframe_syntax_cfa(instrument = instrument, model = model),
        cb_sem = sframe_syntax_sem(model, instrument = instrument),
        pls_sem = sframe_syntax_pls(model),
        efa = sframe_syntax_efa(unlist(lapply(sframe_model_constructs(model), function(con) con$items))),
        ""
      ),
      error = function(e) paste0("Model syntax could not be generated: ", conditionMessage(e))
    )
    sprintf(
      paste(
        "<div class=\"rq-block\">",
        "<h3>%s</h3>",
        "<p><strong>Type:</strong> %s &nbsp; <strong>Engine:</strong> %s</p>%s",
        "<h4>Syntax</h4><pre>%s</pre>",
        "<h4>Model JSON</h4><pre>%s</pre>",
        "</div>",
        sep = "\n"
      ),
      htmltools_escape(model$label %||% model$id),
      htmltools_escape(model$type %||% ""),
      htmltools_escape(model$engine %||% ""),
      sframe_sources_html(instrument, paste0("model:", model$id %||% "")),
      htmltools_escape(syntax),
      json
    )
  }, character(1))

  paste(c("<h2>Model Appendix</h2>", blocks), collapse = "\n")
}

# Render a base-R plot to a base64-embedded PNG <img> for the HTML fallback.
.render_report_plot_png <- function(draw, height = 320, alt = "chart") {
  tmp <- tempfile(fileext = ".png")
  on.exit(unlink(tmp), add = TRUE)
  s <- .sframe_figure_env$settings %||% list()
  res <- s$dpi %||% 150
  grDevices::png(tmp, width = (s$width %||% 7.5) * res,
                 height = (s$height %||% (height / 96)) * res, res = res, bg = "white")
  ok <- tryCatch({ draw(); TRUE }, error = function(e) FALSE)
  grDevices::dev.off()
  if (!isTRUE(ok) || !file.exists(tmp)) return(NULL)
  raw <- readBin(tmp, "raw", file.info(tmp)$size)
  sprintf(
    "<img alt=\"%s\" style=\"max-width:100%%;height:auto\" src=\"data:image/png;base64,%s\">",
    htmltools_escape(alt), openssl::base64_encode(raw)
  )
}

# Render a ggplot object to a base64-embedded PNG <img> for the HTML
# fallback, same embedding pattern as .render_report_plot_png() above but
# for the ggplot2 objects run_analysis_plan(plots = TRUE) attaches.
.render_report_ggplot_png <- function(gg, alt = "result chart") {
  if (!requireNamespace("ggplot2", quietly = TRUE)) return(NULL)
  s <- .sframe_figure_env$settings %||% list()
  # An SVG request falls back to PNG where this R cannot write SVG.
  svg <- identical(s$format, "svg") && sframe_svg_available()
  tmp <- tempfile(fileext = if (svg) ".svg" else ".png")
  on.exit(unlink(tmp), add = TRUE)
  ok <- tryCatch({
    ggplot2::ggsave(tmp, gg, width = s$width %||% 7.2, height = s$height %||% 4.2,
                    dpi = s$dpi %||% 150, bg = "white")
    TRUE
  }, error = function(e) FALSE)
  if (!isTRUE(ok) || !file.exists(tmp)) return(NULL)
  raw <- readBin(tmp, "raw", file.info(tmp)$size)
  sprintf(
    "<img alt=\"%s\" style=\"max-width:100%%;height:auto\" src=\"data:image/%s;base64,%s\">",
    htmltools_escape(alt), if (svg) "svg+xml" else "png", openssl::base64_encode(raw)
  )
}

# The descriptives as both report engines print them, for the instrument's
# items in the data. Items answered with numbers get 2 tables, so each fits a
# page in every format: centre and spread (counts, M, SD, Mdn, IQR, range),
# then shape and interval (skewness, kurtosis, SE, the CI and, when weights
# are given, the weighted mean). Items answered with categories or in words
# have no mean, so they get their own table: their counts and, for
# categories, the most frequent answer and its share. A row of dashes for
# them said nothing. The group column goes when there is
# no split.
# The items an attention check reads. Their answers test the respondent, not
# the topic, so the Data Quality section reports them and the descriptives
# and response distributions leave them out: a mean of "please choose Agree"
# beside the substantive items describes nothing.
sframe_check_item_ids <- function(instrument) {
  unique(as.character(unlist(lapply(instrument$checks %||% list(),
                                    function(k) k$item_id), use.names = FALSE)))
}

sframe_report_descriptives <- function(instrument, data, weights = NULL,
                                       skip = character(0)) {
  # An item answered in its own column, and each row of a matrix, which is a
  # rated item of its own stored as <id>__<row>. The rows were left out, so a
  # matrix had no descriptives.
  checked <- sframe_check_item_ids(instrument)
  items <- Filter(function(i) !(i$id %in% checked), instrument$items %||% list())
  ids <- unique(unlist(lapply(items, function(i) {
    if (i$id %in% colnames(data)) i$id
    else if (identical(i$type, "matrix"))
      intersect(sframe_item_response_columns(instrument, i), colnames(data))
  }), use.names = FALSE))
  # The standard report leaves out what a descriptive or frequency research
  # question already reports, a matrix's rows with it. NULL when nothing is
  # left, so the section is left out.
  if (length(skip)) {
    matrix_rows <- unlist(lapply(Filter(function(i) i$id %in% skip, items), function(i)
      sframe_item_response_columns(instrument, i)), use.names = FALSE)
    kept <- setdiff(ids, c(skip, matrix_rows))
    if (length(ids) && !length(kept)) return(NULL)
    ids <- kept
  }
  if (!length(ids)) {
    # Only items answered in several columns (a multiple choice, a ranking, a
    # comparison), which have no single value to describe.
    charted <- any(vapply(items, function(i) i$type %in% c("multiple_choice", "ranking"),
                          logical(1)))
    rlang::abort(paste0(
      "Every item here is answered in several columns, so none has descriptive statistics. ",
      if (charted) "Their answers are charted under Response distributions."
      else "Their answers are analysed under Results."), class = "sframe_error")
  }
  dr <- sframe_descriptives_results(data, variables = ids, weights = weights)
  raw_ids <- as.character(dr$table$variable)
  tab <- sframe_report_labels(dr$table, instrument)
  if ("group" %in% names(tab) && all(tab$group == "All")) tab$group <- NULL
  if ("weighted_mean" %in% names(tab) && all(is.na(tab$weighted_mean))) {
    tab$weighted_mean <- NULL
  }
  keys <- intersect(c("variable", "group"), names(tab))
  counts <- c(keys, "n", "valid_n", "missing_n")
  categorical <- tab$valid_n > 0 & is.na(tab$mean)
  rows_of <- function(cells, keep) {
    out <- cells[keep, , drop = FALSE]
    attr(out, "sframe_table_spec") <- attr(cells, "sframe_table_spec")
    rownames(out) <- NULL
    out
  }
  cells <- rows_of(sframe_apa_cells(tab), !categorical)
  centre <- intersect(c(counts, "mean", "sd", "median", "iqr", "min", "max"), names(cells))
  shape <- setdiff(names(cells), centre)
  numeric_part <- if (any(!categorical)) list(
    centre = sframe_table_columns(cells, centre),
    shape = sframe_table_columns(cells, c(keys, shape)))

  cat_tab <- NULL
  cat_note <- NULL
  if (any(categorical)) {
    grouped <- "group" %in% names(tab)
    mode_of <- function(id) {
      labels <- sframe_item_value_labels(instrument, id)
      # A date has a most frequent day; only text typed in words has no mode.
      is_date <- any(vapply(instrument$items %||% list(), function(i)
        identical(i$id, id) && identical(i$type, "date"), logical(1)))
      if (grouped || (!length(labels) && !is_date)) return(c(NA_character_, NA_real_))
      v <- as.character(data[[id]])
      v <- v[!is.na(v) & nzchar(v)]
      if (!length(v)) return(c(NA_character_, NA_real_))
      f <- table(v)
      top <- names(f)[f == max(f)]
      shown <- ifelse(top %in% names(labels), unname(labels[top]), top)
      c(paste(shown, collapse = "; "), round(100 * max(f) / length(v), 1))
    }
    modes <- t(vapply(raw_ids[categorical], mode_of, character(2)))
    cat_df <- tab[categorical, counts, drop = FALSE]
    cat_df$mode <- modes[, 1]
    cat_df$mode_percent <- suppressWarnings(as.numeric(modes[, 2]))
    rownames(cat_df) <- NULL
    cat_tab <- sframe_apa_cells(cat_df)
    no_mode <- is.na(cat_df$mode)
    if (any(no_mode)) {
      cat_tab[no_mode, c("mode", "mode_percent")] <- sframe_not_applicable_cell
    }
    cat_note <- paste(c(
      "Mode % is the most frequent answer's share of valid answers; tied answers are listed together.",
      if (any(no_mode)) "A dash marks an answer typed in words, which has no mode.",
      "Each item's full distribution is under Response distributions."), collapse = " ")
  }
  list(centre = numeric_part$centre,
       shape = numeric_part$shape,
       categorical = cat_tab,
       titles = sframe_descriptives_titles,
       note = NULL,
       note_shape = if (!is.null(numeric_part)) sframe_shape_note,
       note_categorical = cat_note)
}
# The estimators behind the shape and interval table, named so a reader can
# match them against other software.
# The plain reading comes first, the estimator names after it.
sframe_shape_note <- paste(
  "Skewness and kurtosis are 0 for a normal distribution. SE is the standard",
  "error of the mean, and the confidence interval is the t interval for the",
  "mean. Skewness is b1 and kurtosis b2 \u2212 3 (type 3 in e1071). SPSS and",
  "jamovi print the bias-adjusted G1 and G2, which run a little further from 0",
  "in small samples.")

sframe_descriptives_titles <- c(
  centre = "Descriptive statistics: centre and spread",
  shape = "Descriptive statistics: shape and interval",
  categorical = "Items answered with categories or in words")

# The items a descriptive or frequency research question reports, each with
# the numbers of the research questions that report it, as the report numbers
# them. The standard report's Descriptives leaves them out.
sframe_descriptives_reported <- function(instrument) {
  plan <- instrument$analysis_plan %||% list()
  item_ids <- vapply(instrument$items %||% list(), function(i) as.character(i$id), character(1))
  out <- list()
  for (k in seq_along(plan)) {
    if (!(as.character(plan[[k]]$test %||% "")[1] %in% c("descriptives", "frequency"))) next
    # Named under the block's roles, or as variables in an older plan.
    vars <- c(sframe_role_values(plan[[k]]$roles %||% list(), "variables"),
              as.character(unlist(plan[[k]]$variables %||% list())))
    for (v in intersect(vars, item_ids))
      out[[v]] <- unique(c(out[[v]], k))
  }
  out
}

# The line under a standard Descriptives table naming what it left out:
# Reported under its research question and not repeated here: "How old are
# you?" (RQ 2).
sframe_descriptives_not_repeated <- function(instrument, reported) {
  if (!length(reported)) return(NULL)
  labels <- vapply(names(reported), function(id) {
    item <- Filter(function(i) identical(i$id, id), instrument$items %||% list())
    lab <- if (length(item)) as.character(item[[1]]$label %||% id)[1] else id
    sprintf("\u201c%s\u201d (RQ %s)", trimws(gsub("\\s+", " ", lab)),
            paste(reported[[id]], collapse = ", "))
  }, character(1))
  paste0(if (length(labels) == 1) "Reported under its research question"
         else "Reported under their research questions",
         " and not repeated here: ", sframe_and_list(labels), ".")
}

# The R code under each result: the surveyframe line that gives it, then the
# same analysis in base R where the package can write it. Both run after the
# setup printed once at the head of Results. Every result has code.
# The last line keeps the rows the analyses used, without the respondents
# the plan's data quality question excludes, so the check code below each
# result reproduces its numbers.
sframe_report_code_setup <- c(
  "library(surveyframe)",
  "instrument <- read_sframe(\"questionnaire.sframe\")",
  "responses  <- read_responses(\"responses.csv\", instrument)",
  "scored     <- score_scales(responses, instrument,",
  "                           keep_items = TRUE, keep_meta = TRUE)",
  "results    <- run_analysis_plan(responses, instrument)",
  "excluded   <- attr(results, \"exclusions\")$respondent",
  "analysed   <- scored[!scored$respondent_id %in% excluded, ]")

# Each result's code stands on its own: where `results` comes from, the
# result's table, the exported function that computes the block where there
# is one, then code that checks the numbers without surveyframe.
sframe_report_result_code <- function(result) {
  id <- as.character(result$block_id %||% "")[1]
  ref <- if (length(id) && !is.na(id) && nzchar(id)) sprintf("results[[\"%s\"]]", id) else "results"
  sf <- c("# With surveyframe (results and analysed come from the R setup at the start of Results)",
          if (is.data.frame(result$table)) paste0(ref, "$table") else ref)
  direct <- sframe_report_direct_call(result)
  if (length(direct)) sf <- c(sf, "# The same numbers from the function that computes them", direct)
  base <- tryCatch(sframe_syntax_result(result, data_expr = "analysed"), error = function(e) NULL)
  c(sf, if (length(base)) c("", "# Check it without surveyframe", base))
}

# The exported function behind a block, for the methods that have one.
sframe_report_direct_call <- function(result) {
  vars <- result$variables %||% result$variable
  if (identical(result$test, "descriptives") && length(vars) && is.null(result$split_by) &&
      is.null(result$weights)) {
    return(sprintf("sframe_descriptives_results(analysed, variables = c(%s))",
                   paste(sprintf("\"%s\"", vars), collapse = ", ")))
  }
  character(0)
}

# Every report says, in its text, which software produced it, so a reader
# can cite it and reproduce it. [@key] resolves in both engines; the
# References list then carries both works.
sframe_software_sentence <- "This report was produced with surveyframe [@surveyframe] in R [@r_core]."

# The 2 software references as APA 7 text, for a template run without a
# bibliography.
sframe_software_refs <- function() {
  cits <- sframe_citations_for_test("")
  unname(unlist(cits[intersect(c("surveyframe", "r_core"), names(cits))]))
}

# Omega needs at least 3 items, so a 2-item scale shows a dash in its place.
sframe_omega_dash_note <- "A dash marks omega for a scale of fewer than 3 items, which omega needs."

# An APA 7 table marks a cell that does not apply with a dash.
sframe_not_applicable_cell <- "\u2014"
sframe_not_applicable_note <- paste(
  "A dash marks a statistic that does not apply to an item answered with",
  "categories.")

# What the Quarto template prints, computed here inside the namespace
# (naming decision 6): the codebook's display table, the distribution
# charts, and the plan results, each with its supplement table. The
# built-in engine computes the same things with the same functions, so the
# 2 engines report the same numbers. `results` is a character string when
# the plan could not run, and NULL when there is no data or no plan.
sframe_report_content <- function(instrument, data = NULL, plot_palette = "web",
                                  include_analysis = TRUE, results = NULL,
                                  references = NULL) {
  keys <- sframe_md_keys(instrument, references)
  items_d <- sframe_codebook_items_display(sframe_codebook(instrument))
  items_d$reverse  <- ifelse(items_d$reverse,  "Yes", "")
  items_d$required <- ifelse(items_d$required, "Yes", "")
  names(items_d) <- c("ID", "Label", "Type", "Response options", "Scale",
                      "Reverse", "Required", "Help text")
  # render_report() passes the results it computed once for both engines.
  if (inherits(results, "error")) results <- conditionMessage(results)
  if (is.null(results) && !is.null(data) && isTRUE(include_analysis) &&
      length(instrument$analysis_plan) > 0) {
    results <- tryCatch(
      run_analysis_plan(data, instrument,
                        plots = requireNamespace("ggplot2", quietly = TRUE),
                        plot_palette = plot_palette),
      error = function(e) conditionMessage(e))
  }
  if (is.list(results)) {
    # The table and chart titles, escaped for the template's HTML, as
    # the built-in engine titles them.
    results <- Map(function(r, i) {
      sup <- sframe_result_supplement(r)
      if (!is.null(sup)) sup$caption_html <- htmltools_escape(sup$caption)
      r["supplement"] <- list(sup)
      title <- sframe_result_float_title(r, i)
      r$caption_html <- htmltools_escape(title)
      r$caption_text <- title
      r$research_question_md <- sframe_field_md_line(r$research_question, keys)
      # The result sentence and its advisory with italic symbols in every
      # engine.
      if (!is.null(r$apa)) r$apa_md <- sframe_apa_markdown(r$apa)
      if (!is.null(r$advisory)) r$advisory_md <- sframe_apa_markdown(r$advisory)
      r$exploratory <- sframe_result_exploratory(r)
      r$code_lines <- sframe_report_result_code(r)
      r$exploratory_label <- sframe_exploratory_label
      r$figure_open <- sframe_apa_figure_open(title, paste("Chart of the result for", title))
      for (k in seq_along(r$extra_plots)) {
        ep_title <- paste0(title, ": ", r$extra_plots[[k]]$title)
        r$extra_plots[[k]]$caption_text <- ep_title
        r$extra_plots[[k]]$figure_open <- sframe_apa_figure_open(ep_title, ep_title)
      }
      r
    }, results, seq_along(results))
  }
  descriptives_full <- if (!is.null(data)) tryCatch(
    sframe_report_descriptives(instrument, data),
    error = function(e) conditionMessage(e))
  reported <- if (!is.null(data) && isTRUE(include_analysis)) sframe_descriptives_reported(instrument) else list()
  charts <- sframe_report_charts(instrument, data, plot_palette)
  for (k in seq_along(charts)) {
    charts[[k]]$figure_open <- sframe_apa_figure_open(charts[[k]]$title, charts[[k]]$alt)
  }
  # Why a straight-lining chart is absent, escaped for the template.
  quality_note <- NULL
  if (!is.null(data)) {
    qr <- tryCatch(sframe_report_quality(data, instrument), error = function(e) NULL)
    note <- if (!is.null(qr) && length(instrument$scales %||% list())) sframe_quality_plot_note(qr)
    if (!is.null(note)) quality_note <- htmltools_escape(note)
  }
  list(codebook_items = items_d, charts = charts, results = results,
       # Labels for the ids report tables would otherwise print, and the
       # dash and its note, so the template needs no internal function.
       labels = sframe_label_lookup(instrument),
       not_applicable_cell = sframe_not_applicable_cell,
       software_sentence = sframe_software_sentence,
       code_setup = sframe_report_code_setup,
       software_sentence_plain = sframe_resolve_citations(sframe_software_sentence, list()),
       software_refs = sframe_software_refs(),
       omega_dash_note = sframe_omega_dash_note,
       authors = sframe_author_lines(instrument$meta$authors),
       study = sframe_report_study(instrument, keys),
       research_questions_md = vapply(instrument$analysis_plan %||% list(), function(b)
         sframe_field_md_line(b$research_question, keys), character(1)),
       amendment_notes_md = sframe_amendment_notes_md(instrument, keys),
       amendments = sframe_report_amendments(instrument),
       quality_note = quality_note,
       plan_md = if (is.null(data)) sframe_plan_md(sframe_plan_blocks(instrument, references = references)),
       demo_data = sframe_is_demo_data(data),
       descriptives = descriptives_full,
       sample_md = {
         ss <- sframe_report_sample_sentence(data, instrument)
         if (!is.null(ss)) sframe_md_escape(ss)
       },
       # The standard report's table: the items no descriptive or frequency
       # research question reports, NULL when none is left, and the line
       # naming what it left out.
       descriptives_standard = if (length(reported)) tryCatch(
         sframe_report_descriptives(instrument, data, skip = names(reported)),
         error = function(e) conditionMessage(e)) else descriptives_full,
       descriptives_not_repeated_md = {
         nr <- sframe_descriptives_not_repeated(instrument, reported)
         if (!is.null(nr)) sframe_md_escape(nr)
       },
       # CR, AVE and HTMT beside alpha and omega, for the Reliability and
       # validity section of both engines and Studio's screen.
       validity = if (!is.null(data)) tryCatch(sframe_scale_validity(data, instrument),
                                               error = function(e) NULL))
}

# The validity tables in the built-in report, under the reliability table:
# CR and AVE by scale, HTMT between scales, the note and any flags. [@key]
# citations are resolved with the rest of the main text.
sframe_validity_html <- function(v) {
  if (is.null(v)) return("")
  paste(c(
    if (is.data.frame(v$table)) .render_report_table(v$table, "Composite reliability and average variance extracted"),
    if (is.data.frame(v$htmt)) .render_report_table(v$htmt, "Heterotrait-monotrait ratio (HTMT) between scales"),
    sprintf("<p class=\"tbl-note\"><em>Note.</em> %s</p>", htmltools_escape(v$note)),
    if (length(v$flags)) paste0("<p><strong>To check:</strong></p><ul>",
                                paste0("<li>", htmltools_escape(v$flags), "</li>", collapse = ""), "</ul>")
  ), collapse = "\n")
}

# The amendment list in the built-in report, under Reproducibility: the
# version a reader holds and how it got there.
.render_report_amendments <- function(instrument, keys = sframe_md_keys(instrument)) {
  tab <- sframe_report_amendments(instrument)
  if (is.null(tab)) return("<p>No amendments are recorded.</p>")
  # Each deviation report formatted below the table, which keeps it as typed.
  notes <- vapply(seq_len(nrow(tab)), function(k) {
    sframe_labelled_html(sprintf("Deviation report, amendment %d", k), tab$`Deviation report`[k], keys)
  }, character(1))
  paste0(sprintf("<h3>Amendments (%d)</h3>", nrow(tab)),
         .render_report_table(tab, "Amendments, oldest first"),
         paste(notes[nzchar(notes)], collapse = "\n"))
}

# The deviation reports as Markdown for the Quarto template.
sframe_amendment_notes_md <- function(instrument, keys = sframe_md_keys(instrument)) {
  tab <- sframe_report_amendments(instrument)
  if (is.null(tab)) return(character(0))
  out <- vapply(seq_len(nrow(tab)), function(k) {
    sframe_labelled_md(sprintf("Deviation report, amendment %d", k),
                       sframe_field_md(tab$`Deviation report`[k], keys))
  }, character(1))
  out[nzchar(out)]
}

# Distribution charts (item bars, grouped Likert scales, matrix questions,
# multi-selects and scale scores), one spec per chart. Both report engines
# draw from these specs: the built-in engine embeds each as an image, and
# render_report() hands them to the Quarto template, which only prints them
# (naming decision 6). Each spec has a heading, a figure title, alt text, an
# optional note, and either `plot` (a ggplot) or `draw` (a function drawing
# with base graphics, with `height` in pixels where it needs more room).
sframe_report_charts <- function(instrument, data, plot_palette = "web") {
  if (is.null(data)) return(list())
  theme <- instrument$render$theme %||% "#16B3B1"
  if (!grepl("^#[0-9A-Fa-f]{3,6}$", theme)) theme <- "#16B3B1"
  has_ggplot <- requireNamespace("ggplot2", quietly = TRUE)
  choice_by <- function(id) {
    for (c in instrument$choices %||% list()) if (identical(c$id, id)) return(c)
    NULL
  }
  checked <- sframe_check_item_ids(instrument)
  q_items <- Filter(
    function(i) !(i$type %in% c("section_break", "text_block")) && !(i$id %in% checked),
    instrument$items %||% list()
  )
  specs <- list()
  add <- function(heading, title, alt = title, plot = NULL, draw = NULL,
                  height = NULL, note = NULL) {
    if (is.null(plot) && is.null(draw)) return(invisible())
    specs[[length(specs) + 1L]] <<- list(
      heading = heading, title = title, alt = alt, note = note,
      plot = plot, draw = draw, height = height)
  }
  item_spec <- function(item, plot = NULL, draw = NULL, height = NULL, note = NULL) {
    label <- item$label %||% item$id
    add(label, paste("Answers to:", label), plot = plot, draw = draw,
        height = height, note = note)
  }

  # A scale's separate Likert items get one grouped diverging chart, the
  # same way a matrix question's rows do, instead of scattering a related
  # batch of items across several single-item charts. group_of[[item_id]]
  # points back to which scale's group it belongs to, and rendered_groups
  # tracks which groups have already produced their one chart.
  scale_groups <- sframe_likert_scale_groups(instrument)
  group_of <- character(0)
  for (g in scale_groups) {
    ids <- vapply(g$items, function(i) i$id, character(1))
    group_of[ids] <- g$scale_id
  }
  rendered_groups <- character(0)

  for (item in q_items) {
    t <- item$type
    if (item$id %in% names(group_of)) {
      gid <- group_of[[item$id]]
      if (has_ggplot) {
        if (!gid %in% rendered_groups) {
          rendered_groups <- c(rendered_groups, gid)
          g <- scale_groups[[gid]]
          gg <- sframe_plot_likert_scale(g$items, data, g$choice_set, g$title,
                                         palette = plot_palette)
          add(g$title, paste("Answers to:", g$title), plot = gg)
        }
        # The group's one chart covers every member item.
        next
      }
      # Without ggplot2 there is no grouped chart, and skipping here removed
      # these items' distributions altogether, though the base-graphics
      # single-item chart below can draw every one of them. A missing optional
      # package should cost the grouping, not the information.
    }
    if (identical(t, "matrix")) {
      # A matrix question has no base response column, only one expanded
      # <id>__<row> column per row, so it needs its own existence check and
      # its own chart: every row grouped together, not one chart per row.
      if (has_ggplot) {
        cs <- choice_by(item$choice_set %||% "")
        item_spec(item, plot = sframe_plot_likert_matrix(item, data, cs,
                                                         palette = plot_palette))
      }
      next
    }
    # A multiple-choice question posts one indicator column per option, named
    # item__option, and never a column of its own, so requiring the parent
    # column dropped every collected multi-select from this section. The
    # indicators are counted here and the denominator is stated, since each
    # respondent may pick more than one.
    if (identical(t, "multiple_choice") && !item$id %in% names(data)) {
      cs <- choice_by(item$choice_set %||% "")
      cols <- sframe_item_expansion_columns(instrument, list(item))
      cols <- setdiff(cols, sframe_other_text_columns(instrument, list(item)))
      present <- intersect(cols, names(data))
      if (length(present) == 0) next
      picked <- vapply(present, function(cn) {
        sum(as.character(data[[cn]]) %in% c("1", "TRUE", "true", "yes"),
            na.rm = TRUE)
      }, numeric(1))
      labels <- sub(paste0("^", item$id, "__"), "", present)
      if (!is.null(cs)) {
        hit <- match(labels, as.character(cs$values))
        labels[!is.na(hit)] <- cs$labels[hit[!is.na(hit)]]
        if (isTRUE(cs$allow_other)) labels[is.na(hit) & labels == "other"] <- "Other"
      }
      names(picked) <- labels
      if (!sum(picked)) next
      item_spec(item, draw = local({
        picked <- picked
        function() {
          op <- graphics::par(mar = c(4, 9, 1, 1)); on.exit(graphics::par(op))
          graphics::barplot(rev(picked), horiz = TRUE, las = 1, col = theme,
                            border = "white", xlab = "Respondents")
        }
      }), note = sprintf("%d respondents, who could pick more than one.", nrow(data)))
      next
    }
    if (!item$id %in% names(data)) next
    col <- data[[item$id]]
    if (t %in% c("likert", "single_choice", "multiple_choice")) {
      cs <- choice_by(item$choice_set %||% "")
      freq <- if (!is.null(cs)) {
        f <- table(factor(col, levels = as.character(cs$values)))
        names(f) <- cs$labels
        f
      } else {
        table(col)
      }
      if (!sum(freq)) next
      if (identical(t, "likert") && length(freq) >= 2) {
        # A Likert item is an ordered agree/disagree scale: a diverging bar
        # shows which way opinion leans, unlike a plain frequency bar.
        item_spec(item, draw = local({
          freq <- freq
          function() sframe_draw_likert_diverging(freq, theme, palette = plot_palette)
        }), height = if (length(freq) <= 5) 320 else 320 + 22 * length(freq))
      } else if (has_ggplot) {
        # Shares theme_surveyframe() (theme_classic()-based) with every
        # other chart in the report.
        item_spec(item, plot = sframe_plot_item_chart(item, col, cs, palette = plot_palette))
      } else {
        item_spec(item, draw = local({
          freq <- freq
          function() {
            op <- graphics::par(mar = c(4, 11, 1, 1)); on.exit(graphics::par(op))
            graphics::barplot(freq, horiz = TRUE, las = 1, col = theme,
                              border = NA, xlab = "Frequency", cex.names = .8)
          }
        }))
      }
    } else if (t %in% c("numeric", "slider", "rating")) {
      num <- suppressWarnings(as.numeric(col)); num <- num[!is.na(num)]
      if (!length(num)) next
      if (has_ggplot) {
        item_spec(item, plot = sframe_plot_item_chart(item, col, NULL, palette = plot_palette))
      } else {
        item_spec(item, draw = local({
          num <- num
          label <- item$label
          function() {
            op <- graphics::par(mar = c(4, 4, 1, 1)); on.exit(graphics::par(op))
            graphics::hist(num, col = theme, border = "white", main = NULL,
                           xlab = label, ylab = "Count", las = 1)
          }
        }))
      }
    }
  }

  # Scale figures plot the scores score_scales() computes, so the method,
  # reversal, weights and min_valid the instrument declares all apply. A row
  # mean of the item columns ignored every one of them, so a declared sum of
  # 2 and 4 was published as 3.
  scale_scores <- NULL
  scale_error <- NULL
  if (length(instrument$scales %||% list()) > 0) {
    scale_scores <- tryCatch(
      score_scales(data, instrument, keep_items = FALSE, keep_meta = FALSE),
      error = function(e) {
        scale_error <<- conditionMessage(e)
        NULL
      })
  }
  for (sc in instrument$scales %||% list()) {
    if (is.null(scale_scores) || !sc$id %in% names(scale_scores)) next
    scores <- scale_scores[[sc$id]]
    scores <- scores[!is.na(scores)]
    if (!length(scores)) next
    label <- sc$label %||% sc$id
    heading <- paste0(label, " (scale score)")
    title <- paste("Distribution of", label, "scale scores")
    alt <- paste(label, "scale score distribution")
    if (has_ggplot) {
      add(heading, title, alt, plot = sframe_plot_scale_chart(scores, label,
                                                              palette = plot_palette))
    } else {
      add(heading, title, alt, draw = local({
        scores <- scores
        function() {
          op <- graphics::par(mar = c(4, 4, 1, 1)); on.exit(graphics::par(op))
          graphics::hist(scores, col = theme, border = "white", main = NULL,
            xlab = paste0(label, " score"), ylab = "Count", las = 1)
          graphics::abline(v = mean(scores), col = "#dc2626", lwd = 2, lty = 2)
        }
      }))
    }
  }
  attr(specs, "scale_error") <- scale_error
  specs
}

# Distribution plots for the built-in HTML engine, each spec embedded as an
# image under its heading.
.render_report_distributions <- function(instrument, data, plot_palette = "web") {
  if (is.null(data)) return("")
  specs <- sframe_report_charts(instrument, data, plot_palette)
  blocks <- character(0)
  if (!is.null(attr(specs, "scale_error"))) {
    blocks <- sprintf("<p><em>Scale scores could not be computed: %s</em></p>",
                      htmltools_escape(attr(specs, "scale_error")))
  }
  for (s in specs) {
    img <- if (!is.null(s$plot)) {
      .render_report_ggplot_png(sframe_figure_plot(s$plot), alt = s$alt)
    } else if (!is.null(s$height)) {
      .render_report_plot_png(s$draw, height = s$height, alt = s$alt)
    } else {
      .render_report_plot_png(s$draw, alt = s$alt)
    }
    if (is.null(img)) next
    note <- if (!is.null(s$note)) sprintf("<p class=\"hint\">%s</p>", htmltools_escape(s$note)) else ""
    blocks <- c(blocks, sprintf("<h3>%s</h3>%s%s", htmltools_escape(s$heading), note,
                                sframe_apa_figure(img, s$title)))
  }
  if (!length(blocks)) return("")
  sprintf("<section><h2>Response distributions</h2>%s</section>",
          paste(blocks, collapse = "\n"))
}

# Turn snake_case data-frame names into "Title Case" table headings, e.g.
# "research_question" -> "Research question", "n_items" -> "N items".
# Labels for variable ids while run_analysis_plan() draws its charts, so a
# chart names "Satisfaction" where the instrument says so, and never the bare
# id "sat". Set only for the duration of a plot call, by
# .sframe_with_plot_labels().
.sframe_plot_label_env <- new.env(parent = emptyenv())

.sframe_with_plot_labels <- function(lookup, code, instrument = NULL) {
  old <- .sframe_plot_label_env$lookup
  old_instrument <- .sframe_plot_label_env$instrument
  .sframe_plot_label_env$lookup <- lookup
  .sframe_plot_label_env$instrument <- instrument
  on.exit({
    .sframe_plot_label_env$lookup <- old
    .sframe_plot_label_env$instrument <- old_instrument
  }, add = TRUE)
  force(code)
}

# An item's coded values as its choice labels, in the choice set's order, so a
# chart shows "In person" where the data hold "in_person". Codes the set lacks,
# and every code outside a labelled plot call, stay as they are.
.sframe_plot_value_labels <- function(item_id, codes) {
  labs <- sframe_item_value_labels(.sframe_plot_label_env$instrument, item_id)
  codes <- as.character(codes)
  if (!length(labs)) return(factor(codes))
  shown <- ifelse(codes %in% names(labs), unname(labs[codes]), codes)
  factor(shown, levels = unique(c(unname(labs), shown)))
}

.sframe_title_case_names <- function(names) {
  lookup <- .sframe_plot_label_env$lookup
  vapply(names, function(nm) {
    if (length(lookup) && !is.na(nm) && nm %in% names(lookup)) {
      return(unname(lookup[[nm]]))
    }
    words <- strsplit(gsub("_", " ", nm), " ")[[1]]
    if (!length(words)) return(nm)
    words[words == "prop"] <- "proportion"
    words[1] <- paste0(toupper(substring(words[1], 1, 1)), substring(words[1], 2))
    paste(words, collapse = " ")
  }, character(1), USE.NAMES = FALSE)
}

.render_report_table <- function(x, caption = NULL, note = NULL, col.names = NULL) {
  if (!is.data.frame(x) || nrow(x) == 0) {
    return("")
  }

  # Cells as every report engine prints them: p by its own rules, the rest to
  # 2 decimals, blanks for missing values. The table spec they carry gives
  # each column's heading, alignment and group, and the table's note.
  # A table formatted already keeps the spec it was formatted by: its
  # cells are text now, and a spec rebuilt from them would read as text.
  if (is.null(attr(x, "sframe_table_spec"))) x <- sframe_apa_cells(x)
  spec <- attr(x, "sframe_table_spec")
  cols <- spec$columns

  # Headings from the spec: symbols set as APA 7 sets them, other names in
  # words, unless the caller supplies its own.
  own <- !is.null(col.names)
  display_names <- if (own) htmltools_escape_each(col.names) else cols$heading_html
  align <- ifelse(cols$align == "right", " class=\"num\"", "")
  # An interval's 2 bounds sit under 1 spanning heading, "95% CI", with
  # Lower and Upper beneath, as APA 7 sets them.
  grouped <- !own && any(nzchar(cols$group))
  header <- if (grouped) {
    top <- character(0); k <- 1L
    while (k <= nrow(cols)) {
      g <- cols$group[k]
      if (nzchar(g)) {
        span <- 1L
        while (k + span <= nrow(cols) && identical(cols$group[k + span], g)) span <- span + 1L
        top <- c(top, sprintf("<th scope=\"colgroup\" colspan=\"%d\" class=\"num\">%s</th>", span, htmltools_escape(g)))
        k <- k + span
      } else {
        top <- c(top, sprintf("<th scope=\"col\" rowspan=\"2\"%s>%s</th>", align[k], display_names[k]))
        k <- k + 1L
      }
    }
    sub_names <- sub(".*CI (lower|upper|<em>LL</em>|<em>UL</em>)$", "\\1",
                     display_names[nzchar(cols$group)])
    sub_names <- paste0(toupper(substr(sub_names, 1, 1)), substring(sub_names, 2))
    paste0("<tr>", paste(top, collapse = ""), "</tr><tr>",
           paste(sprintf("<th scope=\"col\" class=\"num\">%s</th>", sub_names), collapse = ""), "</tr>")
  } else {
    paste0("<tr>", paste(sprintf("<th scope=\"col\"%s>%s</th>", align, display_names), collapse = ""), "</tr>")
  }
  rows <- paste(
    apply(x, 1, function(row) {
      cells <- paste(
        sprintf("<td%s>%s</td>", align, htmltools_escape_each(as.character(row))),
        collapse = ""
      )
      sprintf("<tr>%s</tr>", cells)
    }),
    collapse = "\n"
  )

  # Numbered with the rest of the document's tables.
  cap_html <- if (!is.null(caption) && nzchar(caption)) sframe_apa_caption(caption) else ""

  tbl_html <- sprintf(
    "<table>%s<thead>%s</thead><tbody>%s</tbody></table>",
    cap_html, header, rows
  )

  # No significance stars: the cells give each p value, so the note only
  # spells out the headings' abbreviations.
  note_text <- paste(c(note, if (!own) spec$note), collapse = " ")

  note_html <- if (nzchar(note_text)) {
    sprintf('<p class="tbl-note"><em>Note.</em> %s</p>',
            htmltools_escape(note_text))
  } else ""

  paste0(tbl_html, note_html)
}


# Column widths in twips for a table of cell texts (`rows`, the header row
# first), at most `width` wide. Each column is as wide as its longest cell,
# about 105 twips a character at 10 point plus the cell margins, and never
# narrower than the longest word in any of its cells, at 130 twips a
# character since capitals and digits run wider (RQ1 broke at 105), so a
# word or number never breaks; a header of 8 characters or fewer stays on 1
# line. A table that
# fits keeps that width, as a table set by hand would; a wider one is shrunk
# to `width` by narrowing its text columns. NULL when no row has `ncol`
# cells. Word (sframe_docx_fit_tables()) and OpenDocument
# (sframe_odt_fit_tables()) share it.
sframe_fit_col_widths <- function(rows, ncol, width) {
  need <- rep(0, ncol); floor_w <- rep(216, ncol)
  for (k in seq_along(rows)) {
    txt <- rows[[k]]
    if (length(txt) != ncol) next
    need <- pmax(need, nchar(txt) * 105 + 216)
    floor_w <- pmax(floor_w, vapply(strsplit(txt, "\\s+"), function(x) max(c(0, nchar(x))), numeric(1)) * 130 + 216)
    if (k == 1) floor_w <- pmax(floor_w, ifelse(nchar(txt) <= 8, nchar(txt) * 130 + 216, 0))
  }
  if (!ncol || !all(need > 0)) return(NULL)
  need <- pmax(need, floor_w)
  over <- sum(need) - width
  free <- need > floor_w
  if (over > 0 && any(free)) {
    give <- need[free] - floor_w[free]
    need[free] <- need[free] - min(over, sum(give)) * give / sum(give)
  }
  if (sum(need) > width) need <- need * width / sum(need)
  round(need)
}

# A Word table row never splits across 2 pages. pandoc writes no cantSplit
# and a Lua filter cannot reach row properties, so the rendered file is
# edited. utils::zip() needs a zip program; without one the report stays as
# pandoc wrote it, which only lets a long row break at a page end.
# pandoc sets a Word table's column widths on a fixed 5.5-inch basis, so a
# table in a landscape section (report-tables.lua) filled half the page and
# its numbers wrapped. Each table's grid is scaled to the text width of the
# section it sits in: 9026 twips portrait and 13958 landscape, A4 with
# 1-inch margins. A section ends at the paragraph holding its sectPr.
sframe_docx_fit_tables <- function(xml) {
  # pandoc writes the body's closing sectPr over several lines, hence (?s)
  # in each pattern. Tables after the last sectPr sit in a portrait part.
  ends <- gregexpr("(?s)<w:sectPr>.*?</w:sectPr>", xml, perl = TRUE)[[1]]
  if (ends[1] < 0) return(xml)
  stops <- c(ends + attr(ends, "match.length") - 1L)
  starts <- c(1L, stops + 1L)
  parts <- substring(xml, starts, c(stops, nchar(xml)))
  small <- "<w:sz w:val=\"20\" /><w:szCs w:val=\"20\" />"
  fit_table <- function(t, width, landscape) {
    g <- regmatches(t, regexpr("(?s)<w:tblGrid>.*?</w:tblGrid>", t, perl = TRUE))
    w <- as.numeric(regmatches(g, gregexpr("(?<=w:w=\")[0-9]+", g, perl = TRUE))[[1]])
    natural <- NA_real_
    if (length(w) && sum(w) > 0) {
      rows <- regmatches(t, gregexpr("(?s)<w:tr>.*?</w:tr>", t, perl = TRUE))[[1]]
      cell_text <- function(cl) paste(regmatches(cl, gregexpr("(?<=>)[^<]+(?=</w:t>)", cl, perl = TRUE))[[1]], collapse = "")
      texts <- lapply(rows, function(r) vapply(regmatches(r, gregexpr("(?s)<w:tc>.*?</w:tc>", r, perl = TRUE))[[1]],
                                               cell_text, character(1), USE.NAMES = FALSE))
      fitted <- sframe_fit_col_widths(texts, length(w), width)
      w <- if (is.null(fitted)) w * width / sum(w) else fitted
      w <- round(w)
      natural <- sum(w)
      t <- sub("(?s)<w:tblGrid>.*?</w:tblGrid>",
               paste0("<w:tblGrid>", paste0("<w:gridCol w:w=\"", w, "\" />", collapse = ""), "</w:tblGrid>"),
               t, perl = TRUE)
      # Each cell's own width, which Word reads before the grid.
      t <- gsub("<w:tcW [^>]*/>", "<w:tcW w:type=\"auto\" w:w=\"0\" />", t, perl = TRUE)
    }
    # APA 7 rules: a line above the table, below the header row and at the
    # foot, and no vertical lines or cell grid.
    apa_borders <- paste0("<w:tblBorders>",
      "<w:top w:val=\"single\" w:sz=\"8\" w:space=\"0\" w:color=\"000000\" />",
      "<w:left w:val=\"nil\" />",
      "<w:bottom w:val=\"single\" w:sz=\"8\" w:space=\"0\" w:color=\"000000\" />",
      "<w:right w:val=\"nil\" />",
      "<w:insideH w:val=\"nil\" />",
      "<w:insideV w:val=\"nil\" />",
      "</w:tblBorders>")
    t <- gsub("(?s)<w:tcBorders>.*?</w:tcBorders>", "", t, perl = TRUE)
    # Word reads table properties in a fixed order (tblStyle, tblW, jc, ...,
    # tblBorders, tblLayout, tblCellMar, tblLook): centred and ruled, placed
    # after the width.
    pr <- regmatches(t, regexpr("(?s)<w:tblPr>.*?</w:tblPr>", t, perl = TRUE))
    if (length(pr)) {
      pr2 <- gsub("(?s)<w:jc [^>]*/>|<w:tblBorders>.*?</w:tblBorders>", "", pr, perl = TRUE)
      add_pr <- paste0("<w:jc w:val=\"center\" />", apa_borders)
      pr2 <- if (grepl("<w:tblW [^>]*/>", pr2, perl = TRUE)) {
        sub("(<w:tblW [^>]*/>)", paste0("\\1", add_pr), pr2, perl = TRUE)
      } else if (grepl("<w:tblStyle [^>]*/>", pr2, perl = TRUE)) {
        sub("(<w:tblStyle [^>]*/>)", paste0("\\1", add_pr), pr2, perl = TRUE)
      } else {
        sub("<w:tblPr>", paste0("<w:tblPr>", add_pr), pr2, fixed = TRUE)
      }
      t <- sub(pr, pr2, t, fixed = TRUE)
    }
    # The header rows' rule, a bottom border on each of their cells, after
    # the cell's width and span as Word expects. Header rows are those pandoc
    # marks to repeat on each page; without any, the first row.
    rule <- "<w:tcBorders><w:bottom w:val=\"single\" w:sz=\"6\" w:space=\"0\" w:color=\"000000\" /></w:tcBorders>"
    rule_row <- function(r) {
      # pandoc writes an empty cell's properties as <w:tcPr />, and a cell
      # may hold only 1 tcPr.
      r <- gsub("<w:tcPr />", "<w:tcPr></w:tcPr>", r, fixed = TRUE)
      r <- gsub("<w:tc>(?!<w:tcPr>)", "<w:tc><w:tcPr></w:tcPr>", r, perl = TRUE)
      gsub("(<w:tcPr>(?:<w:tcW [^>]*/>)?(?:<w:gridSpan [^>]*/>)?(?:<w:vMerge[^>]*/>)?)",
           paste0("\\1", rule), r, perl = TRUE)
    }
    rm_ <- gregexpr("(?s)<w:tr>.*?</w:tr>", t, perl = TRUE)
    rws <- regmatches(t, rm_)[[1]]
    if (length(rws)) {
      is_head <- grepl("<w:tblHeader", rws, fixed = TRUE)
      if (!any(is_head)) is_head[1] <- TRUE
      rws[is_head] <- vapply(rws[is_head], rule_row, character(1), USE.NAMES = FALSE)
      regmatches(t, rm_) <- list(rws)
    }
    if (!is.na(natural)) width <- min(width, natural)
    # The table's own width in twips too: a width of 100% was read against
    # the first section's page by LibreOffice.
    t <- sub("<w:tblW [^>]*/>", sprintf("<w:tblW w:type=\"dxa\" w:w=\"%d\" />", width), t, perl = TRUE)
    # Table text is 10 point, as APA 7 allows for tables (never below 9), so numbers stay on 1 line.
    t <- gsub("<w:r><w:rPr>", paste0("<w:r><w:rPr>", small), t, fixed = TRUE)
    t <- gsub("<w:r>(?!<w:rPr>)", paste0("<w:r><w:rPr>", small, "</w:rPr>"), t, perl = TRUE)
    t
  }
  fit <- function(part) {
    sect <- regmatches(part, regexpr("(?s)<w:sectPr>.*?</w:sectPr>$", part, perl = TRUE))
    landscape <- length(sect) > 0 && grepl("w:orient=\"landscape\"", sect, fixed = TRUE)
    width <- if (landscape) 13958 else 9026
    m <- gregexpr("(?s)<w:tbl>.*?</w:tbl>", part, perl = TRUE)
    if (m[[1]][1] < 0) return(part)
    regmatches(part, m) <- list(vapply(regmatches(part, m)[[1]], fit_table, character(1),
                                       width = width, landscape = landscape, USE.NAMES = FALSE))
    part
  }
  paste(vapply(parts, fit, character(1), USE.NAMES = FALSE), collapse = "")
}

# OpenDocument tables to the rules Word's follow (sframe_docx_fit_tables()).
# pandoc wrote each ODT table at the full text width with no rules. Each
# table's own style gets its natural width, centred, and each column style
# its width; the header row's cells a rule above and below, and the last
# row's cells a rule below, through cell styles added here. A table after
# an SF_Landscape paragraph (report-tables.lua) gets the landscape width,
# until an SF_Portrait paragraph.
sframe_odt_fit_tables <- function(xml) {
  tm <- gregexpr("(?s)<table:table [^>]*>.*?</table:table>", xml, perl = TRUE)[[1]]
  if (tm[1] < 0) return(xml)
  tables <- regmatches(xml, list(tm))[[1]]
  marks <- gregexpr("<text:p text:style-name=\"SF_(Landscape|Portrait)\"", xml, perl = TRUE)[[1]]
  mark_kind <- if (marks[1] > 0) regmatches(xml, list(marks))[[1]] else character(0)
  styles <- character(0)
  inch <- function(tw) sprintf("%.4fin", tw / 1440)
  cell_text <- function(cl) {
    txt <- paste(regmatches(cl, gregexpr("(?<=>)[^<]+(?=<)", cl, perl = TRUE))[[1]], collapse = "")
    trimws(gsub("&amp;", "&", gsub("&lt;|&gt;", "x", txt)))
  }
  for (k in seq_along(tables)) {
    t <- tables[[k]]
    before <- marks > 0 & marks < tm[k]
    landscape <- any(before) && grepl("Landscape", mark_kind[max(which(before))], fixed = TRUE)
    width <- if (landscape) 13958 else 9026
    name <- regmatches(t, regexpr("(?<=table:style-name=\")[^\"]+", t, perl = TRUE))
    col_styles <- regmatches(t, gregexpr("(?<=<table:table-column table:style-name=\")[^\"]+", t, perl = TRUE))[[1]]
    rows <- regmatches(t, gregexpr("(?s)<table:table-row>.*?</table:table-row>", t, perl = TRUE))[[1]]
    if (!length(name) || !length(col_styles) || !length(rows)) next
    texts <- lapply(rows, function(r) vapply(
      regmatches(r, gregexpr("(?s)<table:table-cell[ >].*?</table:table-cell>", r, perl = TRUE))[[1]],
      cell_text, character(1), USE.NAMES = FALSE))
    w <- sframe_fit_col_widths(texts, length(col_styles), width)
    if (!is.null(w)) {
      styles[name] <- sprintf("<style:style style:name=\"%s\" style:family=\"table\"><style:table-properties style:width=\"%s\" table:align=\"center\" fo:margin-bottom=\"0.1667in\" /></style:style>",
                              name, inch(sum(w)))
      styles[col_styles] <- sprintf("<style:style style:name=\"%s\" style:family=\"table-column\"><style:table-column-properties style:column-width=\"%s\" /></style:style>",
                                    col_styles, inch(w))
    }
    # The rules. Header rows are those in table:table-header-rows; without
    # any, the first row.
    has_head <- grepl("<table:table-header-rows>", t, fixed = TRUE)
    head_end <- if (has_head) regexpr("</table:table-header-rows>", t, fixed = TRUE) else -1L
    rm_ <- gregexpr("(?s)<table:table-row>.*?</table:table-row>", t, perl = TRUE)
    pos <- rm_[[1]]
    is_head <- if (has_head) pos < head_end else seq_along(pos) == 1L
    restyle <- function(r, style) gsub("(<table:table-cell[^>]*?table:style-name=\")[^\"]*\"", paste0("\\1", style, "\""), r, perl = TRUE)
    last <- length(rows)
    # Every row gets a style of the same padding, so the ruled rows line up
    # with the others.
    rows[!is_head] <- vapply(rows[!is_head], restyle, character(1), style = "SFBodyCell", USE.NAMES = FALSE)
    rows[is_head] <- vapply(rows[is_head], restyle, character(1), style = "SFHeadCell", USE.NAMES = FALSE)
    if (!is_head[last]) rows[last] <- restyle(rows[last], "SFLastCell")
    else rows[last] <- restyle(rows[last], "SFHeadLastCell")
    regmatches(t, rm_) <- list(rows)
    tables[[k]] <- t
  }
  regmatches(xml, list(tm)) <- list(tables)
  # Replace pandoc's table and column styles with the fitted ones.
  for (nm in names(styles)) {
    pat <- paste0("(?s)<style:style style:name=\"", gsub(".", "\\.", nm, fixed = TRUE),
                  "\" style:family=\"table(-column)?\"(?: />|>.*?</style:style>)")
    xml <- sub(pat, styles[[nm]], xml, perl = TRUE)
  }
  pad <- "fo:padding-left=\"0.075in\" fo:padding-right=\"0.075in\" fo:padding-top=\"0.02in\" fo:padding-bottom=\"0.02in\" fo:border-left=\"none\" fo:border-right=\"none\""
  cell_style <- function(nm, top, bottom) sprintf(
    "<style:style style:name=\"%s\" style:family=\"table-cell\"><style:table-cell-properties %s fo:border-top=\"%s\" fo:border-bottom=\"%s\" /></style:style>",
    nm, pad, top, bottom)
  rule_top <- "1pt solid #000000"; rule_head <- "0.75pt solid #000000"
  cells <- paste0(cell_style("SFHeadCell", rule_top, rule_head),
                  cell_style("SFBodyCell", "none", "none"),
                  cell_style("SFLastCell", "none", rule_top),
                  cell_style("SFHeadLastCell", rule_top, rule_top))
  sub("</office:automatic-styles>", paste0(cells, "</office:automatic-styles>"), xml, fixed = TRUE)
}

# An ODT figure as Word sets it: no wider than the portrait text width (9026
# twips, 451.3 pt), its height scaled with it, in a paragraph of the
# reference document's Figure style, which has no first-line indent. pandoc
# put each chart in a body text paragraph at its drawn size, so a 7-inch
# chart ran past the right margin.
sframe_odt_fit_figures <- function(xml) {
  max_pt <- 9026 / 20
  m <- gregexpr("<text:p text:style-name=\"[^\"]*\"><draw:frame [^>]*>", xml, perl = TRUE)
  if (m[[1]][1] < 0) return(xml)
  heads <- regmatches(xml, m)[[1]]
  heads <- vapply(heads, function(h) {
    h <- sub("<text:p text:style-name=\"[^\"]*\">", "<text:p text:style-name=\"Figure\">", h, perl = TRUE)
    w <- as.numeric(regmatches(h, regexpr("(?<=svg:width=\")[0-9.]+(?=pt\")", h, perl = TRUE)))
    hh <- as.numeric(regmatches(h, regexpr("(?<=svg:height=\")[0-9.]+(?=pt\")", h, perl = TRUE)))
    if (length(w) == 1 && length(hh) == 1 && w > max_pt) {
      h <- sub("svg:width=\"[0-9.]+pt\"", sprintf("svg:width=\"%.2fpt\"", max_pt), h, perl = TRUE)
      h <- sub("svg:height=\"[0-9.]+pt\"", sprintf("svg:height=\"%.2fpt\"", hh * max_pt / w), h, perl = TRUE)
    }
    h
  }, character(1), USE.NAMES = FALSE)
  regmatches(xml, m) <- list(heads)
  xml
}

# A table's or figure's number and title stay on the page of what they
# name, as in Word, and a short table is not broken over 2 pages. pandoc
# set neither, so LibreOffice left first_survey's "Table 9" title at the
# foot of a page and broke its 2 rows over 2. The number and title
# paragraphs before a table or a figure take a keep-with-next copy of their
# style, as does a label ending in a colon before a code block, and a table
# of up to 12 rows may not break between rows.
sframe_odt_keep_together <- function(xml, max_rows = 12L) {
  para <- "<text:p text:style-name=\"([^\"]+)\">"
  pat <- paste0("(?s)", para, "(<text:span text:style-name=\"[^\"]*\">(?:Table|Figure) [0-9]+</text:span></text:p>\\s*)",
                para, "((?:(?!</text:p>).)*</text:p>\\s*)(?=<table:table |<text:p text:style-name=\"Figure\"><draw:frame )")
  m <- gregexpr(pat, xml, perl = TRUE)[[1]]
  parents <- character(0)
  if (m[1] > 0) {
    st <- attr(m, "capture.start"); ln <- attr(m, "capture.length")
    cap <- function(k, j) substr(xml, st[k, j], st[k, j] + ln[k, j] - 1L)
    out <- vapply(seq_along(m), function(k) {
      parents <<- c(parents, cap(k, 1), cap(k, 3))
      paste0("<text:p text:style-name=\"SFKeep_", cap(k, 1), "\">", cap(k, 2),
             "<text:p text:style-name=\"SFKeep_", cap(k, 3), "\">", cap(k, 4))
    }, character(1))
    regmatches(xml, list(m)) <- list(out)
  }
  # A paragraph of 1 span just before a kept number, such as a chart's item
  # label, keeps with it.
  one <- "<text:p text:style-name=\"((?!SFKeep_)[^\"]+)\">(?=<text:span [^>]*>[^<]*</text:span></text:p>\\s*<text:p text:style-name=\"SFKeep_[^\"]+\"><text:span [^>]*>(?:Table|Figure) [0-9]+</text:span>)"
  om <- gregexpr(one, xml, perl = TRUE)[[1]]
  if (om[1] > 0) {
    st <- attr(om, "capture.start"); ln <- attr(om, "capture.length")
    names_ <- substring(xml, st[, 1], st[, 1] + ln[, 1] - 1L)
    parents <- c(parents, names_)
    regmatches(xml, list(om)) <- list(paste0("<text:p text:style-name=\"SFKeep_", names_, "\">"))
  }
  # A label ending in a colon, such as "To reproduce:", keeps with the code
  # block after it.
  lab <- "<text:p text:style-name=\"((?!SFKeep_)[^\"]+)\">(?=(?:(?!</text:p>).){0,300}:(?:</text:span>)?</text:p>\\s*<text:p text:style-name=\"Preformatted_20_Text\">)"
  lm <- gregexpr(lab, xml, perl = TRUE)[[1]]
  if (lm[1] > 0) {
    st <- attr(lm, "capture.start"); ln <- attr(lm, "capture.length")
    names_ <- substring(xml, st[, 1], st[, 1] + ln[, 1] - 1L)
    parents <- c(parents, names_)
    regmatches(xml, list(lm)) <- list(paste0("<text:p text:style-name=\"SFKeep_", names_, "\">"))
  }
  if (!length(parents)) return(xml)
  parents <- unique(parents)
  keep <- paste0(sprintf("<style:style style:name=\"SFKeep_%s\" style:family=\"paragraph\" style:parent-style-name=\"%s\"><style:paragraph-properties fo:keep-with-next=\"always\" /></style:style>",
                         parents, parents), collapse = "")
  xml <- sub("</office:automatic-styles>", paste0(keep, "</office:automatic-styles>"), xml, fixed = TRUE)
  # Short tables hold together.
  tables <- regmatches(xml, gregexpr("(?s)<table:table [^>]*>.*?</table:table>", xml, perl = TRUE))[[1]]
  for (t in tables) {
    rows <- lengths(regmatches(t, gregexpr("<table:table-row>", t, fixed = TRUE)))
    name <- regmatches(t, regexpr("(?<=table:style-name=\")[^\"]+", t, perl = TRUE))
    if (!length(name) || rows > max_rows) next
    pat <- paste0("(?s)(<style:style style:name=\"", gsub(".", "\\.", name, fixed = TRUE),
                  "\" style:family=\"table\">.*?<style:table-properties)(?![^>]*may-break-between-rows)")
    xml <- sub(pat, "\\1 style:may-break-between-rows=\"false\"", xml, perl = TRUE)
  }
  xml
}

# Rewrites an .odt's tables and figures with sframe_odt_fit_tables(),
# sframe_odt_fit_figures() and sframe_odt_keep_together(). The mimetype entry
# goes first and stored, as OpenDocument requires. Needs a zip program, as
# sframe_docx_keep_rows() does; without one the file stays as pandoc wrote it.
sframe_odt_fit <- function(path) {
  zipcmd <- Sys.getenv("R_ZIPCMD", "zip")
  if (!nzchar(Sys.which(zipcmd))) return(invisible(FALSE))
  dir <- tempfile("odt-")
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  utils::unzip(path, exdir = dir)
  doc <- file.path(dir, "content.xml")
  if (!file.exists(doc) || !file.exists(file.path(dir, "mimetype"))) return(invisible(FALSE))
  xml <- paste(readLines(doc, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  xml <- sframe_odt_fill_toc(sframe_odt_keep_together(sframe_odt_fit_figures(sframe_odt_fit_tables(xml))))
  writeLines(xml, doc, useBytes = TRUE)
  sty <- file.path(dir, "styles.xml")
  if (file.exists(sty) && grepl("<text:index-body>", xml, fixed = TRUE)) {
    writeLines(sframe_odt_toc_styles(paste(readLines(sty, warn = FALSE, encoding = "UTF-8"), collapse = "\n")),
               sty, useBytes = TRUE)
  }
  files <- setdiff(list.files(dir, recursive = TRUE, all.files = TRUE, no.. = TRUE), "mimetype")
  out <- tempfile(fileext = ".odt")
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  s1 <- utils::zip(out, "mimetype", flags = "-X -0 -q")
  s2 <- utils::zip(out, files, flags = "-X -q")
  setwd(old)
  if (!identical(as.integer(s1), 0L) || !identical(as.integer(s2), 0L) || !file.exists(out)) return(invisible(FALSE))
  invisible(file.copy(out, path, overwrite = TRUE))
}

# A Word table's or figure's number and title stay on the page of what they
# name, and a short table is not broken over 2 pages. pandoc set neither, so
# first_survey's Table 1 title ended page 1 with the table on page 2. The
# number and title paragraphs before a table or a figure keep with the next,
# as does a label ending in a colon before a code block, and so does every
# row but the last of a table of up to 12 rows.
sframe_docx_keep_together <- function(xml, max_rows = 12L) {
  keep <- function(p) sub("^<w:p><w:pPr><w:pStyle w:val=\"([^\"]*)\" />", "<w:p><w:pPr><w:pStyle w:val=\"\\1\" /><w:keepNext />", p, perl = TRUE)
  pat <- paste0("(?s)(<w:p><w:pPr><w:pStyle w:val=\"[^\"]*\" />(?:(?!</w:p>).)*?>(?:Table|Figure) [0-9]+</w:t></w:r></w:p>)(\\s*)",
                "(<w:p><w:pPr><w:pStyle w:val=\"[^\"]*\" />(?:(?!</w:p>).)*</w:p>)(\\s*)",
                "(?=<w:tbl>|<w:p>(?:(?!</w:p>).)*<w:drawing>)")
  m <- gregexpr(pat, xml, perl = TRUE)[[1]]
  if (m[1] > 0) {
    st <- attr(m, "capture.start"); ln <- attr(m, "capture.length")
    cap <- function(k, j) substr(xml, st[k, j], st[k, j] + ln[k, j] - 1L)
    regmatches(xml, list(m)) <- list(vapply(seq_along(m), function(k)
      paste0(keep(cap(k, 1)), cap(k, 2), keep(cap(k, 3)), cap(k, 4)), character(1)))
  }
  # A paragraph of 1 run just before a kept number, such as a chart's item
  # label, keeps with it.
  xml <- gsub(paste0("<w:p><w:pPr><w:pStyle w:val=\"([^\"]*)\" />(?=</w:pPr><w:r>(?:<w:rPr>(?:(?!</w:rPr>).)*</w:rPr>)?<w:t[^>]*>[^<]{1,200}</w:t></w:r></w:p>\\s*",
                     "<w:p><w:pPr><w:pStyle w:val=\"[^\"]*\" /><w:keepNext />(?:(?!</w:p>).)*?>(?:Table|Figure) [0-9]+</w:t>)"),
              "<w:p><w:pPr><w:pStyle w:val=\"\\1\" /><w:keepNext />", xml, perl = TRUE)
  # A label ending in a colon, such as "To reproduce:", keeps with the code
  # block after it.
  xml <- gsub(paste0("(?s)<w:p><w:pPr><w:pStyle w:val=\"((?!SourceCode\")[^\"]*)\" />(?!<w:keepNext)",
                     "(?=(?:(?!</w:p>).){0,400}:</w:t></w:r></w:p>\\s*<w:p><w:pPr><w:pStyle w:val=\"SourceCode\" />)"),
              "<w:p><w:pPr><w:pStyle w:val=\"\\1\" /><w:keepNext />", xml, perl = TRUE)
  tm <- gregexpr("(?s)<w:tbl>.*?</w:tbl>", xml, perl = TRUE)
  if (tm[[1]][1] < 0) return(xml)
  tables <- vapply(regmatches(xml, tm)[[1]], function(t) {
    rm_ <- gregexpr("(?s)<w:tr>.*?</w:tr>", t, perl = TRUE)
    rows <- regmatches(t, rm_)[[1]]
    if (length(rows) < 2 || length(rows) > max_rows) return(t)
    lead <- seq_len(length(rows) - 1L)
    rows[lead] <- vapply(rows[lead], function(r) {
      r <- gsub("<w:p><w:pPr>(<w:pStyle [^>]*/>)?", "<w:p><w:pPr>\\1<w:keepNext />", r, perl = TRUE)
      gsub("<w:p>(?!<w:pPr>)", "<w:p><w:pPr><w:keepNext /></w:pPr>", r, perl = TRUE)
    }, character(1), USE.NAMES = FALSE)
    regmatches(t, rm_) <- list(rows)
    t
  }, character(1), USE.NAMES = FALSE)
  regmatches(xml, tm) <- list(tables)
  xml
}

# The paragraph after a Word table is set 12 points below it, so a note,
# a table number or a label does not sit against the rule at the table's
# foot. pandoc and the reference document leave no space there.
sframe_docx_space_after_tables <- function(xml) {
  gsub("(?s)(</w:tbl>\\s*<w:p><w:pPr><w:pStyle w:val=\"[^\"]*\" />(?:<w:keepNext />)?)(?!<w:spacing)",
       "\\1<w:spacing w:before=\"240\" />", xml, perl = TRUE)
}

# The table of contents of a Word report, filled in. pandoc writes the TOC
# field with nothing in it and marks it for Word to refresh, so it opened
# empty in LibreOffice, Word on the web and Google Docs, and in Word until
# its prompt to update fields was answered. Each heading of levels 1 to 3
# gets a hidden bookmark, and the field's result lists the headings as
# links to them, indented by level. Word still refreshes the field, which
# adds page numbers.
sframe_docx_fill_toc <- function(xml) {
  if (!grepl("<w:instrText xml:space=\"preserve\">TOC ", xml, fixed = TRUE)) return(xml)
  hp <- "<w:p><w:pPr><w:pStyle w:val=\"Heading([1-3])\" />((?:(?!</w:p>).)*)</w:p>"
  m <- gregexpr(hp, xml, perl = TRUE)[[1]]
  if (m[1] < 0) return(xml)
  st <- attr(m, "capture.start"); ln <- attr(m, "capture.length")
  level <- as.integer(substring(xml, st[, 1], st[, 1] + ln[, 1] - 1L))
  heads <- regmatches(xml, list(m))[[1]]
  text <- vapply(heads, function(h) {
    t <- regmatches(h, gregexpr("(?<=<w:t xml:space=\"preserve\">|<w:t>)[^<]*(?=</w:t>)", h, perl = TRUE))[[1]]
    trimws(paste(t, collapse = ""))
  }, character(1), USE.NAMES = FALSE)
  keep <- nzchar(text)
  if (!any(keep)) return(xml)
  name <- sprintf("_TocSF%04d", seq_along(heads))
  bid <- 90000L + seq_along(heads)
  heads[keep] <- vapply(which(keep), function(k)
    sub("</w:pPr>", sprintf("</w:pPr><w:bookmarkStart w:id=\"%d\" w:name=\"%s\" /><w:bookmarkEnd w:id=\"%d\" />",
                            bid[k], name[k], bid[k]), heads[k], fixed = TRUE),
    character(1))
  regmatches(xml, list(m)) <- list(heads)
  level <- level[keep]; text <- text[keep]; name <- name[keep]
  shown <- level - min(level) + 1L
  entries <- sprintf("<w:p><w:pPr><w:pStyle w:val=\"TOC%d\" /></w:pPr>%%s<w:hyperlink w:anchor=\"%s\" w:history=\"1\"><w:r><w:t xml:space=\"preserve\">%s</w:t></w:r></w:hyperlink>%%s</w:p>",
                     shown, name, text)
  n <- length(entries)
  open_ <- character(n); close_ <- character(n)
  fm <- regmatches(xml, regexpr("<w:p><w:r><w:fldChar w:fldCharType=\"begin\"[^>]*/><w:instrText xml:space=\"preserve\">TOC [^<]*</w:instrText><w:fldChar w:fldCharType=\"separate\" /><w:fldChar w:fldCharType=\"end\" /></w:r></w:p>", xml, perl = TRUE))
  if (!length(fm)) return(xml)
  begin <- sub("<w:fldChar w:fldCharType=\"end\" /></w:r></w:p>$", "</w:r>", sub("^<w:p>", "", fm))
  open_[1] <- begin
  close_[n] <- "<w:r><w:fldChar w:fldCharType=\"end\" /></w:r>"
  filled <- paste(vapply(seq_len(n), function(k) sprintf(entries[k], open_[k], close_[k]), character(1)),
                  collapse = "")
  sub(fm, filled, xml, fixed = TRUE)
}

# Word's "toc 1" to "toc 3" paragraph styles, for the filled table of
# contents, when the reference document does not define them: single
# spaced, no first-line indent, each level indented a further half inch.
sframe_docx_toc_styles <- function(styles) {
  add <- vapply(1:3, function(k) {
    if (grepl(sprintf("w:styleId=\"TOC%d\"", k), styles, fixed = TRUE)) return("")
    sprintf(paste0("<w:style w:type=\"paragraph\" w:styleId=\"TOC%d\"><w:name w:val=\"toc %d\" />",
                   "<w:basedOn w:val=\"Normal\" /><w:next w:val=\"Normal\" /><w:uiPriority w:val=\"39\" /><w:unhideWhenUsed />",
                   "<w:pPr><w:spacing w:before=\"0\" w:after=\"100\" w:line=\"240\" w:lineRule=\"auto\" />",
                   "<w:ind w:left=\"%d\" w:firstLine=\"0\" /></w:pPr></w:style>"), k, k, (k - 1L) * 720L)
  }, character(1))
  if (!any(nzchar(add))) return(styles)
  sub("</w:styles>", paste0(paste(add, collapse = ""), "</w:styles>"), styles, fixed = TRUE)
}

# The table of contents of an OpenDocument report, filled in. pandoc writes
# its template with no body, so the contents showed nothing, not even
# their title, until updated by hand in LibreOffice. The body lists the
# headings of levels 1 to 3 as links, each to its heading's bookmark (one
# is added where pandoc set none). Updating the index in LibreOffice adds
# page numbers.
sframe_odt_fill_toc <- function(xml) {
  if (!grepl("</text:table-of-content-source>", xml, fixed = TRUE) ||
      grepl("<text:index-body", xml, fixed = TRUE)) return(xml)
  hp <- "<text:h text:style-name=\"[^\"]*\" text:outline-level=\"([1-3])\">((?:(?!</text:h>).)*)</text:h>"
  m <- gregexpr(hp, xml, perl = TRUE)[[1]]
  if (m[1] < 0) return(xml)
  st <- attr(m, "capture.start"); ln <- attr(m, "capture.length")
  level <- as.integer(substring(xml, st[, 1], st[, 1] + ln[, 1] - 1L))
  inner <- substring(xml, st[, 2], st[, 2] + ln[, 2] - 1L)
  heads <- regmatches(xml, list(m))[[1]]
  text <- trimws(gsub("<[^>]+>", "", inner))
  name <- vapply(seq_along(heads), function(k) {
    b <- regmatches(inner[k], regexpr("(?<=<text:bookmark-start text:name=\")[^\"]+", inner[k], perl = TRUE))
    if (length(b)) b else sprintf("_TocSF%04d", k)
  }, character(1))
  need <- !grepl("<text:bookmark-start ", inner, fixed = TRUE) & nzchar(text)
  heads[need] <- vapply(which(need), function(k)
    sub(">", sprintf("><text:bookmark text:name=\"%s\" />", name[k]), heads[k], fixed = TRUE),
    character(1))
  regmatches(xml, list(m)) <- list(heads)
  keep <- nzchar(text)
  if (!any(keep)) return(xml)
  level <- level[keep]; text <- text[keep]; name <- name[keep]
  shown <- level - min(level) + 1L
  title <- regmatches(xml, regexpr("(?<=<text:index-title-template text:style-name=\"Contents_20_Heading\">)[^<]*", xml, perl = TRUE))
  title <- if (length(title)) title else "Table of contents"
  body <- paste0("<text:index-body><text:index-title text:name=\"SFContentsTitle\">",
                 "<text:p text:style-name=\"Contents_20_Heading\">", title, "</text:p></text:index-title>",
                 paste(sprintf("<text:p text:style-name=\"Contents_20_%d\"><text:a xlink:type=\"simple\" xlink:href=\"#%s\">%s</text:a></text:p>",
                               shown, name, text), collapse = ""),
                 "</text:index-body>")
  sub("</text:table-of-content-source>", paste0("</text:table-of-content-source>", body), xml, fixed = TRUE)
}

# The paragraph styles the filled OpenDocument contents use, when the
# reference document does not define them.
sframe_odt_toc_styles <- function(styles) {
  add <- c(
    if (!grepl("style:name=\"Contents_20_Heading\"", styles, fixed = TRUE))
      paste0("<style:style style:name=\"Contents_20_Heading\" style:display-name=\"Contents Heading\" style:family=\"paragraph\" style:parent-style-name=\"Standard\" style:class=\"index\">",
             "<style:paragraph-properties fo:margin-top=\"0.1665in\" fo:margin-bottom=\"0.0835in\" fo:text-indent=\"0in\" fo:keep-with-next=\"always\" />",
             "<style:text-properties fo:font-size=\"14pt\" fo:font-weight=\"bold\" /></style:style>"),
    unlist(lapply(1:3, function(k) {
      if (grepl(sprintf("style:name=\"Contents_20_%d\"", k), styles, fixed = TRUE)) return(NULL)
      sprintf(paste0("<style:style style:name=\"Contents_20_%d\" style:display-name=\"Contents %d\" style:family=\"paragraph\" style:parent-style-name=\"Standard\" style:class=\"index\">",
                     "<style:paragraph-properties fo:margin-left=\"%.1fin\" fo:margin-top=\"0in\" fo:margin-bottom=\"0.07in\" fo:line-height=\"100%%\" fo:text-indent=\"0in\" /></style:style>"),
              k, k, (k - 1L) * 0.5)
    })))
  if (!length(add)) return(styles)
  sub("</office:styles>", paste0(paste(add, collapse = ""), "</office:styles>"), styles, fixed = TRUE)
}

sframe_docx_keep_rows <- function(path) {
  zipcmd <- Sys.getenv("R_ZIPCMD", "zip")
  if (!nzchar(Sys.which(zipcmd))) return(invisible(FALSE))
  dir <- tempfile("docx-")
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  utils::unzip(path, exdir = dir)
  doc <- file.path(dir, "word", "document.xml")
  if (!file.exists(doc)) return(invisible(FALSE))
  xml <- paste(readLines(doc, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  xml <- gsub("<w:trPr>", "<w:trPr><w:cantSplit/>", xml, fixed = TRUE)
  xml <- gsub("<w:tr>(?!<w:trPr>)", "<w:tr><w:trPr><w:cantSplit/></w:trPr>", xml, perl = TRUE)
  xml <- sframe_docx_space_after_tables(sframe_docx_keep_together(sframe_docx_fit_tables(xml)))
  xml <- sframe_docx_fill_toc(xml)
  writeLines(xml, doc, useBytes = TRUE)
  sty <- file.path(dir, "word", "styles.xml")
  if (file.exists(sty) && grepl("w:pStyle w:val=\"TOC1\"", xml, fixed = TRUE)) {
    writeLines(sframe_docx_toc_styles(paste(readLines(sty, warn = FALSE, encoding = "UTF-8"), collapse = "\n")),
               sty, useBytes = TRUE)
  }
  files <- list.files(dir, recursive = TRUE, all.files = TRUE, no.. = TRUE)
  out <- tempfile(fileext = ".docx")
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE, after = FALSE)
  status <- utils::zip(out, files, flags = "-X -q")
  setwd(old)
  if (!identical(as.integer(status), 0L) || !file.exists(out)) return(invisible(FALSE))
  invisible(file.copy(out, path, overwrite = TRUE))
}
