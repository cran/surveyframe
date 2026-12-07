# R/report_sections.R
#
# The sections of the Quarto report as package functions. report.qmd, the
# report source folder render_report(format = "qmd") writes, and the analysis
# notebooks each call sframe_report_data() once and then
# sframe_report_section() once per section, so a reader opening any of them
# sees 1 line per section and the 3 print the same thing.
#
# The section code is the code the template's chunks held, moved here
# unchanged in what it prints. It runs in the environment sframe_report_data()
# returns, which holds the inputs and the helpers it shares: the table and
# figure numbering, apa_kable(), the citation helpers and the label lookup.

#' Build the inputs of a report's sections
#'
#' Reads or computes everything the report's sections print: the instrument,
#' the responses, the plan results, the codebook, the charts, the declared
#' plan and the provenance, and the helpers that number tables and figures and
#' cite references. Pass the result to [sframe_report_section()].
#'
#' Inside a Quarto document rendered by [render_report()], or the report
#' source folder written by `render_report(format = "qmd")`, call it with the
#' document's `params`. In a notebook of your own, give the instrument and its
#' responses.
#'
#' @param params A list of the report's parameters, as a Quarto document
#'   rendered by [render_report()] receives them in `params`. `NULL` when
#'   `instrument` is given.
#' @param instrument An `sframe` object, when `params` is `NULL`.
#' @param data A `data.frame` of responses, or `NULL` for a report of the
#'   design alone.
#' @param interpretations A named list of written interpretations, keyed by
#'   research question id, as in [render_report()].
#' @param references Further references, as in [render_report()].
#' @param plot_palette,show_code As in [render_report()].
#' @param use_citations Logical. Whether references are cited in the text as
#'   `[@key]`, for a document with a bibliography. Defaults to `TRUE`.
#'
#' @return An environment of class `sframe_report_data`.
#' @seealso [sframe_report_section()], [render_report()]
#' @family Report functions
#' @export
#' @examples
#' \donttest{
#' d <- sframe_demo("two_group", preview = FALSE)
#' report <- sframe_report_data(instrument = d$instrument, data = d$responses)
#' report
#' sframe_report_section(report, "quality")
#' }
sframe_report_data <- function(params = NULL, instrument = NULL, data = NULL,
                               interpretations = list(), references = NULL,
                               plot_palette = "web", show_code = TRUE,
                               use_citations = TRUE) {
  env <- new.env(parent = environment(sframe_report_data))
  if (is.null(params)) {
    if (is.null(instrument)) {
      rlang::abort(paste0("Give the document's `params`, or an `instrument` and its responses, ",
                          "e.g. sframe_report_data(instrument = instr, data = responses)."),
                   class = "sframe_error")
    }
    sframe_check_instrument(instrument)
    if (!is.null(data) && !is.data.frame(data)) {
      rlang::abort("`data` must be a data.frame of responses, or NULL.", class = "sframe_error")
    }
    data <- sframe_screen_data(data, instrument)
    has_data <- !is.null(data)
    plan_results <- NULL
    if (has_data && length(instrument$analysis_plan %||% list())) {
      plan_results <- tryCatch(
        run_analysis_plan(data, instrument, plots = requireNamespace("ggplot2", quietly = TRUE),
                          plot_palette = plot_palette),
        error = function(e) e)
    }
    seed <- sframe_report_seed(data, instrument, TRUE)
    record <- sframe_results_record_json(
      if (is.list(plan_results) && !inherits(plan_results, "error")) plan_results else list(),
      instrument, seed, data = data)
    env$params <- list(
      include_quality = has_data, include_reliability = has_data, include_codebook = TRUE,
      include_missing = has_data, include_descriptives = has_data, include_analysis = TRUE,
      include_models = TRUE, include_study = TRUE, include_distributions = has_data,
      include_references = TRUE, include_provenance = TRUE, include_reproducibility = TRUE,
      show_code = isTRUE(show_code), plot_palette = plot_palette,
      use_citations = isTRUE(use_citations), fig_width = "", fig_height = "", fig_dpi = "",
      fig_format = "", quarto_found = "")
    env$sf_inputs <- list(
      instrument = instrument, responses = data, interps = interpretations %||% list(),
      content = sframe_report_content(instrument, data, plot_palette, include_analysis = TRUE,
                                      results = plan_results, references = references),
      decls = sframe_plan_declarations(instrument, interpretations %||% list(),
                                       sframe_md_keys(instrument, references)),
      prov = sframe_report_provenance(instrument, data, sframe_sha256_text(record)),
      hash = sframe_hash_value(instrument), seed = as.character(seed))
  } else {
    env$params <- as.list(params)
    env$sf_inputs <- NULL
  }
  eval(sframe_report_setup_code, env)
  class(env) <- c("sframe_report_data", class(env))
  env
}

#' @export
print.sframe_report_data <- function(x, ...) {
  n <- if (is.null(x$responses)) "no responses" else sprintf("%d responses", nrow(x$responses))
  cat(sprintf("<sframe_report_data> %s, %s, %d analysis blocks\n",
              x$instrument$meta$title %||% "Untitled", n,
              length(x$instrument$analysis_plan %||% list())))
  cat("Sections:", paste(names(sframe_report_section_code), collapse = ", "), "\n")
  invisible(x)
}

#' Print 1 section of a report
#'
#' Prints a section of the report as Markdown: its heading, text, tables and
#' figures, numbered and cited as the whole report numbers and cites them. In
#' a Quarto chunk with `output: asis`, the section becomes part of the
#' document. A section the report leaves out, such as data quality without
#' responses, prints nothing.
#'
#' @param report The result of [sframe_report_data()].
#' @param section Character. One of `"meta"`, `"study"`, `"quality"`,
#'   `"missing"`, `"descriptives"`, `"distributions"`, `"reliability"`,
#'   `"results"`, `"references"`, `"codebook"`, `"models"`, `"full_tables"`,
#'   `"provenance"` and `"reproducibility"`.
#' @param rq For `section = "results"`, the research questions to print, by
#'   position or research question id. `NULL`, the default, prints the section heading and
#'   every research question.
#'
#' @return `NULL`, invisibly. The section is printed.
#' @seealso [sframe_report_data()], [render_report()]
#' @family Report functions
#' @export
#' @examples
#' \donttest{
#' d <- sframe_demo("two_group", preview = FALSE)
#' report <- sframe_report_data(instrument = d$instrument, data = d$responses)
#' sframe_report_section(report, "study")
#' }
sframe_report_section <- function(report, section, rq = NULL) {
  if (!inherits(report, "sframe_report_data")) {
    rlang::abort("`report` must come from sframe_report_data().", class = "sframe_error")
  }
  if (missing(section) || !is.character(section) || length(section) != 1L ||
      !section %in% names(sframe_report_section_code)) {
    rlang::abort(paste0("`section` must be 1 of: ",
                        paste0("\"", names(sframe_report_section_code), "\"", collapse = ", "), "."),
                 class = "sframe_error")
  }
  if (!is.null(rq) && !identical(section, "results")) {
    rlang::abort("`rq` applies to the \"results\" section only.", class = "sframe_error")
  }
  report$sf_rq <- rq
  eval(sframe_report_section_code[[section]], report)
  report$sf_rq <- NULL
  invisible(NULL)
}

# The shared state and helpers, run once in the report's environment.
sframe_report_setup_code <- quote({
  # A report source folder (render_report(format = "qmd")) names itself in
  # source_dir. sframe_report_source() then reads its .sframe, responses and
  # results record, recomputes every number, checks them against the record and
  # hands over the same inputs render_report() passes. Nothing from the folder's
  # fields is ever written into the .qmd.
  src <- if (is.null(sf_inputs) && nzchar(params$source_dir %||% "")) {
    sframe_report_source(params$source_dir, include_analysis = isTRUE(params$include_analysis),
                         plot_palette = params$plot_palette %||% "web")
  }
  input <- function(name) if (is.null(src)) params[[name]] %||% "" else src[[name]] %||% ""
  read_input <- function(name, default = NULL) {
    p <- input(name)
    if (nzchar(p %||% "") && file.exists(p)) readRDS(p) else default
  }

  # HTML, or Word, OpenDocument and PDF. The HTML report keeps its HTML
  # tables, numbered figures and notes. Every other format gets pipe tables,
  # which pandoc writes as native tables, and a bold title above each figure.
  out_html <- knitr::is_html_output()
  # Outside HTML each table and figure is numbered as APA 7 sets it: "Table 1"
  # in bold on its own line, the title in italics on the next, both above the
  # float. Pandoc's own caption would put "Table 1: Title" on 1 line, so the 2
  # lines are written here as paragraphs in Word, OpenDocument, Typst and LaTeX
  # alike. Row names repeat the first column, so they are left out in every
  # format. In HTML the headings are HTML, so the cells and any given headings
  # are escaped here.
  tbl_n <- 0L
  fig_n <- 0L
  float_head <- function(kind, n, title) sprintf("\n**%s %d**\n\n*%s*\n\n", kind, n, title)
  # A float's number and title stay on the page of their table or figure. A
  # figure and its 2 lines go in 1 block that does not break, a minipage in
  # LaTeX. A table may run over a page, so in LaTeX it starts a new page when
  # fewer than 5 lines are left, or too few for a table of up to 12 rows. In
  # Typst a table of up to 12 rows goes whole
  # in 1 block, so a heading before it has 1 block to stick to: sticky 2 lines
  # before a table left first_survey's "Missing Data" at the foot of a page. A
  # longer table's 2 lines stick to it, which needs Typst 0.12 or later
  # (block's sticky).
  out_to <- knitr::pandoc_to() %||% ""
  typst_sticky <- identical(out_to, "typst") && local({
    bin <- Sys.getenv("QUARTO_BIN_PATH")
    q <- file.path(bin, if (.Platform$OS.type == "windows") "quarto.exe" else "quarto")
    if (!nzchar(bin) || !file.exists(q)) q <- Sys.which("quarto")
    # Quarto writes the Typst version to stderr.
    v <- tryCatch(suppressWarnings(system2(q, c("typst", "--version"), stdout = TRUE, stderr = TRUE)),
                  error = function(e) character(0))
    v <- regmatches(v, regexpr("[0-9]+\\.[0-9]+(\\.[0-9]+)?", v))
    length(v) > 0 && utils::compareVersion(v[1], "0.12") >= 0
  })
  raw_out <- function(fmt, code) sprintf("\n\n```{=%s}\n%s\n```\n\n", fmt, code)
  # Whether a Typst table goes whole in 1 block that does not break.
  typst_whole <- function(kind, rows) kind == "Figure" || rows <= 12L
  keep_open <- function(kind, rows = 0L) {
    if (identical(out_to, "typst")) {
      if (typst_whole(kind, rows)) return(raw_out("typst", "#block(breakable: false, width: 100%)["))
      if (typst_sticky) return(raw_out("typst", "#block(sticky: true, breakable: false)["))
    } else if (identical(out_to, "latex")) {
      # setspace sets a minipage single-spaced, so it takes the page's spacing.
      if (kind == "Figure") return(raw_out("latex", paste0(
        "\\edef\\sfstretch{\\baselinestretch}\\noindent\\begin{minipage}{\\linewidth}",
        "\\ifdefined\\setstretch\\setstretch{\\sfstretch}\\fi\\setlength{\\parskip}{8pt}")))
      # A table of up to 12 rows needs room for all of it, or longtable
      # broke first_survey's 4-row quality summary after its last row and
      # left the repeated header alone on the next page. A row of the small,
      # single-spaced table text takes about half a line of the body's.
      lines <- if (rows <= 12L) 4L + ceiling((rows + 2L) / 2) else 5L
      return(raw_out("latex", sprintf("\\sfneedspace{%d\\baselineskip}", lines)))
    }
    ""
  }
  # Closes keep_open(): `after_head` is TRUE straight after the 2 lines, where
  # a sticky Typst block ends, and FALSE after the float, where the others do.
  keep_close <- function(kind, rows = 0L, after_head = FALSE) {
    if (identical(out_to, "typst")) {
      whole <- typst_whole(kind, rows)
      if ((after_head && !whole && typst_sticky) || (!after_head && whole))
        return(raw_out("typst", "]"))
    } else if (identical(out_to, "latex") && kind == "Figure" && !after_head) {
      return(raw_out("latex", "\\end{minipage}\\par"))
    }
    ""
  }
  html_esc <- function(v) {
    v <- gsub("&", "&amp;", v, fixed = TRUE)
    v <- gsub("<", "&lt;", v, fixed = TRUE)
    gsub(">", "&gt;", v, fixed = TRUE)
  }
  # `raw` keeps an HTML table a raw HTML block, as knitr prints a table
  # outside an asis chunk, so its cells are never read as Markdown: a
  # field's typed text stays as typed, fences and front matter included.
  apa_kable <- function(x, ..., caption = NULL, note = NULL, raw = FALSE) {
    caption0 <- caption
    # Demonstration data stamps each table title.
    if (isTRUE(content$demo_data) && !is.null(caption)) caption <- paste0(caption, " (demonstration data)")
    args <- list(...)
    if (is.null(args$row.names)) args$row.names <- FALSE
    # The table spec sframe_apa_cells() attaches: numbers aligned right, so
    # equal decimals line up, and a note spelling out the headings'
    # abbreviations, as the built-in engine prints them.
    spec <- if (is.data.frame(x)) attr(x, "sframe_table_spec")
    if (!is.null(spec) && nrow(spec$columns) != ncol(x)) spec <- NULL
    if (!is.null(spec) && is.null(args$align)) args$align <- ifelse(spec$columns$align == "right", "r", "l")
    # The caller's note first, then the abbreviations, in 1 Note as APA 7 sets it.
    spec_note <- c(if (!is.null(note) && nzchar(note)) note,
                   if (!is.null(spec) && is.null(args$col.names)) spec$note)
    spec_note <- if (length(spec_note)) paste(spec_note, collapse = " ")
    if (is.data.frame(x) && is.null(args$col.names)) {
      args$col.names <- sframe_apa_col_labels(names(x), if (out_html) "html" else "markdown")
    } else if (out_html && !is.null(args$col.names)) {
      args$col.names <- html_esc(args$col.names)
    }
    if (out_html) {
      if (is.data.frame(x)) x[] <- lapply(x, function(v) {
        v <- as.character(v)
        ifelse(is.na(v), NA_character_, html_esc(v))
      })
      out <- do.call(knitr::kable, c(list(x, format = "html", caption = caption,
                                          escape = FALSE), args))
      if (!is.null(spec_note)) out <- c(out, sprintf("<p class=\"tbl-note\"><em>Note.</em> %s</p>", html_esc(spec_note)))
      if (raw) {
        # The fence is longer than any run of backticks in a cell, so a code
        # fence typed in a field cannot end the block.
        runs <- unlist(regmatches(out, gregexpr("`+", out)))
        fence <- strrep("`", max(3L, nchar(runs) + 1L))
        out <- c("", paste0(fence, "{=html}"), out, fence, "")
      }
      return(structure(out, format = "html", class = "knitr_kable"))
    }
    # A table over 40 rows shows its first 20 here, with a note, and in full in
    # the Full tables appendix, so it does not run on for pages mid-report.
    long_note <- NULL
    if (is.data.frame(x) && nrow(x) > 40 && !isTRUE(in_full_tables) && !is.null(caption)) {
      long_tables[[length(long_tables) + 1L]] <<- list(x = x, args = args, caption = caption0)
      long_note <- sprintf("The first 20 of %d rows. The full table is in the appendix Full tables.", nrow(x))
      x <- utils::head(x, 20)
    }
    note_md <- c(spec_note, long_note)
    note_md <- if (length(note_md)) paste("*Note.*", paste(note_md, collapse = " "))
    out <- do.call(knitr::kable, c(list(x, format = "pipe"), args))
    wide <- FALSE
    if (is.data.frame(x)) {
      out0 <- out
      out <- pipe_widths(out0, x, args$col.names)
      wide <- isTRUE(attr(out, "sf_width") > page_chars)
      # A landscape page has room for wider text columns, so long labels wrap
      # less.
      if (wide) out <- pipe_widths(out0, x, args$col.names, cap = 30L)
    }
    if (is.null(caption)) return(out)
    tbl_n <<- tbl_n + 1L
    rows <- if (is.data.frame(x) || is.matrix(x)) nrow(x) else 0L
    lines <- c(keep_open("Table", rows), float_head("Table", tbl_n, caption),
               keep_close("Table", rows, after_head = TRUE), out,
               keep_close("Table", rows), if (!is.null(note_md)) c("", note_md, ""))
    # Too wide for a portrait page: report-tables.lua sets it in landscape.
    if (wide) lines <- c("", "::: {.sf-landscape}", "", lines, "", ":::", "")
    structure(lines, format = "pipe", class = "knitr_kable")
  }
  # Column widths outside HTML. Pandoc sizes the columns of a wide pipe table
  # by the dashes under each heading, which kable sets to the longest cell, so
  # a column of short identifiers came out narrower than the identifier. Each
  # column gets at least its longest word, and a column of long text, which
  # wraps, about 16 characters. About 95 characters of 10-point table text fit
  # the width of an A4 page with 1-inch margins; a table measured wider goes in
  # landscape.
  page_chars <- 95L
  # Tables over 40 rows, kept for the Full tables appendix.
  long_tables <- list()
  in_full_tables <- FALSE
  pipe_widths <- function(out, x, heads, cap = 16L) {
    plain <- function(v) ifelse(is.na(v), "", gsub("[*~]", "", as.character(v)))
    m <- rbind(plain(heads), as.matrix(data.frame(lapply(x, plain), check.names = FALSE)))
    word <- apply(m, 2, function(col) max(c(1L, nchar(unlist(strsplit(col, "\\s+"))))))
    full <- apply(m, 2, function(col) max(c(1L, nchar(col))))
    width <- pmax(word + 3L, pmin(full, cap) + 2L)
    attr(out, "sf_width") <- sum(width)
    at <- grep("^\\|[-:| ]+\\|$", out)[1]
    if (is.na(at)) return(out)
    tok <- strsplit(sub("^\\|(.*)\\|$", "\\1", out[at]), "|", fixed = TRUE)[[1]]
    if (length(tok) != length(width)) return(out)
    left <- startsWith(trimws(tok), ":")
    right <- endsWith(trimws(tok), ":")
    out[at] <- paste0("|", paste0(ifelse(left, ":", ""), strrep("-", pmax(3L, width - left - right)),
                                  ifelse(right, ":", ""), collapse = "|"), "|")
    out
  }
  # `lead` is printed before the figure, inside its keep block outside HTML,
  # so a chart's item label stays on the page of its chart.
  figure_start <- function(html, title, lead = NULL) {
    # The HTML opening is built in R, stamped there. The other formats stamp
    # the title here.
    if (isTRUE(content$demo_data)) title <- paste0(title, " (demonstration data)")
    if (out_html) cat(lead, "\n", html, "\n\n", sep = "")
    else {
      fig_n <<- fig_n + 1L
      cat(keep_open("Figure"), lead, float_head("Figure", fig_n, title), sep = "")
    }
  }
  # A figure's note sits under the image, inside the figure, as APA 7 sets it.
  figure_end <- function(note = NULL) {
    note <- paste(note[!is.na(note) & nzchar(note)], collapse = " ")
    if (out_html) cat("\n\n", sframe_figure_note_html(note), "</figure>\n\n", sep = "")
    else cat("\n\n", if (nzchar(note)) paste0("*Note.* ", note, "\n\n"), keep_close("Figure"), sep = "")
  }

  # Figure size, resolution and format from render_report(figures = ). Empty
  # keeps the defaults. A stated dpi is the pixel density the figure is
  # written at, so retina doubling is turned off.
  fig_opts <- list()
  if (nzchar(params$fig_width %||% ""))  fig_opts$fig.width  <- as.numeric(params$fig_width)
  if (nzchar(params$fig_height %||% "")) fig_opts$fig.height <- as.numeric(params$fig_height)
  if (nzchar(params$fig_dpi %||% "")) {
    fig_opts$dpi <- as.numeric(params$fig_dpi)
    fig_opts$fig.retina <- 1
  } else if (!out_html) {
    # 150 dpi in Word, OpenDocument and PDF, sharp in print; HTML keeps
    # knitr's retina doubling.
    fig_opts$dpi <- 150
  }
  # svglite writes SVG anywhere. R's own svg() needs Cairo, which on a Mac
  # comes with XQuartz: without it capabilities("cairo") still says TRUE, but
  # svg() opens nothing and no figure is written. Typst draws SVG by default.
  # So where SVG is due and svg() opens no device, svglite draws the figures,
  # else PNG.
  svg_due <- identical(params$fig_format %||% "", "svg") || identical(out_to, "typst")
  if (svg_due) {
    if (identical(params$fig_format %||% "", "svg") && requireNamespace("svglite", quietly = TRUE)) {
      fig_opts$dev <- "svglite"
    } else if (!sframe_svg_opens()) {
      if (requireNamespace("svglite", quietly = TRUE)) {
        fig_opts$dev <- "svglite"
      } else {
        fig_opts$dev <- "png"
        fig_opts$fig.ext <- "png"
      }
    }
  }
  # R's pdf() device writes text in a Latin-1 font encoding, so a Greek
  # symbol in a chart, such as the tau of a Kendall correlation, printed as a
  # dot in the PDF report (and stopped the render under R CMD check).
  # cairo_pdf() draws any character its fonts have. Where Cairo opens no
  # device, pdf() stays.
  if (identical(out_to, "latex") && !svg_due && is.null(fig_opts$dev) && sframe_cairo_pdf_opens()) {
    fig_opts$dev <- "cairo_pdf"
  }
  if (length(fig_opts)) do.call(knitr::opts_chunk$set, fig_opts)

  if (!is.null(sf_inputs)) {
    instrument <- sf_inputs$instrument
    responses <- sf_inputs$responses
    interps <- sf_inputs$interps
    content <- sf_inputs$content
    decls <- sf_inputs$decls
    prov <- sf_inputs$prov
    hash_val <- sf_inputs$hash
    seed_val <- sf_inputs$seed
  } else {
    instrument <- readRDS(input("instrument_path"))
    responses <- read_input("data_path")
    # Written interpretations keyed by analysis-plan block id, supplied by
    # render_report(interpretations = ...). Empty when none were given.
    interps <- read_input("interpretations_path", list())
    # The codebook table, the distribution charts and the plan results,
    # computed by render_report() inside the package, so the template and the
    # built-in engine report the same.
    content <- read_input("content_path", list(codebook_items = NULL, charts = list(), results = NULL))
    # What each block declared and its written interpretation, as safe
    # Markdown built by render_report().
    decls <- read_input("declarations_path", list(blocks = list()))
    prov <- read_input("provenance_path")
    hash_val <- input("instrument_hash")
    seed_val <- input("analysis_seed")
  }
  has_data <- !is.null(responses)
  # The respondents the analyses use, as render_report() screened them.
  if (has_data) responses <- sframe_screen_data(responses, instrument)

  # References. render_report() hands pandoc a CSL-JSON bibliography and sets
  # use_citations, so a citation is written in text as [@key] and the
  # reference appears once, in the References section at the end.
  use_citations <- isTRUE(as.logical(params$use_citations %||% FALSE))
  show_code <- isTRUE(params$show_code %||% TRUE)
  cited_keys <- function(target) {
    # A reference linked to nothing counts as cited by the instrument as a
    # whole, so every reference the instrument carries reaches the list.
    refs <- Filter(function(r) target %in% (r$cited_by %||% character(0)) ||
                     (identical(target, "instrument") && !length(r$cited_by)),
                   instrument$references %||% list())
    vapply(refs, function(r) as.character(r$id), character(1))
  }
  cite <- function(keys) {
    keys <- unique(keys[nzchar(keys)])
    if (!length(keys)) return("")
    paste0("[", paste0("@", keys, collapse = "; "), "]")
  }
  # Ids in report tables read as the instrument's labels, from the lookup
  # render_report() computed. The result objects keep their ids.
  id_to_label <- function(x) {
    lab <- content$labels %||% character(0)
    x <- as.character(x)
    hit <- !is.na(x) & x %in% names(lab)
    x[hit] <- unname(lab[x[hit]])
    x
  }
  sf_label_table <- function(df) {
    if (!is.data.frame(df)) return(df)
    for (cn in intersect(c("variable", "scale_id", "item_id"), names(df))) df[[cn]] <- id_to_label(df[[cn]])
    df
  }
  # A Code column of words (first_time) is an internal id and goes; numeric
  # codes (1 to 5), which a reader meets in the data, stay.
  sf_result_table <- function(tbl) {
    if (!is.data.frame(tbl) || !all(c("Code", "Value") %in% names(tbl))) return(tbl)
    codes <- as.character(tbl$Code)
    codes <- codes[!is.na(codes) & nzchar(codes)]
    if (length(codes) && !all(grepl("^-?[0-9]+(\\.[0-9]+)?$", codes))) tbl$Code <- NULL
    tbl
  }
  na_cell <- content$not_applicable_cell %||% intToUtf8(0x2014L)
  # Without a bibliography (a host calling the template directly), the method
  # references are still gathered here and listed once at the end as text.
  fallback_refs <- character(0)
  sf_rq <- NULL
  has_scales <- length(instrument$scales %||% list()) > 0
})

# Whether R's svg() device opens here.
sframe_svg_opens <- function() {
  sframe_device_opens(grDevices::svg, ".svg")
}

# Whether R's cairo_pdf() device opens here. Like svg(), it needs Cairo,
# which on a Mac comes with XQuartz.
sframe_cairo_pdf_opens <- function() {
  sframe_device_opens(grDevices::cairo_pdf, ".pdf")
}

# Whether the graphics device `open` (a function of a file name) opens a
# device here. It closes the device and the file again.
sframe_device_opens <- function(open, ext) {
  before <- grDevices::dev.list()
  current <- grDevices::dev.cur()
  f <- tempfile(fileext = ext)
  ok <- tryCatch(suppressWarnings({
    open(f)
    opened <- setdiff(grDevices::dev.list(), before)
    if (length(opened)) grDevices::dev.off(opened[[1]])
    length(opened) > 0
  }), error = function(e) FALSE)
  if (current > 1) grDevices::dev.set(current)
  unlink(f)
  isTRUE(ok)
}

# Each section's code, in the report's order. A section whose include_ flag
# is off, or which has nothing to show, prints nothing, heading included.
sframe_report_section_code <- list(

  meta = quote({
    # Between 2 rules: what produced the report, with the questionnaire's
    # short hash, so the hash shows with the Provenance appendix left out.
    cat("---\n\n*Generated by [surveyframe](https://github.com/MohammedAliSharafuddin/surveyframe) ",
        "from the questionnaire with hash `", sframe_short_hash(instrument), "`. ",
        "`render_report()` gives the same report from the same questionnaire file and responses.*",
        "\n\n---\n\n", sep = "")
    amend <- sframe_report_amendment_sentence(
      instrument, listed = isTRUE(params$include_reproducibility %||% TRUE))
    if (!is.null(amend)) {
      call <- 'render_report(sections = "full")'
      cat(sub(sframe_md_escape(call), paste0("`", call, "`"), sframe_md_escape(amend), fixed = TRUE),
          "\n\n", sep = "")
    }
    m <- instrument$meta
    cat(sprintf("**Questionnaire:** %s\n\n", m$title %||% "Untitled"))
    cat(sprintf("**Version:** %s\n\n", m$version %||% ""))
    if (!is.null(m$description) && nzchar(m$description))
      cat(sprintf("**Description:** %s\n\n", m$description))
    sf_authors <- content$authors %||% as.character(unlist(m$authors))
    if (length(sf_authors) > 0)
      cat(sprintf("**Authors:** %s\n\n", paste(sf_authors, collapse = "; ")))
    if (use_citations && length(cited_keys("instrument")) > 0)
      cat(sprintf("**Draws on:** %s\n\n", cite(cited_keys("instrument"))))
    cat(sprintf("**Validation status:** %s\n\n",
      if (isTRUE(m$validated)) "Valid" else "Not validated"))
    if (isTRUE(content$demo_data)) {
      cat("**Demonstration data, not collected from participants.** Every number, table and figure here was computed from it.\n\n")
    }
    # The software that produced the report, cited in the text.
    if (use_citations && length(content$software_sentence)) {
      cat(content$software_sentence, "\n\n")
    } else if (length(content$software_sentence_plain)) {
      cat(content$software_sentence_plain, "\n\n")
      fallback_refs <- c(fallback_refs, content$software_refs)
    }
  }),

  study = quote({
    # The study the plan serves: the problem, its sources, and the trace from
    # objectives to research questions, as render_report() built it for both
    # engines.
    s <- content$study
    if (isTRUE(params$include_study %||% params$include_analysis) && !is.null(s)) {
      cat("## Study {#sec-study .unnumbered}\n\n")
      if (length(s$problem_md) && nzchar(s$problem_md)) {
        if (grepl("\n", s$problem_md, fixed = TRUE)) cat("**Problem:**\n\n", s$problem_md, "\n\n", sep = "")
        else cat("**Problem:** ", s$problem_md, "\n\n", sep = "")
      }
      if (use_citations && length(cited_keys("study")))
        cat(sprintf("**Sources:** %s\n\n", cite(cited_keys("study"))))
      # The sample: responses in, the plan's exclusions, responses analysed.
      if (has_data && length(content$sample_md)) cat(content$sample_md, "\n\n", sep = "")
      if (!is.null(s$trace))
        print(apa_kable(s$trace, caption = "Objectives and the research questions that serve them"))
      if (length(s$unlinked))
        cat(sprintf("\n*Research questions that name no objective: %s.*\n\n", s$unlinked))
    }
  }),

  quality = quote({
    if (isTRUE(params$include_quality)) cat("## Data Quality {#sec-quality .unnumbered}\n\n")
    if (isTRUE(params$include_quality) && has_data) {
      qr <- sframe_report_quality(responses, instrument)
      # The same table and note as the built-in engine: the note says why a
      # straight-lining chart is absent, computed by render_report().
      qs_df <- sframe_quality_summary_table(qr, sframe_exclusions_on(responses))
      print(apa_kable(qs_df, align = c("l", "r"), caption = "Quality summary"))
      if (!is.null(content$quality_note))
        cat(if (out_html) sprintf("\n\n<p class=\"sf-note\">%s</p>\n\n", content$quality_note)
            else sprintf("\n\n*%s*\n\n", content$quality_note))
      excl <- sframe_quality_exclusion_table(qr, sframe_exclusions_on(responses))
      if (!is.null(excl)) {
        print(apa_kable(excl$table, align = c("l", "l"), raw = TRUE,
                        caption = "Respondents excluded under the plan"))
        cat(excl$sentence, "\n\n")
      }
      if (length(qr$attention) > 0) {
        attn_df <- do.call(rbind, lapply(qr$attention, function(a)
          data.frame(Check = a$label %||% a$check_id, Type = a$type,
                     Pass_rate = sprintf("%.1f%%", a$pass_rate * 100),
                     Failures = a$n_fail, Action = a$fail_action,
                     stringsAsFactors = FALSE)))
        print(apa_kable(attn_df, caption = "Attention check results", raw = TRUE,
                        align = c("l", "l", "r", "r", "l")))
      }
      miss_pct <- mean(qr$missing$respondent_miss > qr$missing$flagged_threshold, na.rm = TRUE) * 100
      cat(sprintf("**Respondent missingness:** %.1f%% exceed the %.0f%% threshold.\n\n",
        miss_pct, qr$missing$flagged_threshold * 100))
      high_miss <- qr$missing$item_miss_rate[qr$missing$item_miss_rate > 0.10]
      if (length(high_miss) > 0) {
        print(apa_kable(data.frame(Item = id_to_label(names(high_miss)),
          Missing = sprintf("%.1f%%", high_miss * 100), stringsAsFactors = FALSE),
          align = c("l", "r"), caption = "Items with more than 10% missing"))
      } else {
        cat("No items exceed 10% missing values.\n\n")
      }
      if (length(qr$straightline) > 0) {
        sl_df <- do.call(rbind, lapply(qr$straightline, function(s)
          data.frame(Scale = id_to_label(s$scale_id), Items = s$n_items,
            Flagged = if (isFALSE(s$checked)) {
              sprintf("Not checked: %d items, %d needed", as.integer(s$n_items),
                      as.integer(s$min_items %||% 4L))
            } else sprintf("%.1f%%", s$flag_rate * 100),
            stringsAsFactors = FALSE)))
        print(apa_kable(sl_df, caption = "Straight-lining by scale", raw = TRUE, align = c("l", "c", "r")))
      }
    }
  }),

  missing = quote({
    if (isTRUE(params$include_missing)) cat("## Missing Data {#sec-missing .unnumbered}\n\n")
    if (isTRUE(params$include_missing) && has_data) {
      mr <- tryCatch(sframe_missing_data_results(responses, instrument), error = function(e) NULL)
      if (is.null(mr)) {
        cat("Missing-data diagnostics could not be computed from the supplied data.\n\n")
      } else {
        print(apa_kable(sframe_apa_cells(sf_label_table(mr$item_missing)), caption = "Item-wise missingness"))
        print(apa_kable(sframe_apa_cells(mr$respondent_missing), caption = "Respondent-wise missingness"))
        patterns_display <- mr$patterns[, intersect(c("description", "n", "percent"), names(mr$patterns)),
                                        drop = FALSE]
        print(apa_kable(sframe_apa_cells(patterns_display), caption = "Missing-data patterns"))
        if (!is.null(mr$scale_missing_rules) && nrow(mr$scale_missing_rules) > 0)
          print(apa_kable(sframe_apa_cells(sf_label_table(mr$scale_missing_rules)),
                          caption = "Scale missing rules"))
      }
    }
  }),

  descriptives = quote({
    # The standard report leaves out the items a descriptive or frequency
    # research question reports, and the whole section when none is left.
    standard <- identical(params$descriptives_scope, "standard") &&
      "descriptives_standard" %in% names(content)
    desc <- if (standard) content$descriptives_standard else content$descriptives
    show_desc <- isTRUE(params$include_descriptives) && !(standard && has_data && is.null(desc))
    if (show_desc) cat("## Descriptives {#sec-descriptives .unnumbered}\n\n")
    if (show_desc && has_data) {
      # The instrument's items as the built-in engine prints them, from
      # render_report(): centre and spread, shape and interval, then the items
      # answered with categories or in words.
      if (!is.list(desc)) {
        # The reason, as the built-in engine prints it ("No descriptive
        # variables were available." for an instrument of comparisons alone).
        cat(if (is.character(desc) && length(desc) == 1 && nzchar(desc)) desc
            else "Descriptive statistics could not be computed from the supplied data.", "\n\n")
      } else {
        for (part in c("centre", "shape")) {
          if (!is.null(desc[[part]]))
            print(apa_kable(desc[[part]], caption = desc$titles[[part]],
                            note = if (identical(part, "shape")) desc$note_shape %||% desc$note else desc$note))
        }
        # Items answered with categories or in words, which have no mean.
        if (!is.null(desc$categorical))
          print(apa_kable(desc$categorical, caption = desc$titles[["categorical"]],
                          note = desc$note_categorical))
        if (standard && !is.null(content$descriptives_not_repeated_md))
          cat("\n", content$descriptives_not_repeated_md, "\n\n", sep = "")
      }
    }
  }),

  distributions = quote({
    show_dist <- isTRUE(params$include_distributions %||% params$include_descriptives)
    # The heading only above something: an instrument with nothing to chart
    # (comparisons alone) printed it over an empty section, and the built-in
    # engine leaves the section out.
    if (show_dist && has_data && !length(content$charts) &&
        is.null(attr(content$charts, "scale_error"))) show_dist <- FALSE
    if (show_dist) cat("## Response distributions {#sec-distributions .unnumbered}\n\n")
    if (show_dist && has_data) {
      # Every chart is drawn by render_report() from the shared chart specs, as
      # the built-in engine draws them: a ggplot object, or a base-graphics
      # drawing function where ggplot2 is absent or a diverging bar is wanted.
      if (!is.null(attr(content$charts, "scale_error")))
        cat(sprintf("\n*Scale scores could not be computed: %s*\n\n",
                    attr(content$charts, "scale_error")))
      for (chart in content$charts) {
        lead <- paste0(sprintf("\n**%s**\n\n", chart$heading),
                       if (!is.null(chart$note)) paste0(chart$note, " \n\n"))
        # Numbered and titled after rendering, as the built-in engine's are.
        figure_start(chart$figure_open, chart$title, lead)
        if (!is.null(chart$plot)) print(sframe_figure_plot(chart$plot)) else chart$draw()
        figure_end()
      }
    }
  }),

  reliability = quote({
    if (isTRUE(params$include_reliability) && has_scales) cat("## Reliability and validity {#sec-reliability .unnumbered}\n\n")
    if (isTRUE(params$include_reliability) && has_data && has_scales) {
      rr <- tryCatch(sframe_reliability_results(responses, instrument), error = function(e) NULL)
      if (is.null(rr)) {
        cat("Reliability statistics could not be computed from the supplied data.\n\n")
      } else if (length(rr) == 0) {
        cat("No scales with two or more matching response columns found.\n\n")
      } else {
        rel_df <- do.call(rbind, lapply(rr, function(s)
          data.frame(Scale = s$label %||% s$scale_id,
            Items = s$n_items, N = s$n,
            Alpha = if (!is.null(s$alpha))   sub("^0\\.", ".", sprintf("%.2f", s$alpha))   else na_cell,
            Omega = if (!is.null(s$omega_t)) sub("^0\\.", ".", sprintf("%.2f", s$omega_t)) else na_cell,
            stringsAsFactors = FALSE)))
        # Headings from the column names, as the built-in engine sets
        # them: N in italics, Alpha and Omega as their symbols.
        print(apa_kable(rel_df,
          align = c("l", "c", "c", "r", "r"),
          caption = "Scale reliability statistics"))
        if (any(rel_df$Omega == na_cell)) cat(sprintf("\n*Note.* %s\n\n", content$omega_dash_note %||% ""))
        # The sources of each scale, under its table.
        if (use_citations) {
          src_parts <- vapply(rr, function(s) {
            keys <- cited_keys(paste0("scale:", s$scale_id))
            if (length(keys)) paste0(s$label %||% s$scale_id, " ", cite(keys)) else ""
          }, character(1))
          src_parts <- src_parts[nzchar(src_parts)]
          if (length(src_parts)) cat(sprintf("\n*Sources.* %s.\n\n", paste(src_parts, collapse = "; ")))
        }
      }
      # CR, AVE and HTMT, computed by render_report() as the built-in engine
      # computes them.
      v <- content$validity
      if (!is.null(v)) {
        note <- v$note
        if (!use_citations) {
          note <- sframe_resolve_citations(note, sframe_reference_index(instrument))
          fallback_refs <- c(fallback_refs, vapply(c("fornell_1981", "henseler_2015", "hair_2019"), function(k) {
            h <- sframe_format_reference_html(sframe_builtin_reference(k))
            gsub("<[^>]+>", "", gsub("</?em>", "*", h))
          }, character(1), USE.NAMES = FALSE))
        }
        if (is.data.frame(v$table))
          print(apa_kable(v$table, caption = "Composite reliability and average variance extracted",
                          align = c("l", "r", "r", "r")))
        if (is.data.frame(v$htmt))
          print(apa_kable(v$htmt, caption = "Heterotrait-monotrait ratio (HTMT) between scales",
                          align = c("l", "l", "r")))
        cat(sprintf("\n*Note.* %s\n\n", note))
        if (length(v$flags)) cat("**To check:**\n\n", paste0("- ", v$flags, collapse = "\n"), "\n\n", sep = "")
      }
    }
  }),

  results = quote({
    plan_n <- length(instrument$analysis_plan %||% list())
    if (isTRUE(params$include_analysis) && is.null(sf_rq)) {
      cat("## Results {#sec-analysis .unnumbered}\n\n")
      # The sample sentence opens Results when no study section carries it.
      if (has_data && length(content$sample_md) &&
          !(isTRUE(params$include_study %||% params$include_analysis) && !is.null(content$study)))
        cat(content$sample_md, "\n\n", sep = "")
      # The setup the code under each result runs after, printed once.
      if (show_code && has_data && length(content$code_setup)) {
        if (out_html) {
          cat("::: {.callout-note collapse=\"true\" title=\"R setup for the code under each result\"}\n")
        } else cat("*R setup for the code under each result:*\n\n")
        cat("```r\n", paste(content$code_setup, collapse = "\n"), "\n```\n", sep = "")
        if (out_html) cat(":::\n\n") else cat("\n")
      }
    }
    # The research questions asked for: all, or those named by position or
    # block id.
    plan_ids <- vapply(instrument$analysis_plan %||% list(),
                       function(b) as.character(b$id %||% "")[1], character(1))
    rq_index <- if (is.null(sf_rq)) seq_len(plan_n) else {
      if (is.character(sf_rq)) match(sf_rq, plan_ids) else as.integer(sf_rq)
    }
    rq_index <- rq_index[!is.na(rq_index) & rq_index >= 1L & rq_index <= plan_n]
    # What each block declared before the data prints above its result, and
    # the interpretation below it, as a plain paragraph.
    decl_for <- function(b) {
      id <- as.character(b$block_id %||% b$id %||% "")[1]
      if (nzchar(id) && id %in% names(decls$blocks)) decls$blocks[[id]] else list()
    }
    # The fields as safe Markdown, built in R: Markdown, math and footnotes
    # kept, shortcodes, raw blocks, fences, headings and HTML printed as
    # typed. Printed here as data, so nothing in them is ever run.
    declare_md <- function(b) {
      d <- decl_for(b)$declaration_md
      if (length(d) > 0) cat(d, sep = "")
      # The sources of the hypotheses, beside them.
      id <- as.character(b$block_id %||% b$id %||% "")[1]
      keys <- cited_keys(paste0("hypothesis:", id))
      if (use_citations && length(keys))
        cat(sprintf("**Sources for the hypotheses:** %s\n\n", cite(keys)))
      # The sources linked to the analysis itself, as the built-in engine
      # prints them under its declaration.
      keys <- cited_keys(paste0("plan:", id))
      if (has_data && use_citations && length(keys))
        cat(sprintf("**Sources:** %s\n\n", cite(keys)))
    }
    interp_md <- function(b) {
      text <- decl_for(b)$interpretation_md %||% ""
      if (nzchar(text)) cat("\n", text, sep = "")
    }
    if (!isTRUE(params$include_analysis) || plan_n == 0L) {
      # Nothing planned, or the section left out.
    } else if (!has_data) {
      for (i in rq_index) {
        rq <- instrument$analysis_plan[[i]]
        rq_md <- content$research_questions_md[i] %||% ""
        cat(sprintf("### RQ %d: %s {.sf-rq}\n\n", i, if (!is.na(rq_md) && nzchar(rq_md)) rq_md else "(untitled)"))
        cat(sprintf("**Planned test:** %s\n\n", rq$test %||% ""))
        if (length(rq$variables %||% character(0)) > 0)
          cat(sprintf("**Variables:** %s\n\n", paste(rq$variables, collapse = ", ")))
        declare_md(rq)
        if (use_citations && length(cited_keys(paste0("plan:", rq$id %||% ""))) > 0)
          cat(sprintf("**Sources:** %s\n\n", cite(cited_keys(paste0("plan:", rq$id %||% "")))))
        interp_md(rq)
      }
    } else if (!is.list(content$results)) {
      cat("Analysis plan could not be executed. Check that variable names match response columns.\n\n")
    } else {
      results <- content$results
      for (i in rq_index[rq_index <= length(results)]) {
        r <- results[[i]]
        cat(sprintf("### RQ %d: %s {.sf-rq}\n\n", i, if (nzchar(r$research_question_md %||% "")) r$research_question_md else "(untitled)"))
        if (!is.null(r$error)) {
          cat(sprintf("> **Error:** %s\n\n", r$error))
          next
        }
        declare_md(r)
        scale_entries <- Filter(function(e) is.list(e) && !is.null(e$scale_id), r)
        # Planned or exploratory, decided by render_report().
        if (isTRUE(r$exploratory)) cat(sprintf("**%s**\n\n", r$exploratory_label))
        if (!is.null(r$apa)) {
          cat(sprintf("**Result:** %s\n\n", r$apa_md %||% r$apa))
        } else if (length(scale_entries) == 0) {
          cat("**Result:** see the matching section of this report above.\n\n")
        }
        if (!is.null(r$advisory)) {
          cat(sprintf("**Note:** %s\n\n", r$advisory_md %||% r$advisory))
        }
        if (!is.null(r$syntax)) {
          cat("````\n")
          cat(r$syntax)
          cat("\n````\n\n")
        }
        # Only where the result has no table of its own, as the built-in
        # engine shows it, so no 2 tables share a title.
        if (is.null(r$apa) && length(scale_entries) > 0 && !is.data.frame(r[["table"]])) {
          rel_tab <- do.call(rbind, lapply(scale_entries, function(s)
            data.frame(
              Scale = paste0(s$label %||% s$scale_id, " (", s$scale_id, ")"),
              Items = s$n_items %||% NA,
              Alpha = if (!is.null(s$alpha)) sprintf("%.2f", s$alpha) else "n/a",
              stringsAsFactors = FALSE)))
          print(apa_kable(rel_tab, align = c("l", "c", "r"), row.names = FALSE,
                      caption = if (out_html) r$caption_html else r$caption_text))
          cat("\n")
        }
        if (!is.null(r$effect_label))
          cat(sprintf("**Effect size:** %s\n\n", r$effect_label))
        if (!is.null(r[["table"]]) && is.data.frame(r[["table"]]))
          print(apa_kable(sframe_apa_cells(sf_result_table(r[["table"]])),
                          caption = if (out_html) r$caption_html else r$caption_text,
                          note = sframe_result_table_note(r)))
        # A second table the result carries: the quanteda runner's leading
        # features, or a moderation's conditional slopes at the moderator's
        # own values.
        sup <- r$supplement
        if (!is.null(sup)) {
          cat("\n")
          print(apa_kable(sframe_apa_cells(sup$table),
                      caption = if (out_html) sup$caption_html else sup$caption, row.names = FALSE,
                      note = sup$note))
          cat("\n")
        }
        # The statistical call behind the numbers, folded away in HTML.
        if (show_code) {
          code <- r$code_lines %||% sframe_syntax_result(r)
          if (!is.null(code)) {
            # Elsewhere a fold means nothing, and a callout in Typst makes
            # Quarto import a Typst package from the network, so the code
            # prints as a plain labelled block.
            if (out_html) {
              cat("\n::: {.callout-note collapse=\"true\" title=\"Show R code\"}\n")
            } else {
              cat("\n*R code:*\n\n")
            }
            cat("```r\n", paste(code, collapse = "\n"), "\n```\n", sep = "")
            if (out_html) cat(":::\n\n") else cat("\n")
          }
        }
        # The chart for this result sits directly under its table, as one
        # unit per research question.
        if (!is.null(r$plot)) {
          figure_start(r$figure_open, r$caption_text)
          print(sframe_figure_plot(r$plot))
          figure_end(r$figure_note)
        }
        # A second chart beside the first: a regression's standardised
        # coefficients, a mediation's path diagram.
        for (ep in r$extra_plots) {
          figure_start(ep$figure_open, ep$caption_text)
          print(sframe_figure_plot(ep$plot))
          figure_end()
        }
        interp_md(r)
        # No list of references under each analysis: R and surveyframe are
        # cited once at the top of the report, the sources the user linked
        # to this analysis print beside its declaration, and the References
        # section lists them all, as the built-in engine does.
        if (!use_citations && length(r$citations) > 0)
          fallback_refs <- c(fallback_refs, unlist(r$citations))
      }
    }
  }),

  references = quote({
    # Left out, the list goes too: render_report() tells pandoc to suppress
    # the bibliography, and the citations in the text stay.
    if (!isTRUE(params$include_references %||% TRUE)) return(invisible(NULL))
    cat("## References {#sec-references .unnumbered}\n\n")
    # One list for the whole report, in the bibliography style render_report()
    # was given (APA 7 by default), with a hanging indent. pandoc fills the
    # refs block with every work cited above, each once.
    if (use_citations) {
      cat("::: {#refs .references}\n:::\n\n")
    } else if (length(fallback_refs) > 0) {
      refs <- sort(unique(fallback_refs))
      cat("::: {.references .sf-references}\n", paste0(refs, collapse = "\n\n"), "\n:::\n\n", sep = "")
    } else {
      cat("No references were cited.\n\n")
    }
  }),

  codebook = quote({
    if (isTRUE(params$include_codebook)) {
      cat("## Codebook {#sec-codebook .unnumbered}\n\n")
      cb <- sframe_codebook(instrument)
      print(apa_kable(content$codebook_items, caption = "Survey items", raw = TRUE,
                      align = c("l", "l", "l", "l", "l", "c", "c", "l")))
      if (nrow(cb$scales_table) > 0)
        print(apa_kable(cb$scales_table, caption = "Scale definitions", raw = TRUE,
                        col.names = c("ID", "Label", "Method", "Items (n)", "Item IDs"),
                        align = c("l", "l", "l", "c", "l")))
      if (!is.null(cb$plan_table) && nrow(cb$plan_table) > 0)
        print(apa_kable(cb$plan_table, caption = "Pre-declared analysis plan", raw = TRUE,
                        col.names = c("ID", "Research question", "Method", "Variables", "Decision rule"),
                        align = c("l", "l", "l", "l", "l")))
      # Where each item and scale comes from, cited in text. The works
      # themselves are listed in the References section.
      if (use_citations) {
        sources <- list()
        for (sc in instrument$scales %||% list()) {
          keys <- cited_keys(paste0("scale:", sc$id))
          if (length(keys)) sources[[length(sources) + 1]] <- sprintf("- Scale *%s*: %s", sc$label %||% sc$id, cite(keys))
        }
        for (it in instrument$items %||% list()) {
          keys <- cited_keys(paste0("item:", it$id))
          if (length(keys)) sources[[length(sources) + 1]] <- sprintf("- Item `%s`: %s", it$id, cite(keys))
        }
        if (length(sources))
          cat("**Sources of items and scales**\n\n", paste(unlist(sources), collapse = "\n"), "\n\n", sep = "")
      }
      if (!is.null(cb$models_table) && nrow(cb$models_table) > 0)
        print(apa_kable(cb$models_table, caption = "Measurement and structural models", raw = TRUE,
                        col.names = c("ID", "Label", "Type", "Engine", "Constructs", "Paths"),
                        align = c("l", "l", "l", "l", "c", "c")))
    }
  }),

  models = quote({
    if (isTRUE(params$include_models) && length(instrument$models %||% list()) > 0) {
      cat("## Model Appendix {#sec-models .unnumbered}\n\n")
      for (model in instrument$models) {
        cat(sprintf("### %s\n\n", model$label %||% model$id))
        cat(sprintf("**Type:** %s  \n**Engine:** %s\n\n", model$type %||% "", model$engine %||% ""))
        if (use_citations && length(cited_keys(paste0("model:", model$id %||% ""))) > 0)
          cat(sprintf("**Sources:** %s\n\n", cite(cited_keys(paste0("model:", model$id %||% "")))))
        syntax <- tryCatch(
          switch(model$type,
            cfa = sframe_syntax_cfa(instrument = instrument, model = model),
            cb_sem = sframe_syntax_sem(model, instrument = instrument),
            pls_sem = sframe_syntax_pls(model),
            efa = sframe_syntax_efa(unlist(lapply(model$measurement$constructs, function(con) con$items))),
            ""
          ),
          error = function(e) paste("Model syntax could not be generated:", conditionMessage(e))
        )
        cat("```r\n")
        cat(syntax)
        cat("\n```\n\n")
        cat("```json\n")
        cat(sframe_model_json(model, pretty = TRUE))
        cat("\n```\n\n")
      }
    }
  }),

  full_tables = quote({
    # The long tables in full, each shortened where it first appeared.
    if (!out_html && length(long_tables)) {
      cat("## Full tables {#sec-full-tables .unnumbered}\n\n")
      in_full_tables <- TRUE
      for (t in long_tables) {
        print(do.call(apa_kable, c(list(t$x, caption = paste0(t$caption, ", in full")), t$args)))
        cat("\n\n")
      }
      in_full_tables <- FALSE
    }
  }),

  provenance = quote({
    if (!isTRUE(params$include_provenance %||% TRUE)) return(invisible(NULL))
    cat("## Provenance {#sec-provenance .unnumbered}\n\n")
    # What the report was built from: the instrument hash and its check, the
    # amendment count, the responses sha256 and the results record sha256,
    # from the table render_report() builds for both engines.
    if (is.null(prov)) {
      cat("No provenance was recorded for this render.\n\n")
    } else {
      print(apa_kable(prov, align = c("l", "l"), caption = "Provenance"))
    }
  }),

  reproducibility = quote({
    if (!isTRUE(params$include_reproducibility %||% TRUE)) return(invisible(NULL))
    cat("## Reproducibility {#sec-repro .unnumbered}\n\n")
    hv <- if (is.null(hash_val) || !nzchar(hash_val)) "see .sframe file" else hash_val
    cat(sprintf("**Questionnaire version:** %s\n\n", instrument$meta$version %||% ""))
    # Outside HTML the 64-character hash takes a line of its own, since it
    # cannot break and ran past the LaTeX margin after its label.
    cat(sprintf("**Questionnaire hash:**%s`%s`\n\n", if (out_html) " " else "\\\n", hv))
    # The engine and the seed belong next to the hash: the hash says which
    # instrument this describes, the engine which renderer produced it, and
    # the seed what reproducing the numbers takes.
    cat("**Rendering engine:** Quarto\n\n")
    # The Quarto copy that rendered it and where it was found.
    if (nzchar(params$quarto_found %||% "")) cat(sprintf("**Quarto:** %s\n\n", params$quarto_found))
    # Quarto renders in its own R process, so the version and commit name the
    # surveyframe that process loaded. RemoteSha is written by remotes and pak.
    sf_desc <- utils::packageDescription("surveyframe")
    sf_sha <- sf_desc$RemoteSha %||% ""
    cat(sprintf("**surveyframe:** %s%s\n\n", sf_desc$Version,
                if (nzchar(sf_sha)) {
                  sprintf(", commit `%s`", sub("^([0-9a-f]{12})[0-9a-f]*", "\\1", sf_sha))
                } else ""))
    sv <- if (is.null(seed_val) || !nzchar(seed_val)) "not recorded" else seed_val
    cat(sprintf("**Analysis seed:** `%s`\n\n", sv))
    cat(sprintf("**Report generated:** %s\n\n", format(Sys.time(), "%Y-%m-%d %H:%M %Z")))
    # The version a reader holds and how it got there, from the same table the
    # built-in engine prints.
    if (is.null(content$amendments)) {
      cat("No amendments are recorded.\n\n")
    } else {
      cat(sprintf("**Amendments (%d)**, oldest first:\n\n", nrow(content$amendments)))
      cat(paste(apa_kable(content$amendments), collapse = "\n"))
      cat("\n\n")
      # Each deviation report formatted, below the table that keeps it as typed.
      if (length(content$amendment_notes_md)) cat(content$amendment_notes_md, sep = "")
    }
    cat("**To reproduce:**\n\n")
    cat("```r\nlibrary(surveyframe)\n")
    cat("instr     <- read_sframe(\"questionnaire.sframe\")\n")
    cat("responses <- read_responses(\"responses.csv\", instr)\n")
    cat("render_report(instr, data = responses, output_file = \"report.html\")\n```\n\n")
  })
)
