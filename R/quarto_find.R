# R/quarto_find.R
#
# Where Quarto lives. render_report() looked
# only at Sys.which("quarto"), so the copies RStudio and Positron bundle, which
# neither puts on the PATH, went unused, and QUARTO_PATH was ignored. The
# search order:
#   1. QUARTO_PATH, an executable path, as the quarto R package reads it
#   2. the PATH
#   3. RSTUDIO_QUARTO, which an RStudio session sets
#   4. RStudio's bundled copy for the operating system
#   5. Positron's bundled copy for the operating system
# A candidate counts only when `quarto --version` exits 0, never because its
# directory exists. The result names the executable chosen, its version and
# where it was found, and lists every path checked.

.sframe_quarto_env <- new.env(parent = emptyenv())

# The candidate executables, in search order, as a data frame of source and
# path. Duplicates are kept out, so a PATH copy that is also QUARTO_PATH is
# checked once.
sframe_quarto_candidates <- function(sysname = Sys.info()[["sysname"]]) {
  env_path <- function(name) {
    v <- Sys.getenv(name, unset = "")
    if (nzchar(v)) v else character(0)
  }
  on_path <- unname(Sys.which("quarto"))
  on_path <- on_path[nzchar(on_path)]
  home <- path.expand("~")
  ide <- switch(
    sysname,
    Windows = {
      roots <- unique(c(Sys.getenv("ProgramFiles", "C:/Program Files"),
                        file.path(Sys.getenv("LOCALAPPDATA", ""), "Programs")))
      roots <- gsub("\\\\", "/", roots[nzchar(roots)])
      rbind(
        data.frame(source = "RStudio",
                   path = file.path(roots, "RStudio/resources/app/bin/quarto/bin/quarto.exe")),
        data.frame(source = "Positron",
                   path = file.path(roots, "Positron/resources/app/quarto/bin/quarto.exe"))
      )
    },
    Darwin = {
      apps <- c("/Applications", file.path(home, "Applications"))
      rbind(
        data.frame(source = "RStudio",
                   path = file.path(apps, "RStudio.app/Contents/Resources/app/quarto/bin/quarto")),
        data.frame(source = "Positron",
                   path = file.path(apps, "Positron.app/Contents/Resources/app/quarto/bin/quarto"))
      )
    },
    data.frame(
      source = c(rep("RStudio", 3), rep("Positron", 2)),
      path = c("/usr/lib/rstudio/resources/app/bin/quarto/bin/quarto",
               "/usr/lib/rstudio/bin/quarto/bin/quarto",
               "/usr/lib/rstudio-server/bin/quarto/bin/quarto",
               "/usr/share/positron/resources/app/quarto/bin/quarto",
               "/opt/Positron/resources/app/quarto/bin/quarto")
    )
  )
  out <- rbind(
    data.frame(source = rep("QUARTO_PATH", length(env_path("QUARTO_PATH"))),
               path = env_path("QUARTO_PATH")),
    data.frame(source = rep("PATH", length(on_path)), path = on_path),
    data.frame(source = rep("RSTUDIO_QUARTO", length(env_path("RSTUDIO_QUARTO"))),
               path = env_path("RSTUDIO_QUARTO")),
    ide
  )
  out$source <- as.character(out$source)
  out$path <- as.character(out$path)
  out[!duplicated(out$path), , drop = FALSE]
}

# The version a candidate reports, or NA when it is missing, not executable,
# or does not exit 0.
sframe_quarto_version <- function(path) {
  if (!nzchar(path) || !file.exists(path) || dir.exists(path)) return(NA_character_)
  if (file.access(path, 1L) != 0L) return(NA_character_)
  out <- tryCatch(
    suppressWarnings(system2(path, "--version", stdout = TRUE, stderr = FALSE,
                             timeout = 30)),
    error = function(e) structure(character(0), status = 1L)
  )
  status <- attr(out, "status") %||% 0L
  out <- trimws(out[nzchar(trimws(out))])
  if (!identical(as.integer(status), 0L) || length(out) == 0) return(NA_character_)
  out[length(out)]
}

# The Quarto to render with: a list of path (NA when none runs), version,
# source and checked, a data frame of every path tried with its version or
# why it was passed over. Cached for the session against the environment
# variables and PATH it read, so a changed QUARTO_PATH is seen at once.
sframe_quarto_find <- function(candidates = NULL, refresh = FALSE) {
  key <- NULL
  if (is.null(candidates)) {
    key <- paste(Sys.getenv(c("QUARTO_PATH", "PATH", "RSTUDIO_QUARTO")), collapse = "\n")
    hit <- .sframe_quarto_env$found
    if (!isTRUE(refresh) && !is.null(hit) && identical(hit$key, key)) return(hit$value)
    candidates <- sframe_quarto_candidates()
  }
  checked <- data.frame(source = candidates$source, path = candidates$path,
                        state = "not checked", stringsAsFactors = FALSE)
  found <- list(path = NA_character_, version = NA_character_, source = NA_character_)
  for (i in seq_len(nrow(candidates))) {
    p <- candidates$path[i]
    if (!file.exists(p) || dir.exists(p)) {
      checked$state[i] <- "not found"
      next
    }
    v <- sframe_quarto_version(p)
    if (is.na(v)) {
      checked$state[i] <- "did not run"
      next
    }
    checked$state[i] <- v
    found <- list(path = p, version = v, source = candidates$source[i])
    break
  }
  found$checked <- checked
  if (!is.null(key)) .sframe_quarto_env$found <- list(key = key, value = found)
  found
}

# Where the selected Quarto came from, in words, for the report and messages.
sframe_quarto_label <- function(found) {
  if (is.na(found$path %||% NA_character_)) return("not found")
  where <- switch(found$source,
                  QUARTO_PATH = "set by QUARTO_PATH",
                  PATH = "found on the PATH",
                  RSTUDIO_QUARTO = "set by RSTUDIO_QUARTO",
                  RStudio = "bundled with RStudio",
                  Positron = "bundled with Positron",
                  found$source)
  paste0(found$version, ", ", where)
}

# Typst 0.12 added the keep-together support used by the report template.
# Quarto first bundled a later Typst release in 1.7. Keep older Quarto copies
# working, and state the 1 layout limitation before rendering.
sframe_quarto_typst_note <- function(version, minimum = "1.7.0") {
  current <- tryCatch(numeric_version(version), error = function(e) NULL)
  needed <- numeric_version(minimum)
  if (!is.null(current) && current < needed) {
    rlang::inform(
      paste0("Quarto ", version, " will render this Typst PDF. Quarto ", minimum,
             " or later keeps a long table's number and title together at a page break."),
      class = "sframe_quarto_version_note"
    )
  }
  invisible(NULL)
}

# The LaTeX engine for a Quarto PDF: xelatex or lualatex on the PATH, or
# xelatex from a TinyTeX install, where Quarto looks for one. "" when there
# is none. pdflatex alone does not count: Quarto's default engine is
# xelatex, and with pdflatex alone it tried to install xelatex through
# tlmgr and the render stopped. The render names the engine it found.
# options(surveyframe.latex = FALSE) hides LaTeX, so the Typst route can be
# tested on a machine that has it.
sframe_latex_engine <- function(paths = Sys.which(c("xelatex", "lualatex")),
                                tinytex = c(file.path(path.expand("~"), ".TinyTeX", "bin"),
                                            file.path(path.expand("~"), "Library", "TinyTeX", "bin"),
                                            file.path(Sys.getenv("APPDATA", ""), "TinyTeX", "bin"))) {
  if (identical(getOption("surveyframe.latex"), FALSE)) return("")
  found <- names(paths)[nzchar(paths)]
  if (length(found)) return(found[[1]])
  tinytex <- tinytex[nzchar(tinytex)]
  if (length(tinytex) && any(dir.exists(tinytex))) return("xelatex")
  ""
}

# The serif face for a Typst PDF: the first Times face Typst can find, so
# the PDF matches APA 7 and the Word and ODT reports. Typst's own default is
# Libertinus Serif, and it warns once for each family in a list it does not
# have, so one installed family is named, or none ("") to keep the default.
# fonts is the list of families Typst reports (Quarto prints it on stderr);
# it is read once a session.
sframe_typst_serif <- function(quarto_path = NULL, fonts = NULL) {
  wanted <- c("Times New Roman", "TeX Gyre Termes", "Liberation Serif")
  if (is.null(fonts)) {
    fonts <- .sframe_quarto_env$typst_fonts
    if (is.null(fonts)) {
      fonts <- character(0)
      if (!is.null(quarto_path) && length(quarto_path) == 1L && !is.na(quarto_path) &&
          nzchar(quarto_path)) {
        fonts <- tryCatch(
          suppressWarnings(system2(quarto_path, c("typst", "fonts"),
                                   stdout = TRUE, stderr = TRUE)),
          error = function(e) character(0))
        fonts <- trimws(fonts)
      }
      .sframe_quarto_env$typst_fonts <- fonts
    }
  }
  hit <- wanted[tolower(wanted) %in% tolower(fonts)]
  if (length(hit)) hit[[1]] else ""
}

# Whether a LaTeX engine is at hand for a Quarto PDF.
sframe_latex_available <- function() {
  nzchar(sframe_latex_engine())
}


# Quarto renders the report in its own R process, which inherits this
# process's locale. In a C or other non-UTF-8 locale, cat() in the report's
# chunks wrote every non-ASCII character as <U+XXXX>: the report's dash and
# any accented question text. Returns the LC_ALL setting that gives that
# process a UTF-8 locale, or character(0) when this one is UTF-8 already (as
# on Windows, macOS and most Linux desktops) or none is found.
sframe_utf8_locale_env <- function() {
  if (.Platform$OS.type == "windows" || isTRUE(l10n_info()[["UTF-8"]])) return(character(0))
  old <- Sys.getlocale("LC_CTYPE")
  on.exit(suppressWarnings(Sys.setlocale("LC_CTYPE", old)), add = TRUE)
  for (loc in c("C.UTF-8", "en_US.UTF-8")) {
    if (nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", loc)))) return(paste0("LC_ALL=", loc))
  }
  character(0)
}
