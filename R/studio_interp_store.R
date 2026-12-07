# R/studio_interp_store.R
#
# SurveyStudio keeps the interpretations written on its Interpret tab as the
# user types, so a reload or a restart does not
# lose them. They go in R's own user-data folder, tools::R_user_dir(), one
# JSON file per questionnaire, and never into the .sframe file. The file is
# named from the questionnaire's title and creation time, which an edit or an
# amendment leaves alone, where the hash changes with every edit. Only
# SurveyStudio, which a user starts, writes here; the option
# surveyframe.interp_store_dir, or the environment variable
# SURVEYFRAME_INTERP_STORE_DIR, points it elsewhere (the tests use a temporary
# folder, which Studio's child processes inherit), and FALSE turns it off.
# CRAN's policy asks that what is kept there is managed, outdated material
# included: a write also removes the files no questionnaire has touched for
# a year (sframe_interp_store_prune()).

sframe_interp_store_dir <- function() {
  opt <- getOption("surveyframe.interp_store_dir")
  if (isFALSE(opt)) return(NULL)
  if (is.character(opt) && length(opt) == 1L && nzchar(opt)) return(opt)
  env <- Sys.getenv("SURVEYFRAME_INTERP_STORE_DIR", "")
  if (nzchar(env)) return(env)
  file.path(tools::R_user_dir("surveyframe", which = "data"), "interpretations")
}

# The questionnaire's lasting identity: its title and creation time, or its
# hash when it has no creation time.
sframe_interp_store_key <- function(instrument) {
  meta <- instrument$meta %||% list()
  stamp <- as.character(meta$created_at %||% "")[1]
  id <- if (!is.na(stamp) && nzchar(stamp)) {
    paste(as.character(meta$title %||% "")[1], stamp, sep = "\n")
  } else {
    tryCatch(sframe_hex(sframe_hash_value(instrument)), error = function(e) "")
  }
  if (!nzchar(id)) return("")
  substr(sframe_sha256_text(id), 1L, 16L)
}

sframe_interp_store_path <- function(instrument) {
  dir <- sframe_interp_store_dir()
  if (is.null(dir) || is.null(instrument)) return(NULL)
  key <- sframe_interp_store_key(instrument)
  if (!nzchar(key)) return(NULL)
  file.path(dir, paste0(key, ".json"))
}

# The saved interpretations, a named list of strings by plan block id, or an
# empty list.
sframe_interp_store_read <- function(instrument) {
  path <- sframe_interp_store_path(instrument)
  if (is.null(path) || !file.exists(path)) return(list())
  x <- tryCatch(jsonlite::fromJSON(path, simplifyVector = FALSE), error = function(e) list())
  if (!is.list(x)) return(list())
  x <- x[vapply(x, function(v) is.character(v) && length(v) == 1L && nzchar(trimws(v)), logical(1))]
  if (!length(x)) return(list())
  x[nzchar(names(x))]
}

# Writes the interpretations, or removes the file when there are none.
# Returns TRUE when the store holds them, FALSE when it could not be written.
sframe_interp_store_write <- function(instrument, interpretations) {
  path <- sframe_interp_store_path(instrument)
  if (is.null(path)) return(FALSE)
  keep <- Filter(function(v) is.character(v) && length(v) == 1L && nzchar(trimws(v)),
                 interpretations %||% list())
  if (!length(keep)) {
    if (file.exists(path)) unlink(path)
    return(TRUE)
  }
  ok <- tryCatch({
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    tmp <- paste0(path, ".tmp")
    writeLines(enc2utf8(as.character(jsonlite::toJSON(keep, auto_unbox = TRUE, pretty = TRUE))),
               tmp, useBytes = TRUE)
    done <- file.rename(tmp, path)
    if (!isTRUE(done)) unlink(tmp)
    done
  }, error = function(e) FALSE)
  sframe_interp_store_prune(keep = path)
  isTRUE(ok)
}

# Removes the store's files last written more than max_age_days ago, other
# than keep. Returns the number removed.
sframe_interp_store_prune <- function(max_age_days = 365, keep = NULL) {
  dir <- sframe_interp_store_dir()
  if (is.null(dir) || !dir.exists(dir)) return(0L)
  files <- list.files(dir, pattern = "^[0-9a-f]{16}\\.json(\\.tmp)?$", full.names = TRUE)
  if (!is.null(keep)) files <- setdiff(files, keep)
  if (!length(files)) return(0L)
  age <- difftime(Sys.time(), file.mtime(files), units = "days")
  old <- files[!is.na(age) & age > max_age_days]
  if (length(old)) unlink(old)
  length(old)
}
