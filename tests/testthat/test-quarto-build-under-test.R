# tests/testthat/test-quarto-build-under-test.R
#
# Quarto renders in its own R process,
# which loaded the surveyframe installed earlier rather than the source under
# test. The report now records the surveyframe version and, where the install
# carries one, its commit (labelled -dirty when built from uncommitted
# changes), and this test checks that the Quarto process loaded the build
# under test, which setup-build-under-test.R puts first on R_LIBS for the run.

test_that("the Quarto report was rendered by the build under test", {
  skip_on_cran()
  skip_if_not_slow()
  skip_if(!nzchar(Sys.which("quarto")), "Quarto is not installed")
  old <- options(surveyframe.use_quarto = TRUE)
  on.exit(options(old), add = TRUE)
  ins <- sframe_instrument(title = "Build check", components = list(
    sframe_item("q1", "Comment", type = "text")))
  out <- tempfile(fileext = ".html")
  # With responses, so this is the results report: with no data
  # render_report() writes the pre-analysis plan (48b585e).
  render_report(ins, data = data.frame(q1 = c("a", "b")), output_file = out, sections = "full", open = FALSE)
  html <- paste(readLines(out, warn = FALSE), collapse = "\n")
  line <- regmatches(html, regexpr("surveyframe:</strong> .*?</p>", html, perl = TRUE))
  expect_length(line, 1)

  src <- sframe_build_source()
  if (nzchar(src)) {
    version <- read.dcf(file.path(src, "DESCRIPTION"), fields = "Version")[1, 1]
    commit <- sframe_build_commit(src)
  } else {
    version <- as.character(utils::packageVersion("surveyframe"))
    commit <- utils::packageDescription("surveyframe")$RemoteSha %||% ""
  }
  expect_true(grepl(paste0("</strong> ", version), line, fixed = TRUE))
  # A git source tree always has a commit, so an empty one means the lookup
  # failed, and skipping the comparison would let a stale build pass.
  if (nzchar(src) && nzchar(Sys.which("git")) &&
      file.exists(file.path(src, ".git"))) {
    expect_true(nzchar(commit), label = "the source tree's commit is known")
  }
  if (nzchar(commit)) {
    label <- sub("^([0-9a-f]{12})[0-9a-f]*", "\\1", commit)
    expect_true(grepl(paste0("commit <code>", label, "</code>"), line, fixed = TRUE))
  }
})

# The browser tests started Studio and the survey
# with pkgload::load_all() from source, the pattern behind 7f846f7, where a
# browser test passed while the installed Studio could not start.
test_that("no test starts a child process with load_all()", {
  files <- list.files(test_path(), pattern = "^test-.*\\.R$", full.names = TRUE)
  uses <- vapply(files, function(f) {
    code <- sub("#.*$", "", readLines(f, warn = FALSE))
    any(grepl(paste0("pkgload", "::load_all("), code, fixed = TRUE))
  }, logical(1))
  expect_identical(basename(files[uses]), character(0))
})

# The fast tier makes no source install, so a test that renders
# through Quarto or starts Chrome or a callr process would run the installed
# copy there. Every file that does must call skip_if_not_slow().
test_that("every Quarto, Chrome or callr test belongs to the slow tier", {
  files <- list.files(test_path(), pattern = "^test-.*\\.R$", full.names = TRUE)
  marks <- c(paste0("use_quarto = ", "TRUE"), paste0("chromote", "::"),
             paste0("find_", "chrome("), paste0("callr", "::"),
             paste0("Sys.which(\"", "quarto\")"))
  unmarked <- vapply(files, function(f) {
    code <- sub("#.*$", "", readLines(f, warn = FALSE))
    any(vapply(marks, function(m) any(grepl(m, code, fixed = TRUE)), logical(1))) &&
      !any(grepl("skip_if_not_slow()", code, fixed = TRUE))
  }, logical(1))
  expect_identical(basename(files[unmarked]), character(0))
})
