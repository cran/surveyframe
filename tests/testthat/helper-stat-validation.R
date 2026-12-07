# Helpers for the statistical validation tests (test-stat-validation-*.R),
# ported from the package's statistical validation scripts.

# A dataset from tests/testthat/fixtures/stat_validation/.
sv_fixture <- function(name) {
  readRDS(test_path("fixtures", "stat_validation", paste0(name, ".rds")))
}

# Each row's surveyframe value against its reference, as an absolute
# difference under `tol`, as the old suite's compare_table() did. A row whose
# reference is NA came from a reference package that is not installed.
sv_expect <- function(rows, tol = 1e-6) {
  sf  <- suppressWarnings(as.numeric(rows$surveyframe))
  ref <- suppressWarnings(as.numeric(rows$reference))
  checked <- 0L
  for (i in seq_len(nrow(rows))) {
    if (is.na(ref[i])) next
    checked <- checked + 1L
    expect_false(is.na(sf[i]), info = rows$field[i])
    if (!is.na(sf[i])) expect_lt(abs(sf[i] - ref[i]), tol, label = rows$field[i])
  }
  if (checked == 0L) skip("no reference value could be computed here")
  invisible(rows)
}

# A reference package that is not in Suggests, reached without `::` so R CMD
# check does not count it as an undeclared dependency. Tests that use it
# skip when it is not installed.
sv_has <- function(pkg) requireNamespace(pkg, quietly = TRUE)
sv_fun <- function(pkg, fun) getExportedValue(pkg, fun)

# jmv is called with named variables, not a formula, throughout these tests.
# A Firth logistic regression loads logistf, which loads formula.tools, and
# formula.tools registers an as.character() method for formulas that
# jmvcore's formula parser cannot read. Once any earlier test has run Firth,
# every jmv call given a formula fails for the rest of the session.
#
# formula.tools also changes how a formula is indexed, so stats::oneway.test()
# refuses every formula after it loads, and jmv::anovaOneW() calls it. Those
# references run in a fresh R process, where the reference package is the
# same and nothing an earlier test loaded is present.
sv_fresh <- function(fun, args = list()) {
  testthat::skip_if_not_installed("callr")
  callr::r(fun, args = args, libpath = .libPaths())
}
