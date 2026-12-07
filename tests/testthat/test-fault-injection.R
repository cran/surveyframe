# Each value the codebook does not accept, injected
# into a demo's responses, gives every item-level block the same N and the
# same numbers as removing that value by hand, and the note says how many
# were set aside.

fi_run <- function(block, data, instrument) {
  suppressWarnings(sframe_run_one_block(block, data, instrument))
}

# The fields a block's result is compared on, by method.
fi_fields <- list(
  descriptives = "table", frequency = "table", crosstab = c("chi_sq", "df", "p", "n", "table"),
  chi_square = c("chi_sq", "df", "p", "n"), fisher_exact = c("p", "n"),
  t_test_ind = c("t", "df", "p", "d", "n1", "n2"), mann_whitney = c("U", "p", "n1", "n2"))

fi_check <- function(demo, rows, column, bad_values) {
  dm <- sframe_demo(demo, preview = FALSE)
  d <- dm$responses
  injected <- d
  if (is.numeric(injected[[column]]) && !all(suppressWarnings(!is.na(as.numeric(bad_values))))) {
    injected[[column]] <- as.character(injected[[column]])
  }
  injected[[column]][rows] <- bad_values
  removed <- d
  removed[[column]][rows] <- NA
  for (b in dm$instrument$analysis_plan) {
    m <- sframe_analysis_method(b)
    if (!m %in% names(fi_fields)) next
    if (!column %in% unlist(sframe_analysis_roles(b))) next
    a <- fi_run(b, injected, dm$instrument)
    r <- fi_run(b, removed, dm$instrument)
    info <- paste(demo, b$id, m)
    expect_null(a$error, info = info)
    for (f in fi_fields[[m]]) expect_equal(a[[f]], r[[f]], info = paste(info, f))
    expect_identical(a$n_invalid, length(rows), info = info)
    expect_match(a$advisory, sprintf("%s outside the declared codes or limits %s treated as missing",
                                     sframe_count_noun(length(rows), "value"),
                                     if (length(rows) == 1) "was" else "were"),
                 fixed = TRUE, info = info)
  }
}

test_that("7 and 99 on a 1 to 5 matrix row: descriptives, frequency and crosstab ignore them", {
  fi_check("matrix_likert", c(2, 5), "session__Lectures", c(7, 99))
})

test_that("-9, 0 and 2.5 on a 1 to 5 matrix row are treated as missing", {
  fi_check("matrix_likert", c(3, 8, 11), "session__Lectures", c(-9, 0, 2.5))
})

test_that("an undeclared code, a label and a padded code in a category: crosstab, chi-square and Fisher", {
  fi_check("categorical", 1, "format", "hybrid")
  fi_check("categorical", 4, "format", "Online")
})

test_that("99 in a count bounded by its limits: t test and Mann-Whitney", {
  dm <- sframe_demo("two_group", preview = FALSE)
  it <- Filter(function(i) identical(i$id, "sessions_attended"), dm$instrument$items)[[1]]
  skip_if(is.null(it$slider_max) && is.null(it$choice_set), "sessions_attended declares no limit")
  fi_check("two_group", 3, "sessions_attended", 99)
})

test_that("a code with a trailing space is the code, and is not counted as set aside", {
  dm <- sframe_demo("categorical", preview = FALSE)
  padded <- dm$responses
  padded$format[1:3] <- paste0(padded$format[1:3], " ")
  for (b in dm$instrument$analysis_plan) {
    a <- fi_run(b, padded, dm$instrument)
    r <- fi_run(b, dm$responses, dm$instrument)
    expect_equal(a$p, r$p, info = b$id)
    expect_null(a$n_invalid, info = b$id)
  }
  # read_responses() trims it and names it.
  csv <- tempfile(fileext = ".csv")
  on.exit(unlink(csv), add = TRUE)
  utils::write.csv(padded, csv, row.names = FALSE)
  got <- suppressWarnings(suppressMessages(read_responses(csv, dm$instrument, strict = FALSE,
                                                           meta_cols = names(padded)[!names(padded) %in% vapply(dm$instrument$items, function(i) i$id, "")])))
  expect_identical(got$format, dm$responses$format)
  pr <- attr(got, "sframe_problems")
  expect_true(all(pr$problem[pr$column == "format"] == "spaces"))
})
