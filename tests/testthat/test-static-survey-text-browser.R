# tests/testthat/test-static-survey-text-browser.R
#
# Text answers, stage 1: collection. Answers typed into
# the respondent page export_survey() writes reach the submitted row and
# the page's CSV download as typed, and read_responses() reads that CSV
# back unchanged: line breaks, quotes, commas, a leading "=", right-to-left
# scripts with combining marks, emoji and a long answer. Driven in a real
# Chrome on the page from the build under test.

test_that("text answers survive the respondent page, its CSV and read_responses()", {
  skip_on_cran()
  skip_if_not_slow()
  skip_if_not_installed("chromote")
  chrome <- tryCatch(chromote::find_chrome(), error = function(e) NULL)
  skip_if(length(chrome) != 1L || is.na(chrome) || !nzchar(chrome), "Chrome not found")

  instr <- sframe_instrument(title = "Text check", version = "1.0.0", components = list(
    sframe_item("short", "One word for the day", type = "text"),
    sframe_item("long", "Tell us more", type = "textarea")))
  path <- tempfile(fileext = ".html")
  on.exit(unlink(path), add = TRUE)
  suppressMessages(export_survey(instr, path, open = FALSE, preview = TRUE))

  answers <- list(
    short = "=1+1, \"quoted\"; caf\u00e9",
    long = paste0("Line one\nLine two, with \"quotes\" and 'apostrophes'\n",
                  "\u0789\u07a6\u0790\u07a6\u0787\u07a6\u078d\u07a6 \u0645\u064e\u0631\u0652\u062d\u064e\u0628\u064b\u0627 ",
                  "\U0001F600 <b>not bold</b> ", strrep("long ", 1200)))

  b <- sframe_chrome_session(width = 1000, height = 800)
  on.exit(b$close(), add = TRUE)
  loaded <- b$Page$loadEventFired(wait_ = FALSE)
  b$Page$navigate(paste0("file://", normalizePath(path)), wait_ = FALSE)
  b$wait_for(loaded)
  js <- function(code) b$Runtime$evaluate(code, returnByValue = TRUE)$result$value
  wait <- function(cond) {
    for (i in 1:40) {
      if (isTRUE(tryCatch(js(cond), error = function(e) FALSE))) return(TRUE)
      Sys.sleep(0.25)
    }
    FALSE
  }
  expect_true(wait("!!document.getElementById('inp_long')"))
  # As a respondent types: the value, then the input event the page listens to.
  type_in <- function(id, value) js(sprintf(
    "(function(){var e=document.getElementById('inp_%s');e.focus();e.value=%s;
      e.dispatchEvent(new Event('input',{bubbles:true}));
      e.dispatchEvent(new Event('change',{bubbles:true}));return 1;})()",
    id, jsonlite::toJSON(value, auto_unbox = TRUE)))
  type_in("short", answers$short)
  type_in("long", answers$long)
  js("(function(){var b=[].slice.call(document.querySelectorAll('button')).filter(function(x){return /Submit/.test(x.textContent);})[0];b.click();return 1;})()")
  expect_true(wait("screen === 'thankyou'"))

  # The submitted row holds each answer as typed.
  expect_identical(js("window._lastRow.short"), answers$short)
  expect_identical(js("window._lastRow.long"), answers$long)

  # The page's CSV, read back by read_responses(), holds them too.
  csv <- tempfile(fileext = ".csv")
  on.exit(unlink(csv), add = TRUE)
  con <- file(csv, open = "wb")
  writeBin(charToRaw(enc2utf8(js("window._lastCsv.csv"))), con)
  close(con)
  got <- suppressMessages(suppressWarnings(read_responses(csv, instr)))
  expect_identical(nrow(got), 1L)
  expect_identical(enc2utf8(got$short), enc2utf8(answers$short))
  expect_identical(enc2utf8(got$long), enc2utf8(answers$long))
})

test_that("a required text answer of only spaces is refused on the respondent page", {
  skip_on_cran()
  skip_if_not_slow()
  skip_if_not_installed("chromote")
  chrome <- tryCatch(chromote::find_chrome(), error = function(e) NULL)
  skip_if(length(chrome) != 1L || is.na(chrome) || !nzchar(chrome), "Chrome not found")

  instr <- sframe_instrument(title = "Required text", version = "1.0.0", components = list(
    sframe_item("why", "Why did you choose us?", type = "textarea", required = TRUE)))
  path <- tempfile(fileext = ".html")
  on.exit(unlink(path), add = TRUE)
  suppressMessages(export_survey(instr, path, open = FALSE, preview = TRUE))
  b <- sframe_chrome_session(width = 1000, height = 800)
  on.exit(b$close(), add = TRUE)
  loaded <- b$Page$loadEventFired(wait_ = FALSE)
  b$Page$navigate(paste0("file://", normalizePath(path)), wait_ = FALSE)
  b$wait_for(loaded)
  js <- function(code) b$Runtime$evaluate(code, returnByValue = TRUE)$result$value
  wait <- function(cond) {
    for (i in 1:40) {
      if (isTRUE(tryCatch(js(cond), error = function(e) FALSE))) return(TRUE)
      Sys.sleep(0.25)
    }
    FALSE
  }
  expect_true(wait("!!document.getElementById('inp_why')"))
  type_in <- function(value) js(sprintf(
    "(function(){var e=document.getElementById('inp_why');e.focus();e.value=%s;
      e.dispatchEvent(new Event('input',{bubbles:true}));return 1;})()",
    jsonlite::toJSON(value, auto_unbox = TRUE)))
  submit <- "(function(){var b=[].slice.call(document.querySelectorAll('button')).filter(function(x){return /Submit/.test(x.textContent);})[0];b.click();return 1;})()"
  type_in("   \n  ")
  js(submit)
  Sys.sleep(0.5)
  expect_false(identical(js("screen"), "thankyou"))
  expect_true(js("document.getElementById('err_why').classList.contains('show')"))
  # A real answer then goes through.
  type_in("  The location.  ")
  js(submit)
  expect_true(wait("screen === 'thankyou'"))
  expect_identical(js("window._lastRow.why"), "  The location.  ")
})

test_that("a paste longer than 50,000 characters is cut at the limit on the page", {
  # A Google Sheets cell holds at most 50,000
  # characters, so the page cuts a longer answer where the respondent sees
  # it, not later in the Sheet. The paste goes through Chrome's own text
  # insertion, as a real paste does, since setting .value from script
  # bypasses maxlength.
  skip_on_cran()
  skip_if_not_slow()
  skip_if_not_installed("chromote")
  chrome <- tryCatch(chromote::find_chrome(), error = function(e) NULL)
  skip_if(length(chrome) != 1L || is.na(chrome) || !nzchar(chrome), "Chrome not found")

  instr <- sframe_instrument(title = "Long text", version = "1.0.0", components = list(
    sframe_item("short", "One line", type = "text"),
    sframe_item("long", "Tell us more", type = "textarea")))
  path <- tempfile(fileext = ".html")
  on.exit(unlink(path), add = TRUE)
  suppressMessages(export_survey(instr, path, open = FALSE, preview = TRUE))
  b <- sframe_chrome_session(width = 1000, height = 800)
  on.exit(b$close(), add = TRUE)
  loaded <- b$Page$loadEventFired(wait_ = FALSE)
  b$Page$navigate(paste0("file://", normalizePath(path)), wait_ = FALSE)
  b$wait_for(loaded)
  js <- function(code) b$Runtime$evaluate(code, returnByValue = TRUE)$result$value
  wait <- function(cond) {
    for (i in 1:40) {
      if (isTRUE(tryCatch(js(cond), error = function(e) FALSE))) return(TRUE)
      Sys.sleep(0.25)
    }
    FALSE
  }
  expect_true(wait("!!document.getElementById('inp_long')"))
  pasted <- paste0(strrep("abcdefghij", 5000), "OVERFLOW!!")
  expect_identical(nchar(pasted), 50010L)
  paste_into <- function(id) {
    js(sprintf("(function(){var e=document.getElementById('inp_%s');e.focus();return 1;})()", id))
    b$Input$insertText(text = pasted)
  }
  paste_into("short")
  paste_into("long")
  expect_identical(js("document.getElementById('inp_short').value.length"), 50000L)
  expect_identical(js("document.getElementById('inp_long').value.length"), 50000L)
  js("(function(){var b=[].slice.call(document.querySelectorAll('button')).filter(function(x){return /Submit/.test(x.textContent);})[0];b.click();return 1;})()")
  expect_true(wait("screen === 'thankyou'"))
  # The row sent to the Sheet holds the first 50,000 characters, and the cut
  # part never leaves the page.
  expect_identical(js("window._lastRow.short"), substr(pasted, 1, 50000))
  expect_identical(js("window._lastRow.long"), substr(pasted, 1, 50000))
  expect_false(grepl("OVERFLOW", js("window._lastRow.long"), fixed = TRUE))
})
