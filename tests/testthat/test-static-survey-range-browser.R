# tests/testthat/test-static-survey-range-browser.R
#
# The respondent page export_survey() writes refuses an answer to a numeric
# question outside its accepted range, says what is accepted, and takes the
# answer once it is corrected. Driven in a real Chrome on the page from the
# build under test, as a respondent types and presses Submit.

test_that("the respondent page refuses a number outside the accepted range", {
  skip_on_cran()
  skip_if_not_slow()
  skip_if_not_installed("chromote")
  chrome <- tryCatch(chromote::find_chrome(), error = function(e) NULL)
  skip_if(length(chrome) != 1L || is.na(chrome) || !nzchar(chrome), "Chrome not found")

  instr <- sframe_instrument(title = "Range check", version = "1.0.0", components = list(
    sframe_item("age", "How old are you?", type = "numeric", required = TRUE,
                slider_min = 16, slider_max = 99),
    sframe_item("visits", "How many visits?", type = "numeric", slider_min = 0)))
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
  expect_true(wait("!!document.getElementById('inp_age')"))
  type_in <- function(id, value) js(sprintf(
    "(function(){var e=document.getElementById('inp_%s');e.focus();e.value=%s;
      e.dispatchEvent(new Event('change',{bubbles:true}));return 1;})()",
    id, jsonlite::toJSON(value, auto_unbox = TRUE)))
  press_submit <- function() js(
    "(function(){var b=[].slice.call(document.querySelectorAll('button')).filter(function(x){return /Submit/.test(x.textContent);})[0];b.click();return 1;})()")

  # Above the range: refused, with what is accepted, and still on the page.
  type_in("age", "150")
  press_submit()
  expect_true(wait("document.getElementById('err_age').classList.contains('show')"))
  expect_identical(js("document.getElementById('err_age').textContent"),
                   "Please enter a number from 16 to 99.")
  expect_identical(js("screen"), "survey")
  expect_identical(js("document.activeElement && document.activeElement.id"), "inp_age")

  # Below a lone minimum: refused too.
  type_in("age", "40")
  type_in("visits", "-2")
  press_submit()
  expect_true(wait("document.getElementById('err_visits').classList.contains('show')"))
  expect_identical(js("document.getElementById('err_visits').textContent"),
                   "Please enter a number of 0 or more.")
  expect_identical(js("screen"), "survey")

  # Corrected: submitted as typed.
  type_in("visits", "3")
  press_submit()
  expect_true(wait("screen === 'thankyou'"))
  expect_identical(js("window._lastRow.age"), "40")
  expect_identical(js("window._lastRow.visits"), "3")
})
