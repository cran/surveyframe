# SurveyStudio's Design screen hosts the builder, so the Plan dialog's new
# parts must work there too: Help me choose, and How many respondents?,
# which only Studio can answer because it runs in R.
#
# Skipped on CRAN and wherever chromote or Chrome is unavailable.

skip_on_cran()
skip_if_not_slow()
skip_if_not_installed("chromote")
chrome <- tryCatch(chromote::find_chrome(), error = function(e) NULL)
skip_if(length(chrome) != 1L || is.na(chrome) || !nzchar(chrome), "Chrome not available")

fr <- function(b, code) {
  ui2_js(b, sprintf("(function(){var f=document.getElementById('design_frame');return f.contentWindow.eval(%s)})()",
                    jsonlite::toJSON(code, auto_unbox = TRUE)))
}

test_that("in Studio, Help me choose sets the method and How many respondents? answers from R", {
  b <- ui1_studio("two_group", screen = "design")
  ok <- FALSE
  for (i in 1:120) {
    ok <- isTRUE(tryCatch(fr(b, "typeof openRQModal==='function' && S.items.length>0"), error = function(e) FALSE))
    if (ok) break
    Sys.sleep(0.5)
  }
  expect_true(ok)
  fr(b, "openRQModal();chooserOpen();1")
  for (label in c("Difference between groups or conditions", "Scale", "Yes, n \u2265 30", "Independent samples", "Independent t test")) {
    fr(b, sprintf("[].find.call(document.querySelectorAll('#rqChOpts .ch-opt'),function(x){return x.querySelector('span').textContent===%s}).click();1",
                  jsonlite::toJSON(label, auto_unbox = TRUE)))
  }
  expect_identical(fr(b, "document.getElementById('rq-test').value"), "t_test_ind")
  expect_false(fr(b, "document.getElementById('rq-size-field').hidden"))
  fr(b, "document.getElementById('rq-size-effect').value='0.5';rqSizeAsk();1")
  got <- ""
  for (i in 1:60) {
    got <- fr(b, "document.getElementById('rq-size-out').textContent")
    if (grepl("respondents", got)) break
    Sys.sleep(0.5)
  }
  expect_match(got, "128 respondents in total, 64 per group", fixed = TRUE)
})

ui1_close()
