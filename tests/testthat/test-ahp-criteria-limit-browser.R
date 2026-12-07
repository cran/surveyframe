# tests/testthat/test-ahp-criteria-limit-browser.R
#
# AHP stays within 10 criteria, and the
# researcher learns why before deploying. In a real Chrome, SurveyBuilder
# names the limit and the reason (Saaty, 1987, pp. 171-172) when an 11th
# criterion is entered, and its pre-save check refuses to save or export.
#
# Skipped on CRAN and wherever chromote or Chrome is unavailable.

test_that("SurveyBuilder explains the 10-criterion limit and stops the save", {
  skip_on_cran()
  skip_if_not_slow()
  skip_if_not_installed("chromote")
  chrome <- tryCatch(chromote::find_chrome(), error = function(e) NULL)
  skip_if(length(chrome) != 1L || is.na(chrome) || !nzchar(chrome), "Chrome not available")

  b <- sframe_chrome_session(width = 1280, height = 900)
  on.exit(b$close(), add = TRUE)
  loaded <- b$Page$loadEventFired(wait_ = FALSE)
  b$Page$navigate(paste0("file://", normalizePath(
    system.file("builder", "survey_builder.html", package = "surveyframe"))), wait_ = FALSE)
  b$wait_for(loaded)
  js <- function(code, await = FALSE) b$Runtime$evaluate(code, returnByValue = TRUE,
                                                         awaitPromise = await)$result$value
  toasts <- "[].slice.call(document.querySelectorAll('#toastR .toast')).map(function(e){return e.textContent;}).join('\\n')"

  js("qAdd('pairwise_comparison','saaty');1")
  expect_true(isTRUE(js("!!document.getElementById('fi-cmpitems')")))
  set_criteria <- function(n) js(sprintf(
    "(function(){var e=document.getElementById('fi-cmpitems');e.value=%s;updF('fi-cmpitems');return 1;})()",
    jsonlite::toJSON(paste(paste("Criterion", seq_len(n)), collapse = "\n"), auto_unbox = TRUE)))

  # 10 criteria: no refusal.
  set_criteria(10)
  expect_false(grepl("The maximum is 10", js(toasts), fixed = TRUE))

  # The 11th: the message names the limit and the reason.
  set_criteria(11)
  msg <- js(toasts)
  expect_match(msg, "compares 11 items. The maximum is 10.", fixed = TRUE)
  expect_match(msg, "The consistency ratio cannot be computed past 10 criteria", fixed = TRUE)
  expect_match(msg, "(R. W. Saaty, 1987, p. 171)", fixed = TRUE)
  expect_match(msg, "Saaty (1987, p. 172) advises comparing fewer than 10 elements", fixed = TRUE)

  # The pre-save check: nothing is saved or exported, and the message is shown.
  js(paste0("document.getElementById('toastR').innerHTML='';",
            "window.__blob=null;URL.createObjectURL=function(b){window.__blob=b;return 'blob:x';};",
            "HTMLAnchorElement.prototype.click=function(){};1"))
  js("saveSframe().then(function(){return 1;})", await = TRUE)
  expect_true(isTRUE(js("window.__blob===null")))
  expect_match(js(toasts), "The maximum is 10. The consistency ratio cannot be computed", fixed = TRUE)
  js("document.getElementById('toastR').innerHTML='';exportSurveyHtml();1")
  expect_true(isTRUE(js("window.__blob===null")))
  expect_match(js(toasts), "The maximum is 10.", fixed = TRUE)
})
