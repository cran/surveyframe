# tests/testthat/test-builder-ahp-limit-browser.R
#
# AHP stays within 10 criteria (R. W. Saaty, 1987, p. 172), and the builder
# says so in a real Chrome: when an 11th criterion is typed into a Saaty
# comparison item, and again before a save.
#
# Skipped on CRAN and wherever chromote or Chrome is unavailable.

skip_on_cran()
skip_if_not_slow()
skip_if_not_installed("chromote")
chrome <- tryCatch(chromote::find_chrome(), error = function(e) NULL)
skip_if(length(chrome) != 1L || is.na(chrome) || !nzchar(chrome),
        "Chrome not available")

ahp_b1_instrument <- function() {
  sframe_instrument(
    title = "AHP limit", version = "1.0.0",
    components = list(
      sframe_item("pw", "Compare each pair of criteria", type = "pairwise_comparison",
                  comparison_items = c("a", "b", "c"), comparison_scale = "saaty")))
}

# Keeps every toast the builder shows in window.__toasts.
ahp_b1_watch <- function(session) {
  ui2_js(session, paste0(
    "window.__toasts=[];var __t=toast;",
    "toast=function(m,k,d){window.__toasts.push(m);return __t(m,k,d);};1"))
}

test_that("an 11th criterion on a Saaty item shows the AHP limit and its reason", {
  on.exit(ui2_close(), add = TRUE)
  s <- ui2_builder(ahp_b1_instrument())
  ahp_b1_watch(s)
  ui2_js(s, "selItem('pw');1")
  expect_true(ui2_wait(s, "document.getElementById('fi-cmpitems')"))
  ten <- paste(paste0("k", 1:10), collapse = "\\n")
  ui2_js(s, sprintf("(function(){var e=document.getElementById('fi-cmpitems');e.value='%s';updF('fi-cmpitems');return 1;})()", ten))
  expect_false(any(grepl("Saaty", unlist(ui2_js(s, "window.__toasts")), fixed = TRUE)))
  eleven <- paste(paste0("k", 1:11), collapse = "\\n")
  ui2_js(s, sprintf("(function(){var e=document.getElementById('fi-cmpitems');e.value='%s';updF('fi-cmpitems');return 1;})()", eleven))
  toasts <- unlist(ui2_js(s, "window.__toasts"))
  hit <- toasts[grepl("compares 11 items", toasts, fixed = TRUE)]
  expect_length(hit, 1)
  expect_match(hit, "R. W. Saaty (1987, p. 172)", fixed = TRUE)
  expect_match(hit, "The maximum is 10.", fixed = TRUE)
  # The toast is on the page, where a person reads it.
  expect_true(ui2_wait(s, "Array.from(document.querySelectorAll('#toastR .toast')).some(function(t){return t.textContent.indexOf('compares 11 items')>=0})"))
})

# An 11th criterion stays refused, so the save check
# names the item and the reason and writes nothing.
test_that("the save check names the item past 10 criteria and stops the save", {
  on.exit(ui2_close(), add = TRUE)
  s <- ui2_builder(ahp_b1_instrument())
  ahp_b1_watch(s)
  ui2_js(s, paste0(
    "S.items.find(function(i){return i.id==='pw';}).comparison_items=",
    "['k1','k2','k3','k4','k5','k6','k7','k8','k9','k10','k11'];",
    "window.__blob=null;URL.createObjectURL=function(b){window.__blob=b;return 'blob:x';};",
    "HTMLAnchorElement.prototype.click=function(){};S._origin=null;1"))
  ui2_js(s, "saveSframe().then(function(){return 1;})", await = TRUE)
  toasts <- unlist(ui2_js(s, "window.__toasts"))
  expect_true(any(grepl("compares 11 items. The maximum is 10.", toasts, fixed = TRUE)))
  expect_true(isTRUE(ui2_js(s, "window.__blob===null")))
})
