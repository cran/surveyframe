# tests/testthat/test-studio-try-it-browser.R
#
# Preview is Design's Try it. The old screen id opens Design with the
#   whole survey working in the canvas, built from the builder's own state,
#   so an unsaved edit shows at once. The sidebar has no Preview entry.
# A number outside a numeric question's bounds is named as soon as the
#   respondent leaves the field, not only on Next or Submit.
# A result table's note wraps at the table's width.

test_that("Try it shows the working survey, unsaved edits and number limits", {
  skip_on_cran()
  skip_if_not_slow()
  skip_if_not_installed("shiny")
  skip_if_not_installed("chromote")
  skip_if_not_installed("callr")
  chrome <- tryCatch(chromote::find_chrome(), error = function(e) NULL)
  skip_if(length(chrome) != 1L || is.na(chrome) || !nzchar(chrome), "Chrome not found")

  libpath <- sframe_build_libpath()
  port <- httpuv::randomPort()
  proc <- callr::r_bg(function(port) {
    library(surveyframe)
    launch_studio(demo = "first_survey", screen = "preview", port = port,
                  launch.browser = FALSE)
  }, args = list(port), libpath = libpath)
  on.exit(proc$kill(), add = TRUE)
  url <- paste0("http://127.0.0.1:", port)
  for (i in 1:180) {
    up <- tryCatch({ suppressWarnings(readLines(url, n = 1)); TRUE }, error = function(e) FALSE)
    if (up) break
    Sys.sleep(0.5)
  }
  skip_if(!up, "Studio did not start")
  b <- sframe_chrome_session(width = 1400, height = 1000)
  on.exit(b$close(), add = TRUE)
  b$Page$navigate(url)
  js <- function(code) b$Runtime$evaluate(code, returnByValue = TRUE)$result$value
  wait <- function(cond, n = 120) {
    for (i in 1:n) {
      if (isTRUE(tryCatch(js(cond), error = function(e) FALSE))) return(TRUE)
      Sys.sleep(0.5)
    }
    FALSE
  }
  bw <- "document.getElementById('design_frame').contentWindow"
  tryDoc <- paste0("(function(){ var f = ", bw, ".document.querySelector('#cvPvFrame iframe');",
                   " return f && f.contentDocument; })()")

  # The launch screen "preview" lands on Design, in Try it.
  expect_true(wait("$('#screen-design').hasClass('active')"))
  expect_false(js("$('#screen-preview').length > 0"))
  expect_identical(js("$('.studio-nav a[data-tab=\"preview\"]').length"), 0L)
  expect_true(wait(paste0(bw, ".centreM === 'try'")))
  expect_true(wait(paste0("(function(){ var d = ", tryDoc, "; return !!d && !!d.querySelector('#inp_age'); })()")) ||
              wait(paste0("(function(){ var d = ", tryDoc, "; return !!d && /Start|Begin/.test(d.body.innerText); })()")))

  # An unsaved edit shows in Try it without Save to Studio.
  js(paste0("(function(){ var w = ", bw, "; var it = w.S.items.filter(function(i){ return i.id === 'age'; })[0];",
            " it.label = 'Your age in whole years?'; w.setDirty(); return true; })()"))
  expect_true(wait("$('#design_unsaved').is(':visible')"))
  expect_true(wait(paste0("(function(){ var d = ", tryDoc,
                          "; return !!d && d.documentElement.innerHTML.indexOf('Your age in whole years?') >= 0; })()")))

  # Opened at the age question's page, a number outside 18 to 99 is named
  # when the field is left.
  js(paste0(bw, ".selItem('age'); true"))
  js(paste0(bw, ".renderCentre(); true"))
  expect_true(wait(paste0("(function(){ var d = ", tryDoc, "; return !!d && !!d.getElementById('inp_age'); })()")))
  js(paste0("(function(){ var d = ", tryDoc, "; var i = d.getElementById('inp_age'); i.value = '1';",
            " i.dispatchEvent(new Event('change', {bubbles: true})); return true; })()"))
  expect_true(wait(paste0("(function(){ var d = ", tryDoc, "; var e = d.getElementById('err_age');",
                          " return !!e && e.classList.contains('show') && e.textContent.indexOf('from 18 to 99') >= 0; })()"), n = 20))
  js(paste0("(function(){ var d = ", tryDoc, "; var i = d.getElementById('inp_age'); i.value = '30';",
            " i.dispatchEvent(new Event('change', {bubbles: true})); return true; })()"))
  expect_true(wait(paste0("(function(){ var d = ", tryDoc, "; return !d.getElementById('err_age').classList.contains('show'); })()"), n = 20))

  # Edit goes back to the selected question alone.
  js(paste0(bw, ".centreMode('edit'); true"))
  expect_true(wait(paste0(bw, ".centreM === 'edit'")))

  # On Analyse, each table's note is no wider than its table.
  js("document.querySelector('[data-tab=\"analysis\"]').click(); true")
  expect_true(wait("document.querySelectorAll('#screen-analysis .sf-table-block .sf-table-note').length > 0", n = 240))
  too_wide <- js(paste0(
    "Array.prototype.filter.call(document.querySelectorAll('#screen-analysis .sf-table-block'), function(b) {",
    "  var n = b.querySelector(':scope > .sf-table-note'), t = b.querySelector('table');",
    "  return n && t && n.getBoundingClientRect().width > t.getBoundingClientRect().width + 1 &&",
    "    t.getBoundingClientRect().width < b.parentElement.getBoundingClientRect().width; }).length"))
  expect_identical(too_wide, 0L)
  expect_true(js("document.querySelector('#screen-analysis .sf-table-note em').textContent === 'Note.'"))
})
