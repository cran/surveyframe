# tests/testthat/test-studio-interpret-cards-browser.R
#
# The Interpret tab's cards: each gives the
# research question, its result and whether an interpretation is written,
# then the box and how the report reads it side by side, with no click; the
# table and chart fold under a chevron. Interpretations are saved as typed.

test_that("each Interpret card shows the result, the box and the report's reading", {
  skip_on_cran()
  skip_if_not_slow()
  skip_if_not_installed("shiny")
  skip_if_not_installed("chromote")
  skip_if_not_installed("callr")
  chrome <- tryCatch(chromote::find_chrome(), error = function(e) NULL)
  skip_if(length(chrome) != 1L || is.na(chrome) || !nzchar(chrome), "Chrome not found")

  # The child loads the build under test with library(), as a user would,
  # never the source with load_all() (helper-build-under-test.R).
  libpath <- sframe_build_libpath()
  port <- httpuv::randomPort()
  proc <- callr::r_bg(function(port) {
    library(surveyframe)
    launch_studio(demo = "first_survey", screen = "export", port = port, launch.browser = FALSE)
  }, args = list(port), libpath = libpath)
  on.exit(proc$kill(), add = TRUE)
  url <- paste0("http://127.0.0.1:", port)
  for (i in 1:180) {
    up <- tryCatch({ suppressWarnings(readLines(url, n = 1)); TRUE }, error = function(e) FALSE)
    if (up) break
    Sys.sleep(0.5)
  }
  skip_if(!up, "Studio did not start")
  b <- sframe_chrome_session(width = 1280, height = 900)
  on.exit(b$close(), add = TRUE)
  b$Page$navigate(url)
  js <- function(code) b$Runtime$evaluate(code, returnByValue = TRUE)$result$value
  wait <- function(cond) {
    for (i in 1:300) {
      if (isTRUE(tryCatch(js(cond), error = function(e) FALSE))) return(TRUE)
      Sys.sleep(0.5)
    }
    FALSE
  }
  js("document.getElementById('rtab-interpret').click(); true")
  card <- "document.querySelector('#export_interpretations_ui .sf-interp-card')"
  expect_true(wait(paste0("!!", card)))
  expect_true(wait(paste0("!!", card, ".querySelector('.sf-interp-result')")))
  expect_match(js(paste0(card, ".querySelector('.sf-interp-result').innerText")), "^Result: ")
  expect_identical(js(paste0(card, ".querySelector('.sf-interp-status').innerText.trim()")), "Not written yet")
  expect_null(js(paste0(card, ".querySelector('.sf-interp-action')")))
  # Result lines are set as the HTML report sets them: italic symbols, and d
  # and r with subscripts, never d_z or r_s.
  expect_true(wait("document.querySelectorAll('#export_interpretations_ui .sf-interp-result em').length > 0"))
  expect_false(js("/\\b[dr]_[a-z]\\b/.test([].map.call(document.querySelectorAll('#export_interpretations_ui .sf-interp-result'), function(e){return e.innerText;}).join(' '))"))
  # The box and how the report reads it show without a click,
  # side by side, the reading empty under its heading.
  pv <- paste0(card, ".querySelector('.sf-interp-write .sfcp-pv')")
  expect_true(wait(paste0("!!", pv, " && ", pv, ".innerText.trim() === 'How it reads in the report'")))
  expect_true(js(paste0("(function(){ var t = ", card, ".querySelector('textarea').getBoundingClientRect(), p = ", pv,
                        ".getBoundingClientRect(); return t.width > 0 && p.left >= t.right && Math.abs(p.top - t.top) < 4; })()")))
  # The table and chart fold, with the chevron on the right.
  more <- paste0(card, ".querySelector('details.sf-interp-more')")
  expect_false(js(paste0(more, ".open")))
  expect_identical(js(paste0(more, ".querySelector('summary').innerText.trim()")), "Table and chart")
  expect_identical(js(paste0("getComputedStyle(", more, ".querySelector('summary'), '::after').position")), "absolute")
  expect_match(js("document.getElementById('rpane-interpret').innerText"),
               "The report prints your interpretation after the result.", fixed = TRUE)

  # Typing updates the status and the reading.
  js(paste0("(function(){ var t = ", card, ".querySelector('textarea'); t.value = 'Most came for the first time. That is a new audience.'; t.dispatchEvent(new Event('input', {bubbles: true})); return true; })()"))
  expect_true(wait(paste0(card, ".querySelector('.sf-interp-status').innerText.trim() === 'Written · 2 sentences'")))
  expect_identical(js(paste0(card, ".querySelector('.sf-interp-status').getAttribute('data-written')")), "true")
  expect_true(wait(paste0(pv, ".innerText.indexOf('That is a new audience.') > 0")))
  js(paste0("(function(){ var t = ", card, ".querySelector('textarea'); t.value = 'Most came for the **first** time [@r_core].'; t.dispatchEvent(new Event('input', {bubbles: true})); return true; })()"))
  expect_true(wait(paste0("!!", pv, ".querySelector('strong')")))
  expect_identical(js(paste0(pv, ".querySelector('strong').innerText")), "first")
  # A work the report cites by itself reads as the report prints it.
  expect_true(wait(paste0(pv, ".innerText.indexOf('(R Core Team, ') > 0")))
  expect_false(grepl("@r_core", js(paste0(pv, ".innerText")), fixed = TRUE))
  js(paste0("(function(){ var t = ", card, ".querySelector('textarea'); t.value = ''; t.dispatchEvent(new Event('input', {bubbles: true})); return true; })()"))
  expect_true(wait(paste0(pv, ".innerText.trim() === 'How it reads in the report'")))
  # The list button reads - List, with no bullet character.
  expect_identical(js(paste0(card, ".querySelector('.sfcp-tb[data-tool=\"bullets\"]').innerText")), "- List")

  # Saved as it is typed: after a reload the box and the reading show the
  # text, and the other cards stay empty. The
  # store is a temporary folder (helper-interp-store.R).
  js(paste0("(function(){ var t = ", card, ".querySelector('textarea'); t.value = 'Kept after a reload.'; t.dispatchEvent(new Event('input', {bubbles: true})); return true; })()"))
  Sys.sleep(2.5)
  expect_match(js("document.getElementById('rpane-interpret').innerText"), "Saved as you type, on this computer", fixed = TRUE)
  b$Page$reload()
  expect_true(wait("!!(window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected())"))
  js("document.getElementById('rtab-interpret').click(); true")
  expect_true(wait(paste0("!!", card, " && ", card, ".querySelector('textarea').value === 'Kept after a reload.'")))
  expect_identical(js(paste0(card, ".querySelector('.sf-interp-status').getAttribute('data-written')")), "true")
  expect_true(wait(paste0("!!", pv, " && ", pv, ".innerText.indexOf('Kept after a reload.') > 0")))
  expect_identical(js("document.querySelectorAll('#export_interpretations_ui .sf-interp-status[data-written=\"true\"]').length"), 1L)

  # Clear saved interpretations empties the box and its reading too. The
  # server empties the box, which the reading once missed.
  js("document.getElementById('interp_clear').click(); true")
  expect_true(wait("!!document.getElementById('interp_clear_ok')"))
  js("document.getElementById('interp_clear_ok').click(); true")
  expect_true(wait(paste0(card, ".querySelector('textarea').value === ''")))
  expect_true(wait(paste0(pv, ".innerText.trim() === 'How it reads in the report'")))
})
