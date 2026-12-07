# tests/testthat/test-studio-references-browser.R
#
# SurveyStudio's References screen, driven in a
# real Chrome: paste BibTeX, add it, see it listed, remove it. The rebuild
# that carries references into the open instrument is tested without a
# browser in test-studio-roundtrip-content.R.

test_that("references is a Studio screen launch_studio() accepts", {
  expect_true("references" %in% sframe_studio_screens())
  expect_identical(sframe_studio_screen("references"), "references")
})

test_that("the References screen adds and removes a reference", {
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
    launch_studio(demo = "input_types", screen = "references", port = port, launch.browser = FALSE)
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
  table_text <- "((document.getElementById('refs_table')||{}).innerText||'')"
  expect_true(wait(paste0(table_text, ".indexOf('References in this questionnaire') >= 0")))
  expect_true(wait(paste0(table_text, ".indexOf('None added yet') >= 0")))
  # With nothing added, Remove says so; the
  # automatic works show the key to cite them by.
  expect_true(wait("((document.getElementById('refs_remove_note')||{}).innerText||'').indexOf('Nothing to remove') >= 0"))
  expect_true(wait("((document.getElementById('refs_auto')||{}).innerText||'').indexOf('[@surveyframe]') >= 0"))
  expect_match(js(table_text), "[@field_2018]", fixed = TRUE)
  # Keys are set in the ink colour, not a light accent.
  expect_identical(js("getComputedStyle(document.querySelector('#refs_auto code')).color"), "rgb(15, 23, 42)")

  # The Add button names where the reference goes.
  expect_true(wait("document.getElementById('refs_add_btn').innerText.trim() === 'Add to the questionnaire'"))
  js("document.getElementById('refs_cited_by').selectize.setValue(['instrument']); true")
  expect_true(wait("document.getElementById('refs_add_btn').innerText.trim() === 'Add to the questionnaire'"))
  js("(function(){ var s = document.getElementById('refs_cited_by').selectize; var k = Object.keys(s.options).filter(function(v){ return v.indexOf('item:') === 0; })[0]; s.setValue([k]); return true; })()")
  expect_true(wait("/^Add to Item: /.test(document.getElementById('refs_add_btn').innerText.trim())"))
  js("(function(){ var s = document.getElementById('refs_cited_by').selectize; var k = Object.keys(s.options).filter(function(v){ return v.indexOf('item:') === 0; }).slice(0, 2); s.setValue(k); return true; })()")
  expect_true(wait("document.getElementById('refs_add_btn').innerText.trim() === 'Add to 2 places'"))
  js("document.getElementById('refs_cited_by').selectize.clear(); true")

  js("Shiny.setInputValue('refs_bibtex', '@article{cronbach_1951, author = {Cronbach, Lee J.}, title = {Coefficient alpha and the internal structure of tests}, journal = {Psychometrika}, year = {1951}}'); true")
  Sys.sleep(0.5)
  js("document.getElementById('refs_add_btn').click(); true")
  expect_true(wait(paste0(table_text, ".indexOf('[@cronbach_1951]') >= 0")))
  expect_match(js(table_text), "Cronbach (1951). Coefficient alpha", fixed = TRUE)
  expect_true(wait("((document.getElementById('refs_remove_note')||{}).innerText||'') === ''"))

  # The remove list finds the reference by author or year as one types.
  sel <- "document.getElementById('refs_remove_id').selectize"
  expect_true(wait(paste0(sel, " && Object.keys(", sel, ".options).length === 1")))
  expect_identical(js(paste0(sel, ".search('Cronbach').items.length")), 1L)
  expect_identical(js(paste0(sel, ".search('1951').items.length")), 1L)
  js(paste0(sel, ".setValue('cronbach_1951'); true"))
  expect_true(wait("document.getElementById('refs_remove_id').value === 'cronbach_1951'"))
  js("document.getElementById('refs_remove_btn').click(); true")
  expect_true(wait(paste0(table_text, ".indexOf('None added yet') >= 0")))
})
