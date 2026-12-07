# tests/testthat/test-studio-report-sections-browser.R
#
# The Sections choice on the Report screen's Configure tab:
# Standard, the report a student writes, is where a session
# starts; Full ticks every section; a box ticked by hand moves the choice to
# Custom, or back to the preset it now matches.

test_that("the Sections choice ticks the standard and full sections", {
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
  preset <- "(document.querySelector('input[name=rpt_preset]:checked')||{}).value"
  ticked <- function(id) sprintf("!!(document.getElementById('%s')||{}).checked", id)
  expect_true(wait(paste0(preset, " === 'standard'")))
  for (id in c("rpt_study", "rpt_descriptives", "rpt_analysis", "rpt_references"))
    expect_true(js(ticked(id)), info = id)
  for (id in c("rpt_quality", "rpt_missing", "rpt_distributions", "rpt_codebook",
               "rpt_provenance", "rpt_reproducibility"))
    expect_false(js(ticked(id)), info = id)

  js("document.querySelector('input[name=rpt_preset][value=full]').click(); true")
  expect_true(wait(ticked("rpt_quality")))
  expect_true(wait(ticked("rpt_provenance")))
  expect_true(js(ticked("rpt_codebook")))

  # A box ticked by hand: Custom.
  js("document.getElementById('rpt_codebook').click(); true")
  expect_true(wait(paste0(preset, " === 'custom'")))
  # Back to Standard; then the boxes of standard by hand give Standard again.
  js("document.querySelector('input[name=rpt_preset][value=standard]').click(); true")
  expect_true(wait(paste0("!", ticked("rpt_quality"))))
  expect_true(wait(paste0(preset, " === 'standard'")))
  js("document.getElementById('rpt_quality').click(); true")
  expect_true(wait(paste0(preset, " === 'custom'")))
  js("document.getElementById('rpt_quality').click(); true")
  expect_true(wait(paste0(preset, " === 'standard'")))
})
