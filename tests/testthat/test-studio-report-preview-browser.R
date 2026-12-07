# tests/testthat/test-studio-report-preview-browser.R
#
# The Report screen's Preview tab, the section switches that say why a
# section has nothing to show, and the Study tab's research questions under
# their objectives, in a real Chrome against the build under test.

skip_on_cran()
skip_if_not_slow()
skip_if_not_installed("shiny")
skip_if_not_installed("chromote")
skip_if_not_installed("callr")
chrome <- tryCatch(chromote::find_chrome(), error = function(e) NULL)
skip_if(length(chrome) != 1L || is.na(chrome) || !nzchar(chrome), "Chrome not found")

test_that("a section with nothing to show is switched off with its reason", {
  b <- ui1_studio("first_survey", "export")
  expect_true(ui1_screen(b, "export"))
  ui2_js(b, "$('#rtab-configure').click(); true")
  # first_survey declares no scales and no models.
  expect_true(ui2_wait(b, "$('#rpt_reliability').prop('disabled') === true", 30))
  expect_match(ui2_js(b, "$('#rpt_reliability').closest('.checkbox').find('.rpt-why').text()"),
               "has no scales", fixed = TRUE)
  expect_true(ui2_js(b, "$('#rpt_models').prop('disabled')"))
  expect_false(ui2_js(b, "$('#rpt_study').prop('disabled')"))
  expect_false(ui2_js(b, "$('#rpt_distributions').prop('disabled')"))
})

test_that("Preview builds the report in the pane and says when an option changes", {
  b <- ui1_studio("first_survey", "export")
  ui2_js(b, "$('#rtab-preview').click(); true")
  expect_true(ui2_wait(b, "$('#rpane-preview').is(':visible')", 10))
  ui2_js(b, "$('#rpt_preview_btn').click(); true")
  expect_true(ui2_wait(b, "$('#rpt_preview_iframe').length === 1", 180))
  expect_true(ui2_wait(b, paste0("(function(){var d=document.getElementById('rpt_preview_iframe').contentDocument;",
                                 "return !!d && d.body && d.body.textContent.indexOf('Event feedback') >= 0;})()"), 60))
  expect_match(ui2_js(b, "$('#rpt_preview_status').text()"), "Up to date", fixed = TRUE)
  # Codebook is off in a standard report, so ticking it is the change.
  ui2_js(b, "$('#rtab-configure').click(); $('#rpt_codebook').prop('checked', true).trigger('change'); true")
  expect_true(ui2_wait(b, "$('#rpt_preview_stale').length === 1", 20))
  ui2_js(b, "$('#rpt_codebook').prop('checked', false).trigger('change'); $('#rtab-interpret').click(); true")
})

test_that("the Study tab lists each objective's research questions with Edit in Plan", {
  b <- ui1_studio("first_survey", "design")
  expect_true(ui1_screen(b, "design"))
  fr <- function(code) ui2_js(b, sprintf(
    "(function(){var w=document.getElementById('design_frame').contentWindow;%s})()", code))
  expect_true(ui2_wait(b, paste0("(function(){var f=document.getElementById('design_frame');",
                                 "var w=f&&f.contentWindow;return !!(w&&w.S&&w.S.items&&w.S.items.length);})()"), 60))
  fr("w.openSettings('study');return true;")
  rows <- fr("return w.document.querySelectorAll('#s-objs .obj-row').length;")
  expect_identical(as.integer(rows), 4L)
  first <- fr("return w.document.querySelector('#s-objs .obj-row .obj-rqs').textContent;")
  expect_match(first, "RQ 1: What share of attendees came for the first time?", fixed = TRUE)
  expect_match(first, "Edit in Plan", fixed = TRUE)
  fr("w.closeModal('m-settings');return true;")
})

test_that("Configure shows the instrument's own title and authors", {
  b <- ui1_studio("first_survey", "export")
  expect_true(ui1_screen(b, "export"))
  ins <- sframe_demo("first_survey", preview = FALSE)$instrument
  ui2_js(b, "$('#rtab-configure').click(); true")
  expect_true(ui2_wait(b, sprintf("$('#rpt_title').val() === %s",
                                  jsonlite::toJSON(ins$meta$title, auto_unbox = TRUE)), 20))
  expect_false(identical(ui2_js(b, "$('#rpt_authors').val()"), ""))
  ui2_js(b, "$('#rtab-interpret').click(); true")
})
