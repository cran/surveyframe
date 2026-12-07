# SurveyStudio exported the real instrument into its preview
# iframe without overriding the endpoint, while the text beside it said
# anything entered stays in the preview. The exporter falls back to the
# instrument's configured Google Sheets endpoint, so a configured instrument
# could post test answers into the researcher's live collector, mixed in with
# real participants' data and indistinguishable from it.

collector_instrument <- function() {
  instr <- sframe_instrument("Isolated", components = list(
    sframe_item("q1", "How was it?", type = "text")
  ))
  instr$render <- list(
    google_sheets_endpoint = "https://script.google.com/macros/s/LIVE/exec",
    thankyou = list(redirect_url = "https://example.com/next",
                    message = "Recorded.")
  )
  instr
}

exported <- function(...) {
  path <- tempfile(fileext = ".html")
  suppressMessages(export_survey(output_path = path, open = FALSE, ...))
  on.exit(unlink(path), add = TRUE)
  paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}

test_that("A deployable export still carries its collector", {
  html <- exported(collector_instrument())
  expect_match(html, "macros/s/LIVE/exec", fixed = TRUE)
  expect_match(html, "https://example.com/next", fixed = TRUE)
})

test_that("A preview export carries no collector and no redirect", {
  html <- exported(collector_instrument(), preview = TRUE)
  expect_false(grepl("macros/s/LIVE/exec", html, fixed = TRUE))
  expect_false(grepl("https://example.com/next", html, fixed = TRUE))
  # and it says so on the page, so the isolation is visible
  expect_match(html, "Preview", fixed = TRUE)
})

test_that("A preview refuses a supplied endpoint", {
  expect_error(
    exported(collector_instrument(), preview = TRUE,
             endpoint_url = "https://example.com/collect"),
    class = "sframe_error")
})

test_that("The preview still renders every question", {
  html <- exported(collector_instrument(), preview = TRUE)
  expect_match(html, "How was it?", fixed = TRUE)
})

# Studio's Preview screen became Design's Try it. Try it builds its page in
# the builder, through surveyHtml(true), which drops the endpoint and the
# redirect and sets the page's preview mode, so nothing entered there is
# sent.
test_that("Studio's Try it asks for an isolated page", {
  src <- sframe_installed_text("inst", "builder", "survey_builder.html")
  expect_match(src, "var tryIt=centreM==='try'", fixed = TRUE)
  expect_match(src, "var html=surveyHtml(true);if(html===null)return;", fixed = TRUE)
  expect_match(src, "delete render.google_sheets_endpoint;", fixed = TRUE)
  expect_match(src, "delete render.thankyou.redirect_url;", fixed = TRUE)
  expect_match(src, "html=sub(html,'{{PREVIEW}}',preview?'true':'false');", fixed = TRUE)
})

# The preview removed the endpoint and redirect, but a
# host that defines window.sframeSendResponse still made hasCollector() true,
# so a preview answer reached the host's real data while the page said
# nothing was sent.
test_that("A preview never calls a host sender", {
  ctx <- static_survey_context(collector_instrument(), preview = TRUE,
    pre = "window.__rows = 0; window.sframeSendResponse = function(row){ window.__rows++; return Promise.resolve(true); };")
  expect_false(ctx$get("hasCollector()"))
  ctx$eval("responses['q1'] = 'test'; doSubmit();")
  expect_identical(ctx$get("window.__rows"), 0L)
  expect_identical(ctx$get("deliveryState"), "local")
})

test_that("A deployable export still uses a host sender", {
  ctx <- static_survey_context(collector_instrument(),
    pre = "window.__rows = 0; window.sframeSendResponse = function(row){ window.__rows++; return Promise.resolve(true); };")
  ctx$eval("responses['q1'] = 'test'; doSubmit();")
  expect_identical(ctx$get("window.__rows"), 1L)
})
