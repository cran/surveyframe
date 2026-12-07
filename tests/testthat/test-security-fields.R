# tests/testthat/test-security-fields.R
# Text from a .sframe never runs in a reader's or respondent's browser
# (security findings 1 and 2 of 2026-11-17, and the thank-you redirect).
# Markdown fields make links only to http, https, mailto, an anchor or a
# relative address, in both engines. The Shiny welcome intro is plain text.
# The thank-you redirect is followed only to http or https, written into the
# Shiny script as a JSON string.

unsafe_fields <- c(
  vbscript      = "[a](vbscript:msgbox(1))",
  data          = "[a](data:text/html;base64,PHNjcmlwdD5hbGVydCgxKTwvc2NyaXB0Pg==)",
  reference     = "[a][r]\n\n[r]: javascript:alert(1)",
  entity        = "[a](jav&#x61;script:alert(1))",
  upper         = "[a]( JAVASCRIPT:alert(1))",
  image         = "![i](javascript:alert(1))",
  tab           = "[a](java\tscript:alert(1))",
  escaped_slash = "\\\\[a](vbscript:msgbox(1))"
)

bad_scheme <- "(?i)(href|src)=\"\\s*(javascript|vbscript|data):"

test_that("sframe_safe_url() keeps http, https, mailto, anchors and relative addresses only", {
  ok <- c("https://surveyframe.org", "http://x.org/a?b=1&c=2", "mailto:a@b.org",
          "#section", "figures/plot.png", "page.html")
  bad <- c("javascript:alert(1)", " JAVASCRIPT:alert(1)", "java\tscript:x",
           "vbscript:msgbox(1)", "data:text/html,x", "file:///etc/passwd")
  expect_true(all(surveyframe:::sframe_safe_url(ok)))
  expect_false(any(surveyframe:::sframe_safe_url(bad)))
  # A redirect takes http and https alone, never a relative address.
  expect_false(surveyframe:::sframe_safe_url("page.html", c("http", "https"), relative = FALSE))
  expect_false(surveyframe:::sframe_safe_url("mailto:a@b.org", c("http", "https"), relative = FALSE))
  expect_true(surveyframe:::sframe_safe_url("https://x.org", c("http", "https"), relative = FALSE))
})

test_that("no unsafe link survives the built-in engine", {
  for (nm in names(unsafe_fields)) {
    html <- surveyframe:::sframe_field_html(unsafe_fields[[nm]])
    expect_no_match(html, bad_scheme, perl = TRUE, info = nm)
  }
})

test_that("no unsafe link reaches Pandoc either: the Markdown itself holds none", {
  for (nm in names(unsafe_fields)) {
    md <- surveyframe:::sframe_field_md(unsafe_fields[[nm]])
    dest <- surveyframe:::sframe_md_destinations(md)
    expect_true(all(surveyframe:::sframe_safe_url(dest)), info = nm)
  }
})

test_that("HTML tags in a field are printed, not run", {
  for (s in c("<script>alert(1)</script>", "<img src=x onerror=alert(1)>")) {
    html <- surveyframe:::sframe_field_html(s)
    expect_no_match(html, "<(script|img)", perl = TRUE)
    expect_match(html, "&lt;", fixed = TRUE)
  }
})

test_that("safe links, citations, code and equations still work", {
  html <- surveyframe:::sframe_field_html(
    "See [the site](https://surveyframe.org), [mail](mailto:a@b.org) and [above](#top).")
  expect_match(html, "href=\"https://surveyframe.org\"", fixed = TRUE)
  expect_match(html, "href=\"mailto:a@b.org\"", fixed = TRUE)
  expect_match(html, "href=\"#top\"", fixed = TRUE)
  # A field with an unsafe link keeps its code and equations as typed.
  md <- surveyframe:::sframe_field_md("`x[1]` and $a_{[i]}$ with [a](vbscript:x)")
  expect_match(md, "`x[1]`", fixed = TRUE)
  expect_match(md, "$a_{[i]}$", fixed = TRUE)
})

test_that("the HTML second layer turns an unsafe href or src into #", {
  out <- surveyframe:::sframe_html_safe_urls(
    "<a href=\"javascript:alert(1)\">a</a><img src=\"data:x\"><a href=\"https://x.org/?a=1&amp;b=2\">b</a>")
  expect_match(out, "<a href=\"#\">a</a>", fixed = TRUE)
  expect_match(out, "<img src=\"#\">", fixed = TRUE)
  expect_match(out, "href=\"https://x.org/?a=1&amp;b=2\"", fixed = TRUE)
})

test_that("the Shiny welcome intro is plain text", {
  skip_if_not_installed("shiny")
  ins <- sframe_instrument("Welcome test",
    components = list(sframe_item("q1", "Q?", "text")),
    render = list(welcome = list(title = "Hello",
                                 intro_text = "Line 1\n<img src=x onerror=alert(1)><script>alert(2)</script>",
                                 consent_text = "")))
  html <- NULL
  shiny::testServer(run_survey(ins), {
    html <<- as.character(output$survey_ui$html)
  })
  expect_match(html, "sf-welcome-intro", fixed = TRUE)
  expect_no_match(html, "<img src=x", fixed = TRUE)
  expect_no_match(html, "<script>alert(2)", fixed = TRUE)
  expect_match(html, "&lt;img src=x onerror=alert(1)&gt;", fixed = TRUE)
})

test_that("both survey pages follow the thank-you redirect only to http or https", {
  src <- sframe_source_text("R", "render_survey.R")
  skip_if(is.na(src), "no source tree here: R/render_survey.R")
  expect_match(src, "sframe_safe_url(thankyou_redirect, c(\"http\", \"https\"), relative = FALSE)", fixed = TRUE)
  expect_match(src, "jsonlite::toJSON(thankyou_redirect, auto_unbox = TRUE)", fixed = TRUE)
  expect_no_match(src, "window.location.href='%s'", fixed = TRUE)
  for (f in c(system.file("static_survey", "template.html", package = "surveyframe"),
              system.file("builder", "survey_builder.html", package = "surveyframe"))) {
    skip_if(!nzchar(f), "template not installed")
    tpl <- paste(readLines(f, warn = FALSE), collapse = "\n")
    expect_match(tpl, "const TY_REDIRECT = /^https?:", fixed = TRUE, info = basename(f))
    expect_no_match(tpl, "href=TY.redirect_url", fixed = TRUE, info = basename(f))
    expect_no_match(tpl, "esc(TY.redirect_url)", fixed = TRUE, info = basename(f))
  }
})
