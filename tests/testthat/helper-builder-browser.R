# tests/testthat/helper-builder-browser.R
#
# The builder browser tests share 1 Chrome tab per app, opened through
# sframe_chrome_session() the first time a test asks for it and closed by
# ui2_close() at the end of the file. Each test reloads the page, so no state
# passes from one test to the next, and Chrome starts once per app, not once
# per test.

ui2_sessions <- new.env(parent = emptyenv())

ui2_session <- function(app, width = 1280, height = 900) {
  s <- ui2_sessions[[app]]
  if (is.null(s)) {
    s <- sframe_chrome_session(width = width, height = height)
    ui2_sessions[[app]] <- s
  } else {
    s$Emulation$setDeviceMetricsOverride(width = width, height = height,
                                         deviceScaleFactor = 1, mobile = FALSE)
  }
  # Focus and blur events reach only the tab in front, and a test may have
  # opened another app's tab since.
  try(s$Page$bringToFront(), silent = TRUE)
  s
}

ui2_close <- function() {
  for (app in ls(ui2_sessions)) {
    try(ui2_sessions[[app]]$close(), silent = TRUE)
    rm(list = app, envir = ui2_sessions)
  }
  invisible(NULL)
}

ui2_js <- function(session, code, await = FALSE, timeout = 10) {
  r <- session$Runtime$evaluate(code, returnByValue = TRUE, awaitPromise = await,
                                timeout_ = timeout)
  if (!is.null(r$exceptionDetails)) {
    d <- r$exceptionDetails
    stop("JavaScript error: ",
         if (is.null(d$exception$description)) d$text else d$exception$description,
         call. = FALSE)
  }
  r$result$value
}

ui2_navigate <- function(session, url) {
  loaded <- session$Page$loadEventFired(wait_ = FALSE)
  session$Page$navigate(url, wait_ = FALSE)
  session$wait_for(loaded)
  invisible(session)
}

# Waits until `cond` (JavaScript) is true, for up to `timeout` seconds. A
# condition that throws counts as not yet true: the centre preview reloads
# after an edit and its body is null for a moment (Windows CI, ui2:258).
ui2_wait <- function(session, cond, timeout = 5) {
  end <- Sys.time() + timeout
  repeat {
    probe <- paste0("(function(){try{return !!(", cond, ")}catch(e){return false}})()")
    if (isTRUE(ui2_js(session, probe))) return(TRUE)
    if (Sys.time() > end) return(FALSE)
    Sys.sleep(0.1)
  }
}

# The shipped builder, standalone or as Studio hosts it (?host=studio), with
# `instrument` opened as the Open button would.
ui2_builder <- function(instrument = NULL, width = 1280, height = 900,
                        query = "") {
  session <- ui2_session("builder", width, height)
  path <- system.file("builder", "survey_builder.html", package = "surveyframe")
  ui2_navigate(session, paste0("file://", normalizePath(path), query))
  if (!is.null(instrument)) {
    src <- tempfile(fileext = ".sframe")
    on.exit(unlink(src), add = TRUE)
    write_sframe(instrument, src)
    text <- paste(readLines(src, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    ui2_js(session, paste0("openSframeText(",
                           jsonlite::toJSON(text, auto_unbox = TRUE), ");1"))
  }
  session
}

# Types `text` at the end of field `id` as a keyboard would: the value grows,
# the caret sits at its end, and an input event fires.
ui2_type <- function(session, id, text) {
  ui2_js(session, sprintf(
    "(function(){var e=document.getElementById(%s);e.focus();e.value+=%s;
      e.setSelectionRange(e.value.length,e.value.length);
      e.dispatchEvent(new Event('input',{bubbles:true}));return 1;})()",
    jsonlite::toJSON(id, auto_unbox = TRUE), jsonlite::toJSON(text, auto_unbox = TRUE)))
}

ui2_key <- function(session, selector, key, shift = FALSE, ctrl = FALSE) {
  # An empty selector sends the key to the element with focus.
  ui2_js(session, sprintf(
    "(function(){var s=%s;var e=s?document.querySelector(s):document.activeElement;
      e.dispatchEvent(new KeyboardEvent('keydown',{key:%s,shiftKey:%s,ctrlKey:%s,bubbles:true,cancelable:true}));return 1;})()",
    jsonlite::toJSON(selector, auto_unbox = TRUE), jsonlite::toJSON(key, auto_unbox = TRUE),
    if (shift) "true" else "false", if (ctrl) "true" else "false"))
}


# The builder inside an iframe served over http, as Studio hosts it
# (?host=studio), so the builder's Studio route runs and its messages to the
# parent are kept in window.__msgs. Returns the session and the server.
ui2_studio_host <- function() {
  testthat::skip_if_not_installed("httpuv")
  dir <- tempfile("ui2host")
  dir.create(dir)
  file.copy(system.file("builder", "survey_builder.html", package = "surveyframe"),
            file.path(dir, "survey_builder.html"))
  writeLines(paste0(
    "<!DOCTYPE html><html><body><script>window.__msgs=[];",
    "window.addEventListener('message',function(e){window.__msgs.push(e.data);});</script>",
    "<iframe id='b' src='survey_builder.html?host=studio' style='width:1200px;height:850px'></iframe>",
    "</body></html>"), file.path(dir, "index.html"))
  port <- httpuv::randomPort()
  server <- httpuv::startServer("127.0.0.1", port,
                                list(staticPaths = list("/" = httpuv::staticPath(dir))))
  session <- ui2_session("studio-host")
  ui2_navigate(session, sprintf("http://127.0.0.1:%d/index.html", port))
  ui2_wait(session, "document.getElementById('b').contentWindow.STUDIO_HOST===true", timeout = 10)
  list(session = session, server = server)
}
