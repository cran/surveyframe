# tests/testthat/test-studio-namespace.R
#
# Naming decision 6. launch_studio() sources SurveyStudio's app.R into an
# environment whose parent is the package namespace, as launch_dashboard()
# does, so the app calls internal helpers directly with no `:::` and no
# copies. Before 0.4.3 it ran app.R through shiny::runApp() on the folder,
# where only exported functions were visible, and the installed app failed
# at start-up when it called an internal one. That the
# installed app starts is checked in a browser by
# test-studio-screens-browser.R, which launches it from the build under test.

skip_if_not_installed("shiny")

test_that("SurveyStudio is built in an environment under the namespace", {
  app <- sframe_studio_app()
  expect_s3_class(app, "shiny.appobj")
  server <- app$serverFuncSource()
  expect_identical(parent.env(environment(server)), asNamespace("surveyframe"))
})

test_that("app.R keeps no copies of package helpers", {
  src <- sframe_installed_text("shiny", "app.R")
  # The screen list and the ordered-choice check were written out in 7f846f7.
  expect_no_match(src, "studio_choice_set_ordered", fixed = TRUE)
  expect_no_match(src, "\"quality\", \"reliability\", \"analysis\", \"dashboard\", \"export\"",
                  fixed = TRUE)
  expect_no_match(src, "surveyframe::", fixed = TRUE)
})

test_that("launch_studio() runs the app object, not the folder", {
  seen <- NULL
  local_mocked_bindings(
    runApp = function(appDir, ...) { seen <<- appDir; invisible(NULL) },
    .package = "shiny")
  launch_studio(launch.browser = FALSE)
  expect_s3_class(seen, "shiny.appobj")
  expect_true("sfstudio" %in% names(shiny::resourcePaths()))
})

test_that("every shiny function app.R calls bare has a local alias", {
  # launch_studio() sources app.R under the package namespace, where shiny is
  # not attached. A bare call to a shiny function with no `name <-
  # shiny::name` line fails for a user who has not run library(shiny); the
  # full test suite hid this for actionLink() and 11 others until the
  # CRAN-mode run of 6 December 2026, because an earlier file attached shiny.
  src <- sframe_installed_text("shiny", "app.R")
  pd <- utils::getParseData(parse(text = src, keep.source = TRUE))
  pd <- pd[pd$terminal, ]
  pd <- pd[order(pd$line1, pd$col1), ]
  i <- which(pd$token == "SYMBOL_FUNCTION_CALL")
  prev <- pd$token[pmax(i - 1L, 1L)]
  bare <- unique(pd$text[i][!(prev %in% c("'$'", "NS_GET", "NS_GET_INT", "'@'"))])
  shiny_fns <- intersect(bare, getNamespaceExports("shiny"))
  aliased <- vapply(shiny_fns, function(fn) {
    grepl(paste0("(^|\n)", fn, " <- shiny::", fn, "\n"), src)
  }, logical(1))
  expect_identical(shiny_fns[!aliased], character(0))
})
