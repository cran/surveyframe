# tests/testthat/test-manifest-raw-export.R
# A report's manifest names the response file the responses were read from,
# with its SHA-256, beside the hash of the responses as typed columns.

test_that("read_responses() records the file and the manifest lists it", {
  d <- sframe_demo("two_group")
  csv <- tempfile(fileext = ".csv")
  utils::write.csv(d$responses, csv, row.names = FALSE, na = "")
  r <- suppressMessages(read_responses(csv, d$instrument, respondent_id = "respondent_id",
                                       meta_cols = c("started_at", "submitted_at", "data_status"),
                                       strict = FALSE))
  src <- attr(r, "sframe_source_file")
  expect_identical(src$file, basename(csv))
  expect_identical(src$sha256, surveyframe:::sframe_sha256_file(csv))
  out <- tempfile(fileext = ".html")
  old_opt <- options(surveyframe.use_quarto = FALSE)
  on.exit(options(old_opt), add = TRUE)
  suppressMessages(render_report(d$instrument, r, output_file = out, open = FALSE))
  man <- jsonlite::fromJSON(sub("\\.html$", "_manifest.json", out), simplifyVector = FALSE)
  ids <- vapply(man$objects, function(o) o$object_id, character(1))
  expect_true("responses_file" %in% ids)
  rf <- man$objects[[match("responses_file", ids)]]
  expect_identical(rf$hash_value, src$sha256)
})
