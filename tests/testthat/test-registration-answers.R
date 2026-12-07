# tests/testthat/test-registration-answers.R
#
# sframe_registration_answers(): the .sframe stays registry-neutral, and each
# registry is a profile of questions mapped onto neutral concepts.

test_that("every profile maps only onto concepts the package builds", {
  profs <- surveyframe:::sframe_registry_profiles()
  expect_setequal(setdiff(names(profs), "_about"), c("generic", "osf", "aspredicted"))
  ins <- sframe_demo("first_survey")$instrument
  known <- names(surveyframe:::sframe_registration_concepts(ins))
  for (nm in c("generic", "osf", "aspredicted")) {
    p <- profs[[nm]]
    expect_match(p$checked, "^\\d{4}-\\d{2}-\\d{2}$", info = nm)
    keys <- unlist(lapply(p$questions, function(q) unlist(q$answer)))
    expect_true(all(keys %in% known), info = paste(nm, paste(setdiff(keys, known), collapse = ",")))
  }
  # The generic profile reaches every preregistration field.
  gen <- unlist(lapply(profs$generic$questions, function(q) unlist(q$answer)))
  expect_true(all(setdiff(surveyframe:::sframe_preregistration_fields,
                          c("exclusion_rules", "missing_data")) %in% gen))
  expect_true(all(c("exclusion", "missing") %in% gen))
  expect_length(profs$osf$questions, 29)
  expect_length(profs$aspredicted$questions, 9)
})

test_that("answers come from the file, and a missing one says where to add it", {
  ins <- sframe_demo("first_survey")$instrument
  a <- sframe_registration_answers(ins, "aspredicted")
  expect_named(a, c("section", "question", "asks", "answer"))
  expect_identical(a$answer[a$question == "Title"], "Event feedback")
  hyp <- a$answer[a$question == "2) Hypothesis"]
  expect_match(hyp, "RQ 3: Do first-time and returning attendees differ in age?", fixed = TRUE)
  expect_match(hyp, "Null hypothesis (H0):", fixed = TRUE)
  expect_match(a$answer[a$question == "5) Analyses"], "outcome: age (How old are you?)", fixed = TRUE)
  expect_identical(a$answer[a$question == "4) Conditions"], "Not specified.")
  expect_match(a$answer[a$question == "8) Other"], surveyframe:::sframe_hash_value(ins), fixed = TRUE)
  expect_false(any(grepl("list(", a$answer, fixed = TRUE)))
})

test_that("a declared field reaches every registry that asks for it", {
  ins <- sframe_demo("first_survey")$instrument
  ins$study$preregistration <- list(existing_data = "No data have been collected.",
                                    exclusion_rules = "Responses under 60 seconds are excluded.")
  ins$meta$authors <- list(sframe_author("Josiah Carberry", "0000-0002-1825-0097"))
  osf <- sframe_registration_answers(ins, "osf")
  expect_match(osf$answer[osf$question == "Foreknowledge of data or evidence"],
               "^The questionnaire says: No data have been collected\\.")
  expect_match(osf$answer[osf$question == "Data inclusion and exclusion"], "under 60 seconds", fixed = TRUE)
  expect_match(osf$answer[osf$question == "Contributors"], "https://orcid.org/0000-0002-1825-0097", fixed = TRUE)
  asp <- sframe_registration_answers(ins, "aspredicted")
  expect_identical(asp$answer[asp$question == "1) Data collection"], "No data have been collected.")
})

test_that("the written answers carry the hash, cite surveyframe and R, and list them", {
  ins <- sframe_demo("first_survey")$instrument
  out <- sframe_registration_answers(ins, "osf", output_file = tempfile(fileext = ".md"), format = "md")
  md <- paste(readLines(out), collapse = "\n")
  expect_match(md, surveyframe:::sframe_hash_value(ins), fixed = TRUE)
  expect_match(md, "using surveyframe (Sharafuddin, ", fixed = TRUE)
  expect_match(md, "in R (R Core Team, ", fixed = TRUE)
  refs <- sub(".*## References", "", md)
  expect_match(refs, "surveyframe: Design, Plan, Seal and Report", fixed = TRUE)
  expect_match(refs, "R Core Team.", fixed = TRUE)
  expect_match(md, "## Analysis Plan", fixed = TRUE)
  expect_match(md, "### Inference criteria", fixed = TRUE)
  html <- sframe_registration_answers(ins, "generic", output_file = tempfile(fileext = ".html"), format = "html")
  expect_match(paste(readLines(html), collapse = "\n"), "<h3>Research questions and hypotheses</h3>", fixed = TRUE)
})

test_that("Word and PDF answers are written when Quarto is found", {
  skip_on_cran()
  skip_if(is.na(surveyframe:::sframe_quarto_find()$path), "Quarto not found")
  ins <- sframe_demo("first_survey")$instrument
  for (f in c("docx", "pdf")) {
    out <- sframe_registration_answers(ins, "aspredicted", output_file = tempfile(fileext = paste0(".", f)), format = f)
    expect_gt(file.size(out), 5000)
  }
})
