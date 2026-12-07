# AHP's consistency ratio and its random index.

test_that("the random index table is pinned", {
  expect_identical(sframe_saaty_ri[3:10], c(0.58, 0.90, 1.12, 1.24, 1.32, 1.41, 1.45, 1.49))
  expect_identical(sframe_saaty_ri[1:2], c(0, 0))
})

test_that("more than 10 criteria gives the weights, with CR = NA and a note", {
  v <- c(9, 8, 7, 6, 5, 4, 3, 2, 1.5, 1.2, 1)
  m <- outer(v, v, "/")
  dimnames(m) <- list(paste0("c", 1:11), paste0("c", 1:11))
  fit <- sframe_ahp_compute(m)
  expect_null(fit$error)
  expect_true(is.na(fit$cr))
  expect_equal(unname(fit$weights), v / sum(v), tolerance = 1e-12)
  expect_match(fit$cr_note, "not available for more than 10 criteria")
  expect_match(fit$cr_note, "R. W. Saaty, 1987, p. 172", fixed = TRUE)
  r <- sframe_run_ahp(data.frame(), list(), list(matrix = unname(lapply(seq_len(11), function(i) m[i, ])),
                                                 criteria = rownames(m)), NULL)
  expect_null(r$error)
  expect_match(r$apa, "with the consistency ratio not available for more than 10 criteria.", fixed = TRUE)
  expect_true(any(grepl("not available for more than 10 criteria", r$notes)))
  # At 10 the ratio is defined, and 0 for a consistent matrix.
  m10 <- outer(v[1:10], v[1:10], "/")
  expect_equal(sframe_ahp_compute(m10)$cr, 0, tolerance = 1e-12)
})

test_that("the AHP line states the ratio and finishes its clause", {
  m <- matrix(c(1, 3, 5, 1/3, 1, 3, 1/5, 1/3, 1), 3, byrow = TRUE,
              dimnames = list(c("a", "b", "c"), c("a", "b", "c")))
  r <- sframe_run_ahp(data.frame(), list(), list(matrix = unname(lapply(1:3, function(i) m[i, ])),
                                                 criteria = c("a", "b", "c")), NULL)
  expect_match(r$apa, "Of these, a carried the highest weight \\(\\.[0-9]{3}\\), with a consistency ratio of CR = 0\\.[0-9]{3} \\(\u03bbmax = [0-9.]+\\)\\.$")
  bad <- matrix(c(1, 9, 1/9, 1/9, 1, 9, 9, 1/9, 1), 3, byrow = TRUE)
  r2 <- sframe_run_ahp(data.frame(), list(), list(matrix = unname(lapply(1:3, function(i) bad[i, ])),
                                                  criteria = c("a", "b", "c")), NULL)
  expect_match(r2$apa, "is at or above 0.10.", fixed = TRUE)
  # Weights that tie at the top are all named.
  eq <- matrix(1, 3, 3)
  r3 <- sframe_run_ahp(data.frame(), list(), list(matrix = unname(lapply(1:3, function(i) eq[i, ])),
                                                  criteria = c("a", "b", "c")), NULL)
  expect_match(r3$apa, "a, b and c each carried the highest weight", fixed = TRUE)
  # A consistent matrix's ratio is 0, never -0.000.
  expect_match(r3$apa, "CR = 0.000 (\u03bbmax = 3.000)", fixed = TRUE)
})
