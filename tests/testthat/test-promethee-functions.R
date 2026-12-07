# PROMETHEE's preference functions at their boundaries, against Brans,
# Vincke and Mareschal's generalised criteria as PROMETHEE 1.1 and
# mcdabench 1.1.2 implement them.

pref <- function(d, fn, p = NULL, q = NULL) surveyframe:::.sframe_promethee_preference(d, fn, p, q)

test_that("each preference function takes the right value at its boundaries", {
  # usual (type I)
  expect_identical(pref(c(-1, 0, 0.001, 5), "usual"), c(0, 0, 1, 1))
  # V-shape (type III): 0 at 0, d / p up to p, 1 above
  expect_equal(pref(c(-1, 0, 1, 2, 3), "linear", p = 2), c(0, 0, 0.5, 1, 1))
  # linear with indifference (type V): 0 up to q, (d - q) / (p - q), 1 above p
  expect_equal(pref(c(0, 1, 1.5, 2, 3), "linear", p = 2, q = 1), c(0, 0, 0.5, 1, 1))
  # level (type IV): 0 up to q, 1/2 for q < d <= p, 1 above p
  expect_equal(pref(c(0, 1, 1.5, 2, 2.001), "level", p = 2, q = 1), c(0, 0, 0.5, 0.5, 1))
})

test_that("level gives 1/2 at d = p", {
  x <- matrix(c(0, 2, 4), ncol = 1, dimnames = list(c("a", "b", "c"), "g"))
  fit <- sframe_promethee_compute(x, 1, "benefit", "level", list(list(preference = 2, indifference = 1)))
  # b over a and c over b are gaps of exactly p = 2; c over a is 4 > p.
  P <- fit$preference_array[, , 1]
  expect_equal(P[2, 1], 0.5)
  expect_equal(P[3, 2], 0.5)
  expect_equal(P[3, 1], 1)
})

test_that("a threshold-bearing function with no thresholds stops, in every path", {
  x <- matrix(c(4.4, 3.8, 3.5, 3.9, 4.2, 3.4), 3, dimnames = list(c("E", "H", "P"), c("s", "l")))
  for (fn in c("linear", "level")) {
    expect_error(sframe_promethee_compute(x, c(.5, .5), c("benefit", "benefit"), fn), "needs declared thresholds")
    r <- sframe_run_promethee(data.frame(), list(), list(matrix = unname(x), alternatives = rownames(x),
      criteria = colnames(x), weights = c(.5, .5), criteria_types = c("benefit", "benefit"),
      preference_function = fn), NULL)
    expect_match(r$error, "does not derive them from the data")
    expect_match(sframe_check_decision_tuning("promethee", list(preference_function = fn), 2), "needs declared thresholds")
  }
  expect_null(sframe_check_decision_tuning("promethee", list(preference_function = "usual"), 2))
})

test_that("the line and note name the function's type and the thresholds", {
  x <- matrix(c(4.4, 3.8, 3.5, 3.9, 4.2, 3.4), 3)
  r <- sframe_run_promethee(data.frame(), list(), list(matrix = unname(x), alternatives = c("E", "H", "P"),
    criteria = c("service", "location"), weights = c(.5, .5), criteria_types = c("benefit", "benefit"),
    preference_function = "linear",
    thresholds = list(list(preference = 0.5, indifference = 0.1), list(preference = 0.6, indifference = 0.2))), NULL)
  expect_null(r$error)
  expect_match(r$apa, "linear with indifference (type V) preference function with declared thresholds (service: p = 0.5, q = 0.1; location: p = 0.6, q = 0.2)", fixed = TRUE)
  expect_true(any(grepl("Preference function: linear with indifference (type V)", r$notes, fixed = TRUE)))
  # q must stay below p
  expect_match(sframe_check_decision_tuning("promethee", list(preference_function = "linear",
    thresholds = list(list(preference = 1, indifference = 1), list(preference = 1))), 2), "threshold 1")
})

test_that("net flows match PROMETHEE 1.1 for level, type V and type III", {
  skip_if_not_installed("PROMETHEE")
  set.seed(1)
  x <- matrix(sample(1:5, 24, TRUE), 6)
  w <- c(.4, .3, .2, .1); P <- c(2, 1.5, 3, 2); Q <- c(1, 0.5, 1, 1)
  for (fn in c("Level", "Linear", "V-shape")) {
    ref <- PROMETHEE::PROMETHEE(x, matrix(fn, 6, 4), matrix(P, 6, 4, byrow = TRUE),
                                matrix(Q, 6, 4, byrow = TRUE), matrix(w, 6, 4, byrow = TRUE),
                                matrix("max", 6, 4), matrix(0, 6, 4))$PROMETHEE2
    thr <- lapply(1:4, function(j) if (fn == "V-shape") list(preference = P[j])
                  else list(preference = P[j], indifference = Q[j]))
    f <- sframe_promethee_compute(x, w, rep("benefit", 4), if (fn == "Level") "level" else "linear", thr)
    # PROMETHEE 1.1 divides the flows by the number of criteria as well as
    # by n - 1, so its net flows are surveyframe's over 4. Integer gaps fall
    # on p, so the level boundary at d = p is exercised.
    expect_equal(unname(f$net_flow), as.numeric(ref) * 4, tolerance = 1e-12, info = fn)
  }
})
