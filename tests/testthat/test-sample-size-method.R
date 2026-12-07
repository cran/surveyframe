# The Plan dialog's "How many respondents?" numbers come from R:
# sframe_sample_size_plan(), power.t.test() for paired designs, and the rank
# tests' efficiency (0.955 normal, 0.864 at least) on top.

test_that("each method's size matches its base R or pwr calculation", {
  expect_identical(sframe_sample_size_for_method("t_test_ind", 0.5)$n, 128L)
  expect_identical(sframe_sample_size_for_method("t_test_ind", 0.5)$per_group, 64L)
  expect_identical(sframe_sample_size_for_method("t_test_pair", 0.5)$n,
                   as.integer(ceiling(stats::power.t.test(delta = 0.5, sd = 1, power = 0.8, type = "paired")$n)))
  mw <- sframe_sample_size_for_method("mann_whitney", 0.5)
  expect_identical(c(mw$n_rank_normal, mw$n_rank_any), as.integer(ceiling(128 / c(0.955, 0.864))))
})

test_that("an assumed effect is flagged, and an unsupported method says so", {
  expect_true(sframe_sample_size_for_method("t_test_ind")$assumed)
  expect_match(sframe_sample_size_for_method("t_test_ind")$message, "placeholder", fixed = TRUE)
  expect_false(sframe_sample_size_for_method("chi_square")$supported)
})
