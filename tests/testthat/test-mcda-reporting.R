# What each MCDA result reports: named columns with each
# method's components at full precision, the weights and their source in
# the table note, consistency for AHP and ANP, DEMATEL's threshold and
# total-relation matrix, ELECTRE's pairwise table and kernel order, labels
# and question wording instead of ids, and the charts.

mcda_results <- function() {
  d <- sframe_demo("mcdm_choice")
  res <- run_analysis_plan(d$responses, d$instrument, plots = TRUE)
  stats::setNames(res, vapply(res, function(r) r$test, ""))
}

test_that("each ranking table names its quantity and shows its components", {
  skip_if_not_installed("ggplot2")
  res <- mcda_results()
  expect_identical(names(res$topsis$table), c("Alternative", "D+", "D\u2212", "Closeness coefficient", "Rank"))
  expect_identical(names(res$vikor$table), c("Alternative", "S", "R", "Q", "Rank"))
  expect_identical(names(res$moora$table), c("Alternative", "Ratio system", "Rank", "Reference point", "Reference-point rank"))
  expect_identical(names(res$smart$table), c("Alternative", "Weighted utility", "Rank"))
  expect_identical(names(res$waspas$table), c("Alternative", "WSM", "WPM", "Q", "Rank"))
  expect_identical(names(res$promethee$table), c("Alternative", "\u03c6+", "\u03c6\u2212", "\u03c6", "Rank"))
  expect_identical(names(res$electre$table), c("Alternative", "Outranks", "Outranked by", "Net outranking", "In kernel", "Rank"))
  expect_identical(names(res$dematel$table), c("Criterion", "D", "R", "D + R", "D \u2212 R", "Role"))
  expect_identical(names(res$anp$table), c("Criterion", "Weight", "Rank"))
  # Full precision in the table, so the report rounds once and the chart
  # plots the same numbers.
  tp <- res$topsis
  expect_equal(tp$table[["Closeness coefficient"]], unname(sort(tp$scores, decreasing = TRUE)), tolerance = 1e-12)
  expect_equal(sort(tp$table[["D+"]]), sort(unname(tp$separation_positive)), tolerance = 1e-12)
  expect_equal(res$waspas$table$WSM[1], unname(res$waspas$wsm_scores[res$waspas$table$Alternative[1]]))
  expect_equal(res$promethee$table[["\u03c6+"]] - res$promethee$table[["\u03c6\u2212"]],
               res$promethee$table[["\u03c6"]], tolerance = 1e-12)
})

test_that("MCDA tables print to 3 decimals, bounded columns without a leading zero", {
  res <- mcda_results()
  cells <- sframe_apa_cells(res$topsis$table)
  expect_true(all(grepl("^\\.\\d{3}$", cells[["Closeness coefficient"]])))
  expect_true(all(grepl("^\\.\\d{3}$", cells[["D+"]])))
  # DEMATEL's R exceeds 1, so its column keeps the leading zero; VIKOR's
  # R cannot, so it drops it.
  dm <- sframe_apa_cells(res$dematel$table)
  expect_true(all(grepl("^-?\\d+\\.\\d{3}$", dm[["D \u2212 R"]])))
  vk <- sframe_apa_cells(res$vikor$table)
  expect_true(all(grepl("^\\.\\d{3}$", vk$R)))
  # A heading set by its symbol.
  spec <- attr(cells, "sframe_table_spec")
  expect_identical(spec$columns$heading_html[2], "<em>D</em><sup>+</sup>")
  expect_identical(sframe_html_heading_md(spec$columns$heading_html[2]), "*D*^+^")
})

test_that("VIKOR reports Q, lower is better, and its compromise solution", {
  res <- mcda_results()
  vk <- res$vikor
  expect_equal(vk$table$Q, sort(unname(vk$Q)), tolerance = 1e-12)
  expect_match(vk$apa, "the lowest Q of \\.000")
  expect_match(vk$table_note, "lower Q is better")
  expect_match(vk$table_note, "Acceptable advantage .*: met\\. Acceptable stability .*: met\\.")
  expect_identical(vk$score_label, "Q (lower is better)")

  # Advantage fails: every alternative whose Q is within 1/(n - 1) of the
  # first's is in the compromise set.
  x <- matrix(c(10, 9.9, 9.8, 1, 1, 1, 5, 5.1, 5.2), 3,
              dimnames = list(c("a", "b", "c"), c("k1", "k2", "k3")))
  fit <- sframe_vikor_compute(x, c(0.6, 0.2, 0.2), rep("benefit", 3))
  expect_false(fit$acceptable_advantage)
  expect_true(all(fit$compromise %in% c("a", "b", "c")))
  expect_true(length(fit$compromise) >= 2)
  q <- fit$Q[fit$compromise]
  expect_true(all(q - min(fit$Q) < fit$dq))
})

test_that("the table note gives the weights, their source and the method", {
  res <- mcda_results()
  for (m in c("topsis", "vikor", "moora", "smart", "waspas", "promethee", "electre")) {
    r <- res[[m]]
    expect_match(r$table_note, "Criterion weights \\(summing to 1\\): cost \\.\\d{3}, capacity", info = m)
    expect_match(r$table_note, "the question \u201c", info = m)
    expect_true(nzchar(r$figure_note), info = m)
  }
  expect_match(res$topsis$table_note, "vector-normalised")
  expect_match(res$smart$table_note, "rescaled from 0")
  expect_match(res$waspas$table_note, "\u03bb = 0\\.50")
  expect_match(res$moora$table_note, "reference point is each criterion's best weighted value")
  expect_match(res$promethee$table_note, "usual \\(type I\\) for every criterion")
  expect_match(res$electre$table_note, "at least 0\\.70 and the discordance at most 0\\.30")
})

test_that("no sentence, note or chart names an internal item id", {
  res <- mcda_results()
  ids <- c("crit_pairs", "crit_points", "crit_influence")
  for (r in res) {
    text <- paste(c(r$apa, r$table_note, r$figure_note, unlist(r$notes)), collapse = " ")
    for (id in ids) expect_false(grepl(id, text, fixed = TRUE), info = paste(r$test, id))
    expect_false(grepl("'[a-z]+'", r$apa), info = r$test)
  }
})

test_that("AHP and ANP report consistency in the sentence and the note", {
  res <- mcda_results()
  ahp <- res$ahp
  expect_match(ahp$apa, "CR = 0\\.\\d{3} \\(\u03bbmax = \\d\\.\\d{3}\\)")
  expect_match(ahp$apa, "geometric mean of the pairwise judgements of 12 respondents")
  expect_match(ahp$apa, "Of the 12 respondent matrices, (none|\\d+) had a consistency ratio at or above 0\\.10")
  expect_match(ahp$table_note, "CI = 0\\.\\d{3} and RI = 0\\.90 for 4 criteria")
  expect_match(res$anp$apa, "The comparison matrix had a consistency ratio of CR = ")
  expect_match(res$anp$table_note, "limiting priorities")
  # A supplied matrix that is not reciprocal has no consistency ratio.
  m <- matrix(c(0, 1, 2, 1, 0, 1, 2, 1, 0), 3, dimnames = list(letters[1:3], letters[1:3]))
  cons <- sframe_decision_consistency(m, list(matrix_source = "supplied"), NULL)
  expect_true(is.na(cons$cr))
  expect_identical(cons$note, character(0))
})

test_that("DEMATEL reports its threshold and the total-relation matrix", {
  res <- mcda_results()
  dm <- res$dematel
  expect_match(dm$apa, sprintf("threshold of %.3f", dm$threshold), fixed = TRUE)
  tr <- dm$total_relation
  n_above <- sum(tr >= dm$threshold & row(tr) != col(tr))
  expect_identical(dm$n_above_threshold, n_above)
  sup <- sframe_result_supplement(dm)
  expect_identical(nrow(sup$table), nrow(tr))
  expect_identical(sum(grepl("\u2020$", unlist(sup$table[-1]))), n_above)
  expect_match(sup$note, "threshold")
  # The matrix's headings keep the criteria as typed, as its rows do.
  heads <- attr(sframe_apa_cells(sup$table), "sframe_table_spec")$columns$heading_html
  expect_identical(heads[-1], sup$table$Criterion)
})

test_that("ELECTRE lists its kernel by rank and tabulates every pair", {
  res <- mcda_results()
  el <- res$electre
  expect_match(el$apa, "listed by net outranking count: Harbour Suite, ")
  sup <- sframe_result_supplement(el)
  n <- length(el$alternatives)
  expect_identical(nrow(sup$table), as.integer(n * (n - 1)))
  expect_identical(sum(sup$table$Outranks == "Yes"), sum(el$outranking))
})

test_that("ranking charts are dot plots of the table's values, with no title", {
  skip_if_not_installed("ggplot2")
  res <- mcda_results()
  geoms <- function(p) vapply(p$layers, function(l) class(l$geom)[1], "")
  xs <- function(p) ggplot2::ggplot_build(p)$data[[which(geoms(p) == "GeomPoint")[1]]]$x
  for (m in c("ahp", "anp", "topsis", "vikor", "moora", "smart", "waspas", "promethee")) {
    p <- res[[m]]$plot
    expect_true("GeomPoint" %in% geoms(p), info = m)
    expect_false("GeomCol" %in% geoms(p), info = m)
    expect_null(p$labels$title, info = m)
  }
  expect_equal(sort(xs(res$vikor$plot)), sort(unname(res$vikor$Q)), tolerance = 1e-9)
  expect_equal(sort(xs(res$topsis$plot)), sort(res$topsis$table[["Closeness coefficient"]]), tolerance = 1e-9)
  expect_identical(ggplot2::get_labs(res$vikor$plot)$x, "Q (lower is better)")
  expect_identical(ggplot2::get_labs(res$ahp$plot)$y, "Criterion")
})

test_that("ELECTRE draws an outranking graph and DEMATEL a map with arrows", {
  skip_if_not_installed("ggplot2")
  res <- mcda_results()
  geoms <- function(p) vapply(p$layers, function(l) class(l$geom)[1], "")
  el <- res$electre$plot
  expect_true(all(c("GeomSegment", "GeomPoint") %in% geoms(el)))
  b <- ggplot2::ggplot_build(el)
  expect_identical(nrow(b$data[[which(geoms(el) == "GeomSegment")]]), as.integer(sum(res$electre$outranking)))
  expect_null(el$labels$title)

  dm <- res$dematel$plot
  expect_true(all(c("GeomPoint", "GeomText", "GeomSegment") %in% geoms(dm)))
  b <- ggplot2::ggplot_build(dm)
  expect_identical(nrow(b$data[[which(geoms(dm) == "GeomSegment")]]), res$dematel$n_above_threshold)
  # Cause and effect differ by shape, not colour alone.
  pts <- b$data[[which(geoms(dm) == "GeomPoint")]]
  expect_identical(length(unique(pts$shape)), 2L)
  expect_null(dm$labels$title)
})

test_that("reports carry the MCDA table note and figure note", {
  skip_if_not_installed("ggplot2")
  d <- sframe_demo("mcdm_choice")
  res <- run_analysis_plan(d$responses, d$instrument, plots = TRUE)
  h <- sframe_format_result(res[[4]], d$instrument, data = d$responses, format = "html")$html
  expect_match(h, "<p class=\"tbl-note\"><em>Note.</em> Each criterion was vector-normalised", fixed = TRUE)
  expect_match(h, "<p class=\"fig-note\"><em>Note.</em> Alternatives are ordered by rank", fixed = TRUE)
  expect_identical(sframe_figure_note_html(""), "")
})
