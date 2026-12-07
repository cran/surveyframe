# Alternatives that share rank 1 are all named in the result line, as the
# table shows them. A duplicated alternative ties with its
# copy in every compensatory method and in PROMETHEE.

ties_opts <- function(types = c("benefit", "benefit", "benefit", "cost")) {
  m <- rbind(Equator = c(4.4, 3.9, 4.1, 210), Harbour = c(3.8, 4.2, 3.6, 180),
             Parkview = c(3.5, 3.4, 4.4, 160), `Equator copy` = c(4.4, 3.9, 4.1, 210))
  list(matrix = unname(m), alternatives = rownames(m), criteria = c("service", "location", "food", "price"),
       weights = rep(0.25, 4), criteria_types = types)
}

test_that("a tie for first is reported for every ranking method", {
  runners <- list(topsis = sframe_run_topsis, vikor = sframe_run_vikor, moora = sframe_run_moora,
                  smart = sframe_run_smart, waspas = sframe_run_waspas, promethee = sframe_run_promethee)
  seen <- character(0)
  for (types in list(rep("benefit", 4), c("benefit", "benefit", "benefit", "cost"))) {
    for (m in names(runners)) {
      r <- runners[[m]](data.frame(), list(), ties_opts(types), NULL)
      expect_null(r$error)
      top <- r$table$Alternative[r$table$Rank == 1]
      if (!setequal(top, c("Equator", "Equator copy"))) next
      seen <- c(seen, m)
      expect_match(r$apa, "Equator and Equator copy tied for first, each with", fixed = TRUE, info = m)
      expect_no_match(r$apa, "ranked first", info = m)
    }
  }
  # Every method put the 2 copies first on at least 1 of the 2 matrices.
  expect_setequal(unique(seen), names(runners))
})

test_that("a single winner still reads as ranked first", {
  o <- ties_opts(); o$matrix <- o$matrix[1:3, ]; o$alternatives <- o$alternatives[1:3]
  r <- sframe_run_topsis(data.frame(), list(), o, NULL)
  expect_match(r$apa, "^TOPSIS ranked 3 alternatives on 4 criteria\\. [A-Za-z]+ ranked first with a closeness coefficient of [0-9.]+\\.$")
  expect_identical(sframe_and_list(c("A", "B", "C")), "A, B and C")
})
