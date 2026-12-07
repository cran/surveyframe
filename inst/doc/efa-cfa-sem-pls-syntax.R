## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")
library(surveyframe)

## ----item-ids-----------------------------------------------------------------
dmre <- paste0("dmre_", 1:4); dmau <- paste0("dmau_", 1:3)
dmeu <- paste0("dmeu_", 1:3); dmpv <- paste0("dmpv_", 1:4)
dsqa <- paste0("dsqa_", 1:3); dsqt <- paste0("dsqt_", 1:5)
dsuq <- paste0("dsuq_", 1:5); ts <- paste0("ts_", 1:3); bi <- paste0("bi_", 1:3)

## ----efa-syntax---------------------------------------------------------------
cat(sframe_syntax_efa(items = c(dmre, dmau, dmeu, dmpv), nfactors = 4,
               extraction = "minres", rotation = "oblimin"))

## ----cfa----------------------------------------------------------------------
construct_def <- list(
  DMRE = dmre, DMAU = dmau, DMEU = dmeu, DMPV = dmpv,
  DSQA = dsqa, DSQT = dsqt, DSUQ = dsuq, TS = ts, BI = bi
)

cfa_model <- sframe_model_spec(
  id    = "lower_order_cfa",
  label = "Lower-order measurement model",
  type  = "cfa",
  constructs = Map(function(id, items) sframe_construct(id, id, items),
                   names(construct_def), construct_def)
)

cat(sframe_syntax_cfa(model = cfa_model))

## ----cbsem--------------------------------------------------------------------
sem_model <- sframe_model_spec(
  id    = "tourism_structural",
  label = "Digital marketing structural model",
  type  = "cb_sem",
  constructs = list(
    sframe_construct("DME",  "Digital marketing effectiveness", c(dmre, dmau, dmeu, dmpv)),
    sframe_construct("DSQ",  "Destination service quality",     c(dsqa, dsqt)),
    sframe_construct("DSUQ", "Destination sustainability quality", dsuq),
    sframe_construct("TS",   "Tourist satisfaction", ts),
    sframe_construct("BI",   "Behavioural intention", bi)
  ),
  paths = list(
    sframe_path("DME", "DSQ", label = "h1"),  sframe_path("DME", "DSUQ", label = "h2"),
    sframe_path("DME", "TS",  label = "h3"),  sframe_path("DME", "BI",   label = "h4"),
    sframe_path("DSQ", "TS",  label = "h5"),  sframe_path("DSQ", "BI",   label = "h6"),
    sframe_path("DSUQ", "TS", label = "h7"),  sframe_path("DSUQ", "BI",  label = "h8"),
    sframe_path("TS", "BI",   label = "h9")
  ),
  indirect = list(
    sframe_indirect_effect("DME", "DSQ", "TS",  label = "h10"),
    sframe_indirect_effect("DME", "DSUQ", "TS", label = "h11"),
    sframe_indirect_effect("DME", c("DSQ", "TS"), "BI",  label = "h12"),
    sframe_indirect_effect("DME", c("DSUQ", "TS"), "BI", label = "h13")
  ),
  options = list(estimator = "MLR", missing = "fiml", standardised = TRUE)
)

sframe_validate_model(sem_model)
cat(sframe_syntax_sem(sem_model))

## ----pls----------------------------------------------------------------------
pls_model <- sframe_model_spec(
  id    = "tourism_pls",
  label = "Two-stage higher-order PLS model",
  type  = "pls_sem",
  constructs = list(
    sframe_construct("DME",  "Digital marketing effectiveness",
                 c("DMRE", "DMAU", "DMEU", "DMPV"), mode = "composite"),
    sframe_construct("DSQ",  "Destination service quality",
                 c("DSQA", "DSQT"), mode = "composite"),
    sframe_construct("DSUQ", "Destination sustainability quality", dsuq, mode = "composite"),
    sframe_construct("TS",   "Tourist satisfaction", ts, mode = "composite"),
    sframe_construct("BI",   "Behavioural intention", bi, mode = "composite")
  ),
  paths = list(
    sframe_path("DME", "DSQ"), sframe_path("DME", "DSUQ"),
    sframe_path("DME", "TS"),  sframe_path("DME", "BI"),
    sframe_path("DSQ", "TS"),  sframe_path("DSQ", "BI"),
    sframe_path("DSUQ", "TS"), sframe_path("DSUQ", "BI"),
    sframe_path("TS", "BI")
  ),
  options = list(bootstrap = 1000)
)

cat(sframe_syntax_pls(pls_model))

## ----json---------------------------------------------------------------------
cat(sframe_model_outline(sem_model, include_json = FALSE))

