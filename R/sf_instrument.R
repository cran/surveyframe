# sf_instrument.R

#' Create a survey instrument object
#'
#' Assembles a survey instrument from its component objects. This is
#' the top-level constructor for the `sframe` class. All other constructors
#' ([sframe_item()], [sframe_choice_set()], [sframe_scale()], [sframe_branch()], [sframe_attention_check()])
#' produce components that are passed into this function via `components`.
#'
#' @param title Character. The title of the survey instrument.
#' @param version Character. A semantic version string. Defaults to `"0.1.0"`.
#' @param description Character or NULL. A brief description of the instrument
#'   and its intended population or purpose.
#' @param authors Character vector, list or NULL. Author names, used in
#'   codebooks, plans and reports. A list may hold [sframe_author()] entries,
#'   which add an optional ORCID iD and affiliation to a name.
#' @param languages Character vector. Language codes for the instrument.
#'   Defaults to `"en"`. Multi-language support is planned for a later release.
#' @param components List. A list of component objects created by the
#'   constructor family: [sframe_item()], [sframe_choice_set()], [sframe_scale()],
#'   [sframe_branch()], [sframe_attention_check()], [sframe_conjoint_design()] and [sframe_reference()].
#'   Components are
#'   sorted by class automatically, so they can be supplied in any order.
#' @param render List or NULL. Optional rendering hints passed to
#'   [run_survey()], such as theme colour or progress bar visibility.
#' @param analysis_plan List. Optional pre-planned research questions created in
#'   the HTML SurveyBuilder Plan mode.
#' @param models List. Optional model specifications created with [sframe_model_spec()]
#'   or imported from a `.sframe` file.
#' @param study List or `NULL`. The study the instrument serves: `problem` (1
#'   short paragraph), `objectives` (a list, each with an `id` such as `"O1"`
#'   and its `text`), `sampling` (`population`, `method` from
#'   [sframe_sampling_methods()] and `planned_n`) and `preregistration`
#'   (`exclusion_rules`, `stopping_rule`, `primary_outcomes`,
#'   `secondary_outcomes`, `multiplicity` and `contingency`, each optional
#'   text). Never shown to respondents. See [sframe_get_study()].
#'
#' @return An object of class `sframe` with slots `meta`, `items`, `choices`,
#'   `scales`, `branching`, `checks`, `analysis_plan`, `models` and `render`.
#' @export
#' @seealso [sframe_item()], [sframe_choice_set()], [sframe_scale()], [sframe_branch()],
#'   [sframe_attention_check()], [validate_sframe()], [write_sframe()]
#'
#' @examples
#' choices <- sframe_choice_set("agree5", 1:5,
#'   c("Strongly disagree", "Disagree", "Neutral", "Agree", "Strongly agree"))
#'
#' visitor_cs <- sframe_choice_set("visitor", c("new", "returning"),
#'                           c("New visitor", "Returning visitor"))
#'
#' item1 <- sframe_item("sat_1", "The service met my expectations.",
#'                      type = "likert", choice_set = "agree5",
#'                      scale_id = "sat", required = TRUE)
#' item2 <- sframe_item("sat_2", "I would recommend this service.",
#'                      type = "likert", choice_set = "agree5",
#'                      scale_id = "sat", required = TRUE)
#' item3 <- sframe_item("visitor_type", "I am a",
#'                      type = "single_choice", choice_set = "visitor")
#'
#' scale <- sframe_scale("sat", "Satisfaction", items = c("sat_1", "sat_2"))
#'
#' # The analysis_plan binds each research question to a statistical method
#' # and the variable roles it needs. Declare it before any data arrive.
#' plan <- list(
#'   list(
#'     id               = "RQ1",
#'     research_question = "Do new and returning visitors differ in satisfaction?",
#'     family           = "group_comparison",
#'     method           = "mann_whitney",
#'     roles            = list(group = "visitor_type", outcome = "sat"),
#'     options          = list(alpha = 0.05)
#'   )
#' )
#'
#' instr <- sframe_instrument(
#'   title         = "Service Quality Survey",
#'   version       = "1.0.0",
#'   components    = list(choices, visitor_cs, item1, item2, item3, scale),
#'   analysis_plan = plan
#' )
#' print(instr)
#' length(sframe_plan(instr))
#' @family Design functions
sframe_instrument <- function(
    title,
    version     = "0.1.0",
    description = NULL,
    authors     = NULL,
    languages   = "en",
    components  = list(),
    render      = NULL,
    analysis_plan = list(),
    models = list(),
    study = NULL
) {
  # Sort components by class into named slots
  items     <- Filter(function(x) inherits(x, "sf_item"),    components)
  choices   <- Filter(function(x) inherits(x, "sf_choices"), components)
  scales    <- Filter(function(x) inherits(x, "sf_scale"),   components)
  branching <- Filter(function(x) inherits(x, "sf_branch"),  components)
  checks    <- Filter(function(x) inherits(x, "sf_check"),   components)
  designs   <- Filter(function(x) inherits(x, "sf_conjoint_design"), components)
  references <- Filter(function(x) inherits(x, "sf_reference"), components)

  # Keep the component list limited to known surveyframe classes.
  known_classes <- c("sf_item", "sf_choices", "sf_scale", "sf_branch",
                     "sf_check", "sf_conjoint_design", "sf_reference")
  unknown <- Filter(
    function(x) !any(vapply(known_classes, function(cls) inherits(x, cls), logical(1))),
    components
  )
  if (length(unknown) > 0) {
    sframe_abort_validation(
      paste0(
        "All components must be created by the sf_ constructor family. ",
        sframe_count_noun(length(unknown), "unrecognised component"),
        " found."
      ),
      instrument_title = title
    )
  }

  # A scale that lists an item with no number to score scored nothing (V-01).
  type_problems <- sframe_scale_item_type_problems(scales, items)
  if (length(type_problems) > 0) {
    sframe_abort_validation(paste(type_problems, collapse = " "), instrument_title = title)
  }

  instrument <- structure(
    list(
      meta = list(
        title       = title,
        version     = version,
        description = description,
        authors     = authors,
        languages   = languages,
        validated   = FALSE,
        created_at  = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
      ),
      items     = items,
      choices   = choices,
      scales    = scales,
      branching = branching,
      checks    = checks,
      designs   = designs,
      analysis_plan = analysis_plan %||% list(),
      models    = models %||% list(),
      # A classed render, such as sframe_demo_branding(), is stored plain,
      # and an empty one as an empty named list, which is written as {}.
      render    = if (length(render) == 0) structure(list(), names = character(0))
                  else unclass(render),
      references = unname(references),
      study      = study
    ),
    class = "sframe"
  )

  instrument
}
