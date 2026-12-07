# tests/testthat/test-builder-plan-chooser-browser.R
#
# The Plan dialog in a real Chrome: a new plan has no method until one is
# chosen (Mann-Whitney U stood there as a placeholder, so a plan saved
# without touching the list was preregistered as a test nobody chose), Save
# refuses a plan with no method, and Help me choose walks the method chooser
# tree with questions worded for before the data exist.
#
# Skipped on CRAN and wherever chromote or Chrome is unavailable.

skip_on_cran()
skip_if_not_slow()
skip_if_not_installed("chromote")
chrome <- tryCatch(chromote::find_chrome(), error = function(e) NULL)
skip_if(length(chrome) != 1L || is.na(chrome) || !nzchar(chrome),
        "Chrome not available")

# The two_group demo: format (single choice, nominal) and sessions_attended
# (number, scale), with 2 plan blocks.
pc_open <- function() {
  s <- ui2_builder(sframe_demo("two_group")$instrument)
  expect_true(ui2_wait(s, "typeof openRQModal==='function' && S.items.length>0", 10))
  s
}

pc_click <- function(s, label) {
  ui2_js(s, sprintf(
    "(function(){var b=[].find.call(document.querySelectorAll('#rqChOpts .ch-opt'),function(x){return x.querySelector('span').textContent===%s});if(!b)return false;b.click();return true})()",
    jsonlite::toJSON(label, auto_unbox = TRUE)))
}

test_that("a new plan has no method and no roles until one is chosen", {
  s <- pc_open()
  ui2_js(s, "openRQModal();1")
  expect_identical(ui2_js(s, "document.getElementById('rq-test').value"), "")
  expect_identical(ui2_js(s, "document.querySelectorAll('#rqRoleFields select').length"), 0L)
  expect_match(ui2_js(s, "document.getElementById('rqRoleFields').textContent"), "Choose a method")
  # nothing reads as complete, there is no output to describe, and Save waits
  expect_match(ui2_js(s, "document.getElementById('rqValidMsg').textContent"), "^Choose a method first")
  expect_false(ui2_js(s, "document.getElementById('rqValidMsg').classList.contains('ok')"))
  expect_true(ui2_js(s, "document.getElementById('rqPreview').hidden"))
  expect_true(ui2_js(s, "document.getElementById('rqSaveBtn').disabled"))
})

test_that("Save refuses a plan with no method and stores nothing", {
  s <- pc_open()
  n0 <- ui2_js(s, "S.analysis_plan.length")
  ui2_js(s, "openRQModal();document.getElementById('rq-q').value='Do the groups differ?';saveRQ();1")
  expect_identical(ui2_js(s, "S.analysis_plan.length"), n0)
  expect_match(ui2_js(s, "document.getElementById('toastR').textContent"), "Choose an analysis method")
})

test_that("a saved plan with no method opens with none, not Mann-Whitney U", {
  s <- pc_open()
  ui2_js(s, "S.analysis_plan.push({id:'RQ9',research_question:'Is there a difference?',roles:{}});openRQModal('RQ9');1")
  expect_identical(ui2_js(s, "document.getElementById('rq-test').value"), "")
})

test_that("a method chosen from the list shows its roles", {
  s <- pc_open()
  ui2_js(s, "openRQModal();var t=document.getElementById('rq-test');t.value='t_test_ind';onTestChg();1")
  roles <- ui2_js(s, "[].map.call(document.querySelectorAll('#rqRoleFields select[data-role-id]'),function(x){return x.getAttribute('data-role-id')}).join(',')")
  expect_identical(roles, "group,outcome")
})

test_that("Help me choose asks about normality as an expectation, before the data", {
  s <- pc_open()
  ui2_js(s, "openRQModal();chooserOpen();1")
  expect_true(pc_click(s, "Difference between groups or conditions"))
  expect_true(pc_click(s, "Scale"))
  expect_identical(ui2_js(s, "document.getElementById('rqChQ').textContent"), "Normal distribution expected?")
  hint <- ui2_js(s, "document.getElementById('rqChHint').textContent")
  expect_match(hint, "before collecting data")
  # why it is asked now, and what happens when the data disagree
  expect_match(hint, "Your answer only picks the planned test")
  expect_match(hint, "tests normality on the data")
  expect_match(hint, "the rank test is reported as the main result, with the check that failed, and the planned test is shown beside it")
  expect_false(ui2_js(s, "document.getElementById('rqChHint').hidden"))
})

test_that("Help me choose sets the independent t test and fills its 2 roles", {
  s <- pc_open()
  ui2_js(s, "openRQModal();document.getElementById('rq-q').value='Do in-person and online attendees attend a different number of sessions?';chooserOpen();1")
  for (label in c("Difference between groups or conditions", "Scale", "Yes, n ≥ 30",
                  "Independent samples", "Independent t test")) {
    expect_true(pc_click(s, label), info = label)
  }
  expect_identical(ui2_js(s, "document.getElementById('rq-test').value"), "t_test_ind")
  expect_identical(
    ui2_js(s, "[].map.call(document.querySelectorAll('#rqRoleFields select[data-role-id]'),function(x){return x.getAttribute('data-role-id')+'='+x.value}).join(',')"),
    "group=format,outcome=sessions_attended")
  expect_true(ui2_js(s, "document.getElementById('rqChOpts').hidden"))
  n0 <- ui2_js(s, "S.analysis_plan.length")
  # the demo's study has objectives, so the plan chooses one (here none) too
  ui2_js(s, "if(!document.getElementById('rq-obj-field').hidden)document.getElementById('rq-obj').value='__none';saveRQ();1")
  expect_identical(ui2_js(s, "S.analysis_plan.length"), n0 + 1L)
  expect_identical(ui2_js(s, "S.analysis_plan[S.analysis_plan.length-1].method"), "t_test_ind")
})

test_that("the No branch of the normality question leads to the rank tests", {
  s <- pc_open()
  ui2_js(s, "openRQModal();chooserOpen();1")
  for (label in c("Difference between groups or conditions", "Scale", "No, or n < 30",
                  "Independent samples", "Mann-Whitney U")) {
    expect_true(pc_click(s, label), info = label)
  }
  expect_identical(ui2_js(s, "document.getElementById('rq-test').value"), "mann_whitney")
})

test_that("the method list comes from the tree: grouped by chart, in its words", {
  s <- pc_open()
  ui2_js(s, "openRQModal();1")
  groups <- ui2_js(s, "[].map.call(document.querySelectorAll('#rq-test optgroup'),function(g){return g.label})")
  expect_identical(unlist(groups), c("Difference between groups or conditions", "Relationship between variables",
    "Predict an outcome", "Measure a construct", "Descriptive statistics", "Weight the criteria",
    "Rank the alternatives", "Text analysis"))
  ids <- unlist(ui2_js(s, "[].map.call(document.querySelectorAll('#rq-test option[value]:not([value=\"\"])'),function(o){return o.value})"))
  expect_false(anyDuplicated(ids) > 0)
  expect_setequal(ids, setdiff(sframe_dispatch_methods(), "pls_sem"))
  expect_identical(ui2_js(s, "document.querySelector('#rq-test option[value=t_test_ind]').textContent"), "Independent t test")
  expect_identical(ui2_js(s, "ANALYSIS_REGISTRY.correlation_kendall.label"), "Kendall's tau")
})

test_that("Kendall's tau takes scale variables, as the Relationship chart sends them", {
  s <- pc_open()
  ui2_js(s, "openRQModal();var t=document.getElementById('rq-test');t.value='correlation_kendall';onTestChg();1")
  opts <- unlist(ui2_js(s, "[].map.call(document.querySelectorAll('#rqRoleFields select[data-role-id=x] option'),function(o){return o.value})"))
  expect_true("sessions_attended" %in% opts)
})

test_that("2 variables open Help me choose at their question and fill the roles", {
  s <- pc_open()
  ui2_js(s, "openRQModal();var a=document.getElementById('rq-sug-a'),b=document.getElementById('rq-sug-b');a.value='sessions_attended';b.value='format';suggestFromPair();1")
  expect_identical(ui2_js(s, "document.getElementById('rq-test').value"), "")
  expect_identical(ui2_js(s, "document.getElementById('rqChQ').textContent"), "Normal distribution expected?")
  for (label in c("Yes, n \u2265 30", "Independent samples", "Independent t test")) {
    expect_true(pc_click(s, label), info = label)
  }
  expect_identical(
    ui2_js(s, "[].map.call(document.querySelectorAll('#rqRoleFields select[data-role-id]'),function(x){return x.getAttribute('data-role-id')+'='+x.value}).join(',')"),
    "group=format,outcome=sessions_attended")
})

test_that("the Direction field names the groups and writes only a one-sided choice", {
  s <- pc_open()
  ui2_js(s, "openRQModal();var t=document.getElementById('rq-test');t.value='t_test_ind';onTestChg();document.querySelector('#rqRoleFields select[data-role-id=group]').value='format';document.querySelector('#rqRoleFields select[data-role-id=outcome]').value='sessions_attended';validatePlanRoles();1")
  expect_false(ui2_js(s, "document.getElementById('rq-alt-field').hidden"))
  expect_identical(ui2_js(s, "document.getElementById('rq-alt').value"), "two.sided")
  expect_identical(ui2_js(s, "document.getElementById('rq-alt').options[1].textContent"), "One-sided: In person higher than Online")
  n0 <- ui2_js(s, "S.analysis_plan.length")
  ui2_js(s, "document.getElementById('rq-q').value='Do in-person attendees attend more sessions?';document.getElementById('rq-alt').value='greater';if(!document.getElementById('rq-obj-field').hidden)document.getElementById('rq-obj').value='__none';saveRQ();1")
  expect_identical(ui2_js(s, "S.analysis_plan.length"), n0 + 1L)
  expect_identical(ui2_js(s, "S.analysis_plan[S.analysis_plan.length-1].options.alternative"), "greater")
  # two-sided is the convention and is not written
  ui2_js(s, "openRQModal();document.getElementById('rq-q').value='Do they differ?';var t=document.getElementById('rq-test');t.value='t_test_ind';onTestChg();document.querySelector('#rqRoleFields select[data-role-id=group]').value='format';document.querySelector('#rqRoleFields select[data-role-id=outcome]').value='sessions_attended';validatePlanRoles();if(!document.getElementById('rq-obj-field').hidden)document.getElementById('rq-obj').value='__none';saveRQ();1")
  expect_null(ui2_js(s, "(S.analysis_plan[S.analysis_plan.length-1].options||{}).alternative"))
})

test_that("the Direction field is hidden for a method that cannot test a direction", {
  s <- pc_open()
  ui2_js(s, "openRQModal();var t=document.getElementById('rq-test');t.value='kruskal_wallis';onTestChg();1")
  expect_true(ui2_js(s, "document.getElementById('rq-alt-field').hidden"))
})

test_that("an ordered single-choice question can be the t test's and ANOVA's group", {
  instr <- sframe_instrument("Ordered groups", components = list(
    sframe_choice_set("band", c("18_29", "30_49", "50_plus"), c("18 to 29", "30 to 49", "50 and over"), ordered = TRUE),
    sframe_item("age_band", "Age band", type = "single_choice", choice_set = "band"),
    sframe_item("score", "Score", type = "numeric")))
  s <- ui2_builder(instr)
  expect_true(ui2_wait(s, "typeof openRQModal==='function' && S.items.length>0", 10))
  for (m in c("t_test_ind", "anova_one")) {
    opts <- unlist(ui2_js(s, sprintf("openRQModal();var t=document.getElementById('rq-test');t.value='%s';onTestChg();[].map.call(document.querySelectorAll('#rqRoleFields select[data-role-id=group] option'),function(o){return o.value})", m)))
    expect_true("age_band" %in% opts, info = m)
  }
})

pc_ttest <- function(s, extra = "") {
  ui2_js(s, paste0("openRQModal();document.getElementById('rq-q').value='Do they differ?';var t=document.getElementById('rq-test');t.value='t_test_ind';onTestChg();",
                   "document.querySelector('#rqRoleFields select[data-role-id=group]').value='format';",
                   "document.querySelector('#rqRoleFields select[data-role-id=outcome]').value='sessions_attended';validatePlanRoles();",
                   extra, "if(!document.getElementById('rq-obj-field').hidden)document.getElementById('rq-obj').value='__none';saveRQ();1"))
  ui2_js(s, "S.analysis_plan[S.analysis_plan.length-1].options")
}

test_that("a new plan pre-fills the chart's alternative, and saving writes it", {
  s <- pc_open()
  opts <- pc_ttest(s)
  expect_identical(opts$if_assumptions_fail, "mann_whitney")
})

test_that("an alternative can be cleared, and then nothing is written", {
  s <- pc_open()
  opts <- pc_ttest(s, "document.getElementById('rq-opt-if_assumptions_fail').value='';")
  expect_null(opts$if_assumptions_fail)
})

test_that("a saved plan without an alternative opens with none, and saves unchanged", {
  s <- pc_open()
  ui2_js(s, "S.analysis_plan[0].options={};openRQModal(S.analysis_plan[0].id);1")
  expect_identical(ui2_js(s, "document.getElementById('rq-opt-if_assumptions_fail').value"), "")
})

test_that("options the dialog does not show are kept when a plan is edited", {
  s <- pc_open()
  ui2_js(s, "S.analysis_plan[0].options={sphericity_note:'kept',seed:7};openRQModal(S.analysis_plan[0].id);if(!document.getElementById('rq-obj-field').hidden&&!document.getElementById('rq-obj').value)document.getElementById('rq-obj').value='__none';saveRQ();1")
  expect_identical(ui2_js(s, "S.analysis_plan[0].options.sphericity_note"), "kept")
})

test_that("Welch's F is written only when it differs from Automatic", {
  s <- pc_open()
  ui2_js(s, "openRQModal();var t=document.getElementById('rq-test');t.value='anova_one';onTestChg();1")
  expect_identical(ui2_js(s, "document.getElementById('rq-opt-welch').value"), "auto")
  expect_identical(ui2_js(s, "(function(){var o={};document.getElementById('rq-opt-welch').value='true';planOptsCollect('anova_one',o);return o.welch})()"), TRUE)
  expect_null(ui2_js(s, "(function(){var o={};document.getElementById('rq-opt-welch').value='auto';planOptsCollect('anova_one',o);return o.welch})()"))
})

test_that("the builder's alternatives and text defaults are R's", {
  s <- pc_open()
  alt <- unlist(ui2_js(s, "PLAN_ALT"))
  expect_identical(alt[order(names(alt))], sframe_assumption_alternatives[order(names(sframe_assumption_alternatives))])
  td <- ui2_js(s, "TEXT_DEFAULTS")
  for (m in names(sframe_text_defaults)) {
    expect_equal(lapply(td[[m]], as.integer), lapply(sframe_text_defaults[[m]], as.integer), info = m)
  }
})

test_that("Help me choose reaches a method on every chart", {
  paths <- list(
    t_test_pair = c("Difference between groups or conditions", "Scale", "Yes, n \u2265 30", "Related samples", "Paired t test"),
    mcnemar = c("Difference between groups or conditions", "Nominal", "Related samples", "McNemar"),
    correlation_spearman = c("Relationship between variables", "Ordinal", "Spearman correlation"),
    firth_logistic = c("Predict an outcome", "1 outcome", "Binary", "Yes"),
    cfa_lavaan_syntax = c("Measure a construct", "Confirmatory", "No"),
    descriptives = c("Descriptive statistics", "Univariate", "Scale"),
    anp = c("Weight the criteria", "Pairwise comparison", "Yes"),
    electre = c("Rank the alternatives", "Outranking (non-compensatory)", "ELECTRE I"),
    stm_topics = c("Text analysis", "Topic modelling", "Yes")
  )
  s <- pc_open()
  for (m in names(paths)) {
    ui2_js(s, "openRQModal();chooserOpen();1")
    for (label in paths[[m]]) expect_true(pc_click(s, label), info = paste(m, label))
    expect_identical(ui2_js(s, "document.getElementById('rq-test').value"), m, info = m)
    ui2_js(s, "closeModal('m-rq');1")
  }
})

ui2_close()

test_that("a stored third shows as 0.333 and saves unchanged unless edited", {
  s <- pc_open()
  ui2_js(s, "openRQModal();var t=document.getElementById('rq-test');t.value='quality';onTestChg();rqOptState.opts={speed_ratio:1/3};planOptsRender();1")
  expect_identical(ui2_js(s, "document.getElementById('rq-opt-speed_ratio').value"), "0.333")
  expect_equal(ui2_js(s, "(function(){var o={};planOptsCollect('quality',o);return o.speed_ratio})()"), 1/3)
  expect_equal(ui2_js(s, "(function(){var o={};document.getElementById('rq-opt-speed_ratio').value='0.4';planOptsCollect('quality',o);return o.speed_ratio})()"), 0.4)
  # The exclusion ticks sit two per row, each label on one line.
  expect_identical(ui2_js(s, "getComputedStyle(document.querySelector('#rqOptFields .chk-grid')).display"), "grid")
  expect_true(ui2_js(s, "[].every.call(document.querySelectorAll('#rqOptFields .chk-grid .chk'),function(l){return l.getBoundingClientRect().height<30})"))
})

test_that("a third edited away and typed back as 0.333 saves 0.333", {
  s <- pc_open()
  ui2_js(s, "openRQModal();var t=document.getElementById('rq-test');t.value='quality';onTestChg();rqOptState.opts={speed_ratio:1/3};planOptsRender();1")
  expect_equal(ui2_js(s, "(function(){var e=document.getElementById('rq-opt-speed_ratio');e.value='0.4';e.dispatchEvent(new Event('input'));e.value='0.333';e.dispatchEvent(new Event('input'));var o={};planOptsCollect('quality',o);return o.speed_ratio})()"), 0.333)
})
