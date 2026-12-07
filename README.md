<p align="center">
  <img src="https://raw.githubusercontent.com/MohammedAliSharafuddin/surveyframe/main/.github/readme/wordmark.svg" width="520" alt="surveyframe: From research design to reporting" />
</p>

<h1 align="center">surveyframe: plan, run and report survey research in R</h1>

<p align="center">
An R package for questionnaire design, a pre-declared analysis plan, statistical tests chosen before the data, and APA 7 reports.<br/>
Design, collect and analyse in SurveyStudio, where you point and click through every step, or script every step in R.<br/>
Both routes write the same study to the same verifiable file.
</p>

<p align="center">
  <a href="https://CRAN.R-project.org/package=surveyframe"><img src="https://www.r-pkg.org/badges/version/surveyframe" alt="CRAN version" /></a>
  <a href="https://cran.r-project.org/package=surveyframe"><img src="https://cranlogs.r-pkg.org/badges/grand-total/surveyframe" alt="CRAN downloads" /></a>
  <a href="https://opensource.org/licenses/MIT"><img src="https://img.shields.io/badge/License-MIT-0a6f6d.svg" alt="MIT licence" /></a>
  <a href="https://github.com/MohammedAliSharafuddin/surveyframe"><img src="https://img.shields.io/github/stars/MohammedAliSharafuddin/surveyframe?style=flat&color=0a6f6d" alt="GitHub stars" /></a>
  <a href="https://github.com/MohammedAliSharafuddin/surveyframe/actions/workflows/R-CMD-check.yaml"><img src="https://github.com/MohammedAliSharafuddin/surveyframe/actions/workflows/R-CMD-check.yaml/badge.svg" alt="R-CMD-check" /></a>
</p>

<p align="center">
  Visit the <a href="https://surveyframe.org/">website</a> to
  <a href="https://surveyframe.org/articles/start.html">get started</a>, browse the
  <a href="https://surveyframe.org/articles/templates.html">templates</a> and the
  <a href="https://surveyframe.org/articles/docs.html">documentation</a>,
  <a href="https://surveyframe.org/verify/">verify a file</a> or
  <a href="https://surveyframe.org/articles/cite.html">cite surveyframe</a>.
</p>

<p align="center">
  <img src="https://raw.githubusercontent.com/MohammedAliSharafuddin/surveyframe/main/.github/readme/studio.png" width="900" alt="SurveyStudio's Design screen with a question open: the question list on the left, the live survey preview in the centre at phone width and the question settings on the right" />
</p>

## What you get

You write your analysis plan with your questions. When the answers arrive, surveyframe runs that plan and writes the report.

- SurveyStudio lets you build, preview and run a whole study by point and click. It opens from 1 line of R or the RStudio Addins menu.
- Each research question is tied to its test and its variables at design time, so the plan is ready to preregister before the data arrive.
- Reports follow APA 7, with tables, figures, effect sizes and references in HTML, Word, PDF or Quarto.
- Psychometric tools run reliability, item analysis and EFA, and 1 model writes CFA, SEM and PLS-SEM syntax.
- Small samples get exact tests and Firth regression, and decisions get 10 multi-criteria methods.
- Every questionnaire file carries a hash of its contents and an amendment log that anyone can verify.

surveyframe is free and open source under the MIT licence, and it needs no account.
The analysis runs on your computer, and you choose where responses are collected and stored.

## How it works

| Stage | In SurveyStudio | In R |
|---|---|---|
| **Build** | Design the questionnaire, then plan each research question with its test, variables, hypotheses and decision rule, before any answer arrives | `sframe_instrument()`, `sframe_plan()` |
| **Collect** | Export the survey as 1 web page, collect into your own Google Sheet or any survey tool, then load the responses | `export_survey()`, `read_responses()` |
| **Analyse** | Look for failed attention checks, speeding, identical answers across a scale and missing answers, then run the plan as written | `sframe_quality_results()`, `run_analysis_plan()` |
| **Report** | Write the APA 7 report as HTML, Word, PDF or OpenDocument | `render_report()` |
| **Record** | Keep the references and every amendment, each with its reason, inside the file | `sframe_get_references()`, `amend_sframe()`, `sframe_get_amendments()` |

[Run a study in SurveyStudio](https://surveyframe.org/articles/run-a-study-in-surveystudio.html) shows each stage by point and click, and [Run a study in R](https://surveyframe.org/articles/run-a-study-in-r.html) shows the same stages in code.

## Get started

```r
install.packages("surveyframe")
surveyframe::launch_studio()
```

Or open RStudio's **Addins** menu, choose **surveyframe: Try a demo** and pick a study. It opens in SurveyStudio with its questionnaire, plan and demonstration responses.

To get the newest features before they reach CRAN, install the development version:

```r
# install.packages("remotes")
remotes::install_github("MohammedAliSharafuddin/surveyframe")
```

## The same study in R

Every step in SurveyStudio has an R function, and both write the same `.sframe` file, so you can switch between them at any point.

```r
library(surveyframe)
demo    <- sframe_demo("first_survey")
results <- run_analysis_plan(demo$responses, demo$instrument)
render_report(demo$instrument, data = demo$responses)
```

Already have data from Google Forms, Qualtrics or REDCap? Describe the questions, then load the CSV with `read_responses()`. The [how-to guides](https://surveyframe.org/articles/guides.html) show each analysis step by step.

## Which statistical test should I use?

Start from what your research question asks: a difference, a relationship, a prediction or a measurement. Then follow the level of measurement of your answers (scale, ordinal or nominal) and the design. In SurveyStudio, **Help me choose** in the Plan dialog asks these questions and sets the test.

<details>
<summary>Show the chart for differences between groups or conditions</summary>

<p align="center">
  <img src="https://raw.githubusercontent.com/MohammedAliSharafuddin/surveyframe/main/.github/readme/method-chooser-difference.svg" width="880" alt="Flowchart for a difference between groups or conditions, by the outcome's level of measurement. Scale: if normality is met and n is at least 30, the paired or independent samples t test, then repeated-measures, one-way or two-way ANOVA or ANCOVA for k of 3 or more; otherwise the rank tests. Ordinal: Wilcoxon signed-rank or Mann-Whitney U, then Friedman or Kruskal-Wallis. Nominal: McNemar or chi-squared, then Cochran's Q, or Fisher's exact test when expected counts are under 5." />
</p>

</details>

Every test has its own page with the plan in SurveyStudio and in R, the sample size, the assumption check and an APA report: see [Which statistical test should I use?](https://surveyframe.org/articles/docs/methods/choose-a-method.html), with charts for relationships, predictions, measurement, descriptive statistics, decision analysis and text analysis.

## From plan to preregistration

<table>
<tr>
<td width="50%"><img src="https://raw.githubusercontent.com/MohammedAliSharafuddin/surveyframe/main/.github/readme/plan.png" alt="SurveyStudio's Plan dialog for an independent samples t test: the research question, the objective it serves, the grouping variable and the outcome, the hypotheses and the decision rule" /></td>
<td width="50%"><img src="https://raw.githubusercontent.com/MohammedAliSharafuddin/surveyframe/main/.github/readme/plan-document.png" alt="Page 1 of the pre-analysis plan document written by render_report() before any data: the instrument hash, the study purpose, and a table of objectives and research questions" /></td>
</tr>
<tr>
<td>Each research question is tied to its test and variables in the Plan dialog.</td>
<td>The plan document, with the file's hash, is ready to upload to OSF before data collection.</td>
</tr>
</table>

## Is it the right tool?

Use surveyframe when:

- you want the questionnaire and its analysis plan kept together, planned before collection or added to data you already have
- you are validating a scale or fitting a measurement model
- you need an audit trail showing the plan did not change after the results

Another tool fits better when:

- you only need to collect responses, with no plan up front (Google Forms, Qualtrics, REDCap, [surveydown](https://github.com/surveydown-dev/surveydown)). surveyframe can read their exported data later.
- you need weighting or complex-sample variance ([survey](https://cran.r-project.org/package=survey), [srvyr](https://cran.r-project.org/package=srvyr)). surveyframe works alongside them.

## FAQ

**Do I need to know R?** You can work without R. SurveyStudio covers every stage, and each stage also has an R function for when you want to script it.

**Which statistical test should I use?** It depends on what your question asks, the level of measurement of your answers and the design. The [method chooser](https://surveyframe.org/articles/docs/methods/choose-a-method.html) walks through it, and Help me choose in the Plan dialog does the same.

**Can I use data I have already collected?** Collected data works too: describe the questions, then load the CSV with `read_responses()`.

**What is a pre-declared analysis plan?** It is your research questions, each tied to a test and its variables, written before any response arrives.

**Can I preregister the plan on OSF?** `render_report()` without data writes the pre-analysis plan with the file's hash, ready to upload to OSF or AsPredicted, and [Register on OSF](https://surveyframe.org/articles/learn/register-on-osf.html) shows each step.

**How long will it be available?** The GitHub repository is the canonical source, and every CRAN release is deposited on Zenodo with its own DOI.

<h2 id="cite">Cite</h2>

```r
citation("surveyframe")
```

## Learn more

- [Quantitative Analysis with Small Samples](https://doi.org/10.5281/zenodo.20221929), a companion textbook on the small-sample methods in surveyframe.
- [Website](https://surveyframe.org/), [questionnaire templates](https://surveyframe.org/articles/templates.html), [how-to guides](https://surveyframe.org/articles/guides.html) and [changelog](https://surveyframe.org/news/index.html).

## Contributing

Questions and bug reports are welcome in [issues](https://github.com/MohammedAliSharafuddin/surveyframe/issues).

## Licence

MIT, copyright 2026 Mohammed Ali Sharafuddin. See [LICENSE](LICENSE).
