# Get started with nomologR

``` r

library(nomologR)
```

## Who nomologR is for

`nomologR` is written for three audiences:

- **graduate students** (master’s and doctoral) who are learning scale
  development and construct validation and need to understand *why* each
  analysis is performed, not only how to run it;
- **faculty and advisors** who teach measurement and want output that
  explains its own reasoning, with exercises in [Teaching with
  nomologR](https://juhalt.github.io/nomologR/articles/teaching.md); and
- **researchers** who need a defensible, reproducible record of how a
  measure was evaluated.

The package coordinates established engines — `psych`, `EFAtools`,
`lavaan`, and `semTools` — and adds a teaching layer: diagnostics framed
as evidence, explanations tied to the methodological literature, and a
record of every consequential researcher decision.

## The question behind every stage

At each step, `nomologR` tries to help answer one question:

> **What does this result tell me about the claim that these
> observations measure the construct I say they measure, and what should
> I investigate next?**

The package flags, explains, and documents. It never silently deletes
items, respecifies models, or declares a scale “valid.”

## What nomologR assumes about the items

Every analysis in `nomologR` assumes *reflective* measurement: the
construct causes the responses, so its items are interchangeable
manifestations of it and should correlate with one another. That
assumption is what makes factor loadings, internal consistency, AVE,
HTMT, and measurement invariance meaningful, and what makes a weakly
loading item worth reviewing (Bollen & Lennox, 1991).

Some measures are built the other way. In a *formative* measure, the
indicators define the construct, as income, education, and occupation
define socioeconomic status. They need not correlate, and dropping one
changes what is measured (Diamantopoulos & Winklhofer, 2001). The tools
here do not apply to such a measure, and applying them misleads: low
internal consistency is expected, and deleting a “weak” indicator
removes part of the construct. Decide which model a measure follows
before choosing tools; Jarvis et al. (2003) and MacKenzie et al. (2005)
give criteria. Whether formative latent variables are meaningful at all
is still debated (Howell et al., 2007; Edwards, 2011; Bollen &
Diamantopoulos, 2017), and `nomologR` does not fit them. A formative
index can still enter a nomological network as an observed variable in
[`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md),
and its content can still be reviewed with `contentvalidR`.

## The workflow at a glance

| Stage | Question it answers | Functions | Walkthrough |
|----|----|----|----|
| Planning the sample | How many cases does the planned model need? | [`nomo_power_rmsea()`](https://juhalt.github.io/nomologR/reference/nomo_power_rmsea.md), [`nomo_power_simulate()`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md) | [From CFA to a defensible measurement model](https://juhalt.github.io/nomologR/articles/measurement-model-evidence.md) |
| 1\. Item and data audit | What do the items and responses look like? | [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md) | [From item audit to exploratory structure](https://juhalt.github.io/nomologR/articles/exploratory-workflow.md) |
| 2\. Dimensionality | How many latent dimensions deserve investigation? | [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md) | [From item audit to exploratory structure](https://juhalt.github.io/nomologR/articles/exploratory-workflow.md) |
| 3\. Exploratory structure | What does a requested factor solution look like? | [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md) | [From item audit to exploratory structure](https://juhalt.github.io/nomologR/articles/exploratory-workflow.md) |
| Stability of the exploration | How often do the number of factors and the structure come back when the cases are resampled? | [`nomo_stability()`](https://juhalt.github.io/nomologR/reference/nomo_stability.md) | [From item audit to exploratory structure](https://juhalt.github.io/nomologR/articles/exploratory-workflow.md) |
| 4\. Confirmatory measurement model | Does a prespecified model reproduce the data, and where is there strain, such as cross-loadings or shared method? | [`nomo_model()`](https://juhalt.github.io/nomologR/reference/nomo_model.md), [`nomo_split()`](https://juhalt.github.io/nomologR/reference/nomo_split.md), [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md), [`nomo_esem()`](https://juhalt.github.io/nomologR/reference/nomo_esem.md), [`nomo_method_variance()`](https://juhalt.github.io/nomologR/reference/nomo_method_variance.md) | [From CFA to a defensible measurement model](https://juhalt.github.io/nomologR/articles/measurement-model-evidence.md) |
| Fit cutoffs for the model | What would the fit indices be if this model were correct, and if it left something out? | [`nomo_fit_cutoffs()`](https://juhalt.github.io/nomologR/reference/nomo_fit_cutoffs.md) | [From CFA to a defensible measurement model](https://juhalt.github.io/nomologR/articles/measurement-model-evidence.md) |
| Bayesian refit | Do the estimates depend on the priors, and how probable is each predicted factor correlation? | [`nomo_bayes_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_bayes_cfa.md) | [From CFA to a defensible measurement model](https://juhalt.github.io/nomologR/articles/measurement-model-evidence.md) |
| Comparing models | Does a competing model fit the same data better, and was it planned or suggested by the results? | [`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md) | [From CFA to a defensible measurement model](https://juhalt.github.io/nomologR/articles/measurement-model-evidence.md) |
| Missing data | Does a result depend on how missing data were handled? | [`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md) | [From CFA to a defensible measurement model](https://juhalt.github.io/nomologR/articles/measurement-model-evidence.md) |
| 5\. Reliability and construct-validity evidence | How precise and how stable are scores, and are constructs distinguishable? | [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md), [`nomo_retest()`](https://juhalt.github.io/nomologR/reference/nomo_retest.md), [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md) | [From CFA to a defensible measurement model](https://juhalt.github.io/nomologR/articles/measurement-model-evidence.md) |
| Total and subscale scores | Is a total score defensible, and what does each subscale add beyond it? | [`nomo_model()`](https://juhalt.github.io/nomologR/reference/nomo_model.md), [`nomo_hierarchical()`](https://juhalt.github.io/nomologR/reference/nomo_hierarchical.md) | [Total and subscale scores: bifactor and higher-order models](https://juhalt.github.io/nomologR/articles/hierarchical-models.md) |
| Scoring | What do the scores carried into later analyses estimate, and what do they distort? | [`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md) | [Scoring a measurement model with nomo_scores()](https://juhalt.github.io/nomologR/articles/scoring.md) |
| 6\. Generalizability | Is the construct measured comparably across groups and occasions, and do their latent means differ? | [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md), [`nomo_invariance_longitudinal()`](https://juhalt.github.io/nomologR/reference/nomo_invariance_longitudinal.md), [`nomo_partial()`](https://juhalt.github.io/nomologR/reference/nomo_partial.md) | [Measurement invariance](https://juhalt.github.io/nomologR/articles/measurement-invariance.md) |
| 7\. Nomological network | Does the construct relate to others as theory predicted? | [`nomo_hypotheses()`](https://juhalt.github.io/nomologR/reference/nomo_hypotheses.md), [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md), [`nomo_single_indicator()`](https://juhalt.github.io/nomologR/reference/nomo_single_indicator.md) | [Theory-specified nomological networks](https://juhalt.github.io/nomologR/articles/nomological-network.md) |
| Guided workflow | How do the stages fit together with explicit decisions, and how is a revision recorded? | [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md), [`nomo_revise()`](https://juhalt.github.io/nomologR/reference/nomo_revise.md) | [Guided workflow with nomo_run()](https://juhalt.github.io/nomologR/articles/guided-workflow.md) |
| Starting from content review | What does empirical evidence add to an expert review of the items? | [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md) and [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md) with a `contentvalidR` handoff | [From content review to empirical screening](https://juhalt.github.io/nomologR/articles/content-review.md) |
| Reporting | How do I archive the evidence and decisions, and report them in a manuscript? | [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md), [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md), [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md), [`nomo_methods()`](https://juhalt.github.io/nomologR/reference/nomo_methods.md) | [Archiving a nomologR workflow with nomo_report()](https://juhalt.github.io/nomologR/articles/reproducible-report.md) |

## Teaching datasets

The examples and walkthroughs use simulated datasets whose population
models are documented. Because the truth is known, you can check what
the package reports against what actually generated the data — something
real data never allow.

| Dataset | Design | What it teaches |
|----|----|----|
| `nomo_demo_continuous` | Two correlated factors, five candidate items each, 500 cases | A cross-loading item (`a5`), a weak item (`b5`), and a small amount of missing data |
| `nomo_demo_ordinal` | The same latent responses cut into five ordered categories | Polychoric correlations, WLSMV estimation, and ordinal reliability |
| `nomo_demo_network` | Three constructs, an observed outcome, two administration groups, 800 cases | Theory-specified predictions, equivalence regions, replication, and a known source of scalar non-invariance |
| `nomo_demo_walkthrough` | Twelve items an expert panel reviewed in `contentvalidR`, two facets, two cohorts, 400 cases | Items that pass content review and fail empirically, and the reverse; reverse-worded items; a cohort difference |
| `nomo_demo_longitudinal` | Four Wellbeing items answered by the same people on three occasions, 500 cases | Longitudinal invariance, item residuals correlated across occasions, latent change, and a known intercept drift in `w3` |

See
[`?nomo_demo_continuous`](https://juhalt.github.io/nomologR/reference/nomo_demo_continuous.md),
[`?nomo_demo_ordinal`](https://juhalt.github.io/nomologR/reference/nomo_demo_ordinal.md),
[`?nomo_demo_network`](https://juhalt.github.io/nomologR/reference/nomo_demo_network.md),
[`?nomo_demo_walkthrough`](https://juhalt.github.io/nomologR/reference/nomo_demo_walkthrough.md),
and
[`?nomo_demo_longitudinal`](https://juhalt.github.io/nomologR/reference/nomo_demo_longitudinal.md)
for the full population models.

`EF2` and `TF2` in `nomo_demo_walkthrough` are reverse-worded.
`nomologR` never recodes data. Screen the items as answered, then recode
reverse-keyed items before fitting factor models or estimating
reliability: an item left as answered loads against its factor, so omega
and alpha count it against the construct. On a 1 to 5 scale the recoded
response is 6 minus the response, and `walk` is the data those analyses
would use:

``` r

walk <- nomo_demo_walkthrough
walk[c("EF2", "TF2")] <- 6L - walk[c("EF2", "TF2")]
```

## A first look

An item audit describes the data without changing it:

``` r

scr <- nomo_screen(nomo_demo_continuous)
scr
#> <nomo_screen> Item and data audit
#> Cases: 500 | Candidate items: 10 (all columns)
#> Item flags: 0 concern, 1 review
#> Items with missing responses: 2 | Constant: 0 | All missing: 0
#> Items in correlation diagnostics: 10 | Item-rest correlations: 10
#> Response concentration flags: 0 | Near-zero variance: 0
#> Decision log: 4 entries | Flagged entries: 0 concern, 1 review
#> No rows or items were removed or modified.
#> 
#> See summary(x) for each item's review and nomo_table(x, "decision_log") for
#> every log entry.
```

Factor-retention evidence triangulates several criteria rather than
trusting a single rule:

``` r

fac <- nomo_factors(nomo_demo_continuous, n_iter = 20, seed = 2026)
fac
#> <nomo_factors> Factor-retention evidence
#> Cases: 500 (minimum pairwise N: 473) | Items: 10 (all columns)
#> Correlation: Pearson
#> Criterion set: core | Methods run: 3 | Families: 2 | Not run: 1 | Flags: none
#> Parallel analysis (percentile rule): 2 | MAP: 2 (TR2), 2 (TR4) | KMO: .87
#> MAP = Velicer's minimum average partial criterion, original (TR2) and revised
#> (TR4); KMO = Kaiser-Meyer-Olkin measure of sampling adequacy.
#> 
#> Both available criterion families (3 methods) point to 2 factors. Agreement
#> between two criterion families is limited evidence for investigating that
#> solution, not proof of dimensionality. 1 requested method was not evaluated;
#> nomo_table(x, "criteria") gives the reason.
#> 
#> See summary(x) for the evidence by method and the criteria that did not run.
```

`n_iter = 20` draws 20 null data sets for parallel analysis instead of
the default 100, so that this article builds quickly. A reported
analysis should keep the default or use more.

In an interactive console, an analysis that runs for more than a second
or two shows a progress bar with the time left.
`options(nomologR.progress = FALSE)` turns the bars off; **Progress
bars** in
[`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md)
lists the analyses that have one.

The population model for these data has two factors, and the retention
evidence points to investigating two. Notice the wording: the evidence
supports *investigating* a two-factor solution; it does not prove that
the scale “has” two factors.

## How to read nomologR output

- **Observation, reason, options, consequence.** Recommendations state
  what was found, why it may matter, what defensible choices exist, and
  what each choice changes downstream.
- **Reference values are prompts, not verdicts.** Familiar numbers such
  as a loading of 0.40 or a CFI of .95 flag evidence for review. An item
  can be flagged for review or concern, never for deletion. The
  references live in
  [`nomo_defaults()`](https://juhalt.github.io/nomologR/reference/nomo_defaults.md),
  and changing them is a visible researcher choice.
- **One flag wording on screen.** Printed output, plots, and reports use
  one flag wording: “review”, then “concern”, “not computed” for a value
  that could not be computed, and no flag when no reference fired (a
  plot legend calls that “No flag”). Plots show each by shape as well as
  color. The returned tables keep each analysis’s own values (`KEEP`,
  `REVIEW`, and `STRONG REVIEW` for loadings; `info`, `review`, and
  `concern` for evidence), so code that filters on them is unaffected.
  [`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md)
  sets out how these words correspond to the statuses `contentvalidR`
  reports.
- **Historical methods are labeled.** Techniques you will meet in
  published work — eigenvalues greater than one, coefficient alpha, the
  Fornell–Larcker comparison — are shown as context where useful,
  qualified, and kept separate from contemporary evidence.
- **Engine results are never hidden.** The fitted `psych` or `lavaan`
  model stays in the result for direct inspection: in `$fit` for
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md),
  [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md),
  and
  [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md),
  and in `$fits` for
  [`nomo_esem()`](https://juhalt.github.io/nomologR/reference/nomo_esem.md),
  [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md),
  and
  [`nomo_method_variance()`](https://juhalt.github.io/nomologR/reference/nomo_method_variance.md).
- **Decisions are recorded.** Each result carries a decision log, and
  [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
  records the researcher’s decisions and rationales across stages.

## A suggested learning path

1.  [From item audit to exploratory
    structure](https://juhalt.github.io/nomologR/articles/exploratory-workflow.md)
    — screening, factor retention, and EFA.
2.  [From CFA to a defensible measurement
    model](https://juhalt.github.io/nomologR/articles/measurement-model-evidence.md)
    — confirmatory fit, fit cutoffs simulated for the model, a Bayesian
    fit beside maximum likelihood, model comparison, missing data,
    reliability, and convergent and discriminant evidence; then ESEM
    beside the CFA, test-retest reliability, method variance from a
    marker variable, and sample-size planning.
3.  [Total and subscale scores: bifactor and higher-order
    models](https://juhalt.github.io/nomologR/articles/hierarchical-models.md)
    — whether a total score is defensible and what each subscale adds,
    and why fit cannot choose the structure.
4.  [Scoring a measurement model with
    nomo_scores()](https://juhalt.github.io/nomologR/articles/scoring.md)
    — what sum and factor scores assume, what they distort, and how to
    put them back with the data.
5.  [Measurement
    invariance](https://juhalt.github.io/nomologR/articles/measurement-invariance.md)
    — comparability across groups, localized strain,
    researcher-controlled partial invariance, latent means as
    known-groups evidence, and invariance across occasions.
6.  [Theory-specified nomological
    networks](https://juhalt.github.io/nomologR/articles/nomological-network.md)
    — predictions, equivalence regions, replication, and observed
    composites corrected for their unreliability.
7.  [Guided workflow with
    nomo_run()](https://juhalt.github.io/nomologR/articles/guided-workflow.md)
    — the stages combined with explicit decisions, a calibration and
    validation design, and revisions with a recorded lineage.
8.  [From content review to empirical
    screening](https://juhalt.github.io/nomologR/articles/content-review.md)
    — the items a `contentvalidR` review carried forward, screened,
    including where the two stages disagree.
9.  [Archiving a nomologR workflow with
    nomo_report()](https://juhalt.github.io/nomologR/articles/reproducible-report.md)
    — a reproducible report, manuscript tables, and reporting a
    validation study.
10. [Teaching with
    nomologR](https://juhalt.github.io/nomologR/articles/teaching.md) —
    exercises whose answers come from the teaching datasets’ population
    models.

Throughout, the [research
basis](https://juhalt.github.io/nomologR/articles/research-basis.md)
article explains where each method came from, what the contemporary
literature recommends, and what `nomologR` implements. Every function’s
help page lists its references.

## Where nomologR is heading

`nomologR` has a partner package,
[`contentvalidR`](https://github.com/JUhalt/contentvalidR), which covers
the content-review stage before this package’s. From 1.0.0, the
interfaces of both packages are stable, and the handoff between them is
a supported contract. Larger extensions, such as IRT, multiple
imputation, and formative models, are candidates for 1.x releases. See
the [roadmap](https://github.com/JUhalt/nomologR/blob/master/ROADMAP.md)
and the [open issues](https://github.com/JUhalt/nomologR/issues).

## Citing nomologR

``` r

citation("nomologR")
#> To cite nomologR in publications, please use:
#> 
#>   Uhalt, J. (2027). nomologR: Guided scale development and construct
#>   validation (Version 1.1.0.9000) [Computer software].
#>   https://github.com/JUhalt/nomologR
#> 
#> A BibTeX entry for LaTeX users is
#> 
#>   @Manual{,
#>     title = {{nomologR}: Guided Scale Development and Construct Validation},
#>     author = {Joshua Uhalt},
#>     year = {2027},
#>     note = {(Version 1.1.0.9000) [Computer software]},
#>     url = {https://github.com/JUhalt/nomologR},
#>   }
```
