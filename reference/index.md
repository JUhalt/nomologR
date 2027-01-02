# Package index

## Package overview and conventions

The workflow by stage, the stability policy, the progress bars of long
analyses and how to turn them off, the conventions of the returned
tables and decision logs, and the status words shared with
contentvalidR.

- [`nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md)
  [`nomologR-package`](https://juhalt.github.io/nomologR/reference/nomologR-package.md)
  : nomologR: Guided scale development and construct validation

## Guided workflow and reporting

Run the staged workflow with explicit researcher decisions, extract
report-ready tables, and archive evidence and decisions.

- [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
  : Run the guided nomologR workflow
- [`nomo_revise()`](https://juhalt.github.io/nomologR/reference/nomo_revise.md)
  : Revise a guided workflow and keep its lineage
- [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
  : Render a reproducible nomologR analysis report
- [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
  : Extract report-ready evidence tables
- [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
  : Manuscript-ready tables in APA style
- [`print(`*`<nomo_apa_table>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<nomo_bayes_cfa>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<summary_nomo_bayes_cfa>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<nomo_cfa>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<summary_nomo_cfa>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<nomo_compare>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<summary_nomo_compare>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<nomo_efa>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<summary_nomo_efa>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<nomo_esem>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<summary_nomo_esem>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<nomo_fit_cutoffs>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<summary_nomo_fit_cutoffs>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<nomo_hierarchical>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<summary_nomo_hierarchical>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<nomo_hypotheses>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<summary_nomo_hypotheses>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<nomo_invariance>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<summary_nomo_invariance>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<nomo_method_variance>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<summary_nomo_method_variance>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<nomo_missing>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<summary_nomo_missing>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<nomo_model>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<nomo_network>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<summary_nomo_network>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<nomo_partial>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<nomo_power>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<summary_nomo_power>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<nomo_reliability>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<summary_nomo_reliability>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<nomo_retest>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<summary_nomo_retest>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<nomo_run>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<summary_nomo_run>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<nomo_scores>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<summary_nomo_scores>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<nomo_single_indicator>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<nomo_split>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<nomo_stability>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<summary_nomo_stability>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<nomo_validity>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  [`print(`*`<summary_nomo_validity>`*`)`](https://juhalt.github.io/nomologR/reference/printing.md)
  : Print a result or its summary
- [`nomo_defaults()`](https://juhalt.github.io/nomologR/reference/nomo_defaults.md)
  : Default guidance settings for nomologR

## Research basis

The methods the package implements, where each sits between historical
and contemporary practice, and the literature behind it.

- [`nomo_methods()`](https://juhalt.github.io/nomologR/reference/nomo_methods.md)
  : The methods registry: what nomologR computes, and where it comes
  from

## 1. Item and data audit

- [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)
  : Audit item-level data before factor modeling
- [`print(`*`<nomo_screen>`*`)`](https://juhalt.github.io/nomologR/reference/print.nomo_screen.md)
  : Print a nomo_screen object
- [`summary(`*`<nomo_screen>`*`)`](https://juhalt.github.io/nomologR/reference/summary.nomo_screen.md)
  : Summarize a nomo_screen audit
- [`print(`*`<summary_nomo_screen>`*`)`](https://juhalt.github.io/nomologR/reference/print.summary_nomo_screen.md)
  : Print a summary_nomo_screen object
- [`plot(`*`<nomo_screen>`*`)`](https://juhalt.github.io/nomologR/reference/plot.nomo_screen.md)
  : Plot a nomo_screen audit

## 2. Dimensionality and exploratory structure

- [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  : Evaluate evidence about the number of latent factors
- [`print(`*`<nomo_factors>`*`)`](https://juhalt.github.io/nomologR/reference/print.nomo_factors.md)
  : Print factor-retention evidence
- [`summary(`*`<nomo_factors>`*`)`](https://juhalt.github.io/nomologR/reference/summary.nomo_factors.md)
  : Summarize factor-retention evidence
- [`print(`*`<summary_nomo_factors>`*`)`](https://juhalt.github.io/nomologR/reference/print.summary_nomo_factors.md)
  : Print a factor-retention summary
- [`plot(`*`<nomo_factors>`*`)`](https://juhalt.github.io/nomologR/reference/plot.nomo_factors.md)
  : Plot factor-retention evidence
- [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  : Guided exploratory factor analysis
- [`summary(`*`<nomo_efa>`*`)`](https://juhalt.github.io/nomologR/reference/summary.nomo_efa.md)
  : Summarize a guided exploratory factor analysis
- [`plot(`*`<nomo_efa>`*`)`](https://juhalt.github.io/nomologR/reference/plot.nomo_efa.md)
  : Plot exploratory factor-analysis evidence
- [`nomo_stability()`](https://juhalt.github.io/nomologR/reference/nomo_stability.md)
  : Bootstrap stability of an exploratory factor analysis
- [`plot(`*`<nomo_stability>`*`)`](https://juhalt.github.io/nomologR/reference/plot.nomo_stability.md)
  : Plot bootstrap stability

## 3. Confirmatory measurement model

- [`nomo_method_variance()`](https://juhalt.github.io/nomologR/reference/nomo_method_variance.md)
  : Method variance from a marker variable: the comprehensive CFA marker
  technique
- [`nomo_power_rmsea()`](https://juhalt.github.io/nomologR/reference/nomo_power_rmsea.md)
  : Power of the RMSEA tests of model fit
- [`nomo_power_simulate()`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md)
  : Monte Carlo power and sample size for a planned model
- [`plot(`*`<nomo_power>`*`)`](https://juhalt.github.io/nomologR/reference/plot.nomo_power.md)
  : Plot power by sample size
- [`nomo_fit_cutoffs()`](https://juhalt.github.io/nomologR/reference/nomo_fit_cutoffs.md)
  : Fit cutoffs simulated for your own model
- [`plot(`*`<nomo_fit_cutoffs>`*`)`](https://juhalt.github.io/nomologR/reference/plot.nomo_fit_cutoffs.md)
  : Plot simulated fit cutoffs
- [`nomo_bayes_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_bayes_cfa.md)
  : A Bayesian CFA beside maximum likelihood
- [`nomo_esem()`](https://juhalt.github.io/nomologR/reference/nomo_esem.md)
  : Exploratory structural equation modeling beside its CFA
- [`nomo_model()`](https://juhalt.github.io/nomologR/reference/nomo_model.md)
  : Build confirmatory factor-analysis syntax
- [`nomo_split()`](https://juhalt.github.io/nomologR/reference/nomo_split.md)
  : Create a reproducible calibration/validation split
- [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
  : Guided confirmatory factor analysis
- [`summary(`*`<nomo_cfa>`*`)`](https://juhalt.github.io/nomologR/reference/summary.nomo_cfa.md)
  : Summarize a guided confirmatory factor analysis
- [`plot(`*`<nomo_cfa>`*`)`](https://juhalt.github.io/nomologR/reference/plot.nomo_cfa.md)
  : Plot confirmatory factor-analysis evidence
- [`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md)
  : Compare confirmatory measurement models
- [`summary(`*`<nomo_compare>`*`)`](https://juhalt.github.io/nomologR/reference/summary.nomo_compare.md)
  : Summarize a measurement-model comparison
- [`plot(`*`<nomo_compare>`*`)`](https://juhalt.github.io/nomologR/reference/plot.nomo_compare.md)
  : Plot a measurement-model comparison
- [`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md)
  : Missing-data sensitivity: does a result depend on how missing data
  were handled?
- [`plot(`*`<nomo_missing>`*`)`](https://juhalt.github.io/nomologR/reference/plot.nomo_missing.md)
  : Plot missing-data sensitivity

## 4. Reliability and construct-validity evidence

- [`nomo_retest()`](https://juhalt.github.io/nomologR/reference/nomo_retest.md)
  : Test-retest reliability, measurement error, and reliable change
- [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md)
  : Model-based reliability evidence
- [`summary(`*`<nomo_reliability>`*`)`](https://juhalt.github.io/nomologR/reference/summary.nomo_reliability.md)
  : Summarize model-based reliability evidence
- [`plot(`*`<nomo_reliability>`*`)`](https://juhalt.github.io/nomologR/reference/plot.nomo_reliability.md)
  : Plot model-based reliability evidence
- [`nomo_hierarchical()`](https://juhalt.github.io/nomologR/reference/nomo_hierarchical.md)
  : Evaluate general-factor strength in bifactor and higher-order models
- [`plot(`*`<nomo_hierarchical>`*`)`](https://juhalt.github.io/nomologR/reference/plot.nomo_hierarchical.md)
  : Plot hierarchical measurement evidence
- [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
  : Convergent and discriminant construct-validity evidence
- [`summary(`*`<nomo_validity>`*`)`](https://juhalt.github.io/nomologR/reference/summary.nomo_validity.md)
  : Summarize convergent and discriminant measurement evidence
- [`plot(`*`<nomo_validity>`*`)`](https://juhalt.github.io/nomologR/reference/plot.nomo_validity.md)
  : Plot convergent or discriminant validity evidence

## 5. Measurement invariance

- [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md)
  : Evaluate measurement invariance across groups
- [`nomo_partial()`](https://juhalt.github.io/nomologR/reference/nomo_partial.md)
  : Specify researcher-controlled partial-invariance releases
- [`nomo_invariance_longitudinal()`](https://juhalt.github.io/nomologR/reference/nomo_invariance_longitudinal.md)
  : Evaluate measurement invariance across occasions
- [`plot(`*`<nomo_invariance>`*`)`](https://juhalt.github.io/nomologR/reference/plot.nomo_invariance.md)
  : Plot measurement-invariance evidence

## 6. Scoring

- [`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md)
  : Score a measurement model, with the evidence for the scoring choice
- [`plot(`*`<nomo_scores>`*`)`](https://juhalt.github.io/nomologR/reference/plot.nomo_scores.md)
  : Plot the validity of scores

## 7. Theory-specified nomological network

- [`nomo_hypotheses()`](https://juhalt.github.io/nomologR/reference/nomo_hypotheses.md)
  : Specify a priori expectations for a nomological network
- [`positive()`](https://juhalt.github.io/nomologR/reference/nomo_expectations.md)
  [`negative()`](https://juhalt.github.io/nomologR/reference/nomo_expectations.md)
  [`negligible()`](https://juhalt.github.io/nomologR/reference/nomo_expectations.md)
  : Specify directional or negligible theoretical expectations
- [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
  : Evaluate a theory-specified nomological network
- [`nomo_single_indicator()`](https://juhalt.github.io/nomologR/reference/nomo_single_indicator.md)
  : The reliability of a composite modeled as a single indicator
- [`plot(`*`<nomo_network>`*`)`](https://juhalt.github.io/nomologR/reference/plot.nomo_network.md)
  : Plot nomological-network evidence

## Teaching datasets

Simulated data with documented population models, so learners can
compare package evidence with the known truth.

- [`nomo_demo_continuous`](https://juhalt.github.io/nomologR/reference/nomo_demo_continuous.md)
  : Simulated two-factor item data with known teaching features
- [`nomo_demo_ordinal`](https://juhalt.github.io/nomologR/reference/nomo_demo_ordinal.md)
  : Simulated five-category ordered item data
- [`nomo_demo_network`](https://juhalt.github.io/nomologR/reference/nomo_demo_network.md)
  : Simulated multi-construct validation study
- [`nomo_demo_longitudinal`](https://juhalt.github.io/nomologR/reference/nomo_demo_longitudinal.md)
  : Simulated repeated measures of one construct
- [`nomo_demo_walkthrough`](https://juhalt.github.io/nomologR/reference/nomo_demo_walkthrough.md)
  [`nomo_demo_walkthrough_items`](https://juhalt.github.io/nomologR/reference/nomo_demo_walkthrough.md)
  : Shared walkthrough data from content review to empirical screening
