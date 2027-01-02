# nomologR: Guided scale development and construct validation

`nomologR` coordinates established psychometric and structural-equation
modeling tools while adding evidence-guided diagnostics, transparent
decision logging, and teaching-oriented interpretation.

## Details

The package follows a measurement-first philosophy: understand the item
set and measurement model before interpreting a theory-specified
structural network. Numerical reference values are prompts for
investigation rather than universal deletion or validity rules.

[`print()`](https://rdrr.io/r/base/print.html) shows a result's main
evidence and any flags and ends with a pointer to where to look next;
[`summary()`](https://rdrr.io/r/base/summary.html) shows the full
evidence, with the reason for every flag. Either printout takes `digits`
for the decimals of the statistics it shows; see
[printing](https://juhalt.github.io/nomologR/reference/printing.md).

## Workflow

Start with
[`vignette("nomologR")`](https://juhalt.github.io/nomologR/articles/nomologR.md),
which introduces the package and suggests an order for the articles.
[`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
is the guided entry point: it runs the stages in order, pauses at each
consequential decision for the researcher to make, and logs every design
choice. Each stage can also be run on its own:

1.  Item and data audit:
    [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md).

2.  Dimensionality and exploratory structure:
    [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md),
    then
    [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md).
    [`nomo_stability()`](https://juhalt.github.io/nomologR/reference/nomo_stability.md)
    shows how often both results come back when the cases are resampled.
    Article:
    [`vignette("exploratory-workflow")`](https://juhalt.github.io/nomologR/articles/exploratory-workflow.md).

3.  Confirmatory measurement model:
    [`nomo_model()`](https://juhalt.github.io/nomologR/reference/nomo_model.md)
    writes the model and
    [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
    fits it.
    [`nomo_split()`](https://juhalt.github.io/nomologR/reference/nomo_split.md)
    holds out validation cases and
    [`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md)
    compares rival models.
    [`nomo_esem()`](https://juhalt.github.io/nomologR/reference/nomo_esem.md)
    checks the model against cross-loadings,
    [`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md)
    against the missing-data strategy, and
    [`nomo_method_variance()`](https://juhalt.github.io/nomologR/reference/nomo_method_variance.md)
    against a method marker.
    [`nomo_power_rmsea()`](https://juhalt.github.io/nomologR/reference/nomo_power_rmsea.md)
    and
    [`nomo_power_simulate()`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md)
    plan the sample size,
    [`nomo_fit_cutoffs()`](https://juhalt.github.io/nomologR/reference/nomo_fit_cutoffs.md)
    simulates fit cutoffs for the fitted model, and
    [`nomo_bayes_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_bayes_cfa.md)
    refits it as a Bayesian model under several priors. Article:
    [`vignette("measurement-model-evidence")`](https://juhalt.github.io/nomologR/articles/measurement-model-evidence.md).

4.  Reliability and construct-validity evidence:
    [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md),
    [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md),
    [`nomo_hierarchical()`](https://juhalt.github.io/nomologR/reference/nomo_hierarchical.md)
    for bifactor and higher-order models, and
    [`nomo_retest()`](https://juhalt.github.io/nomologR/reference/nomo_retest.md).
    Articles:
    [`vignette("measurement-model-evidence")`](https://juhalt.github.io/nomologR/articles/measurement-model-evidence.md)
    and
    [`vignette("hierarchical-models")`](https://juhalt.github.io/nomologR/articles/hierarchical-models.md).

5.  Measurement invariance:
    [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md)
    across groups and
    [`nomo_invariance_longitudinal()`](https://juhalt.github.io/nomologR/reference/nomo_invariance_longitudinal.md)
    across occasions, with
    [`nomo_partial()`](https://juhalt.github.io/nomologR/reference/nomo_partial.md)
    for releases the researcher specifies. Article:
    [`vignette("measurement-invariance")`](https://juhalt.github.io/nomologR/articles/measurement-invariance.md).

6.  Scoring:
    [`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md).
    Article:
    [`vignette("scoring")`](https://juhalt.github.io/nomologR/articles/scoring.md).

7.  Theory-specified nomological network:
    [`nomo_hypotheses()`](https://juhalt.github.io/nomologR/reference/nomo_hypotheses.md)
    records the predictions made with
    [`positive()`](https://juhalt.github.io/nomologR/reference/nomo_expectations.md),
    [`negative()`](https://juhalt.github.io/nomologR/reference/nomo_expectations.md),
    and
    [`negligible()`](https://juhalt.github.io/nomologR/reference/nomo_expectations.md),
    and
    [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
    evaluates them;
    [`nomo_single_indicator()`](https://juhalt.github.io/nomologR/reference/nomo_single_indicator.md)
    models a composite as one indicator. Article:
    [`vignette("nomological-network")`](https://juhalt.github.io/nomologR/articles/nomological-network.md).

[`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
returns the tables of an analysis result, and
[`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
formats APA tables for the results that have them.
[`nomo_revise()`](https://juhalt.github.io/nomologR/reference/nomo_revise.md)
revises a guided run,
[`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
archives it, and
[`nomo_methods()`](https://juhalt.github.io/nomologR/reference/nomo_methods.md)
lists the methods a result used with their literature.
[`nomo_defaults()`](https://juhalt.github.io/nomologR/reference/nomo_defaults.md)
holds the review references the analyses read.

More articles:
[`vignette("guided-workflow")`](https://juhalt.github.io/nomologR/articles/guided-workflow.md)
and
[`vignette("reproducible-report")`](https://juhalt.github.io/nomologR/articles/reproducible-report.md)
cover the guided run and its report,
[`vignette("content-review")`](https://juhalt.github.io/nomologR/articles/content-review.md)
starts from a `contentvalidR` review,
[`vignette("research-basis")`](https://juhalt.github.io/nomologR/articles/research-basis.md)
places each method in its literature, and
[`vignette("teaching")`](https://juhalt.github.io/nomologR/articles/teaching.md)
suggests uses in a course.

## Stability and deprecation

From version 1.0.0, the public interface changes only after a
deprecation period. Code written against one release keeps working in
the next.

**What is covered.** The interface is:

- the exported functions;

- their documented arguments and defaults;

- the documented fields of the objects they return;

- the `type` values
  [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
  accepts;

- the columns of decision logs. Each analysis's decision log has the
  columns `stage`, `object`, `metric`, `value`, `reference`, `severity`,
  `observation`, `recommendation`, `decision`, and `rationale`, which
  **Decision logs** below defines; the guided workflow keeps its own
  log, described in
  [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md).

Functions reached only with `:::`, undocumented fields, the wording of
decision-log rows, and the layout of rendered reports are not covered.
Names and values that differ from one table to another are covered as
they stand; **Conventions in returned tables** below sets them out.

**Deprecation before removal.** A breaking change is deprecated for at
least one minor release before it takes effect. Breaking changes include
removing or renaming any part of the interface, or changing a default in
a way that changes results. While deprecated, the function or argument
keeps working, warns once per session naming its replacement, and is
listed in NEWS.

**What is not breaking.** Any release may add new functions, new
arguments whose defaults leave results unchanged, new fields in returned
objects, or new decision-log rows. Address fields by name, not position.

**APA formatting.** The `type` values of
[`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
and the structure of the object it returns are covered. The formatting
of a table, meaning its headings, number formats, and notes, may still
be corrected where it departs from APA style, with the correction
described in NEWS.

**Experimental.** Five functions, and one strategy of a sixth, are
experimental. They may change during 1.x without a deprecation period,
with each change described in NEWS:

- [`nomo_stability()`](https://juhalt.github.io/nomologR/reference/nomo_stability.md).
  Its arguments and output may change as it is tried on more kinds of
  data.

- [`nomo_method_variance()`](https://juhalt.github.io/nomologR/reference/nomo_method_variance.md).
  Its output may be reorganized as the marker technique is extended
  beyond continuous indicators.

- [`nomo_bayes_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_bayes_cfa.md).
  Its priors and output may change as it is tested on small samples and
  extended to structural models.

- [`nomo_fit_cutoffs()`](https://juhalt.github.io/nomologR/reference/nomo_fit_cutoffs.md).
  Its arguments and output may change as it is extended beyond
  continuous items.

- [`nomo_power_simulate()`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md).
  The metric of its estimates and its summaries may be refined as it is
  extended beyond complete continuous data.

- `"mi"`, multiple imputation, in
  [`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md).
  Its settings, pooling, and output may change as it is tried on more
  kinds of data. The other strategies are not experimental.

**The contentvalidR handoff.** The exchange object is versioned by its
producer. Within a schema version, fields are only added, and nomologR
ignores fields it does not know. Anything else is a new schema version,
agreed with `contentvalidR`. nomologR refuses a schema version it does
not read, naming both package versions.

## Progress bars

A few analyses repeat a slow step many times and can run for minutes on
real data. While they run, they show a progress bar with the steps done
and an estimate of the time left: the null data sets of the parallel
analysis in
[`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md),
the replications of
[`nomo_power_simulate()`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md),
the samples of
[`nomo_fit_cutoffs()`](https://juhalt.github.io/nomologR/reference/nomo_fit_cutoffs.md),
the prior sets of
[`nomo_bayes_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_bayes_cfa.md),
the bootstrap resamples of
[`nomo_stability()`](https://juhalt.github.io/nomologR/reference/nomo_stability.md),
[`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md),
and
[`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
when they are analyzed in this session rather than on workers, the
levels fitted by
[`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md)
and
[`nomo_invariance_longitudinal()`](https://juhalt.github.io/nomologR/reference/nomo_invariance_longitudinal.md),
the refits of
[`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md)
and the imputations and fits of its multiple imputation, the models of
[`nomo_method_variance()`](https://juhalt.github.io/nomologR/reference/nomo_method_variance.md),
and the sensitivity refits of a
[`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
with single indicators. The guided workflow,
[`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md),
shows the same bars when it reaches those analyses.

The bars are drawn by the `cli` package, and only in a console that can
redraw a line in place, as
[`cli::is_dynamic_tty()`](https://cli.r-lib.org/reference/is_dynamic_tty.html)
reports, such as the RStudio console or a terminal. They are not drawn
while `knitr` renders a document, such as a vignette or the report from
[`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md),
or when output goes to a file, as under `R CMD check`, so they do not
appear in rendered documents, check logs, or test snapshots. A bar moves
on when a step ends. Over steps that can each take minutes, such as the
levels of an invariance sequence or the null data sets of a parallel
analysis with polychoric correlations, it is drawn as soon as the
analysis starts. Over many short steps, such as the replications of a
simulation, it appears only once the analysis has run for a second or
two, so a quick run shows none. The bar is cleared when the analysis
ends.

A bar is a message, so
[`suppressMessages()`](https://rdrr.io/r/base/message.html) hides it.
Code that handles messages itself sees a bar too:
[`withCallingHandlers()`](https://rdrr.io/r/base/conditions.html) sees
each redraw as a message, and with
[`tryCatch()`](https://rdrr.io/r/base/conditions.html) the first draw
ends the analysis. Set `options(nomologR.progress = FALSE)` there.

A bar changes nothing that an analysis computes or returns, and it draws
no random numbers, so a seeded analysis gives the same result with a bar
or without one. `options(nomologR.progress = FALSE)` turns every bar
off. `cli`'s own options, such as `cli.progress_show_after`, set how
soon a bar appears.

## Conventions in returned tables

A few names and values differ from one table to another. They are part
of the interface described above and are kept as they are, so they are
set out here.

**Proportions and percentages.** A column named `pct_*` holds a
proportion between 0 and 1, not a percentage, although printed output
shows it as a percentage: `pct_missing` in the `item_summary` and
`case_summary` of
[`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)
and in the `variables` table of
[`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md),
`pct_incomplete` in the `pattern` table of
[`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md),
and `pct_dropped` in the `sample_summary` of
[`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md).
Columns named `*_prop` or `proportion_*` are proportions too. The one
percentage is `percent_unique` in the `item_summary` of
[`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md),
the number of distinct responses as a percentage (0 to 100) of the
observed responses, which is the scale of the near-zero-variance rule.
Its reference in
[`nomo_defaults()`](https://juhalt.github.io/nomologR/reference/nomo_defaults.md),
`nzv_percent_unique_reference`, is a percentage as well.

**Flags.** A stored flag uses one of three vocabularies:

- Loading tables. `attention` in the `item_summary` of
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  and in the `standardized_loadings` of
  [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
  and
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
  is `"KEEP"`, `"REVIEW"`, or `"STRONG REVIEW"`.

- The item review of
  [`summary.nomo_screen()`](https://juhalt.github.io/nomologR/reference/summary.nomo_screen.md).
  `attention` is `"none"`, `"review"`, or `"concern"`.

- Decision logs and other evidence. `severity` in each analysis's
  decision log and in the `heywood` table of
  [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md),
  and the `attention`, `measurement_attention`, and `signal` columns of
  the other evidence tables, are `"info"`, `"review"`, or `"concern"`.
  An evidence table may also mark a value that could not be computed as
  `"unavailable"`, as the `fit_evidence` of
  [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
  does.

The three describe the same levels. Printed output, plots, and reports
show them in one wording: no flag for `"KEEP"`, `"none"`, and `"info"`;
"review" for `"REVIEW"` and `"review"`; "concern" for `"STRONG REVIEW"`
and `"concern"`; and "not computed" for `"unavailable"`. The stored
values do not change, so code that filters a table uses that table's own
values. **Status words shared with contentvalidR** below relates these
words to that package's.

**p values and fit indices.** A *p* value is named `p_value`, or
`<model>_p_value` where a table holds one for each model. Three kinds of
table differ:

- `lavaan`'s parameter tables, `parameter_estimates` and
  `standardized_solution`, keep `lavaan`'s name, `pvalue`.

- The `models` tables of
  [`nomo_esem()`](https://juhalt.github.io/nomologR/reference/nomo_esem.md),
  [`nomo_method_variance()`](https://juhalt.github.io/nomologR/reference/nomo_method_variance.md),
  and
  [`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md),
  and the `fit_evidence` of
  [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md)
  and
  [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md),
  name the fit indices they hold as
  [`lavaan::fitMeasures()`](https://rdrr.io/pkg/lavaan/man/fitMeasures.html)
  does: `chisq`, `df`, `pvalue`, `cfi`, `tli`, `rmsea`, `srmr`, `aic`,
  and `bic`. In
  [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md),
  the likelihood-ratio test against the level before is `lrt_chisq`,
  `lrt_df`, and `lrt_p`.

- The `fit_evidence` of
  [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
  is long, one row per index named in `metric`. It and the `fit` table
  of
  [`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md)
  spell the indices `chi_square`, `df`, `p_value`, `CFI`, `TLI`,
  `RMSEA`, and `SRMR`.

The **Fit tables** section of
[`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
names the index columns of each fit table.

## Decision logs

Most analyses return a `decision_log`, one row per check, event, or
recorded choice, which `nomo_table(x, "decision_log")` also returns. A
guided run gathers its components' logs in
`nomo_table(run, "component_log")`, with the columns
`pipeline_component` and `pipeline_scope` in front. The columns are:

- `stage`: the analysis that wrote the row, such as `"screen"`, `"cfa"`,
  or `"validity"`.

- `object`: what the row is about: an item, a construct, a pair of
  constructs, or a part of the analysis, such as `"model"` or
  `"sample"`.

- `metric`: a short name for what was checked, such as `"kmo"` or
  `"corrected_item_rest"`.

- `value`: the number checked, or `NA` when the row records an event
  without one.

- `reference`: what `value` is read against, as text. Its form differs
  from one analysis to another. For example, it is a configured review
  reference from
  [`nomo_defaults()`](https://juhalt.github.io/nomologR/reference/nomo_defaults.md)
  with its value, as in "configured review reference = .50" in the AVE
  rows of
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md);
  a standard stated in prose, as in
  [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md);
  the literature the row follows; the engine function that computed the
  value; or the groups, levels, or setting the row compares, as in
  [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md).
  It is context to read, not a number to compare with.

- `severity`: `"info"`, `"review"`, or `"concern"`. A review or a
  concern asks for a second look; no row deletes an item or changes a
  model.

- `observation`: what was found, in a sentence.

- `recommendation`: what to examine next, written by the package.

- `decision`: empty (`""`) unless the row records a decision. In these
  logs only
  [`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md)
  writes one, "no model selected automatically". A researcher's
  decisions in a guided run are recorded in the log of
  [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md).

- `rationale`: in
  [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md),
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md),
  and
  [`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md),
  why the row's guidance holds, written by the package; empty in the
  other analyses. The row of
  [`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md)
  that records the comparison is the exception: its `rationale` is the
  researcher's, as given to that function's `rationale` argument. The
  rationale of a release from
  [`nomo_partial()`](https://juhalt.github.io/nomologR/reference/nomo_partial.md)
  is quoted in the `recommendation` of the row
  [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md)
  writes for that release.

## Status words shared with contentvalidR

`nomologR` and `contentvalidR`, which reviews item content before the
analyses here, show status in words that correspond, so an item can be
followed from one package to the other:

|                   |              |
|-------------------|--------------|
| `contentvalidR`   | `nomologR`   |
| Supported         | no flag      |
| Review            | review       |
| (no counterpart)  | concern      |
| Insufficient data | not computed |
| Descriptive only  | note         |

In both, "review" means look at the item again, never delete it.

The field `recommendation` means different things in the two packages.
In a `nomologR` decision log it is prose advice about what to examine
next; in `contentvalidR`'s results and handoff it is a decision word.

## See also

Useful links:

- <https://github.com/JUhalt/nomologR>

- <https://juhalt.github.io/nomologR/>

- Report bugs at <https://github.com/JUhalt/nomologR/issues>

## Author

**Maintainer**: Joshua Uhalt <Josh.Uhalt@gmail.com>

Authors:

- Joshua Uhalt <Josh.Uhalt@gmail.com>
