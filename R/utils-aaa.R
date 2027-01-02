#' nomologR: Guided scale development and construct validation
#'
#' `nomologR` coordinates established psychometric and structural-equation
#' modeling tools while adding evidence-guided diagnostics, transparent
#' decision logging, and teaching-oriented interpretation.
#'
#' The package follows a measurement-first philosophy: understand the item set
#' and measurement model before interpreting a theory-specified structural
#' network. Numerical reference values are prompts for investigation rather than
#' universal deletion or validity rules.
#'
#' `print()` shows a result's main evidence and any flags and ends with a
#' pointer to where to look next; `summary()` shows the full evidence, with the
#' reason for every flag. Either printout takes `digits` for the decimals of
#' the statistics it shows; see [printing].
#'
#' @section Workflow:
#' Start with `vignette("nomologR")`, which introduces the package and suggests
#' an order for the articles. [nomo_run()] is the guided entry point: it
#' runs the stages in order, pauses at each consequential decision for the
#' researcher to make, and logs every design choice. Each stage can also be run
#' on its own:
#'
#' 1. Item and data audit: [nomo_screen()].
#' 2. Dimensionality and exploratory structure: [nomo_factors()], then
#'    [nomo_efa()]. [nomo_stability()] shows how often both results come back
#'    when the cases are resampled. Article: `vignette("exploratory-workflow")`.
#' 3. Confirmatory measurement model: [nomo_model()] writes the model and
#'    [nomo_cfa()] fits it. [nomo_split()] holds out validation cases and
#'    [nomo_compare()] compares rival models. [nomo_esem()] checks the model
#'    against cross-loadings, [nomo_missing()] against the missing-data
#'    strategy, and [nomo_method_variance()] against a method marker.
#'    [nomo_power_rmsea()] and [nomo_power_simulate()] plan the sample size,
#'    [nomo_fit_cutoffs()] simulates fit cutoffs for the fitted model, and
#'    [nomo_bayes_cfa()] refits it as a Bayesian model under several priors.
#'    Article: `vignette("measurement-model-evidence")`.
#' 4. Reliability and construct-validity evidence: [nomo_reliability()],
#'    [nomo_validity()], [nomo_hierarchical()] for bifactor and higher-order
#'    models, and [nomo_retest()]. Articles:
#'    `vignette("measurement-model-evidence")` and
#'    `vignette("hierarchical-models")`.
#' 5. Measurement invariance: [nomo_invariance()] across groups and
#'    [nomo_invariance_longitudinal()] across occasions, with [nomo_partial()]
#'    for releases the researcher specifies. Article:
#'    `vignette("measurement-invariance")`.
#' 6. Scoring: [nomo_scores()]. Article: `vignette("scoring")`.
#' 7. Theory-specified nomological network: [nomo_hypotheses()] records the
#'    predictions made with [positive()], [negative()], and [negligible()],
#'    and [nomo_network()] evaluates them; [nomo_single_indicator()] models a
#'    composite as one indicator. Article: `vignette("nomological-network")`.
#'
#' [nomo_table()] returns the tables of an analysis result, and
#' [nomo_apa_table()] formats APA tables for the results that have them.
#' [nomo_revise()] revises a guided run, [nomo_report()] archives it, and
#' [nomo_methods()] lists the methods a result used with their literature.
#' [nomo_defaults()] holds the review references the analyses read.
#'
#' More articles: `vignette("guided-workflow")` and
#' `vignette("reproducible-report")` cover the guided run and its report,
#' `vignette("content-review")` starts from a `contentvalidR` review,
#' `vignette("research-basis")` places each method in its literature, and
#' `vignette("teaching")` suggests uses in a course.
#'
#' @section Stability and deprecation:
#' From version 1.0.0, the public interface changes only after a deprecation
#' period. Code written against one release keeps working in the next.
#'
#' **What is covered.** The interface is:
#'
#' * the exported functions;
#' * their documented arguments and defaults;
#' * the documented fields of the objects they return;
#' * the `type` values [nomo_table()] accepts;
#' * the columns of decision logs. Each analysis's decision log has the
#'   columns `stage`, `object`, `metric`, `value`, `reference`, `severity`,
#'   `observation`, `recommendation`, `decision`, and `rationale`, which
#'   **Decision logs** below defines; the guided workflow keeps its own log,
#'   described in [nomo_run()].
#'
#' Functions reached only with `:::`, undocumented fields, the wording of
#' decision-log rows, and the layout of rendered reports are not covered.
#' Names and values that differ from one table to another are covered as they
#' stand; **Conventions in returned tables** below sets them out.
#'
#' **Deprecation before removal.** A breaking change is deprecated for at least
#' one minor release before it takes effect. Breaking changes include removing
#' or renaming any part of the interface, or changing a default in a way that
#' changes results. While deprecated, the function or argument keeps working,
#' warns once per session naming its replacement, and is listed in NEWS.
#'
#' **What is not breaking.** Any release may add new functions, new arguments
#' whose defaults leave results unchanged, new fields in returned objects, or
#' new decision-log rows. Address fields by name, not position.
#'
#' **APA formatting.** The `type` values of [nomo_apa_table()] and the structure
#' of the object it returns are covered. The formatting of a table, meaning its
#' headings, number formats, and notes, may still be corrected where it departs
#' from APA style, with the correction described in NEWS.
#'
#' **Experimental.** Five functions, and one strategy of a sixth, are
#' experimental. They may change during 1.x without a deprecation period, with
#' each change described in NEWS:
#'
#' * [nomo_stability()]. Its arguments and output may change as it is tried on
#'   more kinds of data.
#' * [nomo_method_variance()]. Its output may be reorganized as the marker
#'   technique is extended beyond continuous indicators.
#' * [nomo_bayes_cfa()]. Its priors and output may change as it is tested on
#'   small samples and extended to structural models.
#' * [nomo_fit_cutoffs()]. Its arguments and output may change as it is
#'   extended beyond continuous items.
#' * [nomo_power_simulate()]. The metric of its estimates and its summaries may
#'   be refined as it is extended beyond complete continuous data.
#' * `"mi"`, multiple imputation, in [nomo_missing()]. Its settings, pooling, and
#'   output may change as it is tried on more kinds of data. The other strategies
#'   are not experimental.
#'
#' **The contentvalidR handoff.** The exchange object is versioned by its
#' producer. Within a schema version, fields are only added, and nomologR
#' ignores fields it does not know. Anything else is a new schema version,
#' agreed with `contentvalidR`. nomologR refuses a schema version it does not
#' read, naming both package versions.
#'
#' @section Progress bars:
#' A few analyses repeat a slow step many times and can run for minutes on
#' real data. While they run, they show a progress bar with the steps done and
#' an estimate of the time left: the null data sets of the parallel analysis
#' in [nomo_factors()], the replications of [nomo_power_simulate()], the
#' samples of [nomo_fit_cutoffs()], the prior sets of [nomo_bayes_cfa()], the
#' bootstrap resamples of [nomo_stability()], [nomo_reliability()], and
#' [nomo_validity()] when they
#' are analyzed in this session rather than on workers, the levels fitted by
#' [nomo_invariance()]
#' and [nomo_invariance_longitudinal()], the refits of [nomo_missing()] and the
#' imputations and fits of its multiple imputation, the models of
#' [nomo_method_variance()], and the sensitivity refits of a [nomo_network()]
#' with single indicators. The guided workflow, [nomo_run()], shows the same
#' bars when it reaches those analyses.
#'
#' The bars are drawn by the `cli` package, and only in a console that can
#' redraw a line in place, as [cli::is_dynamic_tty()] reports, such as the
#' RStudio console or a terminal. They are not drawn while `knitr` renders a
#' document, such as a vignette or the report from [nomo_report()], or when
#' output goes to a file, as under `R CMD check`, so they do not appear in
#' rendered documents, check logs, or test snapshots. A bar moves on when a
#' step ends. Over steps that can each take minutes, such as the levels of an
#' invariance sequence or the null data sets of a parallel analysis with
#' polychoric correlations, it is drawn as soon as the analysis starts. Over
#' many short steps, such as the replications of a simulation, it appears only
#' once the analysis has run for a second or two, so a quick run shows none.
#' The bar is cleared when the analysis ends.
#'
#' A bar is a message, so [suppressMessages()] hides it. Code that handles
#' messages itself sees a bar too: [withCallingHandlers()] sees each redraw as
#' a message, and with [tryCatch()] the first draw ends the analysis. Set
#' `options(nomologR.progress = FALSE)` there.
#'
#' A bar changes nothing that an analysis computes or returns, and it draws no
#' random numbers, so a seeded analysis gives the same result with a bar or
#' without one. `options(nomologR.progress = FALSE)` turns every bar off.
#' `cli`'s own options, such as `cli.progress_show_after`, set how soon a bar
#' appears.
#'
#' @section Conventions in returned tables:
#' A few names and values differ from one table to another. They are part of
#' the interface described above and are kept as they are, so they are set
#' out here.
#'
#' **Proportions and percentages.** A column named `pct_*` holds a proportion
#' between 0 and 1, not a percentage, although printed output shows it as a
#' percentage: `pct_missing` in the `item_summary` and `case_summary` of
#' [nomo_screen()] and in the `variables` table of [nomo_missing()],
#' `pct_incomplete` in the `pattern` table of [nomo_missing()], and
#' `pct_dropped` in the `sample_summary` of [nomo_cfa()]. Columns named
#' `*_prop` or `proportion_*` are proportions too. The one percentage is
#' `percent_unique` in the `item_summary` of [nomo_screen()], the number of
#' distinct responses as a percentage (0 to 100) of the observed responses,
#' which is the scale of the near-zero-variance rule. Its reference in
#' [nomo_defaults()], `nzv_percent_unique_reference`, is a percentage as well.
#'
#' **Flags.** A stored flag uses one of three vocabularies:
#'
#' * Loading tables. `attention` in the `item_summary` of [nomo_efa()] and in
#'   the `standardized_loadings` of [nomo_cfa()] and [nomo_validity()] is
#'   `"KEEP"`, `"REVIEW"`, or `"STRONG REVIEW"`.
#' * The item review of [summary.nomo_screen()]. `attention` is `"none"`,
#'   `"review"`, or `"concern"`.
#' * Decision logs and other evidence. `severity` in each analysis's decision
#'   log and in the `heywood` table of [nomo_cfa()], and the `attention`,
#'   `measurement_attention`, and `signal` columns of the other evidence
#'   tables, are `"info"`, `"review"`, or `"concern"`. An evidence table may
#'   also mark a value that could not be computed as `"unavailable"`, as the
#'   `fit_evidence` of [nomo_cfa()] does.
#'
#' The three describe the same levels. Printed output, plots, and reports show
#' them in one wording: no flag for `"KEEP"`, `"none"`, and `"info"`; "review"
#' for `"REVIEW"` and `"review"`; "concern" for `"STRONG REVIEW"` and
#' `"concern"`; and "not computed" for `"unavailable"`. The stored values do
#' not change, so code that filters a table uses that table's own values.
#' **Status words shared with contentvalidR** below relates these words to
#' that package's.
#'
#' **p values and fit indices.** A *p* value is named `p_value`, or
#' `<model>_p_value` where a table holds one for each model. Three kinds of
#' table differ:
#'
#' * `lavaan`'s parameter tables, `parameter_estimates` and
#'   `standardized_solution`, keep `lavaan`'s name, `pvalue`.
#' * The `models` tables of [nomo_esem()], [nomo_method_variance()], and
#'   [nomo_compare()], and the `fit_evidence` of [nomo_invariance()] and
#'   [nomo_network()], name the fit indices they hold as
#'   [lavaan::fitMeasures()] does: `chisq`, `df`, `pvalue`, `cfi`, `tli`,
#'   `rmsea`, `srmr`, `aic`, and `bic`. In [nomo_invariance()], the
#'   likelihood-ratio test against the level before is `lrt_chisq`, `lrt_df`,
#'   and `lrt_p`.
#' * The `fit_evidence` of [nomo_cfa()] is long, one row per index named in
#'   `metric`. It and the `fit` table of [nomo_missing()] spell the indices
#'   `chi_square`, `df`, `p_value`, `CFI`, `TLI`, `RMSEA`, and `SRMR`.
#'
#' The **Fit tables** section of [nomo_table()] names the index columns of
#' each fit table.
#'
#' @section Decision logs:
#' Most analyses return a `decision_log`, one row per check, event, or
#' recorded choice, which `nomo_table(x, "decision_log")` also returns. A
#' guided run gathers its components' logs in `nomo_table(run,
#' "component_log")`, with the columns `pipeline_component` and
#' `pipeline_scope` in front. The columns are:
#'
#' * `stage`: the analysis that wrote the row, such as `"screen"`, `"cfa"`,
#'   or `"validity"`.
#' * `object`: what the row is about: an item, a construct, a pair of
#'   constructs, or a part of the analysis, such as `"model"` or `"sample"`.
#' * `metric`: a short name for what was checked, such as `"kmo"` or
#'   `"corrected_item_rest"`.
#' * `value`: the number checked, or `NA` when the row records an event
#'   without one.
#' * `reference`: what `value` is read against, as text. Its form differs
#'   from one analysis to another. For example, it is a configured review
#'   reference from [nomo_defaults()] with its value, as in "configured review
#'   reference = .50" in the AVE rows of [nomo_validity()]; a standard stated
#'   in prose, as in [nomo_cfa()]; the literature the row follows; the engine
#'   function that computed the value; or the groups, levels, or setting the
#'   row compares, as in [nomo_invariance()]. It is context to read, not a
#'   number to compare with.
#' * `severity`: `"info"`, `"review"`, or `"concern"`. A review or a concern
#'   asks for a second look; no row deletes an item or changes a model.
#' * `observation`: what was found, in a sentence.
#' * `recommendation`: what to examine next, written by the package.
#' * `decision`: empty (`""`) unless the row records a decision. In these
#'   logs only [nomo_compare()] writes one, "no model selected
#'   automatically". A researcher's decisions in a guided run are recorded in
#'   the log of [nomo_run()].
#' * `rationale`: in [nomo_reliability()], [nomo_validity()], and
#'   [nomo_compare()], why the row's guidance holds, written by the package;
#'   empty in the other analyses. The row of [nomo_compare()] that records
#'   the comparison is the exception: its `rationale` is the researcher's, as
#'   given to that function's `rationale` argument. The rationale of a release
#'   from [nomo_partial()] is quoted in the `recommendation` of the row
#'   [nomo_invariance()] writes for that release.
#'
#' @section Status words shared with contentvalidR:
#' `nomologR` and `contentvalidR`, which reviews item content before the
#' analyses here, show status in words that correspond, so an item can be
#' followed from one package to the other:
#'
#' | `contentvalidR` | `nomologR` |
#' |---|---|
#' | Supported | no flag |
#' | Review | review |
#' | (no counterpart) | concern |
#' | Insufficient data | not computed |
#' | Descriptive only | note |
#'
#' In both, "review" means look at the item again, never delete it.
#'
#' The field `recommendation` means different things in the two packages. In
#' a `nomologR` decision log it is prose advice about what to examine next; in
#' `contentvalidR`'s results and handoff it is a decision word.
#'
"_PACKAGE"
