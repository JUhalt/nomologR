# Changelog

## nomologR (development version)

- The handoff reader is tested against contentvalidR 1.4.0, whose Delphi
  can reach consensus against an item. Such an item is held back, and
  the decision log gives the recommendation as contentvalidR words it.
  The reader did not change.
- [`print()`](https://rdrr.io/r/base/print.html) and
  [`summary()`](https://rdrr.io/r/base/summary.html) of a
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  result say when the correlation matrix was smoothed, or was nearly
  singular and used as it is. Only the decision log said so before.
- For a nearly singular matrix, the error of
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  and
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  calls it that, not “not positive definite”, and says what
  `smooth = TRUE` does with it.

### No HTMT for items that were never answered together ([\#207](https://github.com/JUhalt/nomologR/issues/207))

- With planned missing data, two items can have no case in common. Their
  correlation is unknown, but `lavaan` fills one in: 0 under pairwise
  deletion, and 0 or another arbitrary value under full information.
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
  used it. HTMT2 could then be 0.00 for two constructs with such items,
  and was called evidence of separation, or infinite when both items
  were in the same construct. In other cases it rested on a made-up
  correlation without showing it. Such a pair of constructs now has no
  HTMT2 or HTMT. The output names the items, and the pair’s flag in
  [`summary()`](https://rdrr.io/r/base/summary.html) and
  [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
  rests on the latent correlation.
- In such a design the other pairs of constructs could be wrong too.
  Under full information the made-up correlation changed the rest, and
  with strong loadings HTMT2 and HTMT came out too low, by about .05 in
  simulated data, which could hide a pair above the reference. Each of
  these pairs is now computed from the items of its own two constructs.
  **If you used
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
  with a planned-missing design, run it again.** When every two items
  have cases in common, nothing changes.
- The output also says when the latent correlation is no safe
  substitute: the CFA used pairwise deletion, in which `lavaan` takes
  the unknown correlation as 0 too, or no one answered items of both
  constructs. In the second case
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
  gives no latent correlation, also for a construct with one item and
  with `htmt = "none"`, where it had shown `lavaan`’s .00 as evidence of
  separation.
- The separation count of
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
  and
  [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
  says when a pair has no evidence at all, as in “none (2 of 3 pairs
  evaluated)”. It had counted such a pair as not flagged.
- Bootstrap intervals leave the pairs without a value out, and a
  resample no longer fails because of them. Before, such a design got no
  intervals at all.
- An infinite HTMT2, which a correlation of exactly zero within a
  construct gives, was marked a concern in `x$discriminant`, but
  [`print()`](https://rdrr.io/r/base/print.html),
  [`summary()`](https://rdrr.io/r/base/summary.html), and
  [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
  took the pair’s flag from HTMT and could say “Separation flags: none”.
  It is now a concern in all of them, and they show it. So do the plot,
  the APA table, the report, and
  [`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md),
  and the output says why it is infinite. An undefined HTMT2, zero
  divided by zero, is flagged as well. A correlation that is zero up to
  rounding now counts as zero, as it did in the bootstrap. Before, it
  gave an HTMT2 in the thousands.
- The discriminant plot keeps its pairs in order when only some have an
  interval.

### Multiple imputation in `nomo_missing()` ([\#195](https://github.com/JUhalt/nomologR/issues/195))

- `strategies` may now name `"mi"` (experimental) for a `nomo_cfa`.
  `mice` imputes the items, `lavaan.mi` fits the model to each imputed
  data set, and the estimates are pooled by Rubin’s rules and compared
  with the other strategies’. Nothing changes unless `"mi"` is asked
  for.
- Continuous items are imputed by normal theory and the test is pooled
  with D4. A model fitted with MLR is refitted with MLM. Ordered items
  are imputed as categories and keep their estimator. Their test is
  pooled with D2, and the output says that it, and the CFI, TLI, and
  RMSEA computed from it, may make fit look better or worse than it is.
  With continuous items, it says that RMSEA can look too good.
- `imputations` sets the number of imputed data sets. By default a pilot
  of 20 and von Hippel’s (2020) rule set it. `auxiliary` names columns
  that inform the imputations without entering the model, and `seed`
  makes a run repeatable.
- `mice` runs 50 iterations for continuous items and 20 for ordered
  ones. Its default of 5 is too few when a whole scale is missing for
  the same cases.
- A new `"imputation"` table records the settings, the pilot’s fraction
  of missing information, and how many imputed data sets were left out
  because the model did not converge. `"imputation_variables"` gives the
  method for each variable and whether mice used it.
- When multiple imputation and FIML disagree, the output names what may
  be the cause: misfit of the model rather than the missing data, or
  auxiliary variables, which FIML does not use.
- `mice` and `lavaan.mi` are suggested, not required. Attach the second
  with [`library(lavaan.mi)`](https://github.com/TDJorgensen/lavaan.mi)
  first. Multiple imputation also needs lavaan 0.7-4 or later and asks
  for it; nomologR’s own minimum stays 0.6-21. A `nomo_network` is not
  supported yet.

## nomologR 1.1.0

Everything here is additive, apart from how some numbers and tables
print and one fix. New are the bootstrap stability of an exploratory
analysis, intervals for HTMT2 and HTMT, fit cutoffs simulated for your
own model, a Bayesian CFA beside the maximum likelihood one, and
progress bars. Fit indices now print with two decimals. The fix is to
`smooth = TRUE`, which could leave a singular correlation matrix as it
was. This version is on GitHub and R-universe; the version submitted to
CRAN is 1.0.1.

### How stable is an exploratory analysis? ([\#196](https://github.com/JUhalt/nomologR/issues/196))

- [`nomo_stability()`](https://juhalt.github.io/nomologR/reference/nomo_stability.md)
  (experimental) draws new samples from your cases, with replacement,
  and repeats the exploratory analysis on each. It reports how often
  each criterion suggests each number of factors, how often each item
  keeps its primary factor and its
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  marks, how often the whole structure comes back, and the bootstrap
  standard error of every loading. Each share has its Monte Carlo
  standard error.
- Resamples use the settings of the full-sample
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  and
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  results. The null eigenvalues of parallel analysis are computed once,
  from the full sample. Criteria that simulate their own data, such as
  NEST, are not repeated.
- A share is not the chance that a new sample would agree. Resamples
  repeat cases, so parallel analysis and the empirical Kaiser criterion
  tend to suggest more factors in them than in new samples, and MAP
  fewer. The output says so, and the help page gives the size of the
  difference in simulated data.
- Shares for items and structure come from each resample’s own rotation,
  with its factors matched to the full sample’s. Standard errors come
  from a rotation toward the full-sample loadings, which would make the
  shares look too good. For an item that loads on more than one factor,
  they are somewhat too small.
- Resamples that fail are counted with the reason. Improper (Heywood)
  solutions are counted and kept. With `smooth = TRUE` in
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md),
  a resample whose correlation matrix is not positive definite is
  smoothed, counted, and kept; one that is only nearly singular is used
  as it is. No share is called stable, and no item is removed.
- The same seed gives the same result on one process or several
  (`workers`), and with any
  [`RNGkind()`](https://rdrr.io/r/base/Random.html).
- `GPArotation` and `parallel` are now imported. `psych` already needed
  both, so nothing new is installed.

### Bootstrap intervals for HTMT2 and HTMT ([\#203](https://github.com/JUhalt/nomologR/issues/203))

- `nomo_validity(ci = "bootstrap")` gives each HTMT2 and HTMT value a
  percentile interval from resampled cases. `ci`, `ci_level`, `ci_boot`,
  `ci_seed`, and `ci_ncpus` have the names, defaults, and meaning they
  have in
  [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md).
  Intervals are off by default, and a call without them gives the
  results it gave before.
- **The estimate still decides a pair’s flag.** The interval is shown
  beside it, with a sentence that says whether its upper limit is below
  the review reference.
- [`print()`](https://rdrr.io/r/base/print.html),
  [`summary()`](https://rdrr.io/r/base/summary.html),
  [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md),
  [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md),
  the report, and the discriminant plot show the intervals when they
  were requested. `nomo_table(x, "ci_status")`, a new type, describes
  how they were made.
- An `htmt_reference` you set prints as you wrote it, up to four
  decimals, and a ratio or upper limit near it shows the decimals that
  tell the two apart, in the report too. A reference of .545 used to
  print as 0.55.
- Resamples that fail are counted and explained. An interval is given
  only when at least half of them gave a value. A resample in which
  HTMT2 is infinite, because a correlation within a construct is zero,
  counts as the largest value, so an upper limit can be infinite. Where
  HTMT is not computed, as with several groups, `ci_status` says why
  there is no interval either. A model fitted with clustered cases gets
  none, because resampling single cases would make the intervals too
  narrow.
- The resamples are drawn before the work is shared out, so the
  intervals are the same on any number of workers. One process shows a
  progress bar.
- [`?nomo_validity`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
  says how this differs from the test of Henseler et al. (2015), and how
  long it takes: seconds for complete continuous items, minutes with
  missing values under full information or with ordered items.
- [`nomo_methods()`](https://juhalt.github.io/nomologR/reference/nomo_methods.md)
  has an entry for these intervals, and
  [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
  announces them as it does the reliability bootstrap.
- The note of
  [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
  under bootstrap intervals, those of
  [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md)
  included, gives the smallest number of usable draws when some failed
  (“from at least 951 usable draws of 1000”). It gave only the number
  requested.
- The level of an interval has at most two decimals in headings and
  text. A level adjusted for three pairs, `1 - 0.10 / 3`, reads 96.67%,
  not 96.66667%.

### A singular correlation matrix is always smoothed ([\#205](https://github.com/JUhalt/nomologR/issues/205))

- With `smooth = TRUE`,
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  and
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  could say that they had smoothed a singular correlation matrix when it
  was unchanged, as when one item is the sum of others.
  [`psych::cor.smooth()`](https://rdrr.io/pkg/psych/man/cor.smooth.html)
  acts only when the smallest eigenvalue is not above zero, and rounding
  can leave it just above. The empirical Kaiser criterion was then not
  available. Such a matrix is now always smoothed. Matrices that were
  smoothed before give the same results, apart from rounding, and
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  no longer passes on psych’s warning about it. The decision log records
  the smoothing, as before.
- A nearly singular matrix, whose smallest eigenvalue is from 1e-10 to
  1e-08, still needs `smooth = TRUE` and is still used as it is, because
  smoothing would bring it closer to singular. The output now says that;
  it used to say that the matrix had been smoothed. `smoothed` is then
  `FALSE`.

### Fit indices have two decimals ([\#201](https://github.com/JUhalt/nomologR/issues/201))

- CFI, TLI, RMSEA, SRMR, and RMSR now print with two decimals, not
  three, in the console, plots, reports, and
  [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md),
  as most other statistics do. A *p* value keeps three, in line with APA
  style.
- A change in a fit index keeps three decimals, because changes of -.008
  and -.012 would both read “-.01”. So do the cutoffs from
  [`nomo_fit_cutoffs()`](https://juhalt.github.io/nomologR/reference/nomo_fit_cutoffs.md).
- An index that would print as its review reference still takes the
  decimals that tell them apart (a CFI of .948 beside .95), and a
  reference or an RMSEA you give prints as you wrote it, up to four
  decimals. `print(x, digits = 3)` shows three decimals in the console.
  Returned values are not rounded.
- The fit line of [`print()`](https://rdrr.io/r/base/print.html) for a
  CFA, and the fit tables of an invariance or network result, now follow
  the first of these rules too, as their flags did.

### A Bayesian CFA beside maximum likelihood ([\#192](https://github.com/JUhalt/nomologR/issues/192))

- [`nomo_bayes_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_bayes_cfa.md)
  (experimental) refits a confirmatory factor model with `blavaan` under
  three sets of priors (blavaan’s defaults, a wider set, and a narrower
  set scaled to the items) and shows the posterior estimates beside the
  maximum likelihood ones. A standardized estimate that moves by more
  than .10 between the sets is flagged, because then the data do not
  settle it.
- Each fit reports its largest R-hat, smallest effective sample size,
  and divergent transitions. A fit with an R-hat above 1.05 or any
  divergent transition is not used.
- Given
  [`nomo_hypotheses()`](https://juhalt.github.io/nomologR/reference/nomo_hypotheses.md),
  it gives the posterior probability that each predicted factor
  correlation lies in its region, under each prior set, beside the ML
  estimate and its interval. No probability is called high enough.
- It covers continuous items in one group with complete data. A model
  that the refit could not carry, such as one with parameter labels or
  constraints, or with a factor’s scale set twice, is refused with the
  reason.
- `blavaan` and `rstan` are suggested, not required; the function asks
  for them, and for lavaan 0.7-1 or later, when it is called.

### Fit cutoffs for your own model ([\#23](https://github.com/JUhalt/nomologR/issues/23))

- [`nomo_fit_cutoffs()`](https://juhalt.github.io/nomologR/reference/nomo_fit_cutoffs.md)
  (experimental) simulates what SRMR, RMSEA, and CFI look like for a
  fitted model if it is correct, and if it leaves out cross-loadings or
  residual correlations of a stated size, and gives the values that tell
  the two apart. These are the dynamic fit index cutoffs of McNeish and
  Wolf (2023). Fixed cutoffs come from a simulation of one kind of model
  and can mislead for others.
- It covers continuous items fitted by maximum likelihood to complete
  data in one group, and refuses other models with the reason. Each
  cutoff comes with its simulation error, and an index that cannot tell
  a level from a correct model at the sample size has no cutoff there.
- The levels are yardsticks for the size of misfit, not pass marks.
  [`nomo_methods()`](https://juhalt.github.io/nomologR/reference/nomo_methods.md)
  lists the method as emerging.

### Progress bars ([\#186](https://github.com/JUhalt/nomologR/issues/186))

- Analyses that repeat a slow step show a progress bar with the steps
  done and the time left: the null data sets of
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)’s
  parallel analysis, the replications of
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
  (not on workers), the levels of
  [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md)
  and
  [`nomo_invariance_longitudinal()`](https://juhalt.github.io/nomologR/reference/nomo_invariance_longitudinal.md),
  the refits of
  [`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md),
  the models of
  [`nomo_method_variance()`](https://juhalt.github.io/nomologR/reference/nomo_method_variance.md),
  and the single-indicator refits of
  [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md).
- `options(nomologR.progress = FALSE)` turns the bars off. None is drawn
  while knitr renders a document, or when output goes to a file. Results
  and the random-number stream are the same with a bar or without one.
- `cli` (3.6.6 or later) is a new import.
  [`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md)
  describes the bars.

### Tables on a narrow console ([\#198](https://github.com/JUhalt/nomologR/issues/198))

Printed tables follow the rule for a console narrower than the table
that nomologR now shares with contentvalidR. No stored value, argument,
or column of
[`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
changes.

- A table is laid out for the console’s width as it is. On a console
  narrower than 40 columns it now drops columns to fit, where it used to
  be laid out for 40 columns and wrap.
- The note on dropped columns ends by naming a call that shows every
  column, as in “Not shown for width: RMSEA, SRMR. See
  nomo_table(x,”fit”) for every column.” A dropped column that shares
  its heading with another is named after the column it follows, as in
  “95% CI for Change”.
- When nothing more can be dropped, long row names are shortened in the
  middle, keeping their start and end, and a line says so. Names are
  shortened only when that makes the table fit and no two different
  names come to look alike. A name that already repeats may still
  repeat.
- Intervals, counts such as “18/20”, percentages, and “\< .001” are
  right-aligned, as numbers are.
- A table keeps a p value’s test statistic and df beside it, and each
  table keeps the columns a reader needs to check its decision or the
  estimate it reports.

## nomologR 1.0.1

Changes since 1.0.0, made before the first CRAN submission
([\#175](https://github.com/JUhalt/nomologR/issues/175)). They fix the
findings of the audit before the interface freeze
([\#145](https://github.com/JUhalt/nomologR/issues/145)) that 1.0.0 left
open and those of a fresh audit of 1.0.0
([\#183](https://github.com/JUhalt/nomologR/issues/183)), and one raises
the minimum version of R
([\#185](https://github.com/JUhalt/nomologR/issues/185)). Every change
fits a 1.0.x patch under the stability policy in
[`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md).
No estimate changes. The analyses flag more than they did, and a few
changes correct APA formatting, as the policy allows; they are described
here.

### Requirements

- nomologR now requires R 4.5.0 or later; 1.0.0 required R 4.2 or later
  ([\#185](https://github.com/JUhalt/nomologR/issues/185)). No code
  needed the change: R 4.5.0 is now the minimum for every R package by
  the same maintainer. On an older R,
  `pak::pak("JUhalt/nomologR@v1.0.0")` installs 1.0.0 from GitHub.

### A change a script may notice

- The stub heading of the factor-correlation APA table is now `Factor`,
  and that of the construct-pair (discriminant) table is `Construct`.
  APA 7 writes column headings in the singular. Code that read
  `tab$body$Factors` or `tab$body$Constructs` should read
  `tab$body$Factor` or `tab$body$Construct`, or `tab$body[[tab$stub]]`
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
- A negative number in an APA table is written with the minus sign
  (U+2212), not the hyphen
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). Code that
  reads a cell of `tab$body` as a number should replace the minus sign
  first, `sub("\u2212", "-", cell)`, or read the value from the result
  or from
  [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md),
  which keep the hyphen.
- A `guidance` list with a name that is not a setting of
  [`nomo_defaults()`](https://juhalt.github.io/nomologR/reference/nomo_defaults.md)
  is now an error that names it
  ([\#183](https://github.com/JUhalt/nomologR/issues/183)). Before, the
  name was ignored.

### APA tables ([\#145](https://github.com/JUhalt/nomologR/issues/145))

- APA tables write standardized loadings and standardized path
  coefficients without the leading zero, as APA’s own sample tables do:
  `.82`, not `0.82`. The predicted region beside a standardized path
  follows the same rule. A standardized value of 1 or more keeps its
  integer digit (`1.04`). Unstandardized estimates, TLI, RMSEA, SRMR,
  and HTMT keep the zero. Console output is unchanged. `contentvalidR`
  follows the same rules.
- A *p* cell in an APA table reads `<.001` or `>.999`, without a space,
  as APA writes them in tables. Table notes, running text, and console
  output keep “p \< .001”.
- Knitted to HTML, an APA table is written as an HTML table with its own
  style sheet. It has APA’s rules in any HTML document and theme: one
  above the table, one beneath the column headings, one below it, and
  none between rows. Before, an `html_document` drew a rule above every
  row. The manuscript tables of the HTML report use the same table and
  style sheet. Markdown, GitHub, and EPUB targets keep the Markdown
  table.
- Tables printed in one R Markdown chunk stay apart when knitted to
  Word, PDF, or Markdown. Before, the number of a table ran into the
  last note of the table before it.
- The package ships a Word reference document,
  `system.file("rmarkdown", "nomo-apa-reference.docx", package = "nomologR")`.
  It is pandoc’s default, except that its table style draws APA’s three
  rules. A Word report from
  [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
  uses it.
  [`?nomo_apa_table`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
  shows how to name it as `reference_docx` in your own Word document.
- A negative number in a cell or a note takes the minus sign (U+2212),
  as APA sets it: only a hyphen that starts a number changes, so
  “Tucker-Lewis” and a range such as “1-2” keep theirs, and the stub and
  the names of groups, in a column or a note, are left as written. HTML
  and Word keep the character, and a PDF gets it as TeX math.
  [`print()`](https://rdrr.io/r/base/print.html) shows a hyphen where
  the character cannot be shown: in a locale that is not UTF-8, and in a
  document knitted to PDF. Console printouts of the results, decision
  logs, and
  [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
  keep the hyphen. `contentvalidR` 1.0.1 also writes negative numbers
  with the minus sign.
- The names you give to groups, items, factors, occasions, and
  hypotheses, and the `interval` of
  [`nomo_retest()`](https://juhalt.github.io/nomologR/reference/nomo_retest.md),
  are shown as written, in print and in every knitted format, when they
  hold Markdown, HTML, or TeX characters
  ([\#187](https://github.com/JUhalt/nomologR/issues/187)). Before, a
  group named “*star*” lost its asterisks, and in Word and PDF “**tag**”
  lost its tags and “A–3” its hyphens.

### Printed output ([\#145](https://github.com/JUhalt/nomologR/issues/145))

- **Cases in reliability, validity, and hierarchical printouts.**
  [`print()`](https://rdrr.io/r/base/print.html) and
  [`summary()`](https://rdrr.io/r/base/summary.html) of
  [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md),
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md),
  and
  [`nomo_hierarchical()`](https://juhalt.github.io/nomologR/reference/nomo_hierarchical.md)
  results now give the cases the model analyzed, as the CFA’s do:
  “Cases: 473 of 500 used”, or “Cases: 500” when every row was used. The
  counts come from the fitted lavaan model and are summed over groups.
  The summaries hold them as `n_used` and `data_n`.
  [`print()`](https://rdrr.io/r/base/print.html) of a
  [`nomo_split()`](https://juhalt.github.io/nomologR/reference/nomo_split.md)
  result says “Cases” where it said “Rows”.
- **One name for reference values.** Printed text, summaries, plots, and
  decision logs now call the value a flag is read against a review
  reference, as the item, loading, and AVE flags already did. Before,
  the CFA’s fit flags read “the teaching reference of .950”, and their
  explanations and decision-log references said “configured teaching
  reference”. The EFA, factor retention, and the item audit used
  “teaching reference”, “teaching review reference”, or “teaching
  prompt” for some rows. A reference now follows its sentence without
  “of”: “is below the review reference .950”. The CFA and network
  summaries both say “References are review values, not cutoffs.” The
  help pages, the articles, and the method registry use the same term.
  Option names are unchanged.
- **`digits` in every [`print()`](https://rdrr.io/r/base/print.html).**
  Every print method, for a result or for its summary, takes
  `digits = NULL`. `NULL` prints as before. A number gives every
  statistic shown that many decimals, interval bounds included. Some
  things keep their own format: *p* values, degrees of freedom,
  significance levels and power targets, counts, and percentages.
  References and values you gave can take more decimals but never fewer.
  These include a review reference, a requested validation proportion, a
  reliability given to
  [`nomo_single_indicator()`](https://juhalt.github.io/nomologR/reference/nomo_single_indicator.md),
  and a bound of a predicted region. So a CFI reference of .95 never
  prints as “1.0”. A value flagged against its reference still shows the
  decimals that tell them apart, and a value equal to its reference
  prints as the reference does. Text written when the analysis ran, such
  as a flag’s explanation, keeps its decimals. Before, only
  `nomo_scores`, `nomo_hierarchical`, and `nomo_missing` objects took
  `digits`, and every other method ignored it without a word. For a
  `nomo_missing` object, `digits` now also sets the differences in
  standard errors and the covariance coverage, not only the estimates.
  Five printouts have no statistic to round and say so in a message: a
  `nomo_model`, a `nomo_partial`, a `nomo_apa_table`,
  [`print()`](https://rdrr.io/r/base/print.html) of a `nomo_screen`, and
  the summary of a `nomo_run`.
  [`?printing`](https://juhalt.github.io/nomologR/reference/printing.md)
  sets out the rule.
- **Plurals.** The report’s content-review paragraph writes “Declared
  reverse-keyed item: EF2” or “items” by the count, where it wrote
  “item(s)”. The guided run’s keying row and the item audit’s keying row
  do the same.

### Plots ([\#145](https://github.com/JUhalt/nomologR/issues/145))

- `plot(x, type = "fit")` now draws global fit the same way for
  [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md),
  [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md),
  and
  [`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md).
  Each index has its own panel and scale, and the strip names the
  direction that favors fit. The only axis label is 1 for CFI and TLI
  and 0 for RMSEA and SRMR. Each model is a row. The review reference is
  a dashed line. Each value is printed above its point in its own
  format, and the line is hidden behind its digits. A value beyond its
  reference is flagged with the package’s status shapes, and the
  comparison plot now flags values too.
- The three global-fit plots name the review references and the versions
  of CFI, TLI, and RMSEA in the same words in their captions. The
  comparison plot now names robust or scaled versions. The network plot
  no longer names a chi-square it does not show. With a validation
  sample, the network fit plot says its values are from the calibration
  sample.
- [`summary()`](https://rdrr.io/r/base/summary.html) of a
  [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
  result now states the fit references below the fit lines, as
  [`summary()`](https://rdrr.io/r/base/summary.html) of a
  [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
  fit does. A value that would print the same as its reference shows the
  extra decimals that tell them apart. The summary object gains a
  `fit_reference` field.
- Plot subtitles and captions are sentences and end with a period in
  every plot. Titles take none. The EFA residual and MAP subtitles are
  now sentences instead of facts joined by ” \| “. The parallel-analysis
  retention subtitle no longer begins with a numeral.

### Help pages and literature ([\#145](https://github.com/JUhalt/nomologR/issues/145))

- Help pages now cite every work that
  [`nomo_methods()`](https://juhalt.github.io/nomologR/reference/nomo_methods.md)
  cites for the methods their function implements: Kaiser (1970), Flora
  and Curran (2004), and Rhemtulla et al. (2012) in
  [`?nomo_factors`](https://juhalt.github.io/nomologR/reference/nomo_factors.md);
  Schuirmann (1987) in
  [`?nomo_hypotheses`](https://juhalt.github.io/nomologR/reference/nomo_hypotheses.md);
  Bollen (1989), Enders and Bandalos (2001), and Schafer and
  Graham (2002) in
  [`?nomo_cfa`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md);
  Meredith (1993) in
  [`?nomo_invariance_longitudinal`](https://juhalt.github.io/nomologR/reference/nomo_invariance_longitudinal.md);
  Bonifay et al. (2017) and Murray and Johnson
  2013. in
        [`?nomo_model`](https://juhalt.github.io/nomologR/reference/nomo_model.md);
        Spearman (1904), Hayduk (1987), Williams and Hazer (1986),
        Bagozzi and Heatherton (1994), DeShon (1998), and Fokkema and
        Greiff
  2014. in
        [`?nomo_network`](https://juhalt.github.io/nomologR/reference/nomo_network.md);
        Clark and Watson (2019) and Wicherts et al. (2016) in
        [`?nomo_run`](https://juhalt.github.io/nomologR/reference/nomo_run.md);
        Grice (2001) in
        [`?nomo_hierarchical`](https://juhalt.github.io/nomologR/reference/nomo_hierarchical.md);
        and Flake and Fried
  2015. and Wicherts et al. (2016) in a new references section of
        [`?nomo_report`](https://juhalt.github.io/nomologR/reference/nomo_report.md).
        A test now holds each help page to the registry.
- Each reference for factor score estimates is credited to the work that
  states it, checked against the book. Gorsuch (1983, p. 260) judged
  estimates that correlate about .80 with their factors adequate for
  most scientific purposes. The .90 for scores that substitute for the
  factors is Grice’s (2001), and the .70 for competing sets of scores
  Rodriguez et al.’s (2016); both attribute theirs to Gorsuch, whose
  text does not give them. 1.0.0 credited all three to him. No flag
  changes: determinacy and score validity are still flagged at .90.

### What the analyses now say ([\#183](https://github.com/JUhalt/nomologR/issues/183))

The audit of 1.0.0 used the package on real, messy data. These changes
add review and concern rows, printed lines, and messages where an
analysis said nothing before. No estimate changes.

- **Partial guidance lists.** Every function that takes `guidance`
  completes a list that holds only the settings to change from
  [`nomo_defaults()`](https://juhalt.github.io/nomologR/reference/nomo_defaults.md),
  `fit_reference` included. Before,
  [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)
  dropped flags and
  [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md)
  lost its model-strain check with such a list; only
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  completed it.
- **Screening.** Without `scale_range`,
  [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)
  names values set apart from an item’s other responses, with their
  counts. A common missing-value code (-9, -99, -999, -9999, 99,
  999, 9999) is a concern; another isolated value is a review when it
  holds at most 5% of the item’s responses. Values that a column’s
  labels declare missing are a concern. Nothing is recoded.
- **Redundant items.** Item pairs that correlate at .90 or more in
  absolute value are a review, and pairs at .99 or more, or with the
  same responses in every row, a concern, when at least 30 cases answer
  both items.
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  and
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  name such pairs, or the items that carry the smallest eigenvalue, when
  the correlation matrix is not positive definite.
- **Columns that are not items.** With `items = NULL`,
  [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)
  and
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  print “(all columns)” and name columns that look like identifiers,
  demographics, or grouping variables. A pooled screen with many
  negative or near-zero inter-item correlations suggests giving
  `scales`, `reverse`, and `scale_range`.
- **Screening printout.** Skipped correlations for category items are a
  review line, the item flags are shown as the summary counts them, and
  the suggestion to declare scales comes before the status lines.
- **Improper solutions.**
  [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
  and
  [`nomo_esem()`](https://juhalt.github.io/nomologR/reference/nomo_esem.md)
  flag a latent or residual covariance matrix that is not positive
  definite, and
  [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
  flags a model fitted to fewer cases than free parameters.
  [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md)
  and
  [`nomo_invariance_longitudinal()`](https://juhalt.github.io/nomologR/reference/nomo_invariance_longitudinal.md)
  make the same check on each converged level, group by group, and name
  the level and the group.
- **Few categories.**
  [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
  and
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  flag numeric indicators with four or fewer observed categories that
  are fitted as continuous, and give the remedy.
- **Ordered columns in ESEM.**
  [`nomo_esem()`](https://juhalt.github.io/nomologR/reference/nomo_esem.md)
  records indicators stored as ordered factors and the estimator
  `lavaan` used, and logs them. `lavaan` fitted such columns as
  categorical before too; the result did not say so.
- **Loading signs and reverse keying.**
  [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
  flags loadings that run against most of their factor’s, and
  [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md),
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md),
  and
  [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
  say so.
  [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
  judges items declared reverse-keyed against the items of their factor
  that are not declared, and its recommendation gives the recode for the
  declared response scale.
  [`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md)
  names the items against most of a factor’s loadings, the rule the CFA
  uses, where it named the items against the strongest loading.
- **Named fit flags.** CFA fit flags and out-of-range reliabilities name
  the index or coefficient and its value.
- **Configural fit in invariance.**
  [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md)
  and
  [`nomo_invariance_longitudinal()`](https://juhalt.github.io/nomologR/reference/nomo_invariance_longitudinal.md)
  read the configural model against `guidance$fit_reference`: a
  `configural_fit` review row and a line under Flagged.
- **A new lavaan warning.** With ordered indicators, lavaan 0.7-4 warns
  at each level with constrained thresholds that robust fit measures are
  not available.
  [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md)
  and
  [`nomo_invariance_longitudinal()`](https://juhalt.github.io/nomologR/reference/nomo_invariance_longitudinal.md)
  record a warning raised with a level’s fit measures in
  `engine_warnings`, with the level’s other warnings, where it was
  printed once per level. The fit evidence already used one version of
  each measure at every level.
- **Power.**
  [`nomo_power_rmsea()`](https://juhalt.github.io/nomologR/reference/nomo_power_rmsea.md)
  keeps the model’s free parameters as `n_parameters` and flags a
  smallest N under five cases per free parameter, as a prompt to
  simulate (Wolf et al., 2013).
- **Network.** [`print()`](https://rdrr.io/r/base/print.html) and
  [`summary()`](https://rdrr.io/r/base/summary.html) of a
  [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
  result add a line under the hypothesis table when relations were fixed
  to zero.
- **Factor retention.** When EKC, NEST, Hull, comparison data, or
  Bartlett’s test is skipped for missing data, the reason gives the way
  out: `missing = "complete"`, on the number of complete cases it names.
- **Expectations.** [`print()`](https://rdrr.io/r/base/print.html) of
  [`positive()`](https://juhalt.github.io/nomologR/reference/nomo_expectations.md),
  [`negative()`](https://juhalt.github.io/nomologR/reference/nomo_expectations.md),
  and
  [`negligible()`](https://juhalt.github.io/nomologR/reference/nomo_expectations.md)
  gives the prediction, its region in words, the scale, the origin, and
  whether it can be confirmed.

### Speed and long runs ([\#183](https://github.com/JUhalt/nomologR/issues/183))

- [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md)
  and
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
  reuse the fit measures a
  [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
  result stores.
  [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md)
  computes each level’s fit measures once.
  [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md),
  its APA fit table,
  [`nomo_esem()`](https://juhalt.github.io/nomologR/reference/nomo_esem.md),
  and
  [`nomo_method_variance()`](https://juhalt.github.io/nomologR/reference/nomo_method_variance.md)
  ask `lavaan` only for the measures they read. With FIML, the full set
  took most of the time. Results are those of 1.0.0, and tests hold them
  to it, ULS fits included.
- A report is written faster: the text of a report is escaped a vector
  at a time.
- [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  says, before a parallel analysis with polychoric or mixed
  correlations, how many null data sets it will compute and that a
  smaller `n_iter` shortens it.
  [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
  says when each long step starts. These are messages, which
  [`suppressMessages()`](https://rdrr.io/r/base/message.html) silences.

### Help pages, articles, and README ([\#183](https://github.com/JUhalt/nomologR/issues/183))

- [`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md)
  is listed in
  [`help(package = "nomologR")`](https://juhalt.github.io/nomologR/reference)
  and on the reference index. It gains a Workflow section that lists the
  functions by stage and a Decision logs section that defines the log’s
  ten columns.
- Every exported function’s page names the others of its stage under See
  Also.
- [`?nomo_defaults`](https://juhalt.github.io/nomologR/reference/nomo_defaults.md)
  lists each setting with its default, its unit, and the function and
  flag it controls.
- [`?nomo_efa`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  and
  [`?nomo_cfa`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
  state the KEEP, REVIEW, and STRONG REVIEW rules.
  [`?nomo_screen`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)
  lists the `item_type` values. Help pages state the limits the code
  enforces on `n_iter`, `ci_boot`, `reps`, `n`, and `df`.
- Every [`plot()`](https://rdrr.io/r/graphics/plot.default.html) method
  has a help page with a runnable example of each type.
- The articles read their output against the known answers of the
  simulated data, in the method-variance, hierarchical,
  longitudinal-invariance, network, and careless-responding examples.
  New sections cover a calibration and validation design, reporting a
  validation study, and putting scores back with the data.
- Get started, the README, and the website list the same ten articles in
  one order. Every README example runs on the packaged teaching data.
- The articles build faster: they use fewer iterations and resamples
  than a reported analysis should, and each says so.

### Tests and checks

- The slowest `\donttest{}` examples use fewer replications, so the
  check is shorter.

- `Suggests` asks for `testthat` 3.1.7 or later, the version the tests
  need ([\#183](https://github.com/JUhalt/nomologR/issues/183)). A test
  that ran on CRAN asserted `psych`’s own message wording; it now
  asserts it only off CRAN.

- Tests that assert that code raises no warning, or runs silently, now
  make that assertion only off CRAN, so a warning added by a later
  release of lavaan, psych, semTools, EFAtools, or ggplot2 cannot fail
  the CRAN check
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). The rest of
  each test still runs on CRAN. A new test keeps such assertions off
  CRAN in later changes.

- Tests that run a full guided workflow now skip on CRAN
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). So do other
  slow tests, except those that compare results with lavaan’s or
  semTools’ own. They still run in continuous integration.

- The CRAN-conditions check in continuous integration now sets CRAN’s
  limit of 2.5 for the ratio of CPU time to elapsed time in examples,
  tests, and vignettes, so it notes what CRAN’s incoming checks would
  note.

- The R-CMD-check workflow has a job on R 4.5.0, the minimum version of
  R ([\#185](https://github.com/JUhalt/nomologR/issues/185)).

## nomologR 1.0.0

The first stable release under the stability policy in
[`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md),
released on the same day as `contentvalidR` 1.0.0
(<https://github.com/JUhalt/contentvalidR>), its partner for content
review ([\#53](https://github.com/JUhalt/nomologR/issues/53)). The
handoff between them is schema version 1, which `contentvalidR` 1.x
writes and nomologR 1.x reads. 1.0.0 goes to GitHub and R-universe
first; the CRAN submission follows it.

The release candidate, 0.99.0, was planned for 2026-11-24, or earlier if
both packages were ready. Both packages tagged it `v1.0.0-rc.1` on
2026-11-21, and its tag was the interface freeze. 1.0.0 is that
candidate with its version changed, its reader tested against
`contentvalidR` 1.0.0’s handoffs, and the walkthrough handoff it ships
made by `contentvalidR` 1.0.0.

- **New methods.** The gap review
  ([\#129](https://github.com/JUhalt/nomologR/issues/129)) added the
  methods social-science scale developers were missing, each taken from
  its literature.
- **Fixes.** A verified audit of every module
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)) found about
  110 distinct defects, none critical. The fixes are listed by area:
  returned values, documented defaults, input checks, decision logs, APA
  tables, and the report.
- **One output style.** Printed output, plots, APA tables, and the
  report follow one style, shared with `contentvalidR`
  ([\#144](https://github.com/JUhalt/nomologR/issues/144)).
- **The CRAN review.** CRAN returned 0.3.0 with two requests. Both are
  met: no function writes a file unless it is given the path, and no
  code in the package writes to the global environment.
- **The 1.0 contract.** The contract is now settled: the stability
  policy covers every exported function and documented field except
  [`nomo_method_variance()`](https://juhalt.github.io/nomologR/reference/nomo_method_variance.md)
  and
  [`nomo_power_simulate()`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md),
  which stay experimental into 1.x.

Calls whose results or behavior change are listed first. A function that
is new since 0.9.0 is described once, as it is now, under “New methods”
or “Invariance across groups and occasions”.

### Calls that now behave differently

This section lists what a call written for 0.9.0 can run into. The
sections after it give the details. These changes were made before the
stability promise takes effect at 1.0.0, so none of them went through a
deprecation period.

#### Errors where calls used to be accepted

These calls ran in 0.9.0. Most of them returned a result that was wrong,
or one that had ignored the argument.

- [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
  requires `file`. It no longer writes `nomologR-report.html` to the
  working directory by default.
- **`guidance` with `auto_delete` or `auto_respecify` set to `TRUE`** is
  refused by the 13 functions that took `guidance` in 0.9.0:
  [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md),
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md),
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md),
  [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md),
  [`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md),
  [`nomo_split()`](https://juhalt.github.io/nomologR/reference/nomo_split.md),
  [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md),
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md),
  [`nomo_hierarchical()`](https://juhalt.github.io/nomologR/reference/nomo_hierarchical.md),
  [`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md),
  [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md),
  [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md),
  and
  [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md).
  The two settings record that nomologR never deletes an item or
  respecifies a model. Set to `TRUE`, they had been accepted and
  ignored. The new
  [`nomo_esem()`](https://juhalt.github.io/nomologR/reference/nomo_esem.md)
  and
  [`nomo_invariance_longitudinal()`](https://juhalt.github.io/nomologR/reference/nomo_invariance_longitudinal.md)
  refuse it too.
- **Columns stored as ordered factors** are treated as ordered
  indicators, whether or not `ordered` names them, because lavaan
  already fitted them that way. This applies in
  [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md),
  [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md),
  [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md),
  [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md),
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md),
  and
  [`nomo_hierarchical()`](https://juhalt.github.io/nomologR/reference/nomo_hierarchical.md).
  The calls that newly stop are
  [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md)
  calls written for continuous indicators: `levels` from the continuous
  sequence, `ID.fac = "UL"`, an ML-family `estimator`, or
  `missing = "fiml"`. In
  [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
  and
  [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md),
  an ML-family estimator or FIML with such columns already stopped, with
  lavaan’s error; the message now names the columns.
- [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md):
  - A partial-invariance release that matches no parameter, that the
    model already fixes, or that would break nesting is an error.
  - `ID.cat` accepts only Wu and Estabrook’s identification.
- [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  and
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  no longer accept `fm = "minrank"`. psych needs the `Rcsdp` package for
  it, which nomologR does not declare, so the call ran only where that
  package was installed.
- [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  refuses `rotation = "targetQ"`, for which psych had silently used
  `"Promax"`.
- [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  refuses an `fm` it does not know. An unknown value had been accepted
  and recorded, and psych ran `minres` in its place.
- [`nomo_hypotheses()`](https://juhalt.github.io/nomologR/reference/nomo_hypotheses.md)
  and
  [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
  refuse a directed path and an association for the same pair.
  [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
  also refuses a hypothesis that adds a path opposite to another, and an
  ordered-factor covariate.
- [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)
  checks `reverse` and `scale_range` in every mode. With `effort = TRUE`
  it refuses a reverse-keyed item whose responses fall outside
  `scale_range`.
  [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
  refuses an unknown `reverse` item.
- The content-review reader refuses a handoff whose schema version is
  not one whole number, whose keying is not 1 or -1, or that lists an
  item twice.
- [`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md)
  refuses the model labels `factor` and `item`.
- [`nomo_model()`](https://juhalt.github.io/nomologR/reference/nomo_model.md)
  refuses a factor, indicator, or general-factor name that lavaan would
  rename or cannot read.
- [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md)
  refuses a `ci_level`, `ci_boot`, or `ci_seed` that is not one valid
  value.
- [`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md)
  refuses a `guidance` that is not a list.
- [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
  refuses at the start what used to surface at a later stage: a scale
  with fewer than three items, an invariance `group` that is not a
  column, and a missing-data strategy lavaan does not have. When a run
  is resumed, it refuses two kinds of settings it used to store unused:
  those for an invariance or network branch that a complete run marked
  not requested, and those for `scores` or `missing` once the CFA is
  fitted. Settings for a completed or blocked stage were already
  refused.
- [`nomo_revise()`](https://juhalt.github.io/nomologR/reference/nomo_revise.md)
  refuses `cfa_model` inside `decisions`.
- [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
  refuses a `type` for a result that has one table and a `title` that is
  not one string. `nomo_apa_table(x, "factor_correlations")` stops for a
  model that fixes every factor correlation, such as a bifactor model;
  it had tabled the fixed zeros as estimates.
  [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
  refuses a `type` for a `nomo_hypotheses` object.
- For a `nomo_validity` result whose model fixes every factor
  correlation and has no HTMT, such as a bifactor model,
  `nomo_apa_table(x)` and `plot(x, type = "discriminant")` stop, because
  no pair is left to table or draw. They had shown the fixed zeros as
  estimates.

#### Results that change

- **Item screening.**
  - The careless-responding indices of `nomo_screen(effort = TRUE)` on
    short item sets.
  - `floor_prop` and `ceiling_prop` when `scale_range` is given.
  - Which items of a declared scale are reviewed on an item-rest
    correlation.
- **Factor retention and EFA.** `fm = "minchi"` in
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  and
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md),
  and
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)’s
  cases per item when item values are missing. The decision-log row for
  a single numeric-discrete item modeled as continuous reads “1
  numeric-discrete item was”, not “were”.
- **CFA and model comparison.**
  - [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)’s
    `fit_evidence` when lavaan cannot compute a scaled test, and its
    `ordered`.
  - [`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md)’s
    `relation` when nesting cannot be checked, `models$df` for adjusted
    tests, and the pair names in `evidence`. Models whose missing-data
    handling lavaan applied alike are now compared.
- **Reliability and validity.**
  - [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md)
    for a multi-group fit and beside a single-indicator factor.
  - [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)’s
    HTMT cases under FIML, its `ave` when indicators cross-load, and the
    flag of a construct pair that has no HTMT.
  - `nomo_table(x, "discriminant")` for a `nomo_validity` result: a
    latent correlation the model fixes is left out.
  - [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)’s
    `latent_correlations$block` for a model with more than one level,
    which did not name the level.
- **Hierarchical models.**
  [`nomo_hierarchical()`](https://juhalt.github.io/nomologR/reference/nomo_hierarchical.md)
  under the theta parameterization, and with a negative variance.
- **Scores.**
  [`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md)’s
  parallel-model test, when its univocality note appears, and the class
  of its [`summary()`](https://rdrr.io/r/base/summary.html).
- **Invariance.** In
  [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md):
  the sequence for ordered-factor columns, the level a release applies
  from, `completed_levels`, and the version of the fit statistics under
  a robust estimator. The decision-log row that counts the score
  diagnostics is information, no longer a review flag.
- **Nomological network.**
  [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)’s
  concordance values, what its measurement context is judged on, the
  `estimator` and the engine warnings it records and, for some networks,
  the fitted model.
- **Missing data.** The label of a
  [`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md)
  strategy when lavaan ran another method than the one requested. For a
  network, a standardized association has no leading zero in the
  decision log, [`print()`](https://rdrr.io/r/base/print.html), and
  [`summary()`](https://rdrr.io/r/base/summary.html) (“.151”), as in the
  network’s own output.
- **Guided workflow.** The settings the downstream stages of
  [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
  are fitted with, the keying a run takes from a `contentvalidR`
  handoff, and what
  [`nomo_revise()`](https://juhalt.github.io/nomologR/reference/nomo_revise.md)
  keeps of that handoff.
- **Methods.** What `nomo_methods(x)` credits, and the text, dates, and
  references of the registry.
- **Tables.** The headings and cells of
  [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md),
  and the columns of an empty
  [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md).
- **Printed numbers.** Display rounds half away from zero. Returned
  values are unchanged.
- **`digits` in [`print()`](https://rdrr.io/r/base/print.html).**
  [`print()`](https://rdrr.io/r/base/print.html) for `nomo_scores`,
  `nomo_hierarchical`, and `nomo_missing` objects, and for the summary
  of a `nomo_scores` object, has `digits = NULL` as its default; it
  was 3. `NULL` gives each statistic the decimals of the shared style,
  and a number given sets them as before.

#### New refusals

Input that used to fail inside lavaan, psych, or nomologR, with an error
that named neither the function nor the argument, now stops early with a
message that does. A call that worked is not affected.

- [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md):
  data with two columns of one name, and a handoff that carries no items
  or is not a list.
- [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  and
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md):
  `fm = "alpha"` where psych cannot fit it (in
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md),
  and with one factor in
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)),
  `fm = "minrank"` without the `Rcsdp` package, a misspelled `rotation`,
  `"bifactor"` and `"biquartimin"`, an ordinal item with more than 8
  categories under polychoric or mixed correlations, and a `types`
  vector with a missing name.
- [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md),
  [`nomo_split()`](https://juhalt.github.io/nomologR/reference/nomo_split.md),
  and
  [`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md):
  an `mi_top`, `seed`, or `reference` beyond R’s integer range.
- [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md):
  an unknown `ID.fac`.
- [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md):
  a hypothesis that names a variable lavaan cannot read.
- [`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md):
  a factor with no observed indicators, a path from an observed
  covariate to a factor, and a covariance between a factor and an
  observed variable.
- [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md):
  an object that has no tables.
- [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) on a
  result object: it stops and points to
  [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md).
  It had ended in “node stack overflow”, or had run the analysis again
  and again.
- [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md):
  factor correlations for a higher-order model. The error had said that
  the model has one factor.

### Fixes from the audit, by area ([\#145](https://github.com/JUhalt/nomologR/issues/145))

#### Item screening and careless responding

- `nomo_screen(effort = TRUE)` no longer produces careless-responding
  flags or values by arithmetic
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  - **Antonym and synonym correlations.** A respondent needs at least
    three usable pairs, as the help page said. One who left a pair
    member unanswered had been given a correlation over two pairs, which
    is exactly +1 or -1, and could be flagged on it. `antonym_r` and
    `synonym_r` are now `NA` for that respondent.
  - **Even-odd consistency.** `even_odd` is bounded at -1, as
    `careless::evenodd()` bounds it. The Spearman-Brown correction
    passes -1 at a within-person correlation of -1/3 and diverges below
    it, and had returned values such as -482. A within-person
    correlation of exactly -1, which was `NA`, is now -1. Values above
    -1 are unchanged.
  - **Long-string.** The half-length rule is flagged only when at least
    `long_string_min_items` items are screened, a new setting in
    [`nomo_defaults()`](https://juhalt.github.io/nomologR/reference/nomo_defaults.md)
    (20). With fewer items, each case’s run is still reported in
    `long_string`, no case is flagged on it, and the decision log states
    the number of items and the share of cases that reached half the
    length. Before, the rule flagged every case at one or two items and
    about a third of attentive respondents at six. `effort_settings`
    gains `long_string_min_items` and `long_string_rule_applied`, and
    the print reads “Long-string: not applied”. Results are unchanged at
    20 or more items; set `guidance$long_string_min_items` lower to
    apply the rule to a shorter set.
  - **An index without a value.** The decision log says why: the
    `mahalanobis` and `per_scale_indices` rows, and `even_odd` when it
    is not computed.
- [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)
  checks the declared response scale and keying
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  - **In both modes.** With `effort = FALSE`, a `reverse` naming an item
    that is not screened, a `reverse` that is not character, and a
    `scale_range` that is not `c(min, max)` with min below max were
    accepted silently, although both arguments feed the item audit’s
    keying explanation. They are now errors, as with `effort = TRUE`. A
    non-finite `scale_range` is refused in both modes.
  - **Keying without a range.** Naming reverse-keyed items without
    `scale_range` is still refused with `effort = TRUE`. With
    `effort = FALSE` the audit runs, and a `keying_not_used` row says
    the declared keying was not used.
  - **Responses outside the range.** They get an `out_of_range` row, a
    concern. With `effort = TRUE`, a reverse-keyed item with such
    responses is refused; it had been recoded on the wrong scale.
  - **Floor and ceiling.** `floor_prop` and `ceiling_prop` of a
    numeric-discrete item use the ends of `scale_range` when it is
    given. The row for a concentrated item suggests `scale_range` only
    for a numeric-discrete item.
- The item audit within declared scales
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  - An item that is the only one of its declared scale, or is in a scale
    with too few complete cases, is no longer reviewed on the pooled
    item-rest correlation. An `item_rest_not_computed` row says so.
  - A forward-keyed item whose rest score holds a declared reverse-keyed
    item not yet recoded says so, and gives the item-rest value with
    exactly those items recoded. So does the row for negative inter-item
    correlations.
  - A negative pair with an item outside every declared scale is named
    as such.
  - `non_finite_scores` is one row per item, named by the item, so the
    item review flags it.
- `response_distribution` counts numeric values that differ only past 15
  digits once ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
- The content-review reader says what it took from a `contentvalidR`
  handoff ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  - **Decision-log rows.** `keying_completed` and `scales_override` are
    new. `keying_override` appears only when the call replaced declared
    keying. The provenance row credits construct membership to content
    review only when the review made one, and a held-back item with no
    recommendation is no longer quoted as “NA”.
  - **A handoff without items.** The error gives the review’s status
    counts and its carry rule.

#### Factor retention and EFA

- [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  and
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  report the minimum pairwise N beside the case count
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). Under the
  default `missing = "pairwise"`, `n_cases` counts every row, including
  rows with no item data, so it can overstate the information in the
  correlations. Both now print “Cases: 500 (minimum pairwise N: 473)”
  when the two differ, and
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  returns `min_pairwise_n`, as
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  already did; `n_cases` keeps its meaning.
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)’s
  `sample_adequacy$cases_per_item` and its small-sample review row now
  use the minimum pairwise N, as
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)’s
  prompt already did, so the two functions agree on whether a sample is
  small. Nothing changes without missing item values or with
  `missing = "complete"`.
- Every `fm` value
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  and
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  document now runs as documented
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  - **`"minrank"`.**
    [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
    no longer lists or accepts it: psych needs the `Rcsdp` package for
    it, which nomologR does not declare, so it failed on a default
    install.
  - **`"alpha"`.** `nomo_efa(fm = "alpha")` with one factor stops with a
    clear message, because psych cannot fit a one-factor alpha solution.
  - **[`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md).**
    It now checks `fm` and lists the values that work for parallel
    analysis; `"alpha"` and `"minrank"` stop with that list. So does a
    value it does not know, for which psych had run `minres` while the
    result recorded the value as given.
  - **`"minchi"`.** It now runs `minchi` in both functions. psych had
    quietly fitted `minres` instead, because nomologR did not pass the
    pairwise sample sizes `minchi` needs. Results with `fm = "minchi"`
    change.
- [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  records a solution that is improper or did not converge; it had
  discarded psych’s warnings
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  - **Heywood cases.** An item with a communality of .995 or more gets a
    concern row in the decision log, which states the item’s unique
    variance, because psych’s extractions often stop just short of 1. A
    communality above 1 is reported as an ultra-Heywood case.
  - **Convergence and identification.** An extraction that stops at its
    iteration limit gets a concern row, and so does a model with more
    factors than its items can identify (negative degrees of freedom).
    Zero degrees of freedom is a prompt for review.
  - **Other messages.** Any other psych warning or message is recorded
    in the decision log for review.
  - **Display.** [`print()`](https://rdrr.io/r/base/print.html) lists
    these under “Flagged” and counts a Heywood item among the item
    flags. [`summary()`](https://rdrr.io/r/base/summary.html) and the
    items plot show it as a concern. Stored item flags are unchanged.
- [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  checks `rotation`
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  - A misspelled name stops with the list of accepted rotations.
  - A target rotation stops with the reason:
    [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
    passes no target matrix, and psych had silently used `"Promax"` for
    `"targetQ"`.
  - `"bifactor"` and `"biquartimin"` also stop with the reason: psych
    runs them through `GPArotation` only when psych is attached, and
    only for three or more factors.
  - The decision log describes the solution that was fitted. A
    one-factor solution is not rotated, and `"none"` and orthogonal
    rotations are prompts for review. Only an oblique solution asks for
    its factor correlations.
- `nomo_efa(factors = <nomo_factors>, factor_count = k)` runs when
  parallel analysis suggested 0 factors
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). Without
  `factor_count`, the error says that parallel analysis suggested 0 and
  gives an example.
- [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  completes a partial `guidance` list from
  [`nomo_defaults()`](https://juhalt.github.io/nomologR/reference/nomo_defaults.md);
  it had failed with “argument is of length zero”
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
- For polychoric and mixed correlations,
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  and
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  score ordinal items by the rank of their observed values
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). Items coded
  0/25/50/75/100 or 1/3/5, and factors with a level nobody chose, no
  longer fail in psych. Items coded 1, 2, 3, … give the same results as
  before, and Pearson correlations still use the values as coded.
- With tetrachoric or mixed correlations,
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  and
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  no longer print a blank line for every simulated data set
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). psych’s
  warning for each smoothed matrix is replaced by one decision-log row.
- `nomo_factors(criterion_set = "minimal")` no longer prints, plots,
  defines, or logs revised MAP, which that set does not include
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
- Revised MAP (TR4) is described as what it is, the trace of the fourth
  power of the partial-correlation matrix, in the
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  summary, its MAP plot, and the abbreviations of
  [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
  and
  [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). They had
  called it an average of fourth powers, against
  [`?nomo_factors`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  and the methods registry. The values are unchanged.

#### CFA, model comparison, model syntax, and sample splitting

- [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
  treats model indicators stored as ordered factors as declared, whether
  or not `ordered` names them
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). lavaan
  already fitted such columns as categorical. The result, though,
  recorded no ordered indicators, gave the estimator as `DWLS`, and
  logged that lavaan’s continuous-data default was retained. As a result
  `nomo_methods(x)` credited ML,
  [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md)
  stopped with a semTools error, and
  [`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md)
  refused the same model fitted with `ordered`. WLSMV is now requested
  explicitly, the indicators are recorded in `ordered` and the print,
  and the decision log flags them for review. On `nomo_demo_ordinal` the
  fit is unchanged, and a guided run without `ordered` no longer stops
  at the reliability stage. With an ML-family estimator or FIML, such
  columns stop the fit with a message that names them, where lavaan’s
  error used to appear.
- [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
  counts only the model’s own variables in `ordered`
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). Declared
  names that are not in the model are left out of `ordered`, the print,
  and the count, and the decision log lists them.
- [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)’s
  `fit_evidence` no longer mixes versions of a fit when lavaan cannot
  compute a requested scaled test statistic
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). lavaan can
  then still report a scaled RMSEA, such as 0 for a model whose standard
  RMSEA is 0.22, and that value had been shown beside the standard
  chi-square and CFI. In that case every value is now the standard one,
  and the decision log says so for review. Otherwise the order is
  unchanged (robust, then scaled, then standard values), so ML with FIML
  still reports lavaan’s robust CFI, TLI, and RMSEA beside the standard
  chi-square. The RMSEA interval is always the one around the RMSEA
  reported.
- In a higher-order model,
  [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
  reports a negative first-order disturbance once, as a negative latent
  variance; it had also been reported as a negative observed residual
  variance ([\#145](https://github.com/JUhalt/nomologR/issues/145)). A
  weak second-order loading now asks for the first-order factor’s
  definition to be inspected, not item content.
- [`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md)
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)):
  - **Nesting.** When the nesting check cannot run and nesting was not
    declared, `relation` is `"undetermined"`, printed “nesting not
    determined”, and the comparison is logged for review. Before, it
    read “not nested” at severity info. The help lists every `relation`
    and `nesting_check` value.
  - **Degrees of freedom.** `models$df` is the degrees of freedom of the
    chi-square beside it. For mean-and-variance adjusted tests such as
    `MLMVS`, it had paired the scaled chi-square with the model’s
    degrees of freedom. Nesting and `df_difference` still count the
    models’ degrees of freedom.
  - **Pairs.** HTMT2 rows of `evidence` name a pair in model order (“A
    vs B”), as
    [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
    does.
  - **Missing data.** Models are compared by the missing-data handling
    lavaan applied, so `missing = "fiml"` against `"ml"`, or the default
    against `"listwise"`, is no longer refused as different handling.
  - **Improper solutions.** An `improper_solution` row, a concern, names
    each compared model that has one.
  - **Warnings.** The help says what `engine_warnings` holds: the
    warnings from the nesting check and the difference test for each
    compared model. Each fit keeps its own lavaan warnings in `fits`.
- [`nomo_model()`](https://juhalt.github.io/nomologR/reference/nomo_model.md)
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)):
  - **Bifactor structures that are not identified.** Two structures it
    accepts are not identified without an added constraint. One is a
    group factor with two indicators, whose loadings enter the
    covariances only through their product. The other is two group
    factors with no more than three indicators each. The help and notes
    had called them weakly identified or possibly unstable. The notes
    now say they are not identified, at severity concern; lavaan may
    still report convergence, but the loadings are arbitrary. `notes` is
    named by severity (“review” or “concern”), and the print prefixes
    each note with it. These structures are still accepted, and no
    constraint is added.
  - **Names.** A name lavaan would rename or cannot read stops with a
    suggested replacement. lavaan had fitted “self-efficacy” as a factor
    called `efficacy`.
- [`nomo_split()`](https://juhalt.github.io/nomologR/reference/nomo_split.md)
  records the random-number generator its seed depends on, in a new
  `rng_kind` field, the decision log, and the print
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). The same
  seed under another [`RNGkind()`](https://rdrr.io/r/base/Random.html)
  gives a different split.

#### Reliability, validity, and hierarchical models

- Reliability and validity now read semTools’ results by construct and
  group ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  - **Multi-group fits.**
    [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md)
    had given every coefficient of a multi-group CFA the block
    “overall”. The summary then paired one group’s omega with another
    group’s alpha, and bootstrap intervals landed on the wrong group.
    `block` now names each coefficient’s group, and
    [`summary()`](https://rdrr.io/r/base/summary.html),
    [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md),
    the bootstrap intervals, and
    [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
    follow it; the APA table has one row per construct and group.
  - **Single-indicator factors.** In a model with a single-indicator
    factor beside one scale, the scale’s omega and alpha were filed
    under the invented name “construct_1”. They now keep the scale’s
    name. The single-indicator factor’s `alpha_status` and a
    decision-log entry say that no reliability is estimated for it.
  - **Cross-loaded indicators.** When every factor had a cross-loaded
    indicator,
    [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)’s
    `ave` was empty and [`print()`](https://rdrr.io/r/base/print.html),
    [`summary()`](https://rdrr.io/r/base/summary.html), and
    [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
    failed. Each factor now keeps its row. An AVE that a cross-loading
    leaves undefined is `NA` with attention “unavailable”, and the log
    records it as information.
- [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md),
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md),
  and
  [`nomo_hierarchical()`](https://juhalt.github.io/nomologR/reference/nomo_hierarchical.md)
  treat columns stored as ordered factors as ordered indicators, as
  lavaan fitted them, even when `ordered` does not name them
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md)
  had treated them as continuous and failed at the alpha step.
- [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
  flags a latent correlation against the HTMT-family reference, reading
  the limit of its interval farthest from zero (Rönkkö & Cho, 2022)
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  `latent_correlations` gains `reference` and `attention`, and the
  decision log gains `latent_correlation` rows.
  - **Pairs with HTMT.** The `signal` of `nomo_table(x, "discriminant")`
    is still the HTMT2 (or HTMT) flag where one was computed. When the
    latent correlation’s interval reaches past the reference but HTMT2
    does not, the pair is not flagged: the log records it as
    information, and the summary names the pair.
  - **Pairs without HTMT.** Where neither was computed (several groups,
    a cross-loading, a covariance-matrix fit, or `htmt = "none"`),
    `signal` comes from the latent correlation; it used to be
    “unavailable”. A latent correlation near 1 is therefore flagged in
    those cases too, and `plot(x, type = "discriminant")` draws the
    latent correlation with its interval; it had stopped.
  - **Beyond 1.** A latent correlation beyond 1 is a concern either way.
  - **An HTMT that cannot exist.** With one construct, or for a
    construct with one indicator, it is logged as information, not as a
    review or concern flag.
- [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
  no longer presents a correlation the model fixes as evidence that two
  constructs are separate
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). A bifactor
  model fixes its six factor correlations at 0.
  [`summary()`](https://rdrr.io/r/base/summary.html) and
  [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
  tabled each as “.00 \[.00, .00\]”,
  [`print()`](https://rdrr.io/r/base/print.html) counted them as
  “Separation flags: none (6 pairs)” and said that the latent
  correlations carry the construct-separation evidence.
  - **What is shown.** `nomo_table(x, "discriminant")`,
    [`summary()`](https://rdrr.io/r/base/summary.html), the pair count
    of [`print()`](https://rdrr.io/r/base/print.html),
    `plot(x, type = "discriminant")`, and
    [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
    leave out a latent correlation the model fixes. A pair that has an
    HTMT-family value keeps its row and its ratios, because HTMT is
    computed from the data; a pair that has none is not listed.
    [`summary()`](https://rdrr.io/r/base/summary.html) names the fixed
    pairs as the CFA summary does, such as “Fixed at 0 by the model, so
    not estimated: visual with textual.”, and the APA note lists them.
  - **Several groups or levels.** A correlation is left out only in the
    groups or levels where the model fixes it. With
    `visual ~~ c(NA, 0)*textual` in two groups, the first group’s
    estimate is shown and read against the reference as before, and
    [`summary()`](https://rdrr.io/r/base/summary.html) names the other
    group: “visual with textual (Grant-White)”. A pair fixed in every
    group is named once.
  - **When no pair is left.**
    [`print()`](https://rdrr.io/r/base/print.html) reads “Separation
    flags: not evaluated (the model fixes every factor correlation)”,
    [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
    and the plot stop with the reason, and
    `nomo_table(x, "discriminant")` has no rows and its usual columns.
  - **What is stored.** `latent_correlations` still lists a fixed
    correlation at its fixed value, as `factor_correlations` of
    [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
    does. Its decision-log row, in each group or level that fixes it,
    says that the model fixes it, at severity `"info"`; the row had read
    it against the review reference.
  - **Other models.** A model that fixes no factor correlation gives the
    output it gave before, with one exception: for a model with one
    construct, `nomo_table(x, "discriminant")` has no rows and its usual
    columns. It had no columns.
  - **Levels.** For a multilevel model, `latent_correlations$block`
    names the level, and for a model with groups too, the group and the
    level, as `ave$block` does: “within”, “even:within”. It had been
    “overall” in each level of a one-group model, so the within and
    between correlations of a pair could not be told apart in
    `nomo_table(x, "discriminant")` or the decision log. With both
    groups and levels, written with `group:` blocks, it had been `NA`,
    since lavaan stores the group’s label there rather than its number,
    and a fixed pair was named “(NA, within)”.
- [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)’s
  `htmt_missing = "default"` follows the fitted model’s missing-data
  handling: FIML when the CFA used it, pairwise deletion when it used
  that, and listwise deletion otherwise
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). Despite its
  help page, it had always used listwise deletion, so on a FIML CFA,
  HTMT rested on fewer cases than the CFA. `htmt_status` gains `missing`
  and `n`, and a decision-log entry records the cases HTMT used. The
  entry is for review only when a different handling leaves HTMT with
  fewer cases than the CFA.
- [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md)
  checks `ci_level`, `ci_boot`, and `ci_seed` before using them
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). It had cut a
  vector to its first element and truncated a fraction. A bootstrap
  request for a model fitted from a covariance matrix says that raw data
  are needed, and requested intervals that are not available get a
  review row.
- [`nomo_hierarchical()`](https://juhalt.github.io/nomologR/reference/nomo_hierarchical.md)
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)):
  - **Theta parameterization.** It gives the same indices for an ordered
    model fitted with lavaan’s theta parameterization as with delta.
    Under theta, omega had exceeded 1, and every index except PUC was
    wrong.
  - **Negative variances.** It no longer fails with “missing value where
    TRUE/FALSE needed” on a negative disturbance or factor variance. The
    indices that depend on it are `NA`, and a concern note names the
    variance.
  - **Plots.** The caption names any composite or loading a plot leaves
    out.
- With lavaan’s theta parameterization and ordered indicators,
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
  adds a review row that gives the mean squared standardized loading,
  the AVE of the delta fit, and
  `nomo_reliability(ordinal_scale = FALSE)` adds one for the
  latent-response omega and alpha
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
- [`plot()`](https://rdrr.io/r/graphics/plot.default.html) for a
  `nomo_reliability` object takes `type`, as the other plot methods do;
  `"coefficients"` is the one type
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).

#### Measurement invariance

- [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md)
  models indicators stored as ordered factors as ordered, whether or not
  `ordered` names them
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). lavaan
  already fitted such columns as categorical, but nomologR recorded them
  as continuous and used the continuous sequence. The scalar model was
  then unidentified, and a population latent difference of .50 SD was
  reported as 0.00. They now get the threshold-aware sequence, WLSMV,
  and the theta parameterization. `ordered` includes them, a new
  `ordered_detected` field lists them, and the decision log flags them
  for review. Calls written for continuous indicators can therefore
  stop: `levels` from the continuous sequence (such as
  `c("configural", "metric", "scalar")`, where the ordered sequence adds
  `"thresholds"`), `ID.fac = "UL"`, an ML-family `estimator`, or
  `missing = "fiml"`. Each such error names the detected indicators and
  says to convert them to numeric to model them as continuous.
- A partial-invariance release must name a loading, intercept,
  threshold, or residual variance of an indicator in the model, and must
  free it ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  semTools ignores a release it cannot match. A misspelled item
  (`"ag9 ~ 1"`) or a factor name with the wrong case had left the model
  fully constrained while the fit table, summary, and decision log
  reported the release. Such releases are now errors, as is one the
  generated model fixes, such as a marker loading under `ID.fac = "UL"`.
- A release applies from the level that first holds its parameter type
  equal ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  Declared earlier, such as an intercept at `metric`, it is moved to
  that level: `partial` and the summary show the level it applies from,
  and the log records the declared one. Declared later, such as a
  loading at `scalar`, it is an error. The metric model had held that
  loading equal and the scalar model freed it, so the two were not
  nested, yet their likelihood-ratio test and fit changes were reported
  as usual.
- `ID.cat` accepts only Wu and Estabrook’s (2016) identification,
  `"Wu.Estabrook.2016"`, or a semTools alias for it
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). Under
  `"millsap"` or `"mplus"`, the levels kept the Wu-Estabrook sequence
  and notes. The thresholds step then also constrained the intercepts,
  and the scalar step added nothing.
- `ID.fac` accepts semTools’ spellings (“UV”, “fixed.factor”, …) as the
  method they name, so ordered indicators accept them
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). An unknown
  spelling is refused with the choices.
- `completed_levels` holds only the levels that were estimated and
  converged ([\#145](https://github.com/JUhalt/nomologR/issues/145)). A
  level that failed stays in `fit_evidence`. When the first level
  failed, [`print()`](https://rdrr.io/r/base/print.html),
  [`summary()`](https://rdrr.io/r/base/summary.html), and the invariance
  line of
  [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)’s
  key evidence say “none”; the output has no empty fit table and points
  to the decision log.
- The analyzed sample is reported
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). New fields
  `n_used` and `group_n` hold it, and
  [`print()`](https://rdrr.io/r/base/print.html) and
  [`summary()`](https://rdrr.io/r/base/summary.html) show it, such as
  “Cases: 447 of 800 used (A n = 232, B n = 215)”. When lavaan’s
  listwise deletion leaves cases out, the decision log gets a review
  row.
- Every level shows one version of each fit statistic
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). The
  chi-square is scaled, and CFI and RMSEA are robust, where every level
  has those versions. A new `fit_variants` field names the version, and
  the output says which is shown.
- Engine problems are flagged
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). lavaan’s
  warnings at each level, and a level that fails or does not converge,
  become decision-log rows and appear under “Flagged”. lavaan’s messages
  are quoted as sentences in plain words, such as “observed-variable
  variances” where lavaan abbreviates.
- With three or more groups, each score diagnostic frees one group’s
  parameter from the value the others share
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). It is
  labeled by the group it frees, as in “Intercept: y3 (three
  vs. others)”, no longer “(one vs. three)”, which read as a comparison
  of two groups. The first group, the reference, is never freed on its
  own: when it alone differs, every other group shows similar strain. A
  note and the help say so.
- `plot(x, type = "local_strain")` without diagnostics no longer warns,
  and [`summary()`](https://rdrr.io/r/base/summary.html) has no empty
  section of changes
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
- The `score_diagnostics` row of the decision log, which counts the
  score diagnostics that were kept, has severity `"info"`
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). It was
  `"review"` whenever a diagnostic existed, which is every run with the
  default `localize = TRUE`. So “Score diagnostics (Review): 12
  univariate equality-constraint score diagnostics were retained.” was
  the one flag of every invariance print, of the summary, and of a
  guided run’s invariance stage, whatever the fit. The row stays in
  `nomo_table(x, "decision_log")`, and the print still points to
  `nomo_table(x, "local_strain")`. This holds for
  [`nomo_invariance_longitudinal()`](https://juhalt.github.io/nomologR/reference/nomo_invariance_longitudinal.md)
  too.

#### Nomological network

- [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
  judges associations against the model that is fitted
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  - **Associations.** An `A <-> B` hypothesis was called “already in
    model” from `model` alone, where lavaan covaries exogenous factors
    by itself. When another hypothesis made A or B an outcome, lavaan no
    longer added that covariance, so the hypothesis ended “Not
    evaluable” while `model_relations` said the relation was in the
    model. The hypothesized directed paths are now put in place first,
    and each association is added when the model to be fitted lacks it.
    For such networks the fitted model changes, and a hypothesis that
    could not be evaluated is now estimated.
  - **A directed path or an association, not both.**
    [`nomo_hypotheses()`](https://juhalt.github.io/nomologR/reference/nomo_hypotheses.md)
    refuses a set that gives the same two variables both a directed path
    and an association, and
    [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
    stops when an association hypothesis names a pair the model joins
    with a directed path. These calls ran before and returned a
    hypothesis without an estimate.
    [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
    also stops when a hypothesis would add a path opposite to another,
    because a reciprocal pair is not identified without further
    restrictions; before, it fitted that model. A reciprocal pair that
    `model` itself writes is fitted as before, and hypotheses about both
    directions are evaluated.
  - **Residual associations are labeled.** When the fitted model also
    predicts an endpoint of `A <-> B`, by a directed path or because the
    endpoint is an indicator of a factor, the covariance `A ~~ B` is
    between residuals, so the estimate is the association left after
    those predictors. On `nomo_demo_network`, with Agency predicting
    both, `Persistence <-> Performance` is estimated at -.06 where the
    model-implied correlation is .13. The estimate is unchanged. Its
    `evidence_scope` is now `"residual_association"`, its interpretation
    says so, and the decision log has a `residual_association` row for
    review.
- [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
  records the relations that the hypothesized paths change
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). The new
  field `model_changes` lists three kinds of change, the decision log
  records each one (`relation_constrained` for review,
  `relation_auto_freed` for information), and
  [`?nomo_network`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
  states lavaan’s rule.
  - A path that makes a variable an outcome fixes to zero its
    covariances with exogenous variables other than its predictors
    (`"fixed_to_zero"`).
  - A variable that only the hypotheses bring into the model is related
    only as lavaan’s defaults allow: an observed predictor of a factor
    is uncorrelated with the exogenous factors (`"not_estimated"`, with
    the variable in `new_variable`).
  - Two outcomes gain a residual covariance nobody wrote
    (`"added_by_lavaan"`).
- [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
  judges the measurement context on the fit of the measurement model
  alone, which is the network with its structural part saturated
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). It had used
  the fit of the whole network.
  - The network’s own fit is a separate `model_fit` row of the decision
    log. It reports the Delta chi-square test of the structural
    restrictions (`measurement_context$fit`,
    `measurement_context$structural_test`).
  - The row calls misfit strain on the theory’s structure only when the
    measurement model alone meets the references. Otherwise it points to
    the measurement context.
  - A network whose structural restrictions misfit no longer marks its
    measurement context, or each hypothesis’s `measurement_attention`,
    for review.
- Concordance values
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  - New value `"direction_concordant_above_magnitude"`: an estimate with
    the predicted sign that is larger than the region allows had been
    labeled “below magnitude”.
  - An estimate whose whole interval lies outside the region is now
    `"inconsistent"` even when its sign is as predicted; before, a
    prediction with a magnitude could fail only on sign. The below- and
    above-magnitude values now apply only when the interval still
    reaches the region.
  - An estimate without a standard error is `"not_evaluable"`, and the
    measurement context is a concern when no standard error could be
    computed.
  - In replication, the above-magnitude value counts as compatible with
    the prediction, as the below-magnitude value does. A direction that
    both samples share against the prediction is described as such and
    logged as a concern.
- Ordered factors
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). Variables of
  the fitted model stored as ordered factors, in `data` or
  `validation_data`, are treated as declared in `ordered`. The result’s
  `ordered` lists them, the log has an `ordered_detected` row for
  review, WLSMV is recorded as the estimator, and the ML-family and FIML
  checks apply. Estimates are unchanged when the sample’s own columns
  are ordered factors. When a column is an ordered factor in only one of
  `data` and `validation_data`, both samples are now fitted with it
  declared ordered, which changes the other sample’s estimator and
  estimates. An exogenous covariate stored as an ordered factor is
  refused, with a message asking for a numeric or dummy-coded column:
  lavaan does not model a covariate as ordered-categorical.
- [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
  reports what was analyzed
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  - **Cases.** `n_used` and `validation_n_used` hold the cases each
    sample analyzed. Output reads “Cases: 479 of 800”, and a
    `cases_used` row flags rows dropped by listwise deletion for review.
  - **Estimator.** `estimator` holds the estimator lavaan used, such as
    `"ML"`, when none was requested; it had been `NA`.
  - **Fit statistics.** `fit_evidence` names the version of its
    statistics (`chisq_version`, `index_version`), and
    [`summary()`](https://rdrr.io/r/base/summary.html) prints it with
    the estimator.
  - **The validation sample.** Its decision-log rows have the stage
    `"network_validation"`.
  - **Unstandardized bounds.** An `unstandardized_metric` row names the
    identification behind an unstandardized bound on a latent variable,
    which
    [`?nomo_expectations`](https://juhalt.github.io/nomologR/reference/nomo_expectations.md)
    and
    [`?nomo_network`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
    now explain.
  - **Engine warnings.** A warning lavaan raises while the fit measures
    of the network or of its measurement model are read, such as lavaan
    0.7-3’s “computation of robust CFI resulted in NA values” for a
    model with no degrees of freedom, is recorded in `engine_warnings`
    and as a review row of the decision log, as
    [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
    records it; “NaNs produced”, which negative degrees of freedom
    explain, is left out, as there. It had been printed at the console,
    and again by `nomo_apa_table(x, "fit")` and
    [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md),
    which read the RMSEA interval from the same fit. It concerns a fit
    index, not the measurement model, so unlike a warning raised while
    the model is fitted it does not make the measurement context a
    review item or qualify the hypothesis interpretations. In
    [`summary()`](https://rdrr.io/r/base/summary.html), the measurement
    context’s count of the warnings raised while the model is fitted
    reads “Estimation warnings”.

#### Scores and missing data

- [`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md)
  tests the parallel model that unit weighting assumes against a model
  it is nested in
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). The parallel
  model is now the fitted model with equal loadings and equal residual
  variances added and nothing else changed. It is refitted with the
  fit’s own estimator, missing-data handling, and cases. It had been
  written from the loadings alone and refitted with lavaan’s defaults.
  Results for a default correlated-factor model fitted by maximum
  likelihood are unchanged.
  - **Fixed factor covariances.** With uncorrelated factors
    (`orthogonal = TRUE` or `A ~~ 0*B`), the parallel model freed the
    covariances and could fit better than the fitted model. A negative
    chi-square difference with p = 1 was then reported as “consistent
    with these data”. For the Holzinger and Swineford three-factor model
    the difference was -24.95 on 9 df; it is now 36.36 on 12 df, p \<
    .001.
  - **Residual covariances.** A residual covariance was dropped from the
    parallel model, and so tested together with the parallel constraints
    (75.3 on 13 df with `x7 ~~ x8`). It is now kept, and only the
    constraints are tested (69.53 on 12 df).
  - **Robust and FIML fits.** With `estimator = "MLR"` or
    `missing = "ml"`, the test was reported as “could not be computed”.
    It is now computed, as lavaan’s scaled difference under a robust
    estimator.
  - **When there is no test.** In each of these cases
    `parallel_test$available` is `FALSE`: a negative or missing
    difference, a fitted model that is already parallel, loadings fixed
    at different values, or a fit without a test statistic
    (`test = "none"`). `parallel_test$note` gives the reason, with
    lavaan’s message where it gave one.
- [`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md)
  says what the scores are
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  - **Which case.** Results gain `rows`, the row of the fitted data each
    score belongs to. After listwise deletion `scores` has fewer rows
    than the data, and nothing said which cases were missing from it.
    `scores` itself is unchanged:
    `data[x$rows, names(x$scores)] <- x$scores` joins the scores to the
    data.
  - **Cases with no score.** Under FIML a case the model used can lack
    an item, and its sum or mean is `NA`. A review note now gives the
    cases scored on each factor, and the print adds a Scored column.
  - **Ordered indicators.** lavaan’s `"regression"` scores are then
    empirical Bayes modal scores and its `"bartlett"` scores are
    maximum-likelihood scores from the categorical model, while `"sum"`
    and `"mean"` add category numbers. The note had said the scores
    treat the latent responses as continuous. Values are unchanged.
  - **Fits it cannot score.** Three kinds of fit are refused with the
    reason: a factor with no observed indicators, such as a second-order
    factor; a path from an observed covariate to a factor; and a
    covariance between a factor and an observed variable. They had
    stopped with an internal error.
- [`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md)’s
  notes ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  - **Univocality.** A score correlates with another factor through its
    own, by the factor correlation times its validity. The note had
    fired whenever a score correlated .30 or more with another factor,
    so it flagged every correlated-factor model. It now fires when the
    correlation departs from the factor correlation times the validity
    by .05 or more, and it names both values. The `univocality` column
    is unchanged.
  - **Opposite signs.** A concern is raised when a unit-weighted score
    adds an item whose standardized loading has the opposite sign to its
    factor’s strongest loading, and it names the item.
  - **Reliability.** The note points a sum score to omega from the
    fitted model; alpha equals omega only under essential
    tau-equivalence.
- [`summary()`](https://rdrr.io/r/base/summary.html) of a `nomo_scores`
  object has class `summary_nomo_scores`, matching the other summary
  classes ([\#145](https://github.com/JUhalt/nomologR/issues/145)). It
  was `summary.nomo_scores`, which is kept as a second class for one
  release and then removed.
- [`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md)
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)):
  - **Strategy labels.** A strategy is labeled by the method lavaan
    used. When lavaan runs two-stage ML where FIML was requested, as
    with ULS, the strategy reads “Two-stage ML (requested FIML)” in
    `strategies$label`, the print, and the decision log.
  - **The flagging rule.** The half-standard-error flag is described as
    adapted from Schafer and Graham (2002), who judged bias over
    simulated samples. Applied to a difference within one sample, it
    marks a difference to review; sampling variability alone can exceed
    it. The rule is unchanged.
  - **[`summary()`](https://rdrr.io/r/base/summary.html).** It prints
    missing values by variable, fit and reliability by strategy, every
    difference from the reference, and each decision’s recommendation.
    It had printed base R’s listing.
  - **Several strategies.** With more than one comparison strategy, the
    print and summary give each strategy’s differences a table of its
    own. A narrow console had dropped the Strategy column and left rows
    that could not be told apart.
  - **Complete data.** When no modeled variable has a missing value, the
    print names no reference strategy (“Reference: none (complete
    data)”) and no longer points to differences that do not exist, and
    the guided run’s key evidence says so. It had said that only one
    strategy could be fitted, which read as a fitting failure.
  - **Help.**
    [`?nomo_missing`](https://juhalt.github.io/nomologR/reference/nomo_missing.md)
    gives its result in the “fields to read” form the other result pages
    use. `reference` and `fitted_as` are now documented, and so covered
    by the stability policy. `fits`, the refitted models, is named with
    `call`, `object`, and `ordered` as outside the stable interface.
- New [`plot()`](https://rdrr.io/r/graphics/plot.default.html) methods,
  each taking `type`
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)): for
  `nomo_scores`, each score’s validity against Gorsuch’s references; for
  `nomo_missing`, each difference from the reference, in reference
  standard errors.

#### Guided workflow

- The stages of
  [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
  agree with one another
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  - **Estimation settings.** The invariance and network stages refit the
    measurement model with the CFA stage’s `ordered`, `estimator`, and
    `missing` from `settings$cfa`, unless their own settings name them.
    A CFA estimated with FIML, a robust estimator, or ordinal indicators
    used to be refitted downstream as listwise, normal-theory,
    continuous ML, on a different N, with nothing in the log. An
    `estimation_settings:<stage>` row records what was inherited and any
    setting of the stage’s own that differs from the CFA’s; naming one
    as `NULL` in a stage’s settings asks for the default.
  - **Item sets and item types.** Once the CFA is fitted, a
    `cfa_item_set` row says when the measurement model’s items differ
    from the screened scales. An `item_types` row says when the
    exploratory stages treated items as categorical and the CFA treats
    them as continuous.
- [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
  and a `contentvalidR` handoff
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  - **Keying.** `settings$screen$reverse` and `scale_range` are resolved
    one at a time, as
    [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)
    does. Giving either one used to replace the handoff’s declared
    keying entirely. Supplying the response scale a handoff had not
    recorded, which the run asks for, silently dropped the handoff’s
    reverse-keyed items, and supplying `reverse` alone blocked the run
    for want of a range the handoff had. Now each comes from the
    settings if given there, else from the handoff, and a `keying` row
    records a declared value replaced or a response scale supplied.
  - **Unknown items.** A `settings$screen$reverse` that names an item
    outside the run’s scales is refused in both effort modes. With
    `effort = FALSE`, the per-scale item audits used to drop a
    misspelled name without a word.
- [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
  checks what it is given before any stage runs
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)): a scale with
  fewer than three items, an invariance `group` that is not a column of
  the confirmatory data, and a `settings$missing$strategies` name that
  is not a lavaan `missing` option.
- Resuming a run
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  - **Settings.** Settings given when resuming are merged argument by
    argument, and a `settings:<stage>` row records the change. Settings
    for a completed or blocked stage were already refused. The refusal
    now also covers an invariance or network branch that a complete run
    marked not requested, and `scores` or `missing` once the CFA is
    fitted; those settings had been stored unused. At the pause after a
    `"revise"` decision, settings for evidence the run has not computed
    are accepted, since
    [`nomo_revise()`](https://juhalt.github.io/nomologR/reference/nomo_revise.md)
    carries them into the revision.
  - **Guidance.** Resuming with `guidance = nomo_defaults()` no longer
    fails because
    [`nomo_defaults()`](https://juhalt.github.io/nomologR/reference/nomo_defaults.md)
    has gained an element since the run was saved; only a changed value
    stops the resume.
- [`nomo_revise()`](https://juhalt.github.io/nomologR/reference/nomo_revise.md)
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)):
  - **The handoff is kept.** A revision of a run whose scales came from
    content review keeps the `contentvalidR` handoff. The revised run
    was built from the plain scale list, so it lost the handoff’s
    declared reverse keying, the content-review and held-back rows of
    the decision log, and the report’s content-review section, and
    relabeled item membership as researcher input. The revised run now
    carries all of these, and declared keying follows its items.
  - **Departures from content review.** A scale whose items differ from
    those content review carried is recorded as the researcher’s
    definition. Each held-back item a revision reinstates, or carried
    item it removes, gets its own row (`reinstated:<item>`,
    `removed:<item>`) with the rationale of the revision that made the
    change.
  - **Decisions.** A `factor_count` given in `decisions` is used; the
    revision had been refused when the inherited count no longer fitted
    the revised items. `cfa_model` inside `decisions` is refused, since
    the fitted model is the one the `cfa_model` argument gives and the
    lineage records. `decisions` is validated before it is merged, and
    each scale keeps its own inherited rationale.
  - **A priori revisions.** The `revision` row of the log no longer says
    that an a priori revision was evaluated on the sample that motivated
    it. It says that the parent and the revision are evaluated on the
    same sample, or on the same validation rows, so the model that is
    retained still needs confirming in independent data.
- [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
  for a guided run
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  `nomo_table(run, "settings")` gains rows for `scores` and `missing`
  and a `values` column. `nomo_table(run, "recipe")` names
  [`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md),
  [`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md),
  and the careless-responding screen when they were requested.
- The run’s own decision log
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). The
  missing-data row names only the strategies that were fitted, a
  held-back item’s missing status or recommendation is no longer quoted
  as “NA”, and a parallel-analysis count of 0 gets its own request with
  a usable example.
  [`?nomo_run`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
  lists the log’s columns and the values of `source`.

#### Report

- **Breaking:**
  [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
  requires `file`
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). It used to
  default to `"nomologR-report.html"` in the working directory, and CRAN
  policy asks packages not to write to the user’s file space by default.
  A call without `file` now stops with an error that names the argument
  and suggests a path, before anything is written. Calls that give
  `file` are unchanged; to keep the old behavior, pass
  `file = "nomologR-report.html"`.
- [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
  writes the report and nothing else
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). It renders
  in a scratch directory under
  [`tempdir()`](https://rdrr.io/r/base/tempfile.html), which holds the
  copy of the template, the intermediate files, and the figures and is
  removed when the call returns; the finished report is then copied to
  `file`. A render that stopped part-way had left a directory of figures
  beside `file`, and every call left a copy of the template in
  [`tempdir()`](https://rdrr.io/r/base/tempfile.html). A directory
  created for `file` is removed again when the render stops before the
  report is written. The report’s code runs in an environment whose
  parent is the base environment, so objects in the workspace are
  neither read nor changed. The working directory, options, and graphics
  device are left as they were.
- [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
  shows what the run holds, as written
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  - **Model syntax and quotes.** Pandoc reads Markdown inside table
    cells, so lavaan’s `~~` vanished from the modification-index,
    network, and decision tables, `a*x1 + a*x2` lost its asterisks, and
    straight quotes became typographic. Cells, headings, and notes built
    from data are now escaped, including the content-review table of a
    `contentvalidR` handoff.
  - **Text that starts like a list.** A rationale beginning “1) …” or
    “(a) …” became a numbered list in the HTML report, which lost the
    typed marker and ran on through the rows after it. Such cells are
    shown as typed.
  - **Call history.** The workflow’s calls are printed as R code, so a
    copied call parses.
  - **Numbers.** p values read “\< .001” where they read 0, counts and
    degrees of freedom are whole numbers, and each statistic has the
    precision and leading zero printed output gives it. Proportions
    stored as `pct_*` are shown as percentages: 3% missing had read
    0.03. Residual correlations have three decimals; with two, every row
    of the EFA residual table read 0.00.
  - **Deviations.** A scale whose name contains “post”, “partial”,
    “deviation”, or “revision”, such as `PostpartumDepression`, no
    longer has its scale definition and factor count listed under
    “Deviations and post hoc decisions”.
  - **Missing data.** With complete data the section says the reference
    strategy was not fitted; it had said “No comparison strategy was
    fitted” under a table showing one. Strategies are named (“FIML”, not
    `ml`) in every table.
  - **Title.** The title is shown as given. Inline R code in it had been
    run, backslashes dropped, and HTML interpreted.
  - **Software citations.** Each DOI is given once, as its
    `https://doi.org/` address.
  - **Careless responding.** The evidence table keeps the rows that say
    why an index has no value.
- [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
  labels and rounds what it shows as printed output does
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  - **Bartlett’s test.** The supporting-adequacy row reads “Bartlett’s
    test, p”, since its Value is the p value, beside the KMO statistic.
  - **Paused runs.** A run that paused says that each stage it never
    started, the CFA as well as the network, “was not reached”, not that
    it “was not completed”, which read as though it had been requested.
    The stage the run paused at “was not completed”.
  - **Network hypotheses.** A standardized correlation has no leading
    zero, as in [`print()`](https://rdrr.io/r/base/print.html) and the
    APA table, and an estimate just off a bound of its predicted region
    shows the decimals that tell them apart. The region reads as
    [`print()`](https://rdrr.io/r/base/print.html) writes it, “\>=
    0.20”, not “\[0.2, +Inf)”. Elsewhere in the report the estimate
    reads the same: the theory-concordance rows of the flagged evidence
    and the full evidence trace give the estimate and its region as the
    hypotheses table does, and the replication table and the
    missing-data differences show a standardized association without a
    leading zero (“.151”, not “0.151”). Among the missing-data
    differences a factor correlation drops it too, as in
    [`print()`](https://rdrr.io/r/base/print.html).
  - **Scores.** A validity just below Gorsuch’s .90, or a correlational
    accuracy just short of .05, shows the decimal that tells them apart,
    “.903”, as [`print()`](https://rdrr.io/r/base/print.html) does.
  - **Settings and logs.** A stage configured with no setting of its own
    shows “defaults”, not R’s “list()”, and a log’s reference stored as
    the text TRUE or FALSE reads “yes” or “no”. Other text that reads
    TRUE or FALSE, such as an item label, is shown as written.
  - **Intervals.** An interval’s headings carry its level, taken from
    the result, such as “Omega 90% CI lower” for a reliability interval
    bootstrapped at 90%, and “Equivalence 90% CI lower” beside the
    network’s 95% intervals. A reliability analysis run without an
    interval (`ci = "none"`) gives no level to the empty bound columns
    the report names as left out.
  - **Abbreviations.** The closing table defines every estimator a CFA
    can name, `DWLS` among them, in the words
    [`summary()`](https://rdrr.io/r/base/summary.html) uses. Revised MAP
    (TR4) is defined from the trace of the fourth power of the
    partial-correlation matrix; the table had called it an average of
    fourth powers.
  - **Session information.** It is printed at 80 columns, as the
    component summaries are, whatever the width of the console that
    rendered the report.
  - **References in words.** A missing-data difference flagged against
    “half a reference standard error” shows the decimals that tell it
    from .5, “0.503”, not “0.50”.

#### APA tables and `nomo_table()`

- [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
  no longer misreports what a table shows
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  - **Reliability.** The interval heading carries the level the
    intervals were computed at, such as `ω [90% CI]`, and the note gives
    the method and the number of bootstrap draws. The alpha column and
    its sentence are left out when no alpha was computed. Omega for
    ordered indicators is named: categorical omega for the observed
    ordinal scores (Green & Yang, 2009), or omega for the latent
    responses.
  - **Invariance.** A level fitted with releases is labeled “Partial
    scalar”, and a specific note names the freed parameters. The note
    gives the group sizes, *N*, and the estimator, and says when the
    chi-squares are scaled statistics and CFI and RMSEA robust values.
    The first model’s change cells are blank, because no model precedes
    it.
  - **Fit.** The note spells out the estimator, such as “maximum
    likelihood with robust standard errors and a scaled test statistic
    (MLR)”. The network fit table reports the cases analyzed, not the
    rows supplied, and mentions the validation sample when there is one.
    Degrees of freedom that are not whole keep two decimals.
  - **Hypotheses.** Each prediction is given with its region, such as
    “Negligible, \[-.15, .15\]”. A
    [`negligible()`](https://juhalt.github.io/nomologR/reference/nomo_expectations.md)
    prediction shows the equivalence interval its concordance is judged
    on. The evidence labels are the ones the console prints, such as “In
    region, imprecise”, and the note defines each label the table shows.
  - **Factor correlations.** A correlation the model fixes, such as one
    set by `A ~~ 0*B`, is no longer tabled as an estimate with a \[.00,
    .00\] interval; the note lists the pairs left out. A model that
    estimates no factor correlation stops with the reason. For a
    bifactor model, which fixes every one, the call had returned a table
    of zeros; for a higher-order model, the error had said that the
    model has one factor.
- [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
  notes and layout follow APA style more closely
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). Some
  headings and cells change, so code that reads `body` by column name
  may need updating.
  - Every abbreviation in a heading is defined in the note, CI and *r*
    among them, and an em dash is explained wherever one appears.
  - Without `number`, the number line is left out; it had been printed
    as a bare “Table”.
  - Knitted, the general, specific, and probability notes are separate
    paragraphs, and each column’s share of the width follows its widest
    entry.
  - Knitted to PDF, Greek letters and math symbols are written as TeX
    math, so the default `pdflatex` engine compiles the tables. It used
    to stop at the first `χ`.
- [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
  reports what the result holds, as the console does
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  - **AVE.** An AVE that would round to the review reference shows the
    decimal that tells them apart, “.497” beside a reference of “.50”,
    as [`print()`](https://rdrr.io/r/base/print.html) does. Other cells
    keep two decimals.
  - **Sample.** The reliability and validity tables give the estimator
    and the number of cases analyzed, as the other tables do; their
    notes had given neither. Every table whose model used
    full-information maximum likelihood on data with incomplete cases
    says so, since *N* then counts them. With no missing values, there
    is no such sentence. A table from a WLSMV fit names WLSMV, not the
    `DWLS` lavaan files it under.
  - **Improper solutions.** When lavaan’s admissibility check did not
    pass, as with a negative variance estimate, the note of a CFA,
    reliability, or validity table says so, as
    [`summary()`](https://rdrr.io/r/base/summary.html) does. A
    standardized loading that is not finite is explained as such; the
    note had called it “not estimated”, though lavaan estimated it.
- [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
  leaves out what a table cannot show
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  - **One invariance model.** A table of the configural model alone has
    no change columns, which had been four empty columns, and its note
    neither defines the change symbol nor says that each model adds
    constraints.
  - **Narrow console.** [`print()`](https://rdrr.io/r/base/print.html)
    leaves out a specific note whose marker is only in columns not shown
    for width. The notes it keeps keep their letters, so each still
    matches its cells in `x$body`.
  - **Formulas.** The retest note’s formula for the smallest detectable
    change, 1.96 × √2 × *SEM*, is no longer broken across lines in the
    console.
- [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
  refuses invalid arguments it used to ignore
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)): a `type` for
  a result that has one table
  ([`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md),
  [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md)),
  and a `title` that is not a single string, which was pasted together.
- [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)):
  - **Other objects.** An object without tables is refused with the list
    of supported classes; the error had been base R’s “no applicable
    method”.
  - **Hypotheses.** A `nomo_hypotheses` object has one table, so a
    `type` is an error; it used to be ignored.
  - **Empty tables.** `"partial"` for an invariance analysis without
    releases and `"replication"` for a network without validation data
    return a tibble with no rows and the table’s usual columns. They had
    returned a tibble with no columns.
- [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) on a
  result object no longer runs the analysis again
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). A result is
  a list that keeps the call that made it, and base R’s method for a
  list evaluated that call again, for the object it returned too,
  without end. `as.data.frame(x$partial)` on an invariance result
  stopped with “node stack overflow”, and a fitted object whose
  arguments were in scope was fitted again and again.
  - **Results.** For every result that keeps its call, the conversion
    stops with a message that points to
    [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md).
    For a
    [`nomo_split()`](https://juhalt.github.io/nomologR/reference/nomo_split.md)
    result the message names `calibration` and `validation`.
  - **[`nomo_partial()`](https://juhalt.github.io/nomologR/reference/nomo_partial.md).**
    [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html)
    returns its `releases`.
  - **Unchanged.** A result that keeps no call, such as that of
    [`nomo_power_rmsea()`](https://juhalt.github.io/nomologR/reference/nomo_power_rmsea.md)
    or
    [`nomo_single_indicator()`](https://juhalt.github.io/nomologR/reference/nomo_single_indicator.md),
    converts as before, and every result is still a list.

#### Methods registry

- `nomo_methods(x)`, and so the methods section of
  [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md),
  credits what ran
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  - **Estimator.** A CFA is credited from the estimator the result
    records. ML and its robust forms are maximum likelihood, and WLSMV
    is credited only for ordered indicators. `ULS`, `GLS`, `WLS`,
    `DWLS`, and `ULSMV` had been credited as maximum likelihood, or as
    WLSMV when indicators were ordered; a new registry entry,
    `cfa_other_estimator`, now credits them.
  - **Extraction and rotation.** An EFA is credited with its extraction
    for every `fm`: MINRES for `minres`, `uls`, `ols`, and `old.min`,
    and a new entry, `common_factor_extraction`, for `ml`, `pa`, `wls`,
    `gls`, `minchi`, and `alpha`, which had been credited with none. Any
    oblique rotation is credited as “Oblique rotation”, varimax as
    before, another orthogonal rotation by a new entry,
    `orthogonal_rotation_other`, and a solution that was not rotated
    with no rotation; it had been credited with varimax.
  - **Equivalence testing.** It is credited only where a test could run:
    in
    [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md),
    when a hypothesis has an equivalence interval; in
    [`nomo_hypotheses()`](https://juhalt.github.io/nomologR/reference/nomo_hypotheses.md),
    when a negligible prediction states its region. A bare
    [`negligible()`](https://juhalt.github.io/nomologR/reference/nomo_expectations.md)
    had credited it.
- The registry’s text, dates, and references are corrected
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). Values in
  [`nomo_methods()`](https://juhalt.github.io/nomologR/reference/nomo_methods.md)
  change; its columns do not.
  - **What each method estimates.** Revised MAP is the trace of the
    fourth power of the partial-correlation matrix, not a mean of
    fourth-power correlations. Coefficient alpha equals reliability
    under essential tau-equivalence and is a lower bound when loadings
    differ. KMO is the sum of squared correlations divided by that sum
    plus the squared partial correlations. The scaled-and-shifted
    difference test is shifted to match a chi-square’s mean and
    variance, not to stay positive.
  - **Dates.** Change-in-fit evidence for invariance cites Cheung and
    Rensvold (2002) and is dated 2002, not 2007. Bootstrap intervals for
    reliability are no longer dated 2016 from a later evaluation;
    `introduced` is `NA`.
  - **References.** Short citations follow APA 7, with “et al.” for
    three or more authors. Rönkkö and Cho (2022) has its pages,
    Satorra (2000) its editors, and Fokkema and Greiff (2017) its
    subtitle.
- A wrong `stage` or `lineage` in
  [`nomo_methods()`](https://juhalt.github.io/nomologR/reference/nomo_methods.md)
  is reported in the package’s form for a wrong choice, “`stage` must be
  one or more of …”
  ([\#144](https://github.com/JUhalt/nomologR/issues/144)).
- `nomo_methods(stage = , lineage = )` takes a value shortened as far as
  it still names one choice, such as `stage = "rel"` for
  `"reliability"`, as the package’s other choice arguments do
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). It had
  refused one under the error those arguments share. That error now
  shows a missing value as `NA`, not as the string “NA”.

### Output style shared with contentvalidR ([\#144](https://github.com/JUhalt/nomologR/issues/144))

nomologR and `contentvalidR` now print, plot, and tabulate in one style,
so a project that uses both reads as one. The changes are to what is
shown. No field, argument,
[`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
type, or decision-log column changes for it; the observations in
decision logs follow the same number rules.

- **Headers.** Every [`print()`](https://rdrr.io/r/base/print.html) and
  [`summary()`](https://rdrr.io/r/base/summary.html) begins with its
  class and a title, such as `<nomo_cfa> Confirmatory factor analysis`
  and `<nomo_cfa summary> Confirmatory factor analysis`. A technique
  taken from one source names it on the next line.
- **Numbers by kind.** Each statistic has one precision and one
  leading-zero rule wherever it is printed.
  - **Leading zeros.** A statistic bounded by 1 drops the zero, such as
    “CFI .973”, a factor correlation, omega, AVE, power, or a *p* value.
    One that can exceed 1 keeps it, such as “TLI 0.965”, RMSEA, HTMT, or
    a loading.
  - **References.** A reference is written like the value it is compared
    with (“.950” beside CFI). A flagged value shows the decimals that
    tell it from its reference: “The communality, .3997, is below the
    review reference .40.” A flag on an item, a loading, or an AVE calls
    the value it is read against a review reference, in the item audit,
    the EFA, the CFA, and
    [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
    alike; the EFA and the item audit had called it a teaching
    reference.
  - **Rounding.** Display rounds half away from zero, as `contentvalidR`
    does, so .625 prints .63. A value that rounds to zero never prints
    with a sign.
  - **Tests.** A test reads “chi-square(34) = 75.83, p \< .001”, and a
    difference test “Delta chi-square(1) = 46.91, p \< .001”. A *p*
    value that would round to 1.000 prints “p \> .999”, in the console,
    in
    [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
    cells, and in decision-log observations.
  - **Missing values.** A missing value prints “–” in console tables;
    APA tables keep the em dash. An interval with a missing bound prints
    “–”, never half of it.
- **Width.** Prose stops at 79 columns on a wide console, and wrapped
  text never breaks inside a statistical clause such as “p \< .001” or
  “\[0.28, 0.51\]”, nor inside “Delta chi-square”, a page citation such
  as “p. 260”, a short call such as `nomo_table(x, "criteria")`, or a
  column named in a “Not shown for width” line. On a narrow console a
  table first narrows the space between its columns, then drops columns
  from the right. It never drops a status or *p* column, and a line
  beneath it names each dropped column and the call that shows it. The
  columns left take their usual spacing again when it fits, and a note
  that explains a dropped column is left out with it.
- **Flagged sections.** Each output has one “Flagged” section, with
  concern before review. A bullet names the unit and its status, as in
  “- b5 (Review): …”, and units with the same explanation are listed
  together. Counts of flags name concern first too, as in “Flags: 1
  concern, 2 review”. In a summary, an observation ends with a full stop
  before its recommendation, also when it is a lavaan message that has
  none.
- **Status words.** A flag reads “Review”, “Concern”, or “Not computed”
  in a table and at the start of a line, and a cell without a flag is
  blank. Other statuses are in sentence case (“Converged: yes”, “Origin:
  a priori”), and “a priori” and “post hoc” take no hyphen. The “Meets”
  column of
  [`nomo_power_simulate()`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md)
  reads “Yes” or “No”.
- **Abbreviation keys.** Every abbreviation an output shows is defined
  in it, under “What these columns mean” or “Abbreviations”.
- **Pointer lines.** Each [`print()`](https://rdrr.io/r/base/print.html)
  ends with a line that names where the rest is, such as `summary(x)` or
  `nomo_table(x, "fit")`.
- **Plot symbols.** A plot draws a status by shape, and repeats it in
  color: a filled circle for no flag, an open circle for review (it was
  a triangle), a filled square for concern, and a cross for not
  computed. A legend appears whenever a point is flagged. Reference
  lines are dashed and named, an axis for a statistic that cannot exceed
  1 drops the leading zero, and captions wrap to the plot. A value that
  cannot be drawn, such as a CFA loading with no finite standardized
  value or a reliability coefficient that was not computed, is named in
  the caption, and the legend lists only the statuses drawn.
- **APA tables.** [`print()`](https://rdrr.io/r/base/print.html) of an
  APA table opens with the `<nomo_apa_table>` header and fits the
  console: a table too wide wraps its long headings and text cells, then
  drops columns from the right and names them. A note marker prints as
  “(a)” in the cell and before its note. In the HTML report, the
  manuscript tables have APA rules (above the table, beneath the
  headings, below the table) and no rule under each row.
- **The report.** Flags, statuses, and origins use the words above. A
  note at the top says how values are rounded and what the dash and the
  flag words mean, and a closing “Abbreviations” table defines every
  abbreviation the report shows. Evidence flagged for review or concern
  is under “Flagged”, concern first. Columns with no value in any row
  are left out, and a note names them. Component summaries are printed
  at 80 columns whatever the width of the console that rendered the
  report.

Where one class changes more than that:

- **[`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md).**
  “Items in correlation diagnostics” replaces “Relationship eligible”,
  and one line says why category items have no correlations. The
  item-rest plot is now a dot plot. The evidence map and the item-rest
  plot no longer have a “note” level or green bars.
- **[`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  and
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md).**
  Agreement between two criteria is no longer called “strong converging
  evidence”, and zero factors has its own text. Bartlett’s test is
  written as other tests are, and is marked approximate for non-Pearson
  correlations. Percentiles read as ordinals (“93rd”). When original and
  revised MAP disagree, the review flag says so and gives both counts
  (“The two MAP forms disagree: revised MAP (TR4) reaches its minimum at
  1 factor, original MAP (TR2) at 0.”). In the EFA, checks of the
  solution itself, such as identification or convergence, are listed
  under “Flagged”, each under what it checks (“- Identification
  (Concern): …”) or the item of a Heywood case.
- **[`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
  and
  [`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md).**
  The chi-square line says which test it is, such as the Yuan-Bentler
  scaled test statistic. The summary of a CFA that did not converge
  shows no loadings, correlations, or fit. Correlations a model fixes,
  such as a bifactor model’s zeros, are named as fixed. Pairs read “A
  vs. B”. A weak loading’s flag is worded as
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
  words it, “Standardized loading 0.34 is below the review reference
  0.50 in absolute value”, so a guided run lists the two flags on one
  bullet. The summary’s residual correlations drop the leading zero, as
  in the EFA. In the comparison’s measurement evidence, a reliability,
  AVE, or HTMT2 value that would round to its review reference shows the
  decimal that tells them apart, “.497” beside an AVE reference of
  “.50”, as
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
  prints it.
- **[`nomo_model()`](https://juhalt.github.io/nomologR/reference/nomo_model.md).**
  [`print()`](https://rdrr.io/r/base/print.html) starts with a
  `<nomo_model>` header and wraps its identification notes.
- **[`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md),
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md),
  and
  [`nomo_hierarchical()`](https://juhalt.github.io/nomologR/reference/nomo_hierarchical.md).**
  Intervals are in a column of their own. The validity print counts
  flags by name (“Separation flags: none (1 pair)”), and the summary
  states an AVE flag in the print’s words, “AVE .43 is below the review
  reference .50”, before what to inspect. The hierarchical model-choice
  caution is information shown in the summary, not a review flag on
  every model, and [`summary()`](https://rdrr.io/r/base/summary.html)
  includes the factor-score table.
- **[`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md).**
  The tables are headed “Fit by level”, “CFI change”, and “Delta
  chi-square”. The fit table has no cumulative “Constraints” column,
  which had pushed RMSEA and SRMR out at 80 columns; a line beneath it
  says what each level adds, such as
  `Held equal: loadings from metric; intercepts from scalar, except ag3 ~ 1.`
  The fit and change plots angle the level names, and the local-strain
  plot gives each level its own panel.
- **[`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
  and
  [`nomo_hypotheses()`](https://juhalt.github.io/nomologR/reference/nomo_hypotheses.md).**
  Shorter status words, such as “In region, imprecise” and “Replicated”,
  keep the status columns on an 80-column console. A
  [`negligible()`](https://juhalt.github.io/nomologR/reference/nomo_expectations.md)
  prediction shows the equivalence interval its concordance is judged
  on, post hoc predictions are marked “(post hoc)”, and a bare
  [`negligible()`](https://juhalt.github.io/nomologR/reference/nomo_expectations.md)
  draws no theory-compatible band. A flag about a relation names it as
  its unit, as in “- Agency \<-\> Persistence (Review): The relation …”,
  without backticks, and relations with one explanation share a bullet.
  [`print()`](https://rdrr.io/r/base/print.html) counts every flag the
  object holds (“Total flags: 0 concern, 4 review”), also those it
  leaves to the hypothesis tables and to
  [`summary()`](https://rdrr.io/r/base/summary.html); with none, it
  reads “Total flags: no flags”, as the measurement context and model
  fit beside it do. When standardized and unstandardized hypotheses are
  mixed, the effects plot draws each scale in a panel with its own axis.
- **[`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md)
  and
  [`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md).**
  The parallel-model test is printed once, as in “Delta chi-square(16) =
  171.84, p \< .001”, and each note is one bullet per factor under
  “Flagged”.
- **[`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md).**
  Statuses are in sentence case and stages in words. A blocked run is
  shown as one block that says what failed and what to do.
  [`summary()`](https://rdrr.io/r/base/summary.html) lists each
  component flag under “Flagged”, where it was raised, and names each
  fit index’s version. A network flag about a relation is written as the
  network’s own output writes it, as in “- Agency \<-\> Persistence in
  the network (Review): The relation …”, without backticks. The samples
  of a split are named as
  [`nomo_split()`](https://juhalt.github.io/nomologR/reference/nomo_split.md)
  names them: “Sample design: calibration and validation samples”, then
  “Calibration cases” and “Validation cases”.

### Additions to the documented interface

Everything below is new since 0.9.0. The stability policy covers the
functions, arguments, fields, and table types as it covers the rest of
the interface. The exception is the two experimental functions,
[`nomo_method_variance()`](https://juhalt.github.io/nomologR/reference/nomo_method_variance.md)
and
[`nomo_power_simulate()`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md),
whose output may change during 1.x without a deprecation period.

- **New functions.**
  [`nomo_esem()`](https://juhalt.github.io/nomologR/reference/nomo_esem.md),
  [`nomo_invariance_longitudinal()`](https://juhalt.github.io/nomologR/reference/nomo_invariance_longitudinal.md),
  [`nomo_method_variance()`](https://juhalt.github.io/nomologR/reference/nomo_method_variance.md)
  (experimental),
  [`nomo_power_rmsea()`](https://juhalt.github.io/nomologR/reference/nomo_power_rmsea.md),
  [`nomo_power_simulate()`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md)
  (experimental),
  [`nomo_retest()`](https://juhalt.github.io/nomologR/reference/nomo_retest.md),
  and
  [`nomo_single_indicator()`](https://juhalt.github.io/nomologR/reference/nomo_single_indicator.md).
  Each has [`print()`](https://rdrr.io/r/base/print.html), and each but
  the last has [`summary()`](https://rdrr.io/r/base/summary.html),
  [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md),
  and
  [`nomo_methods()`](https://juhalt.github.io/nomologR/reference/nomo_methods.md).
  New dataset `nomo_demo_longitudinal`.
- **New arguments.** `single_indicators` in
  [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md),
  and `type` in [`plot()`](https://rdrr.io/r/graphics/plot.default.html)
  for a `nomo_reliability` object. `file` in
  [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
  has no default.
- **New settings.** `long_string_min_items` in
  [`nomo_defaults()`](https://juhalt.github.io/nomologR/reference/nomo_defaults.md).
- **New result fields.**
  - [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md):
    `long_string_min_items` and `long_string_rule_applied` in
    `effort_settings`.
  - [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md):
    `min_pairwise_n`.
  - [`nomo_split()`](https://juhalt.github.io/nomologR/reference/nomo_split.md):
    `rng_kind`.
  - [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md):
    `reference` and `attention` in `latent_correlations`; `missing` and
    `n` in `htmt_status`.
  - [`nomo_hierarchical()`](https://juhalt.github.io/nomologR/reference/nomo_hierarchical.md):
    `brief` in `notes`, a one-sentence version of each note.
  - [`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md):
    `rows`.
  - [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md):
    `n_used`, `group_n`, `ordered_detected`, `fit_variants`, and
    `latent_means`.
  - [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md):
    `model_changes`, `n_used`, `validation_n_used`, `single_indicators`,
    and `single_indicator_sensitivity`; `chisq_version` and
    `index_version` in `fit_evidence`; `fit` and `structural_test` in
    `measurement_context`.
- **New values.** `"undetermined"` in
  [`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md)’s
  `relation`; `"direction_concordant_above_magnitude"` in
  [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)’s
  `concordance`; `"residual_association"` in its `evidence_scope`;
  `"network_validation"` in the `stage` of its decision log.
- **New
  [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
  types and columns.** `"latent_means"` for
  [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md);
  `"single_indicators"` and `"sensitivity"` for
  [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md),
  whose `"fit"` table gains `chisq_version` and `index_version`;
  `missing` and `n` in `"htmt_status"` for
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md);
  `brief` in `"notes"` for
  [`nomo_hierarchical()`](https://juhalt.github.io/nomologR/reference/nomo_hierarchical.md).
  [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
  has a method for every other object, which stops with the supported
  classes.
- **New
  [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
  method.** For
  [`nomo_retest()`](https://juhalt.github.io/nomologR/reference/nomo_retest.md)
  results.
- **New [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html)
  method.** For
  [`nomo_partial()`](https://juhalt.github.io/nomologR/reference/nomo_partial.md)
  objects; it returns `releases`.
- **New [`plot()`](https://rdrr.io/r/graphics/plot.default.html) and
  [`summary()`](https://rdrr.io/r/base/summary.html) methods.**
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) for
  `nomo_scores`, `nomo_missing`, and `nomo_power` objects, and
  [`summary()`](https://rdrr.io/r/base/summary.html) for `nomo_missing`
  objects. [`summary()`](https://rdrr.io/r/base/summary.html) of a
  `nomo_scores` object has class `summary_nomo_scores`.
- **New decision-log rows**, named by their `metric`, or by their `id`
  in a guided run’s own log.
  - [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md):
    `keying_not_used`, `out_of_range`, `item_rest_not_computed`,
    `mahalanobis`, `per_scale_indices`, `keying_completed`, and
    `scales_override`.
  - [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md):
    `parallel_null_iterations`.
  - [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md):
    `heywood`, `convergence`, `identification`, and `engine_warnings`.
  - [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md):
    `scaled_test_unavailable`.
  - [`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md):
    `improper_solution`.
  - [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md):
    `single_indicator_factor`, `parameterization`, and `bootstrap_ci`.
  - [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md):
    `latent_correlation`, `htmt_missing_data`, `htmt_single_indicator`,
    and `parameterization`.
  - [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md):
    `latent_means`, `latent_means_fixed`, `cases_used`,
    `engine_warning`, and `comparison_warning`.
  - [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md),
    [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md),
    and
    [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md):
    `ordered_detected`;
    [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
    also `cases_used`, `model_fit`, `relation_constrained`,
    `relation_auto_freed`, `residual_association`, and
    `unstandardized_metric`.
  - [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md):
    `keying`, `estimation_settings:<stage>`, `settings:<stage>`,
    `cfa_item_set`, and `item_types`;
    [`nomo_revise()`](https://juhalt.github.io/nomologR/reference/nomo_revise.md):
    `reinstated:<item>` and `removed:<item>`.
- **Conventions in returned tables.** A new section of
  [`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md)
  records three differences between tables that are kept as they are
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)).
  - **Proportions.** Columns named `pct_*` (`pct_missing` in
    [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)
    and
    [`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md),
    `pct_incomplete`, `pct_dropped`) hold proportions from 0 to 1, as do
    `*_prop` and `proportion_*` columns. `percent_unique` in
    [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md),
    and its reference in
    [`nomo_defaults()`](https://juhalt.github.io/nomologR/reference/nomo_defaults.md),
    are percentages.
  - **Flags.** Stored flags use three vocabularies: `KEEP`, `REVIEW`,
    and `STRONG REVIEW` in the loading tables of
    [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md),
    [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md),
    and
    [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md);
    `none`, `review`, and `concern` in the item review of
    [`summary()`](https://rdrr.io/r/base/summary.html) for
    [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md);
    and `info`, `review`, and `concern` in decision logs and the other
    evidence tables, which may also mark a value that could not be
    computed as `unavailable`. The section gives the one wording that
    printed output, plots, and reports use for each.
  - **P-values.** A p-value is `p_value`, with two exceptions that keep
    `pvalue`: lavaan’s parameter tables, and the fit tables that keep
    [`lavaan::fitMeasures()`](https://rdrr.io/pkg/lavaan/man/fitMeasures.html)
    names (`chisq`, `pvalue`, `cfi`, …). These are the `models` of
    [`nomo_esem()`](https://juhalt.github.io/nomologR/reference/nomo_esem.md),
    [`nomo_method_variance()`](https://juhalt.github.io/nomologR/reference/nomo_method_variance.md),
    and
    [`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md),
    and the fit of
    [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md)
    and
    [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md).
    The fit tables of
    [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
    (long by design) and
    [`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md)
    use `chi_square`, `p_value`, `CFI`, ….

### The CRAN review and a new lavaan

CRAN returned 0.3.0 with two requests: not to write to the user’s file
space by default, and not to modify the global environment.

- **No default write path.**
  [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
  requires `file`, and writes the report and nothing else (see
  “Report”).
- **Random-number state.**
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md),
  [`nomo_split()`](https://juhalt.github.io/nomologR/reference/nomo_split.md),
  [`nomo_power_simulate()`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md),
  and
  [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md)
  set their seed with
  [`withr::with_seed()`](https://withr.r-lib.org/reference/with_seed.html).
  The check
  [`nomo_power_simulate()`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md)
  makes of the population’s variances under `standardized = TRUE` draws
  its data inside
  [`withr::with_preserve_seed()`](https://withr.r-lib.org/reference/with_seed.html).
  Results for a given seed are unchanged, and the caller’s random-number
  state is left as it was. No code in the package assigns or removes
  `.Random.seed` in the global environment any more, or writes anything
  else there; `withr` saves and restores the state. `withr` (\>= 3.0.2)
  joins `Imports`; ggplot2 already imports it, so it is not a new
  package among the dependencies.
- **`nomo_reliability(ci_seed = )`.** lavaan still seeds the bootstrap
  draws, so intervals for a given seed and worker count are the same.
  Two cases are fixed. A seeded bootstrap on more than one worker
  (`ci_ncpus`), in a session that had not yet drawn a random number,
  left the session on the `"L'Ecuyer-CMRG"` generator. A bootstrap that
  failed part-way could leave the session on the bootstrap’s seed.
- **Options.**
  [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md),
  called from inside another knitted document, sets knitr’s
  duplicate-label option and chunk options for its render through
  `withr`, which registers the restore where the change is made. One
  function had changed them and returned the restore for its caller to
  run. The caller’s options are left as they were, as before, also when
  the render stops with an error.
- **Examples.** Every exported function has examples that run in the
  ordinary check, except
  [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
  and
  [`nomo_revise()`](https://juhalt.github.io/nomologR/reference/nomo_revise.md),
  whose examples stay in `\donttest{}`.
- **Suggested packages.** The examples and tests that need `rmarkdown`
  are skipped without it, and `covr`, which no package code uses, is no
  longer in `Suggests`.

lavaan 0.7-3 changed the default generator of
[`lavaan::simulateData()`](https://rdrr.io/pkg/lavaan/man/simulateData.html),
so the same seed gives other data than under earlier versions.
Estimation is not affected.

- **Examples and articles.** None draws data with
  [`lavaan::simulateData()`](https://rdrr.io/pkg/lavaan/man/simulateData.html)
  any more. The example of
  [`nomo_method_variance()`](https://juhalt.github.io/nomologR/reference/nomo_method_variance.md)
  uses the social-desirability items of `nomo_demo_network` as the
  marker, and the measurement-evidence article simulates its marker
  example with base R, so both give the same output under every lavaan
  version. The test fixtures are drawn with base R too.
- **[`nomo_power_simulate()`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md).**
  It still generates its samples with
  [`lavaan::simulateData()`](https://rdrr.io/pkg/lavaan/man/simulateData.html),
  so a `seed` reproduces a study only under the same lavaan version. Its
  help page says so.

### New methods ([\#129](https://github.com/JUhalt/nomologR/issues/129))

- Sample-size planning
  ([\#129](https://github.com/JUhalt/nomologR/issues/129)).
  - [`nomo_power_rmsea()`](https://juhalt.github.io/nomologR/reference/nomo_power_rmsea.md)
    gives the power of MacCallum, Browne, and Sugawara’s (1996) RMSEA
    tests of close, not-close, and exact fit, or the smallest N reaching
    a target power. It reproduces their sample sizes (for example, 132
    for close fit and 178 for not-close fit at 100 df). The degrees of
    freedom come from a model string,
    [`nomo_model()`](https://juhalt.github.io/nomologR/reference/nomo_model.md),
    [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md),
    or a single-group lavaan fit. A multi-group fit is refused, because
    lavaan’s RMSEA for several groups carries a factor of the square
    root of their number. So is a `rmsea_null` that contradicts `test`:
    the test of exact fit needs a null of 0.
  - [`nomo_power_simulate()`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md)
    is Muthén and Muthén’s (2002) Monte Carlo approach. It generates
    data from a population model with values, fits the analysis model at
    each N, and reports convergence, improper solutions (Wolf et al.,
    2013), parameter and standard-error bias, coverage, and power. It
    also gives the smallest simulated N meeting their references: biases
    within 10%, coverage .91 to .98, and power .80 for the focus
    parameters. The references hold for every parameter given a
    population value. The result records the `seed` and the call.
    Estimates are in the metric `lavaan::sem(std.lv = TRUE)` sets, so a
    latent regression is not a standardized coefficient; the help page
    shows how the two differ. It warns when `standardized = TRUE` cannot
    give the observed variables unit variance, and names the variances
    the population implies.
    [`nomo_power_simulate()`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md)
    is experimental: it may change during 1.x without a deprecation
    period.
  - **Other outputs.**
    [`summary()`](https://rdrr.io/r/base/summary.html),
    [`plot()`](https://rdrr.io/r/graphics/plot.default.html) (the RMSEA
    power curve, or a simulation’s power by sample size for each focus
    parameter), and
    [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md):
    `"power"` for
    [`nomo_power_rmsea()`](https://juhalt.github.io/nomologR/reference/nomo_power_rmsea.md),
    and `"summary"` or `"parameters"` for
    [`nomo_power_simulate()`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md).
- New
  [`nomo_esem()`](https://juhalt.github.io/nomologR/reference/nomo_esem.md)
  fits a measurement model as exploratory structural equation modeling
  (ESEM) beside its CFA
  ([\#129](https://github.com/JUhalt/nomologR/issues/129)). Every item
  may load on every factor, so the cross-loadings a CFA fixes at zero
  are estimated, and the model still gives fit and standard errors
  (Asparouhov & Muthén, 2009).
  - **Rotation.** By default it uses the target rotation Marsh, Morin,
    Parker, and Kaur (2014) recommend for an a priori structure (Browne,
    2001): each item’s own loading is free and its cross-loadings are
    rotated towards zero. Geomin is available too.
  - **The comparison.** It reports both models’ fit (`models`), their
    factor correlations and the change between them
    (`factor_correlations`), and their difference test (`comparisons`);
    the two lavaan fits are in `fits`. The ESEM is flagged for review
    when it fits better on TLI and RMSEA, which penalize its extra
    parameters; lower ESEM factor correlations then show that the CFA’s
    zero cross-loadings are inflating them. Cross-loadings at or above
    `efa_crossloading_reference` and main loadings below
    `efa_loading_reference` are flagged as evidence about items, not
    instructions.
  - **Problems are kept.** lavaan’s warnings are in `engine_warnings` (a
    list with `ESEM`, `CFA`, and `comparison`) and in the decision log.
    A negative variance, a standardized loading above 1, or a latent
    correlation above 1 in either model is logged as a concern and shown
    under “Flagged”. A model that does not converge stops the call with
    a message that names it and quotes lavaan. Cases lavaan did not use
    are reported: `data_n`, a line such as “Cases: 473 of 500 used” in
    the print and summary, and a `cases_used` row for review.
  - **Other outputs.** [`print()`](https://rdrr.io/r/base/print.html),
    [`summary()`](https://rdrr.io/r/base/summary.html),
    [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md),
    [`nomo_methods()`](https://juhalt.github.io/nomologR/reference/nomo_methods.md)
    (which credits WLSMV for ordered indicators and FIML when it was
    requested, as for
    [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)),
    and a section in the measurement-evidence article, where ESEM finds
    both features built into `nomo_demo_continuous`.
- New
  [`nomo_method_variance()`](https://juhalt.github.io/nomologR/reference/nomo_method_variance.md)
  for common method variance, following Williams, Hartman, and
  Cavazotte’s (2010) comprehensive CFA marker technique
  ([\#129](https://github.com/JUhalt/nomologR/issues/129)). Given a
  measurement model and the indicators of a marker variable, it runs the
  three phases the authors specify:
  - **Model comparisons.** It fits the CFA, Baseline, Method-C,
    Method-U, and Method-R models (`models`, with the scaled chi-square
    and robust indices under a robust estimator, as
    [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
    reports them), and compares them (`comparisons`) to test whether
    marker-based method variance is present, whether its effects are
    equal, and whether it biases the substantive correlations. With
    Method-U retained, a presence test that is not significant under
    equal effects is qualified, flagged for review, and reported with
    its test against Method-U.
  - **Reliability decomposition.** It splits each factor’s reliability
    into substantive and method parts (`reliability`).
  - **Sensitivity.** It fits the Method-S(.05) and Method-S(.01) models,
    with each method loading fixed at the end of its interval farther
    from zero. `correlations` gives each pair of factors’ correlation in
    every model, with p-values named `retained_p_value`,
    `method_s_05_p_value`, and `method_s_01_p_value`.
  - **Problems are kept.** lavaan’s warnings are in `engine_warnings`
    and logged for review, and an improper solution is a concern. A
    model that does not converge, and a CFA that gives the marker a
    negative error variance or no standard errors, stop the analysis
    with the reason. A two-indicator marker is flagged for review, and
    cases left out are counted.

  The log explains what the marker must be: theoretically unrelated to
  the constructs, and tapping the biases the measurement context
  invites. It also says what the technique cannot do. With a nonideal
  marker it can find method variance that is absent, and it does not
  recover substantive correlations accurately (Richardson, Simmering, &
  Sturman, 2009). The measurement-evidence article works an example.
  [`nomo_method_variance()`](https://juhalt.github.io/nomologR/reference/nomo_method_variance.md)
  is experimental: its output may change during 1.x without a
  deprecation period.
- New
  [`nomo_retest()`](https://juhalt.github.io/nomologR/reference/nomo_retest.md)
  for test-retest reliability
  ([\#129](https://github.com/JUhalt/nomologR/issues/129)).
  - **The intraclass correlations.** For `scores`, the columns holding a
    composite on two or more occasions (or a named list of them, one per
    composite), it estimates ICC(A,1), the two-way mixed-effects,
    absolute-agreement, single-measurement form Koo and Li (2016)
    recommend for test-retest data, with its 95% interval. Beside it are
    the consistency form ICC(C,1) (McGraw & Wong, 1996) and the mean
    change between occasions. A systematic shift is flagged, because
    ICC(A,1) counts it as disagreement.
  - **Koo and Li’s description.** The reliability is described in Koo
    and Li’s terms (poor, moderate, good, excellent), read from the
    interval as they ask, and an interval that reaches “poor” is
    flagged.
  - **Measurement error.** It reports the standard error of measurement,
    the square root of the residual mean square, which leaves out any
    shift between occasions, and the smallest detectable change, 1.96 x
    sqrt(2) x SEM (Weir, 2005).
  - **Reliable change.** Each person’s reliable change index follows
    Jacobson and Truax (1991); it exceeds 1.96 exactly when the change
    exceeds the smallest detectable change.
  - **Input.** An infinite score is refused with a message naming the
    column, and cases left out by listwise deletion are recorded in the
    decision log and the print.
  - **Other outputs.**
    [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md),
    [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md),
    [`nomo_methods()`](https://juhalt.github.io/nomologR/reference/nomo_methods.md),
    and the measurement-evidence article cover it.
- [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
  can model an observed composite, such as a scale mean, as a
  single-indicator latent variable, correcting the relations it enters
  for its unreliability
  ([\#129](https://github.com/JUhalt/nomologR/issues/129)). Name it in
  `single_indicators` with its reliability, as a number or a
  [`nomo_single_indicator()`](https://juhalt.github.io/nomologR/reference/nomo_single_indicator.md)
  record. The record can take omega and its bootstrap uncertainty from a
  [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md)
  result; it warns when that omega is a latent-response omega for an
  ordered composite, and records the scale in `source`. The composite
  becomes the one indicator of a latent variable of the same name, so
  the model syntax and hypotheses are unchanged. Its error variance is
  fixed at (1 - reliability) x its variance on the rows lavaan analyzes,
  so the fitted model’s reliability is the one supplied. The method goes
  back to Spearman’s (1904) correction for attenuation and the SEM
  textbooks (Hayduk, 1987; Bollen, 1989), and Savalei (2019) found it
  the most accurate option in samples of 30 to 200 when the reliability
  is close to its true value. So nomologR:
  - refits each hypothesis with each reliability .05 and .10 lower and
    higher, records the result in `single_indicator_sensitivity`, and
    flags any hypothesis whose concordance changes across that range;
  - adds the reliability’s uncertainty to the standard errors,
    intervals, and concordance when its standard error is known, as
    Oberski and Satorra (2013) derive; otherwise the log says the
    standard errors treat it as known;
  - flags coefficient alpha for review, since it understates reliability
    when loadings differ and so overcorrects.

  [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
  gains the `"single_indicators"` and `"sensitivity"` types, and the APA
  hypotheses table notes the correction. The nomological-network article
  shows the correction recovering the population path (.45) from the
  Persistence mean (.41 uncorrected, .46 corrected).

### Invariance across groups and occasions ([\#129](https://github.com/JUhalt/nomologR/issues/129))

- [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md)
  reports latent means, which are known-groups evidence in
  structured-means form
  ([\#129](https://github.com/JUhalt/nomologR/issues/129)). At each
  level that holds intercepts equal, `latent_means` gives each group’s
  latent means relative to the reference group. Under the default
  `ID.fac = "std.lv"` they are in the reference group’s latent standard
  deviations (Hancock, 2001), with intervals. The summary shows them,
  `nomo_table(x, "latent_means")` returns them, and the log says they
  are comparable only with invariant intercepts, fully or partially
  (Byrne, Shavelson, & Muthén, 1989). On `nomo_demo_network`, holding
  the biased `ag3` intercept equal inflates the Agency difference
  between modes to .44 SD. Releasing it gives .33 \[.17, .49\], which
  covers the population’s .25. The measurement-invariance article walks
  through this.
  - **Which means are reported.** The table is decided from the fitted
    model. It reports only factors whose reference latent mean is fixed
    at 0 and variance at 1, and only estimated means. For a model with
    higher-order factors, semTools uses unit loadings whatever `ID.fac`
    asks for, so the table is empty, and `ID.fac` and the log record
    `"ul"`. A mean fixed at 0 because every intercept of a factor was
    released is left out, and the log says why.
- New
  [`nomo_invariance_longitudinal()`](https://juhalt.github.io/nomologR/reference/nomo_invariance_longitudinal.md)
  for measurement invariance across occasions
  ([\#129](https://github.com/JUhalt/nomologR/issues/129)). It asks
  whether the same items mean the same thing each time the same people
  answer them, so that a change in scores can be read as a change in the
  construct (Widaman, Ferrer, & Conger, 2010).
  - **The model.** The model is written for one occasion, in the items’
    own names. `columns` (default `"{item}_{occasion}"`) maps each item
    and occasion to a column. Each item’s unique factors are correlated
    across occasions, over all lags or up to `auto`.
  - **The sequence.** The configural, metric, scalar, and strict levels,
    the ordered-item sequences and identification (with Liu et al.,
    2017, for Millsap and Tein’s conditions over time),
    researcher-specified partial releases, and score diagnostics are
    those of
    [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md),
    applied across occasions through semTools’ longitudinal arguments. A
    release names the item as in the one-occasion model, such as
    `"w3 ~ 1"`, and the diagnostics are labeled by item and occasions,
    such as `Intercept: w3 (t1 vs. t3)`. An item whose columns are
    ordered factors is ordered on every occasion.
  - **Latent change.** Once intercepts are invariant, fully or
    partially, `latent_means` gives each later occasion’s latent mean in
    the first occasion’s latent standard deviations, with intervals.
  - **Other outputs.** The result is also a `nomo_invariance` object, so
    [`print()`](https://rdrr.io/r/base/print.html),
    [`summary()`](https://rdrr.io/r/base/summary.html),
    [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md),
    [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md),
    and [`plot()`](https://rdrr.io/r/graphics/plot.default.html) work as
    they do across groups.
    [`nomo_methods()`](https://juhalt.github.io/nomologR/reference/nomo_methods.md)
    gains `longitudinal_invariance`.
- New teaching dataset `nomo_demo_longitudinal`: four Wellbeing items
  answered on three occasions, with a latent mean rising .30 and then
  .50 SD and the `w3` intercept drifting .40 after the first occasion.
  In the measurement-invariance article, holding that intercept equal
  inflates the change at the third occasion to .66 SD. Releasing it
  gives .55 \[.43, .67\], which covers the population’s .50.

### The stability contract ([\#113](https://github.com/JUhalt/nomologR/issues/113))

- [`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md)
  and
  [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
  leave the experimental list and are covered by the stability policy
  ([\#113](https://github.com/JUhalt/nomologR/issues/113)).
  [`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md)’s
  flagging rule is adapted from Schafer and Graham (2002, p. 157), who
  judged a bias beyond about half a standard error practically
  important, because it degrades interval coverage. Separating sampling
  variability from bias would be new output, added alongside the rule.
  [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)’s
  `type` values and returned structure are covered. A table’s formatting
  (headings, number formats, notes) may still be corrected where it
  departs from APA style, with the correction described in NEWS.
- The stability policy in
  [`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md)
  takes effect at 1.0.0
  ([\#113](https://github.com/JUhalt/nomologR/issues/113)). Its text had
  said 0.3.0, while the roadmap gave 1.0.0, and this release changes
  parts of the interface without a deprecation period; “Calls that now
  behave differently” lists them.

### The contentvalidR handoff ([\#53](https://github.com/JUhalt/nomologR/issues/53))

- The content-review reader is tested against `contentvalidR` 0.10.0 and
  0.10.1 output too
  ([\#53](https://github.com/JUhalt/nomologR/issues/53)). Their handoffs
  are identical to 0.9.0’s apart from the producer version and date, and
  the reader needed no change.
- A handoff that lists an item more than once is still refused, but the
  message no longer says that `content_handoff()` cannot produce such an
  object ([\#46](https://github.com/JUhalt/nomologR/issues/46),
  [\#53](https://github.com/JUhalt/nomologR/issues/53)). `contentvalidR`
  0.10.1 and earlier wrote one row per objective for a congruence fit
  without a target mapping. The message now says that a handoff has one
  row per reviewed item, names the items listed more than once, and says
  that such a congruence handoff has to be made again from a new fit
  with `contentvalidR` 1.0 or later. The reader takes each decision as
  its producer recorded it and does not branch on the producer’s
  version, so a congruence handoff written before 1.0 with a target
  mapping is read as before.
- The refusal of a handoff that carries no items names the statuses its
  items have, which are the ones `keep` would have to name, and writes
  the carry rule as it is typed
  ([\#53](https://github.com/JUhalt/nomologR/issues/53)). A review that
  applies no decision rule, such as a congruence fit without a target
  mapping, gives every item the status “Descriptive only”, and
  `content_handoff()`’s default `keep = "Supported"` then carries none.
- The fixture generator writes three item-objective congruence handoffs
  from `contentvalidR` 0.99.0 on, and the reader’s tests for them are in
  place for the release candidate’s fixtures
  ([\#53](https://github.com/JUhalt/nomologR/issues/53)). The stored
  fixtures are now checked against the version list and their manifest.
- The content-review reader is tested against output from
  `contentvalidR` 0.99.0, the partner package’s release candidate, and
  from 1.0.0 ([\#53](https://github.com/JUhalt/nomologR/issues/53)).
  That covers the five fits stored before and the three congruence fits,
  which are new. The 0.99.0 and 1.0.0 handoffs keep every decision of
  0.10.1’s, and the reader needed no change. The handoff stored with the
  package for the walkthrough items
  (`inst/extdata/content-handoff-walkthrough.rds`) is now the one 1.0.0
  wrote, where it was 0.7.0’s. Its items, scales, keying, and decisions
  are the same.

### Documentation ([\#129](https://github.com/JUhalt/nomologR/issues/129), [\#138](https://github.com/JUhalt/nomologR/issues/138), [\#144](https://github.com/JUhalt/nomologR/issues/144), [\#145](https://github.com/JUhalt/nomologR/issues/145))

- Documentation for 1.0
  ([\#129](https://github.com/JUhalt/nomologR/issues/129),
  [\#138](https://github.com/JUhalt/nomologR/issues/138)). Get started
  and the research-basis article say that every analysis assumes
  reflective measurement, why the tools do not apply to formative
  measures, and where the criteria for choosing between the two are. The
  research-basis article places each method added in
  [\#129](https://github.com/JUhalt/nomologR/issues/129) between
  historical and contemporary practice, and gains the McGraw and
  Wong (1996) entry its test-retest paragraph cites. The README walks
  through the new functions stage by stage, lists
  `nomo_demo_longitudinal`, says what 1.0.0 contains, and notes that
  [`nomo_method_variance()`](https://juhalt.github.io/nomologR/reference/nomo_method_variance.md)
  and
  [`nomo_power_simulate()`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md)
  stay experimental after 1.0.0; its license note now says that releases
  from 0.2.0 on are GPL-3. Get started adds the new functions and
  dataset to its workflow and dataset tables and its learning path, and
  the package description names the new methods. ROADMAP lists the gap
  review in the 1.0.0 scope, names 0.9.0 as the current release, and
  records the release candidate on 2026-11-24, whose tag is the
  interface freeze. The README and the exploratory-workflow article read
  the documented `correlation_method` and `item_types` of
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md),
  not their undocumented aliases.
- The interface frozen at 1.0 is written down where it was missing
  ([\#145](https://github.com/JUhalt/nomologR/issues/145)). No value,
  name, or behavior changes for it.
  - **Help pages.** The pages of
    [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md),
    [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md),
    [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md),
    [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md),
    [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md),
    [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md),
    and
    [`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md)
    name the units and flag values of their own tables. The stability
    policy lists the columns of each analysis’s decision log, and
    [`?nomo_run`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
    those of the run’s own log.
  - **[`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md).**
    [`?nomo_cfa`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
    says that `estimator` is stored in upper case, so a requested
    `"default"` is stored as `"DEFAULT"`.
  - **[`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md).**
    Its help page lists the `"factors"` type of `nomo_hierarchical`, and
    a new “Fit tables” section names the index columns of each fit
    table.
  - **Tables that were not computed.**
    [`?nomo_table`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
    says that two types are errors, each with a message that names the
    argument to set: `"effort"` for a
    [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)
    result run without `effort = TRUE`, and `"reliability"` for a
    [`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md)
    result without a reliability comparison. A table that only lacks
    rows is returned empty.
  - **[`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md).**
    Its help page lists the fields of the returned table (`number`,
    `title`, `body`, `stub`, `notes`, `source`) and says that headings,
    cells, and notes are written in Markdown.
  - **[`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md).**
    [`?nomo_network`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
    defines every `concordance`, `evidence_scope`, and
    `replication_status` value, with its rule and the interval it uses,
    and spells out SESOI (smallest effect size of interest).
  - **[`nomo_defaults()`](https://juhalt.github.io/nomologR/reference/nomo_defaults.md).**
    It documents `auto_delete` and `auto_respecify` as fixed safeguards,
    and the comparison-data settings and how they differ from the
    `EFAtools` defaults.
  - **The safeguards.**
    [`?nomo_defaults`](https://juhalt.github.io/nomologR/reference/nomo_defaults.md)
    names every function that stops when `auto_delete` or
    `auto_respecify` is `TRUE`, which is each of the 15 that take
    `guidance`. It had named
    [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
    and
    [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md).
  - **A complete `guidance` list.**
    [`?nomo_defaults`](https://juhalt.github.io/nomologR/reference/nomo_defaults.md)
    says to pass the whole list, taken from
    [`nomo_defaults()`](https://juhalt.github.io/nomologR/reference/nomo_defaults.md)
    with the settings changed. Only
    [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
    completes a list that holds some of the settings. Another function
    may stop for a setting it misses, or run without the reference and
    not raise the flags that depend on it. Nothing changes for a
    complete list.
  - **Seeds.**
    [`?nomo_reliability`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md)
    (`ci_seed`) and
    [`?nomo_split`](https://juhalt.github.io/nomologR/reference/nomo_split.md)
    (`seed`) say that the session’s random-number state is restored
    afterwards, as
    [`?nomo_factors`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
    and
    [`?nomo_power_simulate`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md)
    did.
  - **Fields the README and the articles read.**
    [`?nomo_efa`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
    lists `fit`, the
    [`psych::fa()`](https://rdrr.io/pkg/psych/man/fa.html) result, whose
    factors keep the labels `psych` gives them, and
    `reproduced_correlations`.
    [`?nomo_factors`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
    describes `parallel$sensitivity`, the factor count under each
    parallel-analysis rule. Get started had said that every result keeps
    the underlying `psych` or `lavaan` object; it now names the six
    functions whose help pages document the field that holds it.
  - **Other pages.**
    [`?nomo_factors`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
    defines the three parallel-analysis rules and TR2 and TR4, and
    [`?nomo_efa`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
    lists the rotations it accepts.
    [`?nomo_invariance`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md)
    says that the reference group is the one that appears first in
    `data`.
    [`?nomo_hierarchical`](https://juhalt.github.io/nomologR/reference/nomo_hierarchical.md)
    says that H equals the squared determinacy for unidimensional data.
    [`?nomo_methods`](https://juhalt.github.io/nomologR/reference/nomo_methods.md)
    lists `"scores"` among its stages and says that the result is an
    ordinary tibble.
- [`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md)
  gains “Status words shared with contentvalidR”
  ([\#144](https://github.com/JUhalt/nomologR/issues/144)): how
  nomologR’s flags correspond to `contentvalidR`’s statuses, that
  “review” never means delete, and that `recommendation` is prose advice
  in nomologR’s decision logs and a decision word in `contentvalidR`.
- The dataset help pages and the articles write population values as the
  output prints them
  ([\#144](https://github.com/JUhalt/nomologR/issues/144)): a loading, a
  path, or a difference in means keeps its leading zero (0.45), and a
  correlation drops it (.40).
- Articles ([\#144](https://github.com/JUhalt/nomologR/issues/144),
  [\#145](https://github.com/JUhalt/nomologR/issues/145)).
  - **Wording.** Numbers in the prose are rounded and written as the
    printed output is. Tests read “Delta chi-square(df) = x, p = .xxx”.
    Three or more authors are cited with “et al.”.
  - **Content review** accounts for all seven items its EFA summary
    flags: besides the three it discusses, four are flagged for review
    only for a communality a little below .40.
  - **Hierarchical models** lists Beauducel (2011), Gorsuch (1983), and
    Hancock and Mueller (2001), which it cites, and shows H beside the
    squared determinacy.
  - **Nomological network** shows each prediction’s classification, its
    equivalence interval, and its replication status, which had been
    hidden at 80 columns. It credits the “total aggregation” name to
    Bagozzi and Heatherton (1994).
  - **Reproducible report** lists every section of the report, adding
    the five it left out: the scores, the missing-data sensitivity, the
    revision lineage, the manuscript tables, and the abbreviations.
    [`?nomo_report`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
    names the scores, the missing-data sensitivity, and the revision
    lineage among the report’s contents.
  - **Research basis** gives Koo and Li’s (2016) recommendation as a
    two-way mixed-effects model with absolute agreement.
  - **Teaching** explains, in the answer to its first exercise, the
    third flag the reader sees: an item flagged only for a communality
    within rounding of .40, as `b4` is, shows sampling variability
    around a teaching reference.
- The README and ROADMAP describe 1.0.0 as released
  ([\#53](https://github.com/JUhalt/nomologR/issues/53)). The handoff
  section of the README shows the example both packages’ READMEs share:
  the walkthrough-sort handoff `h`, read from the copy nomologR ships,
  and `nomo_screen(nomo_demo_walkthrough, items = h)`. It gives
  nomologR’s side of the compatibility table: `contentvalidR` 1.x writes
  handoff schema version 1, and nomologR 1.x reads it. It says that the
  reader is tested against `contentvalidR` 0.6.0 through 1.0.0, and that
  a congruence handoff made by `contentvalidR` 0.10.1 or earlier should
  be made again from a new fit.

## nomologR 0.9.0

nomologR 0.9.0 is the last minor release before 1.0.0, the stable
release planned jointly with `contentvalidR`
([\#53](https://github.com/JUhalt/nomologR/issues/53)). It carries the
1.0 scope selected so far
([\#113](https://github.com/JUhalt/nomologR/issues/113)); what is added
before the release candidate on 2026-10-17 is recorded there. It is
about how the package presents itself and what it teaches:

- **Output that reads well.** Every
  [`print()`](https://rdrr.io/r/base/print.html) and
  [`summary()`](https://rdrr.io/r/base/summary.html) is redesigned
  ([\#89](https://github.com/JUhalt/nomologR/issues/89)): aligned tables
  with the columns that matter, explanations in full, APA-style numbers,
  and one flag wording (“review”, “concern”) in the console, plots, and
  reports.
- **A record of how practice changed.**
  [`nomo_methods()`](https://juhalt.github.io/nomologR/reference/nomo_methods.md)
  gives the year each method entered the literature and, for a
  historical method, the contemporary methods that took over its
  question. The research-basis article draws them into a timeline.
- **Teaching, and the bridge from content review.** “Teaching with
  nomologR” collects exercises whose answers are known from the
  population model. “From content review to empirical screening” carries
  a `contentvalidR` review’s items through the screen, on the joint
  walkthrough’s data, now shipped as `nomo_demo_walkthrough`
  ([\#60](https://github.com/JUhalt/nomologR/issues/60)).
- **Manuscript tables for validity evidence.**
  [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
  formats
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
  results: each construct pair’s latent correlation with its interval
  beside HTMT2, and a table of AVE.
- **The 1.0 contract.** Every help page names the fields of the object
  it returns ([\#114](https://github.com/JUhalt/nomologR/issues/114)).

**No computed estimate changes.** Compared value by value with 0.3.0
across 22 analyses spanning every stage, every estimate is identical.
What differs:

- With two or more declared scales,
  [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)
  reviews each item within its own scale: its item-rest correlation
  against the rest of that scale (`scale`, `scale_item_rest_r`,
  `scale_item_rest_n`), and its negative inter-item correlations only
  with items of the same scale (`scale_negative_interitem_n`). Which
  items are flagged can change. `corrected_item_rest_r` and
  `negative_interitem_n` are unchanged.
- In a multi-group
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
  result, `latent_correlations$block` names the groups by label rather
  than by number.
- A CFA that is not identified (negative degrees of freedom) is logged
  as a concern rather than a review.
- Wording: counts agree with their nouns, some decision-log observations
  read differently, and the invariance summary lists the largest
  diagnostics rather than the first.

**Breaking changes.**

- [`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md)
  takes the fitted model as `fit` rather than `x`
  ([\#114](https://github.com/JUhalt/nomologR/issues/114)). Calls that
  pass the model first without naming it are unaffected. The function
  was marked experimental, so there is no deprecation period.
- [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)
  checks `scales` when `effort = FALSE` too, since the within-scale
  correlations use it. A `scales` that names items not being screened
  now stops with an error instead of being ignored.
- `nomo_report(apa_tables = TRUE)` adds the validity tables, and when
  the run has a validity stage, its construct-pair table takes the place
  of the CFA factor correlations.
- An invalid choice stops with a message that names the argument, such
  as “`method` must be one of …”, instead of base R’s “‘arg’ should be
  one of”. Only code that matches the old message text would notice.

nomologR 0.3.0 is still in CRAN’s queue for new submissions
([\#39](https://github.com/JUhalt/nomologR/issues/39)); until CRAN
accepts it, install from R-universe or GitHub.

- With two or more declared scales, the item audit reviews negative
  inter-item correlations only within a scale
  ([\#113](https://github.com/JUhalt/nomologR/issues/113)), as it does
  item-rest correlations. Two items of one scale should correlate
  positively, so a negative pair there is a keying or wording clue.
  Items of different constructs need not correlate at all, and a
  correlation near zero is negative about half the time. In
  `nomo_demo_network`, social desirability is uncorrelated with the
  other two constructs by design, and its near-zero negative
  correlations with their items had flagged all eight Agency and
  Persistence items. `relationship_summary` gains
  `scale_negative_interitem_n`. `negative_interitem_n` and
  `inter_item_correlations` are unchanged. Negative correlations between
  scales are logged as information (`negative_pairs_between_scales`).
  The log entry for negative pairs now agrees in number: “1 estimable
  inter-item correlation is negative”.
- [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
  formats a
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
  result ([\#113](https://github.com/JUhalt/nomologR/issues/113)).
  `type = "discriminant"`, the default, gives each pair of constructs
  one row: its latent correlation with a 95% confidence interval (Rönkkö
  & Cho, 2022), beside HTMT2 (Roemer et al., 2021) and HTMT (Henseler et
  al., 2015) when they were computed. `type = "convergent"` gives each
  construct’s number of indicators and AVE. The pair table is
  deliberately not the Fornell-Larcker matrix with the square root of
  AVE on its diagonal, the comparison that
  [`nomo_methods()`](https://juhalt.github.io/nomologR/reference/nomo_methods.md)
  records as historical because it often misses constructs that are not
  distinct. Correlations and AVE lose their leading zero; the ratios,
  which can exceed 1, keep it. A multi-group model’s tables add a Group
  column. `nomo_report(apa_tables = TRUE)` adds both tables after
  reliability, and the pair table takes the place of the CFA factor
  correlations, which it repeats.
- In a multi-group
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
  result, `latent_correlations` names its groups (`block`) by their
  labels, as `ave` does, rather than by number.
  [`lavaan::standardizedSolution()`](https://rdrr.io/pkg/lavaan/man/standardizedSolution.html)
  numbers the groups, so the two tables of one result had disagreed, for
  example “1” and “2” against “Pasteur” and “Grant-White”.
- When two or more scales are declared, through `scales` or a
  `contentvalidR` handoff, the item audit reads each item’s corrected
  item-rest correlation within its own scale
  ([\#113](https://github.com/JUhalt/nomologR/issues/113)). An item is
  scored on its scale’s total, so the rest of that scale is what it has
  to agree with (Nunnally & Bernstein, 1994; Clark & Watson, 2019).
  Pooled across constructs, the items of a distinct scale look weak: in
  `nomo_demo_network`, the three social-desirability items correlate .15
  to .17 with the rest of all eleven items and were flagged, and .52 to
  .57 with the rest of their own scale. The relationship summary gains
  `scale`, `scale_item_rest_r`, and `scale_item_rest_n`, and
  `corrected_item_rest_r` keeps the pooled value. The flag, the
  decision-log entry (which names the scale), the summary table, and the
  item-rest plot use the within-scale value. A guided run’s per-scale
  audits were already within-scale; the instrument-wide audit that
  `settings$screen$effort = TRUE` adds now agrees with them. `scales` is
  checked when `effort = FALSE` too, since it now matters there.
- The item-rest plot draws its values in a column past the bars and the
  reference line ([\#89](https://github.com/JUhalt/nomologR/issues/89)).
  A flagged item sits just below the reference, so its value, drawn
  beside the bar, had crossed the dashed line.
- [`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md)
  takes the fitted model as `fit`, as
  [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md),
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md),
  [`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md),
  and
  [`nomo_hierarchical()`](https://juhalt.github.io/nomologR/reference/nomo_hierarchical.md)
  do ([\#114](https://github.com/JUhalt/nomologR/issues/114)). It had
  been `x`. The function is experimental until 1.0.0, so the name
  changes without a deprecation period. Calls that pass the model first,
  without naming it, are unaffected.
- A guided run or validity result with a single construct no longer
  warns “Unknown or uninitialised column” when printed. With one
  construct there are no pairs, and the pair tables have no columns; the
  ordering and key-evidence code read them with `$`, which warns on a
  tibble.
- A new article, “Teaching with nomologR”, collects exercises built on
  the teaching datasets’ known answers. Students find the weak and
  cross-loading items, check whether the factor-retention criteria
  agree, compare alpha with omega, handle ordered categories, and tell a
  structural path from a correlation (including why a path that is not
  significant does not show that it is negligible). They also find the
  non-invariant intercept, see where content review and the empirical
  screen disagree, and see why an item-total correlation depends on
  which total it is computed against. Each answer is stated from the
  population model, not from one run. The article also suggests how to
  use teaching and research modes, decision logs, reports, and
  [`nomo_methods()`](https://juhalt.github.io/nomologR/reference/nomo_methods.md)
  in a course.
- [`nomo_methods()`](https://juhalt.github.io/nomologR/reference/nomo_methods.md)
  records how practice changed
  ([\#113](https://github.com/JUhalt/nomologR/issues/113)). `introduced`
  is the year a method entered the literature, taken from the
  publication that introduced it, and given only when the registry cites
  that publication (46 of 89 methods so far). `contemporary_practice`
  names, for a historical method, the contemporary methods that now
  answer its question: parallel analysis for the
  eigenvalue-greater-than-one rule, omega for coefficient alpha, HTMT2
  and latent-correlation intervals for the Fornell-Larcker comparison,
  FIML for listwise deletion. The research-basis article gains a
  section, “How practice changed”, with a timeline from 1937 to 2022 and
  a table of what took over from each historical method, both drawn from
  the registry. The KMO entry now cites Kaiser (1970), which introduced
  the index. The methods table in
  [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
  shows the year each method was introduced, so an archived report
  carries the same record.
- Every function’s help page now names the fields of the object it
  returns ([\#114](https://github.com/JUhalt/nomologR/issues/114)). The
  stability policy covers “the documented fields of the objects they
  return”, but the Value sections had described contents in prose
  without naming fields, so most fields users read, such as
  `standardized_loadings` and `fit_evidence` on a `nomo_cfa`, were not
  named in the contract. Each Value section now lists the fields to
  read, one line each, and says that the remaining fields (the call,
  settings, and engine intermediates) are not part of the stable
  interface. This changes documentation only.
  [`?nomo_efa`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  no longer explains `factor_count` with an internal milestone label.
- A new article, “From content review to empirical screening”, carries
  the items a `contentvalidR` review carried forward through the
  empirical screen, on the shared teaching data of the joint walkthrough
  ([\#60](https://github.com/JUhalt/nomologR/issues/60),
  [\#53](https://github.com/JUhalt/nomologR/issues/53)). It shows the
  two stages disagreeing, which is the reason the pair exists. `EF4`
  passes content review and carries almost no common variance. `EF3` is
  flagged empirically but is the only item covering part of the domain.
  `TF4` loads on both facets, and `TF6` is not invariant across cohorts.
  The article builds without `contentvalidR` installed.
- New teaching data `nomo_demo_walkthrough` and
  `nomo_demo_walkthrough_items`: 400 simulated responses to twelve Study
  Persistence items in two cohorts, with each item’s built-in role
  ([\#60](https://github.com/JUhalt/nomologR/issues/60)). They are
  `contentvalidR`’s walkthrough files, copied unchanged from its v0.9.0
  release with their git blob hashes. `contentvalidR`’s generator is in
  `data-raw/walkthrough/`.
- The item audit explains a negative item-rest correlation for an item
  declared reverse-keyed, by a `contentvalidR` handoff or by `reverse`
  ([\#60](https://github.com/JUhalt/nomologR/issues/60)). It says the
  sign is what such an item shows before recoding, and gives the
  item-rest correlation computed on a copy recoded as declared. If the
  recoded correlation is still negative, it says the keying does not
  explain it.
  [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
  passes a handoff’s declared keying to each scale’s audit for this. The
  data, the returned correlation, and the flag are unchanged; nomologR
  never recodes data.
- The measurement-invariance summary lists the ten largest
  equality-constraint diagnostics across all levels. It had listed the
  first ten in level order, so the metric level filled the table, and a
  scalar-level strain such as an intercept never appeared. On
  `nomo_demo_network`, the known `ag3` intercept (score 61) had been
  hidden behind a metric loading (score 5).
- Three edge cases read better
  ([\#89](https://github.com/JUhalt/nomologR/issues/89)). The CFA
  summary of a model that did not converge says “No fit index is
  available: the model did not converge.” It had listed the reference
  values with nothing beside them. The item-audit summary shows a column
  with one observed value as “constant” rather than “binary”. The
  returned `item_type` is unchanged. The missing-data print says why a
  strategy was not fitted, such as “FIML: Not fitted: no modeled
  variable has missing values.” for complete data, and shows its N as
  “-” rather than `NA`.
- An invalid choice names the argument it was given for
  ([\#89](https://github.com/JUhalt/nomologR/issues/89)):
  `nomo_scores(fit, method = "eap")` now stops with “`method` must be
  one of”sum”, “mean”, “regression”, or “bartlett”, not “eap”.” instead
  of base R’s “‘arg’ should be one of …”. This applies to every argument
  with a fixed set of values, such as `type` in
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html),
  [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md),
  and
  [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md).
  Partial matching (`type = "load"`) works as before.
- [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
  says when its fit indices cannot test the model
  ([\#89](https://github.com/JUhalt/nomologR/issues/89)). A one-factor
  model with three indicators is just identified (df = 0): it reproduces
  the covariances by construction, and its print had shown “RMSEA 0.000
  \| SRMR 0.000” like a well-fitting model. A model with negative
  degrees of freedom, such as a factor with two indicators, is not
  identified. The print now reads “Fit: not testable (df = 0, just
  identified)”, the summary explains why, and the guided run’s key
  evidence says the same. The decision log’s degrees-of-freedom entry,
  which was already recorded, now names the case, and a model that is
  not identified is a concern rather than a review. Warnings that lavaan
  raises while nomologR reads the results, such as “Could not compute
  standard errors”, are kept with the model’s engine warnings instead of
  printing at the console. The “NaNs produced” warnings that
  [`lavaan::fitMeasures()`](https://rdrr.io/pkg/lavaan/man/fitMeasures.html)
  raises for negative degrees of freedom are no longer shown.
- Counts in printed output agree with their nouns
  ([\#89](https://github.com/JUhalt/nomologR/issues/89)): “2 factors”,
  “1 pair”, “1 more degree of freedom”, rather than “2 factor(s)”. This
  covers the printed counts in scores, reliability, validity,
  hypotheses, and partial releases, and the notes in comparisons and
  bifactor models. Counted phrases in decision-log observations and
  report summaries agree too, with their verbs: “1 indicator was
  declared ordered”, “10 of 12 reviewed items were carried”.
- Plot legends use the display flag wording too
  ([\#89](https://github.com/JUhalt/nomologR/issues/89)). The CFA
  loading and fit plots and the AVE and HTMT plots label their points
  “none”, “review”, or “concern” under “Flag”. The loading plot had
  shown the recorded values `KEEP` and `REVIEW` under “Review”, and the
  validity plots `info` and `review` under “Signal”. The item evidence
  map calls an informational signal a “note”, which is how the console
  shows it. Each flag level keeps the same point shape from plot to
  plot.
- The redesigned console output extends to the guided workflow:
  [`print()`](https://rdrr.io/r/base/print.html) and
  [`summary()`](https://rdrr.io/r/base/summary.html) for
  [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
  ([\#89](https://github.com/JUhalt/nomologR/issues/89)). The print
  opens with the run’s status, mode, sample design, and scales, then
  lists what the run found so far as “Key evidence” (item flags,
  suggested factors, CFA fit, the omega range, validity and invariance
  results). A request repeated for several scales, such as a
  factor-count decision for each of three scales, is shown once with the
  scales it applies to, rather than once per scale. Research mode leaves
  out the teaching-mode reason, options, and consequences, and keeps
  what each scale showed and an example. The summary is about a third of
  its former length: a stage table, recorded decisions as bullets, the
  component recipe, and a count of the methods used with the primary
  method of each stage, pointing to
  [`nomo_methods()`](https://juhalt.github.io/nomologR/reference/nomo_methods.md)
  and
  [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
  for the full entries. The gallery in `dev/output-gallery.R` now
  reports no presentation faults.
- [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
  tables are easier to read
  ([\#89](https://github.com/JUhalt/nomologR/issues/89)). Column
  headings are words, not code names: “Omega CI lower” for
  `omega_ci_lower`, “Change in CFI” for `delta_cfi`, “Corrected
  item-rest r” for `corrected_item_rest_r`. Flags use the console’s
  wording (“review”, “concern”). A missing or empty cell is an em dash
  rather than `NA` or nothing, and TRUE/FALSE is yes/no. Item, scale,
  and factor names are left as written. The values are otherwise
  unchanged, and
  [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
  still returns the code’s column names and flag values. The citations
  table gives each package’s reference as text. It had held R’s whole
  `print(citation())` output, including a BibTeX entry whose `@Manual{`
  pandoc turned into a stray citation, and LaTeX such as
  `\texttt{semTools}`.
- The redesigned console output extends to comparisons, invariance,
  partial releases, hypotheses, networks, splits, and the notes of
  [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
  ([\#89](https://github.com/JUhalt/nomologR/issues/89)).
  - Wide tables are split: model fit apart from information criteria,
    difference tests apart from changes in fit, and fit by level apart
    from changes between levels.
  - Levels that failed or raised warnings are listed with what went
    wrong.
  - Measurement evidence in a comparison reads one column per model.
  - A hypothesis table states once that every relation is on the
    standardized scale, rather than repeating it in each row.
- The redesigned console output extends to reliability, validity,
  scores, missing-data sensitivity, and hierarchical models
  ([\#89](https://github.com/JUhalt/nomologR/issues/89)). Tables replace
  wrapped tibbles. Severity-tagged notes print as `review:` and
  `concern:` bullets. Index names read as written in the literature
  (“omega hierarchical”, “ECV”). A column that holds one value
  throughout, such as a block column that always says “overall”, is left
  out. The note on correlational accuracy names the pair of factors
  whose score correlation strays furthest from the factor correlation.
  It had named one of the two, and which one depended on rounding, so it
  differed between platforms.
- The content-review reader is now tested against `contentvalidR` 0.8.0
  and 0.9.0 output as well as 0.6.0 and 0.7.0
  ([\#53](https://github.com/JUhalt/nomologR/issues/53)). The added
  fixtures include a nine-expert panel whose carry decision changed
  between producers. Seven of nine experts rate item N7 relevant, which
  is what Lynn (1986) requires. `contentvalidR` 0.7.0 compared the I-CVI
  with a rounded .78 and held N7 back; 0.8.0 compares counts and carries
  it. The test confirms that
  [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)
  follows the decision the handoff records rather than inferring one
  from the producer version. The reader needed no change: 0.8.0 and
  0.9.0 keep schema version 1 with the same fields and columns.
- The redesigned console output extends to the item audit, factor
  retention, and EFA
  ([\#89](https://github.com/JUhalt/nomologR/issues/89)):
  [`print()`](https://rdrr.io/r/base/print.html) and
  [`summary()`](https://rdrr.io/r/base/summary.html) for
  [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md),
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md),
  and
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md).
  The screen summary lists each flagged item with the decision log’s own
  explanation rather than internal metric names. The factor-retention
  summary prints the reason a criterion was not run, and the Bartlett
  result, in full rather than cut off in a table cell. The EFA summary
  no longer hides the item flags behind “2 more variables”.
- Plot titles, subtitles, and captions are wrapped to fit the plot
  ([\#89](https://github.com/JUhalt/nomologR/issues/89)). ggplot2 does
  not wrap them, and ten plots had text long enough to run off the edge
  at 7 × 5 inches: four CFA plots, three EFA plots, two network plots,
  and the hierarchical variance plot. The CFA fit plot now draws CFI and
  TLI, which sit near 1, and RMSEA and SRMR, which sit near 0, in
  separate panels with their own scales, and a legend with one entry is
  no longer drawn.
- Console output begins a redesign for readability
  ([\#89](https://github.com/JUhalt/nomologR/issues/89)), starting with
  [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)’s
  [`print()`](https://rdrr.io/r/base/print.html) and
  [`summary()`](https://rdrr.io/r/base/summary.html). Tables are aligned
  text with the columns that matter and no type rows. A flagged
  loading’s explanation is printed in full rather than cut off inside a
  table cell. Numbers have fixed decimals, p-values follow APA style,
  and prose wraps to the console width. Flags are shown in one wording
  across the package: nothing for no flag, then “review”, then
  “concern”. This is display only: returned objects,
  [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
  types, and decision-log values keep their values.
  `dev/output-gallery.R` regenerates every print, summary, and plot and
  reports the remaining presentation faults.
- [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md),
  [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md),
  and
  [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
  name any variable the model uses that the data lack, before fitting
  ([\#89](https://github.com/JUhalt/nomologR/issues/89)): “`model` names
  variable(s) not found in `data`: agX. Check the spelling against
  names(data).” A misspelled item had reached lavaan, and the error
  named lavaan’s internal step (`lavaan->lav_step02_options()`) rather
  than the item. The more specific argument checks, such as for
  `ordered`, still come first, and model syntax that lavaan cannot parse
  is still reported by lavaan.
- [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
  works on every measurement-stage result: `nomo_factors`, `nomo_efa`,
  `nomo_cfa`, `nomo_reliability`, and `nomo_validity`
  ([\#89](https://github.com/JUhalt/nomologR/issues/89)). They had no
  method, so the documented way to extract a table failed for five of
  the package’s main results. Each returns the tables its report section
  shows.
  [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
  now gets them through
  [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md),
  so the two cannot drift apart.
  [`?nomo_table`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
  lists every supported object and type, including `nomo_screen` and
  `nomo_scores`, which were missing from it.
- `plot(<nomo_screen>, type = "responses")` draws a histogram for a
  continuous item
  ([\#89](https://github.com/JUhalt/nomologR/issues/89)). It drew a bar
  for every distinct value, which for continuous responses means one bar
  per respondent: an unreadable plot, with a percentage label on each
  bar. Categorical items keep their bars. When the selected items mix
  the two, the categorical items are drawn and the caption names the
  continuous ones and how to plot them.
- [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
  lists each construct pair once in its print, summary, and report
  section, with the latent correlation and HTMT-family values in the
  same row ([\#89](https://github.com/JUhalt/nomologR/issues/89)).
  Latent correlations name a pair in model order and HTMT names it the
  other way round, so the two never merged. Each pair appeared twice,
  once with its correlation but a signal of “unavailable” and once with
  its HTMT values, and the print counted twice as many pairs as there
  are. Pairs are now shown in model order, including in the HTMT plot.
  The returned tables and every computed value are unchanged.
- [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
  headings are rendered for every scale of a multi-scale run
  ([\#89](https://github.com/JUhalt/nomologR/issues/89)). A heading that
  followed a plot, which is every scale after the first in the item
  audit and factor retention, plus “Careless responding”, was run into
  the plot’s paragraph. It appeared as literal `## Scale: ...` text in
  HTML and Word, and the table of contents filed every scale’s tables
  under the first. The report tests had rendered only single-scale runs
  or had turned plots off; a two-scale report with plots is now tested
  in both formats.
- The reproducible-report article’s overwrite example shows the refusal
  message with its temporary directory as `<report_dir>`. It had printed
  the full temporary path of the computer that built the article,
  including a user name, and the path changed on every build. The
  message still comes from
  [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md),
  and the example still shows that an existing report is refused unless
  `overwrite = TRUE` is given.

## nomologR 0.3.0

nomologR 0.3.0 is the first release submitted to CRAN
([\#39](https://github.com/JUhalt/nomologR/issues/39)), and its scope
was kept deliberately lean for that reason
([\#38](https://github.com/JUhalt/nomologR/issues/38)). It does three
things:

- **Connects content review to empirical validation.** A handoff from
  `contentvalidR` now flows into
  [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)
  and
  [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md),
  and the reasons for each item’s carry decision travel with it
  ([\#46](https://github.com/JUhalt/nomologR/issues/46)).
- **Folds the v0.2.1 tools into the guided workflow and its report.**
  These are careless-responding screens, scores, missing-data
  sensitivity, and manuscript tables
  ([\#73](https://github.com/JUhalt/nomologR/issues/73)).
- **Starts the public interface’s stability promise.** From this release
  the interface changes only after a deprecation period, under the
  policy written on
  [`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md)
  ([\#74](https://github.com/JUhalt/nomologR/issues/74)).

Test coverage is back to every executable line
([\#72](https://github.com/JUhalt/nomologR/issues/72)). Reviewing each
uncovered line found four defects, now fixed. Certification is recorded
in [\#75](https://github.com/JUhalt/nomologR/issues/75). Distribution is
R-universe until CRAN accepts the submission. The joint 1.0.0 release
with `contentvalidR` is tracked in
[\#53](https://github.com/JUhalt/nomologR/issues/53).

- CRAN preparation for the first submission
  ([\#39](https://github.com/JUhalt/nomologR/issues/39)).

  - **Spelling.** `DESCRIPTION` declares `Language: en-US`, and the
    package’s text uses American spelling throughout. About 40 British
    spellings (`analysed`, `modelled`, `behaviour`) are changed in
    messages, help pages, articles, and NEWS; only wording changes, not
    code. `spelling::spell_check_package()` now finds nothing, with
    author names and technical terms listed in `inst/WORDLIST`.
  - **URLs.** `urlchecker::url_check()` finds all 131 URLs correct.
  - **Build.** `.git` and `.gitignore` are excluded from the build. A
    git worktree has a `.git` *file*, and a hidden file in the tarball
    is what CRAN returned `contentvalidR` 0.3.1 for.
  - **Test time.** Under CRAN conditions the tests took about 15 minutes
    on a slow Windows machine; they now take about 3. The 117 tests that
    took 2 seconds or more are skipped on CRAN: simulations, full guided
    runs, and rendered reports. Two stay on CRAN because they check that
    nomologR reproduces lavaan’s own estimates, so a lavaan change that
    alters them is caught there. Continuous integration still runs every
    test, and coverage is unchanged.
  - **Examples.**
    [`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md)
    and
    [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
    gain runnable examples, so every exported function now has one.
  - **Description.** The `DESCRIPTION` cites the two works that frame
    the package, Cronbach and Meehl (1955) and Flake, Pek, and Hehman
    (2017), with their DOIs.
  - **References.** The research-basis article’s reference list gains
    the APA *Publication Manual*, which
    [`?nomo_apa_table`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
    already cited. Its “Planned” notes now say that longitudinal
    invariance and multiple imputation are candidates for v0.4, not
    v0.3.

- `nomo_report(apa_tables = TRUE)` appends a *Manuscript tables*
  appendix ([\#73](https://github.com/JUhalt/nomologR/issues/73), last
  of three parts). It holds the
  [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
  tables for the results a run holds: CFA loadings, fit, and factor
  correlations; reliability; and, when present, invariance and the
  network’s hypotheses and fit. They are numbered in the order the
  report presents them. A table that does not apply is left out rather
  than failing the report. The default, `FALSE`, leaves reports
  unchanged.

- [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
  can score the measurement model and compare missing-data strategies,
  and its report shows both
  ([\#73](https://github.com/JUhalt/nomologR/issues/73), second of three
  parts).

  - **Scores.** `settings = list(scores = list(method = "sum"))` scores
    the model with
    [`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md).
    The researcher must name the method; a request without one,
    including `scores = list()`, is refused, because nomologR does not
    choose a scoring method.
  - **Missing-data sensitivity.** `settings = list(missing = list())`
    compares strategies with
    [`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md)
    for the measurement model, and for the network too when one is
    requested.
  - **When they run.** Both run after convergent and discriminant
    evidence, so they are in view when the researcher decides whether to
    carry the model forward. Each matches the standalone call.
  - **Not stages.** Neither is a stage, so the stage table keeps its
    shape, and a run that requests neither is unchanged.
  - **If they cannot be computed.** Requested evidence that cannot be
    computed is recorded in the design log and the run continues, since
    no later stage depends on it.
  - **Resuming.** Both can be requested when resuming before the CFA,
    and are locked once computed.
  - **Where they appear.** Their evidence joins the component log, their
    methods are credited to the run, and the report gains “Scores” and
    “Missing-data sensitivity” sections.

- A written stability and deprecation policy, on the package help page
  ([`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md))
  and in the README
  ([\#74](https://github.com/JUhalt/nomologR/issues/74)). From 0.3.0,
  the first CRAN release, the public interface changes only after a
  deprecation period.

  - **Covered:** exported functions, documented arguments and defaults,
    documented fields of returned objects,
    [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
    types, and decision-log columns.
  - **Breaking changes:** any change that breaks the interface,
    including a changed default that changes results, is deprecated for
    at least one minor release first.
  - **Experimental until 1.0.0:**
    [`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md),
    whose flagging rule may be refined, and the layout of
    [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
    tables. Both are marked in their help pages.
  - **Required by the joint release:**
    [\#53](https://github.com/JUhalt/nomologR/issues/53) requires this
    policy for the joint 1.0 release with `contentvalidR`.

- [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
  computes careless-responding indices when
  `settings = list(screen = list(effort = TRUE))` is given
  ([\#73](https://github.com/JUhalt/nomologR/issues/73), first of three
  parts).

  - **Once, across the instrument.** The indices describe a respondent
    across the whole instrument, and several cannot be computed within
    one scale. Even-odd consistency correlates across at least three
    scales, and psychometric pairs can span scales. So they are computed
    once, over every item in the run with the run’s scales, and the
    per-scale item audits are unchanged. The result matches a standalone
    `nomo_screen(effort = TRUE)` call exactly.
  - **Keying.** `reverse`, `scale_range`, `pair_magnitude`, and `scales`
    can be set alongside `effort`. When the scales came from a
    `contentvalidR` handoff that declares keying, that keying is used
    unless the settings give their own, and the design log records which
    applied.
  - **Where it appears.** The indices’ log rows join the run’s component
    log, and the methods are credited to the run. The report gains a
    “Careless responding” section after the item audits: a summary, one
    row per index with the rule a source states for it or “none stated”,
    and the evidence rows.
  - **Refusals.** An unreadable `effort` value is refused before any
    stage runs.

- [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)
  and
  [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
  accept a handoff from `contentvalidR`’s `content_handoff()`, so items
  move from content review to empirical screening with their reasons
  intact ([\#46](https://github.com/JUhalt/nomologR/issues/46)). The
  interface is schema version 1, agreed with the `contentvalidR`
  maintainer and documented identically in both packages.

  - **What is analyzed.** `nomo_screen(data, items = handoff)` screens
    only the items content review carried. Every held-back item is
    listed in the decision log with its status and recommendation quoted
    in `contentvalidR`’s own words, and is never analyzed or reinstated.
  - **Guided runs.** `nomo_run(data, scales = handoff)` takes its scales
    from the review, and its design log records that item membership
    came from content review rather than from these data. A review with
    no construct mapping, such as an expert relevance panel, is refused
    by
    [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
    with the carried items listed, because a guided run needs scales and
    nomologR does not invent them. It can still be screened.
  - **Keying.** Declared keying and the response scale fill `reverse`
    and `scale_range` for the careless-responding indices, exactly as
    agreed. An undeclared item is never treated as forward keyed, a
    response scale is never inferred from the data, and arguments given
    in the call take precedence, with a note in the log.
  - **Refusals.** A carried item missing from the data is refused, never
    dropped. A handoff with a schema version this release does not read
    is refused, naming both package versions. Fields this release does
    not know are ignored, so `contentvalidR` can add fields within a
    schema version. An object `content_handoff()` could not have
    produced, such as keying missing for some items but not others, is
    refused as malformed.
  - **Report.**
    [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
    gains a content-review section for runs that came from a handoff, so
    the archive starts where the validity argument starts. Reports of
    other runs are unchanged.
  - **Testing.** `contentvalidR` is not a dependency. The reader is
    tested against genuine output from `contentvalidR` 0.6.0 and 0.7.0,
    stored in `tests/testthat/fixtures` with their generator and
    checksums. The guided-workflow article gains a runnable section
    built on the example handoff in `inst/extdata`.

- The research-basis article describes the careless-responding indices
  that shipped in 0.2.1. It had still listed them as planned.

- Test coverage is back to full executable-line coverage after v0.2.1
  ([\#72](https://github.com/JUhalt/nomologR/issues/72)). Reviewing each
  uncovered line found four defects, now fixed:

  - **Network fit in
    [`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md).**
    For a `nomo_network`, the fit comparison listed every fit index as
    missing. A network’s fit evidence is one wide row, while a CFA’s is
    a long table, and only the long form was read. Every strategy’s
    chi-square, CFI, TLI, RMSEA, and SRMR now appear.
  - **[`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md)
    with ordered indicators.** The parallel-model test that unit
    weighting implies was written for continuous indicators. With
    ordered indicators it was fitted by maximum likelihood against a
    categorical model, failed, and reported only that the comparison
    “could not be computed”. It is now not run for ordered indicators,
    and the note says why.
  - **RMSEA interval in the network fit table.** The APA fit table for a
    `nomo_network` had an “RMSEA \[90% CI\]” column but printed no
    interval. The interval is now read from the fit, using the robust,
    scaled, or plain RMSEA that the evidence reports.
  - **Long-string with no usable scale.** The mean within-scale
    long-string returned `NaN` when no scale had two items. It now
    returns `NA`, as the inter-item SD already did.

- Lines that no input can reach were removed rather than tested.
  Examples are the empty-row checks in the careless-responding indices
  and the guards for fitted models that are always present. The
  remaining guards are tested against real fitted objects:

  - models that did not converge, have several groups, or were fitted
    from a covariance matrix;
  - single-indicator and cross-loaded factors;
  - small and degenerate response sets.

  Failures that only lavaan can produce are simulated.

## nomologR 0.2.1

nomologR 0.2.1 completes the six workstreams that moved out of v0.2.0 at
certification ([\#37](https://github.com/JUhalt/nomologR/issues/37)). It
also carries three workstreams opened during the cycle
([\#54](https://github.com/JUhalt/nomologR/issues/54),
[\#56](https://github.com/JUhalt/nomologR/issues/56),
[\#62](https://github.com/JUhalt/nomologR/issues/62)). Together they
cover what happens after a measurement model is established:

- scoring it, with the evidence for the scoring choice
  ([\#33](https://github.com/JUhalt/nomologR/issues/33));
- screening for careless responding
  ([\#34](https://github.com/JUhalt/nomologR/issues/34));
- checking whether results depend on missing-data handling
  ([\#32](https://github.com/JUhalt/nomologR/issues/32));
- judging factor-score quality
  ([\#56](https://github.com/JUhalt/nomologR/issues/56));
- carrying scores into a network honestly
  ([\#62](https://github.com/JUhalt/nomologR/issues/62));
- reporting in manuscript-ready form
  ([\#35](https://github.com/JUhalt/nomologR/issues/35)), including from
  inside a thesis document
  ([\#40](https://github.com/JUhalt/nomologR/issues/40)).

Where a published worked example exists, the package reproduces it
exactly: Curran’s (2016) examples for the careless-responding indices,
and Rodriguez, Reise, and Haviland’s (2016) MASC values for factor
determinacy and construct replicability. Skrondal and Laake’s (2001)
factor-score regression design and the missing-data comparison are
checked against known population values. Every source cited is in the
research-basis reference list, with its DOI checked against the
registry. Certification is recorded in
[\#70](https://github.com/JUhalt/nomologR/issues/70). Distribution
remains R-universe; the first CRAN submission is targeted for v0.3.0
([\#39](https://github.com/JUhalt/nomologR/issues/39)).

- [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
  now works from inside a knitted R Markdown or Quarto document, such as
  a thesis chapter, with no workaround in the calling document
  ([\#40](https://github.com/JUhalt/nomologR/issues/40)). A nested
  render shares knitr’s state with the document that started it, which
  previously stopped the report with a duplicate chunk label, and which
  silently dropped every figure from the report when the calling
  document set a graphics device its template did not expect. The report
  is now rendered with knitr’s default chunk options, which its own
  template then sets for itself, and the calling document’s chunk
  options and duplicate-label setting are restored afterwards. A report
  therefore renders the same from the console, a script, or a chunk, and
  rendering one does not change the document that asked for it.

- Restored full executable-line coverage by testing every
  [`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md)
  failure guard ([\#54](https://github.com/JUhalt/nomologR/issues/54)).
  These branches handle a failure inside lavaan or semTools rather than
  a researcher-facing input, and several of them produce the explanation
  a researcher reads when a check cannot be run, such as why a nesting
  check was skipped or why a difference test is unavailable. Wording
  that has never executed can be wrong without anyone noticing, so those
  sentences are now asserted against real fitted objects.

- [`nomo_hierarchical()`](https://juhalt.github.io/nomologR/reference/nomo_hierarchical.md)
  now reports factor determinacy and construct replicability for the
  general factor and each group factor, in a new `factors` table
  reachable with `nomo_table(x, "factors")`
  ([\#56](https://github.com/JUhalt/nomologR/issues/56)). Both reproduce
  the published values for the MASC example in Rodriguez, Reise, and
  Haviland (2016) exactly. The two indices are the same quantity only
  when a construct is unidimensional: under a bifactor model,
  determinacy uses the whole reproduced correlation matrix while H sees
  one factor’s loadings alone, and Rodriguez et al. decline to prefer
  either, so both are reported and each is labeled with the question it
  answers. Gorsuch’s (1983) and Hancock and Mueller’s (2001) thresholds
  appear as their authors’ recommendations where a value falls below
  them, never as rules.

- Added
  [`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md),
  which computes sum, mean, regression, or Bartlett scores from a fitted
  measurement model and reports what those scores are and are not
  ([\#33](https://github.com/JUhalt/nomologR/issues/33)). Unit weighting
  is treated as the model it is: McNeish and Wolf

  2020. show that adding items assumes a parallel model, with equal
        unstandardized loadings and equal residual variances, so for
        `"sum"` and `"mean"` that constrained model is fitted and
        compared with the model supplied. Every method reports
        Grice’s (2001) three criteria, computed from the fitted model:
        validity, univocality, and correlational accuracy. Validity for
        regression scores is the factor determinacy coefficient reported
        by
        [`nomo_hierarchical()`](https://juhalt.github.io/nomologR/reference/nomo_hierarchical.md),
        since that method maximizes it. Correlational accuracy is the
        one to read before using scores in a later analysis:
        correlations among scores do not reproduce correlations among
        the factors, the discrepancy is substantial, and its direction
        depends on the method and the model rather than being a constant
        that could be corrected for, so it is reported and left visible.
        Gorsuch’s (1983) thresholds appear as his recommendations where
        a value falls below them, never as rules. The supplied data is
        never modified, and only the cases the model used are scored.
        Includes the **Scoring a measurement model** article.

- [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)
  gains `effort = TRUE`, which adds case-level indices of careless or
  insufficient-effort responding
  ([\#34](https://github.com/JUhalt/nomologR/issues/34)): long-string,
  inter-item standard deviation, Mahalanobis distance, even-odd
  consistency, and psychometric antonym and synonym correlations,
  following Meade and Craig (2012), Huang et al. (2012), Curran (2016),
  and Marjanovic et al. (2015). Curran’s published worked examples are
  reproduced exactly and used as tests. The indices are reported side by
  side rather than combined, because they detect different failures:
  inter-item standard deviation detects random responding and gives a
  respondent who answers every item identically the best possible score,
  which is exactly the case long-string flags. The decision log reports
  that disagreement when it occurs. A case is flagged only where a
  source states a rule, with the source’s own qualification attached;
  the rest are reported without a flag. Inter-item standard deviation is
  averaged within scales, as Marjanovic et al. computed it, since one
  value across every item rates a respondent who is high on one
  construct and low on another as more erratic than a random responder.
  Within-person correlations over fewer than three pairs or scales are
  never reported, because with two every value is exactly +1 or -1.
  Reverse keying and the response range are declared, never inferred,
  and recoding happens on an internal copy only. Cases are flagged,
  never removed, and a screen that does not request these indices is
  unchanged.
  [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
  now supports `nomo_screen` objects.

- [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
  now discloses relationships estimated between observed variables
  ([\#62](https://github.com/JUhalt/nomologR/issues/62)). When an
  endpoint is observed rather than latent, its measurement error enters
  unmodeled, and if it is a composite of several items (a sum, mean, or
  factor score) the relationship carries the discrepancy
  [`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md)
  reports as correlational accuracy. The network cannot tell a composite
  from a single measured variable, so it does not guess: it classifies
  each hypothesis by its endpoints and discloses observed ones in the
  decision log, for review when both ends are observed and for
  information when one is, saying plainly that a single measured
  variable is not a composite. The disclosure points to modeling the
  items as indicators, to
  [`lavaan::sam()`](https://rdrr.io/pkg/lavaan/man/sam.html) (Rosseel &
  Loh, 2024), and, for a linear regression among factor scores, to the
  design Skrondal and Laake (2001) proved consistent: regression-method
  scores for the predictors and Bartlett scores for the outcome, each
  block scored from a measurement model of its own. The second condition
  is easy to miss. In reproducing their result, scoring both factors
  from one joint model biased the estimate by about +.10 in the same
  check that recovered the latent value with separate models. No
  correction is applied automatically.

- [`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md)
  and the scoring article now describe that design
  ([\#62](https://github.com/JUhalt/nomologR/issues/62)). The note on
  correlational accuracy says that scores from one model containing
  every factor are not it, and the article applies it to its own data
  next to the two ways of getting it wrong: the same method for both
  blocks falls well short of the latent slope, and scoring both factors
  jointly overshoots it.

- [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md)
  gains `ci_ncpus`, which runs the bootstrap on several worker processes
  through lavaan’s `snow` backend
  ([\#42](https://github.com/JUhalt/nomologR/issues/42)). The default,
  `1`, keeps the bootstrap serial and unchanged. `snow` is used
  everywhere rather than forking, which is unavailable on Windows, so
  results are comparable across platforms. The draws depend on the
  worker count as well as the seed, so a result is reproducible for a
  given seed and worker count: both are recorded in the bootstrap status
  table and, newly, in the decision log that reaches reports, which
  previously carried neither. An unseeded bootstrap is flagged for
  review as not reproducible. Verified against an installed package: the
  same seed and worker count give identical intervals, and serial and
  two-worker runs differ by under .01, as the draws should. More workers
  are not always faster, since each must start and load its packages; in
  the evaluation recorded on the issue, eight workers were slower than
  four. Tests use at most two workers, following CRAN policy.

- Added
  [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md),
  which formats the evidence in a result as an APA 7 table ready for a
  thesis, dissertation, or manuscript
  ([\#35](https://github.com/JUhalt/nomologR/issues/35)): standardized
  loadings, factor correlations, and model fit from
  [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md);
  reliability from
  [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md);
  the invariance sequence from
  [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md);
  and hypothesis evidence and model fit from
  [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md).
  Tables carry a bold number, an italic title, no vertical rules, and
  notes below in APA’s order, and they knit directly into R Markdown or
  Quarto. Leading zeros follow the statistic rather than its value, as
  APA 7 specifies: statistics that cannot exceed 1 (reliability,
  correlations, CFI, *p*) lose the zero, and those that can (TLI, RMSEA,
  SRMR, standardized loadings) keep it. A value that rounds to zero is
  never printed with a sign, and an estimate the model could not produce
  is shown as an em dash. The hypotheses table reports each estimate’s
  evidence against its prediction, and marks a hypothesis specified
  after the data were seen as exploratory. No cell reads pass or fail.
  Word output for
  [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
  follows separately.

- [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
  now writes Word documents: a `file` ending in `.docx` produces one,
  alongside the existing HTML report
  ([\#35](https://github.com/JUhalt/nomologR/issues/35)). Pandoc drops
  raw HTML when it writes Word, and the report template wrote its
  tables, notes, and its interpretation contract as raw HTML, so a Word
  report would have lost all of them, including the statement that the
  report does not turn review references into pass/fail rules. Each part
  of the template now writes HTML for an HTML report and markdown for a
  Word one, and the HTML report is unchanged. The Word report was
  checked against the HTML one: the same 37 data tables with the same
  header rows in the same order, the interpretation contract, the
  figures, and no raw HTML or escaped entities in its text. Collapsible
  sections are shown expanded, and the document uses Word’s default
  styles. Section numbering is used where the installed rmarkdown
  supports it for Word.

- Added
  [`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md),
  which refits a `nomo_cfa` or `nomo_network` under alternative
  missing-data strategies and reports whether the cases used, the
  estimates, fit, reliability, or theory evidence change
  ([\#32](https://github.com/JUhalt/nomologR/issues/32)).

  - **Strategies compared.** Continuous indicators are compared under
    listwise deletion and FIML, with FIML as the reference. Ordered
    indicators, for which lavaan offers no FIML, are compared under
    listwise and pairwise deletion.
  - **Assumptions and the flag.** Each strategy is labeled with the
    mechanism it requires, following Enders and Bandalos (2001). A
    difference larger than half the reference standard error is flagged
    for review, following Schafer and Graham’s (2002) rule for when bias
    becomes practically important. The flag says that the difference
    estimates bias only if the data are missing at random and the model
    is correct, and how many cases listwise deletion discarded. The
    count matters because, in checks under MCAR, differences from
    sampling alone grew with the share of cases discarded.
  - **Hypotheses.** A hypothesis whose concordance changes between
    strategies is flagged for review.
  - **What agreement means.** Whether data are missing at random cannot
    in general be tested from the data at hand, so agreement is reported
    as insensitivity to the choice, not as evidence that either strategy
    is unbiased.
  - **What lavaan actually did.** Each strategy records what lavaan
    estimated, not only what was requested. When FIML is requested with
    ULS, lavaan 0.7 runs its two-stage method instead (as it does with
    GLS), while lavaan 0.6-21 refuses. With MLM, FIML is refused. Each
    of these is reported, not hidden, and the tests accept either lavaan
    behavior. The data supplied must reproduce the fitted model when
    refitted with its original strategy, so a comparison cannot silently
    run on different data.
  - **Validation.** Tests reproduce lavaan’s estimates for each strategy
    and use simulations with a known factor correlation of .50. Under
    MAR, FIML is within sampling error of it while listwise deletion is
    attenuated and flagged. Under MCAR, both are unbiased, and FIML’s
    standard errors are smaller where it keeps cases listwise deletion
    discards.
  - **Not offered.** Mean substitution is explained and not implemented.
  - **Documentation.** The measurement-model article gains a section
    applying the comparison to `nomo_demo_continuous`, whose missing
    values are MCAR by construction, and to a simulated MAR sample.

## nomologR 0.2.0

nomologR 0.2.0 makes the workflow research-backed from historical to
contemporary practice and more useful to graduate students and
researchers. Every method is placed in its literature and cited in
reports; researchers can compare competing models, revise a model with
its lineage recorded, and evaluate total and subscale scores; and
replication language no longer reads noise as a finding. Scope was
selected in [\#22](https://github.com/JUhalt/nomologR/issues/22).

Six Planned workstreams moved to v0.2.1 at release certification
([\#37](https://github.com/JUhalt/nomologR/issues/37)), each with its
reason recorded: missing-data sensitivity
([\#32](https://github.com/JUhalt/nomologR/issues/32)), score guidance
([\#33](https://github.com/JUhalt/nomologR/issues/33)),
insufficient-effort responding screens
([\#34](https://github.com/JUhalt/nomologR/issues/34)), manuscript-ready
tables ([\#35](https://github.com/JUhalt/nomologR/issues/35)), rendering
reports inside R Markdown or Quarto
([\#40](https://github.com/JUhalt/nomologR/issues/40)), and optional
parallel bootstrap intervals
([\#42](https://github.com/JUhalt/nomologR/issues/42)). The license is
GPL-3.0-only; the published 0.1.0 release keeps its original MIT
license. Distribution remains R-universe; the first CRAN submission is
targeted for v0.3.0
([\#39](https://github.com/JUhalt/nomologR/issues/39)).

### Release certification ([\#37](https://github.com/JUhalt/nomologR/issues/37))

- README links to files excluded from the built package (`ROADMAP.md`,
  `LICENSE.md`) now use absolute URLs, so they resolve for readers of
  the package tarball as well as on GitHub
  ([\#48](https://github.com/JUhalt/nomologR/issues/48)).
- The default-run part of the
  [`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md)
  example now skips the side-by-side evidence, which moved to
  `\donttest{}`, keeping every default-run example within CRAN’s time
  expectations.
- Added the R-hub v2 GitHub Actions workflow (run on demand) for
  multi-platform CRAN-style checks.
- Certification tests of every
  [`nomo_methods()`](https://juhalt.github.io/nomologR/reference/nomo_methods.md)
  crediting rule against real objects found, and fixed, methods that
  reports would have mis-cited: WLSMV comparisons were credited with the
  Satorra-Bentler scaled test instead of the scaled-and-shifted test;
  AIC and BIC were never credited; FIML requested as `missing = "ml"` or
  `"direct"` was not credited; a requested Fornell-Larcker comparison
  was not credited; and a
  [`nomo_partial()`](https://juhalt.github.io/nomologR/reference/nomo_partial.md)
  release specification was credited with a multiple-group fit it does
  not perform. A registry entry for a fixed change-in-CFI rule that no
  function displays was removed.
- [`nomo_revise()`](https://juhalt.github.io/nomologR/reference/nomo_revise.md)
  now refuses an item revision whose measurement model disagrees with
  the revised items. Previously, dropping an item without supplying a
  revised `cfa_model` screened and explored the reduced item set but
  still fitted the dropped item in the CFA, while the lineage recorded
  it as removed.

### Bifactor and higher-order models ([\#29](https://github.com/JUhalt/nomologR/issues/29))

- [`nomo_model()`](https://juhalt.github.io/nomologR/reference/nomo_model.md)
  gains `structure = c("correlated", "higher_order", "bifactor")` and
  `general`. Bifactor syntax writes its identification and orthogonality
  explicitly, so it is identified the same way whatever `std.lv` is
  used. Higher-order models need at least three first-order factors;
  with exactly three the model is noted as fitting exactly as well as
  correlated factors. Impossible configurations are refused and fragile
  ones noted.
- Added
  [`nomo_hierarchical()`](https://juhalt.github.io/nomologR/reference/nomo_hierarchical.md),
  which reads a fitted bifactor or higher-order model and reports omega
  total, omega hierarchical, their ratio, explained common variance
  (ECV), the percentage of uncontaminated correlations (PUC), and, per
  subscale, omega and omega hierarchical subscale, with item-level
  general and group loadings. For higher-order models these are the
  exact Schmid-Leiman decomposition.
- Indices match analytic population values and
  [`semTools::compRelSEM()`](https://rdrr.io/pkg/semTools/man/compRelSEM.html)
  under both observed and model-implied denominators. Ordered indicators
  report the latent-response estimand, labeled as an upper bound on
  observed ordinal sum-score reliability.
- No index is treated as a pass/fail threshold, following Reise (2012),
  who notes that no benchmark value of ECV establishes
  unidimensionality. The output discloses that a bifactor model usually
  fits at least as well as the alternatives even when it did not
  generate the data.
- Models whose general and group factors correlate, multi-group and
  multilevel models, and non-hierarchical models are refused with an
  explanation. The higher-order refusal shared by
  [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md)
  and
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md),
  and
  [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md)’s
  cross-loading refusal, now point to
  [`nomo_hierarchical()`](https://juhalt.github.io/nomologR/reference/nomo_hierarchical.md).
- Added [`print()`](https://rdrr.io/r/base/print.html),
  [`summary()`](https://rdrr.io/r/base/summary.html),
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html), and
  [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
  methods, seven methods-registry entries, and the **Total and subscale
  scores** article.

### Replication-status language ([\#30](https://github.com/JUhalt/nomologR/issues/30))

- A change in sign between primary and validation estimates is no longer
  labeled `"sign_reversal"` from the point estimates alone. Estimates
  scattered around a null relation differ in sign about half the time,
  and the previous label called that “a substantively important
  replication discrepancy.”
- For directional predictions, a sign change is now classified from the
  two 95 percent confidence intervals: `"sign_reversal"` when both
  exclude zero on opposite sides, `"direction_not_replicated"` when
  exactly one excludes zero, and `"sign_change_within_uncertainty"` when
  neither does or an interval is unavailable. The first two are recorded
  as concerns and the third for review.
- The rule and its rationale are documented in
  [`?nomo_network`](https://juhalt.github.io/nomologR/reference/nomo_network.md),
  the nomological-network vignette, and the research-basis article. It
  does not treat a non-significant path as evidence of no relation; that
  still requires a `negligible(within = ...)` prediction.

### Methods registry ([\#26](https://github.com/JUhalt/nomologR/issues/26))

- Added
  [`nomo_methods()`](https://juhalt.github.io/nomologR/reference/nomo_methods.md),
  a machine-readable registry of every method the package implements.
  Each entry records its workflow stage; its lineage (`historical`,
  `contemporary`, or `emerging`); its role (`primary`, `supporting`, or
  `context`); its estimand and key assumptions; the function and
  computational engine that implement it; and its references.
- `role = "context"` marks methods displayed only so readers can
  recognize them in published work, such as the
  eigenvalue-greater-than-one rule and fixed fit-index cutoffs. They
  take no part in any synthesis or decision.
- The registry lists only what the package computes. Planned methods
  stay in the research-basis article and the issue tracker.
- `nomo_methods(x)` returns only the methods a result object actually
  used, read from what each component recorded: a skipped retention
  criterion, alpha that was not computed, or a comparison that was not
  run is not credited. A one-factor solution is credited with no
  rotation method, since none was applied.
- `references = TRUE` expands the result into a reference list with full
  citations and DOIs.
- The “Methods and citations” section of
  [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
  now lists the methods the run used and a deduplicated reference list
  for them, ahead of the software citations it already contained.
  [`summary()`](https://rdrr.io/r/base/summary.html) of a `nomo_run` and
  `nomo_table(run, "methods")` show the same methods.
- Every reference is in a single bibliography that the tests keep
  consistent with the registry in both directions.
  `dev/verify-method-dois.R` resolves each DOI and checks that the
  registered first author, year, and title match the citation; all 79
  DOIs pass.

### Revision lineage ([\#28](https://github.com/JUhalt/nomologR/issues/28))

- Added
  [`nomo_revise()`](https://juhalt.github.io/nomologR/reference/nomo_revise.md),
  which creates a child workflow from a parent
  [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
  with a revised measurement model, a revised item set, or both. The
  parent workflow is never modified.
- Each revision records what changed (model, items, or both), the
  required researcher rationale, and whether the change was prespecified
  or post hoc. Post-hoc revisions are labeled, and the decision log
  recommends confirming the revised model in independent data.
- Parent and revised measurement models are compared with
  [`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md)
  ([\#27](https://github.com/JUhalt/nomologR/issues/27)), so a revision
  carries its own evidence. Item changes alter the observed variables,
  so those comparisons are descriptive, as documented.
- The factor-count decision is inherited from the parent unless the
  researcher supplies a new one, so a revision changes only what was
  intended.
- Revisions chain: `$lineage` accumulates one row per revision and is
  available through `nomo_table(run, "lineage")`, in
  [`print()`](https://rdrr.io/r/base/print.html) output, and in a new
  “Revision lineage” section of
  [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md).
- The `measurement_model = "revise"` decision now points to
  [`nomo_revise()`](https://juhalt.github.io/nomologR/reference/nomo_revise.md)
  instead of only advising a fresh workflow.

### Model comparison ([\#27](https://github.com/JUhalt/nomologR/issues/27))

- Added
  [`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md)
  for comparing two or more fitted
  [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
  models. A researcher rationale is required and recorded, the
  comparison can be labeled a priori or post hoc, and no model is ever
  selected automatically.
- Nested models receive the difference test that matches the estimator,
  computed by
  [`lavaan::lavTestLRT()`](https://rdrr.io/pkg/lavaan/man/lavTestLRT.html):
  the ordinary chi-square difference test for ML, the scaled difference
  test for robust ML (Satorra & Bentler, 2001), and the
  scaled-and-shifted test for WLSMV (Satorra, 2000). A test lavaan
  cannot compute, or a negative scaled statistic, is reported as
  unavailable with lavaan’s message rather than replaced by another
  method.
- Nesting is checked from the models’ implied moments with
  [`semTools::net()`](https://rdrr.io/pkg/semTools/man/net.html)
  (Bentler & Satorra, 2010). Researchers can declare nesting when the
  check cannot run, and a declaration the check contradicts is recorded
  as a concern.
- Each comparison reports changes in CFI, TLI, RMSEA, and SRMR without
  cutoffs, AIC and BIC when they are defined, and a plain-language
  interpretation.
- Side-by-side standardized loadings, reliability, AVE, and HTMT2 are
  reported for each model. Reliability for a model with loadings fixed
  to zero is labeled as describing a composite that still includes those
  items.
- Comparisons are refused, with an explanation, when models use
  different estimators, missing-data handling, cases, or data. Models
  with different observed variables receive descriptive evidence only.
- Added [`print()`](https://rdrr.io/r/base/print.html),
  [`summary()`](https://rdrr.io/r/base/summary.html),
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html), and
  [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
  methods.

### Maintenance ([\#36](https://github.com/JUhalt/nomologR/issues/36))

- Split the guided-workflow implementation (`R/nomo_run.R`, 2,066 lines)
  into `nomo_run_state.R` (state and input validation),
  `nomo_run_decisions.R` (researcher decisions), `nomo_run_stages.R`
  (stage execution and blocking), `nomo_run_provenance.R` (provenance,
  recipe, and settings tables), and `nomo_run.R` (entry point). Every
  function body and signature is unchanged, verified by comparing the
  parsed functions with the previous source, and the generated
  documentation is identical.
- Redistributed the 102 tests in `tests/testthat/test-regressions.R`,
  which were consolidated during pre-v0.1 hardening, into the per-module
  test files. Test names, the number of tests (464), and expectation
  calls are unchanged.
- Raised the declared minimum for `EFAtools` from 0.8.0 to 1.0.0. With
  `EFAtools` 0.8.0,
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  could not run the empirical Kaiser criterion, NEST, Hull, or
  comparison-data criteria, and 22 factor-retention tests failed. The
  full test suite passes with the declared minimums `lavaan` 0.6-21,
  `semTools` 0.5-9, and `EFAtools` 1.0.0.
- Added a CI job that installs the minimum versions declared in
  `DESCRIPTION` Imports, confirms they are the versions installed, and
  runs `R CMD check`, so a declared minimum is never an untested
  promise.
- Evaluated parallel execution for bootstrap reliability intervals. Four
  `snow` workers were about 3.5 times faster than serial refitting, and
  results are reproducible for a given seed and worker count but differ
  across worker counts. Because an opt-in option adds a user-facing
  argument and provenance fields, it is tracked separately
  ([\#42](https://github.com/JUhalt/nomologR/issues/42)); bootstrap
  behavior is unchanged here.
- Recorded the distribution plan: R-universe through `v0.2.x`, a
  CRAN-readiness gate in `v0.2.0` certification
  ([\#37](https://github.com/JUhalt/nomologR/issues/37)), and the first
  CRAN submission targeted for `v0.3.0`
  ([\#39](https://github.com/JUhalt/nomologR/issues/39)).

### Learning foundations toward v0.2.0

- Set the `v0.2.0` direction: research-backed, usable scale-development
  and construct-validation workflows for graduate students and
  researchers, spanning historical to contemporary methods. Scope,
  priorities, and exit criteria were recorded in
  [\#22](https://github.com/JUhalt/nomologR/issues/22) and the linked
  workstream issues
  ([\#25](https://github.com/JUhalt/nomologR/issues/25)–#37); v0.3
  candidates are tracked in
  [\#38](https://github.com/JUhalt/nomologR/issues/38). Distribution
  remains R-universe; CRAN submission is deferred
  ([\#39](https://github.com/JUhalt/nomologR/issues/39)).
- Added three simulated teaching datasets with documented population
  models and fixed-seed generation code in `data-raw/nomo_demo.R`:
  `nomo_demo_continuous` (two correlated factors with a cross-loading
  item, a weak item, and MCAR missingness), `nomo_demo_ordinal`
  (five-category ordered version), and `nomo_demo_network` (three
  constructs, an observed outcome, and two administration groups with a
  known source of scalar non-invariance)
  ([\#25](https://github.com/JUhalt/nomologR/issues/25)).
- All workflow vignettes now evaluate against the teaching datasets, so
  the guided workflow, measurement-invariance, nomological-network, and
  reproducible-report articles show real output
  ([\#25](https://github.com/JUhalt/nomologR/issues/25)).
- Replaced the stale overview article with **Get started**, including a
  learning path for graduate students and researchers, and added a
  **Research basis** article mapping each workflow stage from historical
  to contemporary practice
  ([\#25](https://github.com/JUhalt/nomologR/issues/25),
  [\#26](https://github.com/JUhalt/nomologR/issues/26)).
- Added DOI-verified references to every exported analysis function
  ([\#26](https://github.com/JUhalt/nomologR/issues/26)).
- Replaced `\dontrun{}` examples with runnable examples and added
  examples to
  [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md),
  [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md),
  [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md),
  and
  [`nomo_defaults()`](https://juhalt.github.io/nomologR/reference/nomo_defaults.md)
  ([\#25](https://github.com/JUhalt/nomologR/issues/25)).
- `nomo_table(<nomo_invariance>, "local_strain")` now adds a
  `constraint_display` column with human-readable parameter labels (for
  example `Intercept: ag3 (online vs. paper)`); the raw lavaan
  `constraint` label is retained
  ([\#31](https://github.com/JUhalt/nomologR/issues/31)). No statistical
  behavior changed.
- Fixed invariance figures and constraint labels that used non-ASCII
  symbols (Greek capital delta and arrows). On the default
  [`pdf()`](https://rdrr.io/r/grDevices/pdf.html) device these symbols
  were dropped or mangled, and running the vignette code under
  `R CMD check` failed. Labels now read `Delta CFI`, `Delta RMSEA`,
  `Delta SRMR`, `->`, and `<->`, matching the hypothesis syntax.
- Documented the table types available from
  [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md).
- Grouped the pkgdown reference index by workflow stage and articles by
  learning path, with a redirect from the former overview URL
  ([\#25](https://github.com/JUhalt/nomologR/issues/25)).
- Archived the completed v0.1 roadmap specification in
  `dev/roadmap-v0.1-record.md` and refocused `ROADMAP.md` on v0.2 and
  later.

### Post-v0.1 development

- Changed the current development source to GNU GPL version 3 only
  (`GPL-3.0-only`; `GPL-3` in R metadata), retaining the historical MIT
  notice. Previously published releases retain their original licenses.
- Aligned source citation metadata with development version
  `0.1.0.9000`; release tags retain their release-specific citation
  metadata.
- Reconciled README, roadmap, issue navigation, historical checkpoint
  wording, and the documentation/planning workflow. Candidate methods
  remain proposals until their scope is accepted; no analytical behavior
  changes in this update.
- Opened development toward `v0.2.0`.
- `v0.1.0` remains the current stable public release.

## nomologR 0.1.0

### First stable public release

- First stable public release of the guided empirical scale-development
  and construct-validation workflow.
- Includes the complete v0.1 workflow from item screening through
  reproducible reporting.
- Release certification includes a clean test suite, R CMD check,
  coverage audit, installed-package smoke test, and public pkgdown
  documentation.

### Milestone 9 closeout — reproducible reporting and v0.1 release hardening

- Completed
  [`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md)
  as the archival reporting layer for guided
  [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
  workflows.
- Added self-contained HTML reporting across item screening, factor
  retention, EFA, CFA, reliability, convergent/discriminant evidence,
  invariance, and theory-specified nomological networks.
- Added researcher inputs, data characteristics, decision provenance,
  deviations/post-hoc decisions, methods/citations, reproducibility
  information, and a full evidence trace linking recommendations back to
  their source evidence.
- Added report-render regression tests covering the core workflow and
  optional invariance/network branches.
- Completed pre-v0.1 engineering hardening with the full test suite
  passing, R CMD check at 0 errors / 0 warnings / 0 notes,
  executable-line coverage at 100%, and an empty `covr::zero_coverage()`
  result.
- Finalized `v0.1.0` as the first stable public release after
  release-readiness review and certification.

### Milestone 8 closeout — guided workflow and decision provenance

- Replaced the
  [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
  development stub with a resumable guided workflow spanning screening,
  factor-retention evidence, EFA, CFA, reliability,
  convergent/discriminant evidence, optional invariance, and optional
  theory-specified nomological-network analysis.
- Added explicit researcher handoffs for EFA factor count, CFA model
  specification, and downstream continuation after measurement evidence.
- Preserved completed component results across resume calls;
  future-stage settings can be added without silently recomputing
  completed work.
- Added teaching and research presentation modes that change
  presentation, not statistical behavior.
- Added `nomo_split`-aware sample roles and exact-model network
  replication.
- Added stage maps, decision/rationale provenance, component evidence
  logs, reproducibility recipes, and the guided-workflow vignette.
- Optional invariance/network branches remain researcher configured; no
  automatic parameter freeing, respecification, item deletion, or
  one-number validity score is introduced.
- M8 closeout coverage reached **94.07% package-wide** and **93.16%**
  for `R/nomo_run.R`; the full test suite and R CMD check were clean.
- Milestone 8 is complete. Milestone 9 was subsequently completed in
  this development version; see the closeout above.

### Milestones 6–7 closeout — theory-specified networks, invariance, and Checkpoint C

- Added
  [`positive()`](https://juhalt.github.io/nomologR/reference/nomo_expectations.md),
  [`negative()`](https://juhalt.github.io/nomologR/reference/nomo_expectations.md),
  and
  [`negligible()`](https://juhalt.github.io/nomologR/reference/nomo_expectations.md)
  expectation helpers plus
  [`nomo_hypotheses()`](https://juhalt.github.io/nomologR/reference/nomo_hypotheses.md)
  for machine-readable a-priori and post-hoc theory specifications.
  Quantified negligible predictions use researcher-specified
  SESOI/equivalence regions; bare negligible predictions remain
  qualitative and are never confirmed merely because `p > .05`.
- Added
  [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
  for theory-specified latent SEM with transparent addition of missing
  prespecified theory paths, observed external criteria/outcomes,
  standardized or explicitly unstandardized hypothesis evaluation,
  measurement-context propagation, and calibration/validation
  replication of the exact same prespecified fitted model.
- Kept theory concordance, uncertainty, measurement quality,
  confirmatory status, and replication as distinct evidence streams
  rather than collapsing them into a single validity score.
- Added
  [`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md)
  using current
  [`semTools::measEq.syntax()`](https://rdrr.io/pkg/semTools/man/measEq.syntax.html)
  and `lavaan` infrastructure with identification-aware sequences for
  continuous, ordered 4+ category, three-category, and binary
  indicators.
- Added diagnostic-only localized equality-constraint score tests and
  [`nomo_partial()`](https://juhalt.github.io/nomologR/reference/nomo_partial.md)
  for explicitly researcher-specified partial-invariance releases with
  required rationale and cumulative provenance. The package never
  searches until it finds a partial-invariance model that passes.
- Added
  [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
  methods plus researcher-facing network and invariance figures,
  including theory-compatible regions, replication comparison,
  fit/change evidence, and human-readable localized equality
  constraints.
- Added the **“Nomological network”** and **“Measurement invariance”**
  vignettes plus truth simulations, edge/failure hardening, and
  presentation regression tests.
- Final Checkpoint C coverage audit reached **94.19% package-wide**.
  Core M6/M7 modules: `R/nomo_hypotheses.R` 94.33%, `R/nomo_network.R`
  89.95%, `R/nomo_network_presentation.R` 91.49%, `R/nomo_invariance.R`
  92.04%, `R/nomo_invariance_presentation.R` 93.27%, `R/nomo_partial.R`
  90.57%, and `R/nomo_table.R` 100.00%.
- Advanced the development version to `0.1.0.9003`, marking **Checkpoint
  C: Generalizability and Nomological Evidence Complete**. Milestone 8,
  [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md),
  is the next active development target.

### Milestone 5 closeout — reliability, convergent/discriminant evidence, and Checkpoint B

- Replaced the
  [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md)
  development stub with a model-based reliability workflow using current
  [`semTools::compRelSEM()`](https://rdrr.io/pkg/semTools/man/compRelSEM.html)
  infrastructure.
- Made omega/composite reliability the primary coefficient for the
  general congeneric CFA workflow while retaining coefficient alpha as
  an explicitly qualified secondary statistic.
- Added ordered-indicator reliability guidance that distinguishes
  observed ordinal-score reliability from latent-response-scale
  coefficients and refuses to silently substitute a different alpha
  estimand.
- Added optional nonparametric bootstrap confidence intervals for
  reliability estimates through repeated refitting of the same lavaan
  CFA. Point estimates remain unchanged; uncertainty is additive and
  explicit.
- Replaced the
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
  development stub with convergent and construct-separation evidence
  including standardized loadings, AVE, latent correlations, HTMT2,
  original HTMT, and optional legacy/supporting Fornell-Larcker output.
- Kept AVE in the validity layer rather than mislabeling it as
  reliability.
- Prioritized HTMT2 for congeneric measurement models while retaining
  original HTMT as comparison evidence.
- Added explicit guards for ambiguous or unsupported simple-structure
  reliability/validity estimands, including mixed ordered/continuous
  composites, cross-loaded first-order structures, and silent
  multi-group/multilevel HTMT pooling.
- Added compact
  [`print()`](https://rdrr.io/r/base/print.html)/[`summary()`](https://rdrr.io/r/base/summary.html)
  methods and nonredundant reliability, AVE, and construct-separation
  plots. Coefficient plots use the conceptual 0-to-1 scale by default
  and expand only when empirical estimates or intervals require it.
- User-facing audits confirmed two key teaching cases: excellent global
  CFA fit can coexist with weak reliability/AVE, and strong
  reliability/AVE can coexist with poor construct separation.
- Added the Checkpoint B vignette, **“From CFA to a defensible
  measurement model,”** integrating CFA, reliability, convergent
  evidence, discriminant evidence, uncertainty, and decision guidance.
- Added direct regression tests against
  [`semTools::compRelSEM()`](https://rdrr.io/pkg/semTools/man/compRelSEM.html),
  [`semTools::AVE()`](https://rdrr.io/pkg/semTools/man/AVE.html), and
  [`semTools::htmt()`](https://rdrr.io/pkg/semTools/man/htmt.html), plus
  ordinal, redundant-construct, weak-measurement, bootstrap-uncertainty,
  failure-disclosure, and presentation hardening tests.
- Final M5 coverage audit reached **95.13% package-wide**. Key M5
  modules: `R/nomo_reliability.R` 90.26%, `R/nomo_validity.R` 92.56%,
  `R/nomo_measurement_helpers.R` 92.70%,
  `R/nomo_reliability_uncertainty.R` 89.33%,
  `R/nomo_reliability_presentation.R` 88.93%, and
  `R/nomo_validity_presentation.R` 81.20%. Coverage hardening targeted
  consequential branches rather than artificial 100% execution of
  low-value presentation/failure paths.
- Advanced the development version to `0.1.0.9002`, marking **Checkpoint
  B: Measurement Model Complete**. Milestone 6, theory-specified
  nomological networks, is next.

### Milestone 4 closeout — confirmatory factor analysis

- Replaced the
  [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
  development stub with a production CFA workflow around
  [`lavaan::cfa()`](https://rdrr.io/pkg/lavaan/man/cfa.html) while
  retaining the underlying lavaan fit unchanged.
- Added
  [`nomo_model()`](https://juhalt.github.io/nomologR/reference/nomo_model.md)
  for simple reflective CFA syntax generation without automatically
  adding cross-loadings, residual covariances, or other post-hoc
  parameters.
- Added explicit estimator provenance and guidance for continuous ML,
  researcher-selected robust ML estimators such as MLR, and declared
  ordered-indicator WLSMV workflows.
- Added early guardrails for estimator/missing-data combinations
  incompatible with declared ordered indicators.
- Added convergence status, captured engine warnings, case-retention
  reporting, standardized loadings with uncertainty, latent-factor
  correlations, and global-fit evidence including chi-square, CFI, TLI,
  RMSEA with confidence interval, and SRMR.
- Added localized residual-correlation diagnostics and
  Heywood/improper-solution diagnostics.
- Added modification indices as quarantined post-hoc diagnostics; they
  never free parameters or trigger automatic model respecification.
- Added [`print()`](https://rdrr.io/r/base/print.html),
  [`summary()`](https://rdrr.io/r/base/summary.html), and four CFA plot
  views for standardized loadings, global fit, localized residuals, and
  modification indices.
- Added
  [`nomo_split()`](https://juhalt.github.io/nomologR/reference/nomo_split.md)
  for reproducible calibration/validation splitting, including the
  independence-versus-precision tradeoff and restoration of the caller
  RNG state.
- Added direct regression tests against
  [`lavaan::cfa()`](https://rdrr.io/pkg/lavaan/man/cfa.html) plus stress
  tests for correctly specified and misspecified CFA, omitted
  cross-loading, omitted correlated residual, ordinal CFA, robust ML,
  FIML, nonconvergence, improper solutions, modification-index
  quarantine, and split-sample reproducibility.
- Final M4 coverage audit reached 96.69% package-wide: `R/nomo_cfa.R`
  97.37%, `R/nomo_cfa_presentation.R` 99.58%, `R/nomo_model.R` 97.73%,
  and `R/nomo_split.R` 98.31%.
- User-facing audit confirmed that well-specified, deliberately poor,
  and independent holdout CFA results are clearly differentiated without
  pass/fail validity language or hidden respecification.
- Local tests/checks and GitHub Actions passed; the Milestone 4 PR was
  squash merged before Milestone 5 development began.

### Milestone 3 closeout — exploratory factor analysis and Checkpoint A

- Replaced the
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  development stub with a production common-factor EFA workflow using
  [`psych::fa()`](https://rdrr.io/pkg/psych/man/fa.html) as the
  statistical engine and `nomologR` as the guidance, diagnostics,
  logging, and presentation layer.
- Added researcher-controlled factor counts and direct handoff from
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md),
  including inherited item sets, modeling types, correlation models,
  missing-data decisions, and explicit smoothing choices.
- Preserved M2 retention ambiguity in the EFA decision log so a handoff
  is not misrepresented as proof of dimensionality.
- Added MINRES + oblimin defaults, while keeping extraction and rotation
  choices explicit and validating supported extraction methods before
  calling the engine.
- Added tidy pattern/structure matrices, communalities, uniquenesses,
  loading complexity, factor correlations, reproduced correlations,
  residual matrices, localized residual pairs, and off-diagonal RMSR.
- Added `KEEP`, `REVIEW`, and `STRONG REVIEW` item guidance based on
  configurable loading, cross-loading, and communality teaching
  references without automatic deletion, reverse scoring, factor-count
  changes, rotation hunting, or hidden model refitting.
- Added KMO/Bartlett supporting evidence, descriptive sample-adequacy
  context, small-sample review behavior, and explicit
  non-positive-definite/smoothing handling.
- Added neutral public factor labels (`F1`, `F2`, …) while retaining the
  full underlying `psych` fit object for advanced inspection.
- Added
  [`summary.nomo_efa()`](https://juhalt.github.io/nomologR/reference/summary.nomo_efa.md)
  and four teaching-oriented plot views for pattern loadings,
  primary/secondary loadings, unique residual pairs, and unique
  interfactor correlations.
- Corrected modeling-decision provenance so types inherited from a
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  object are distinguished from new researcher overrides made at the EFA
  stage.
- Added known-structure, cross-loading, weak-item, ordinal, redundancy,
  missingness, orthogonal-rotation, smoothing, validation, handoff,
  provenance, presentation, and failure-mode regression tests.
- Added the Checkpoint A vignette, **“From item audit to exploratory
  structure,”** demonstrating
  [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)
  -\>
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  -\>
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md).
- Milestone 3 coverage closeout reached 97.78% for `R/nomo_efa.R`,
  98.70% for `R/nomo_efa_presentation.R`, and 96.52% package-wide in the
  final pre-closeout audit.
- Advanced the development version to `0.1.0.9001`, marking Checkpoint
  A: the exploratory measurement workflow is complete and Milestone 4
  (CFA) is next.

### Milestone 2 closeout — researcher control and hardening

- Changed modeling-type override precedence so an explicit, valid
  `types` declaration can rescue otherwise ambiguous storage before
  default-type rejection, while storage-compatibility checks still block
  unsafe coercions.
- Added decision-log entries for researcher-specified modeling-type
  overrides.
- Improved error ordering so constant and all-missing items are
  diagnosed as hard data failures before modeling-type inference.
- Expanded README guidance and examples showing when and how to use
  `types`, including ordered interpretation of factor levels and the
  limits of overrides.
- Added ordinal one- and two-factor regression simulations plus targeted
  coverage hardening for validation, criterion, presentation, and
  failure paths.
- Milestone 2 core computational files exceed the v0.1 \>=90% coverage
  gate; presentation coverage reached 100% in the closeout audit.

### Milestone 2B — retention triangulation and sensitivity

- Refined concordance to group closely related methods into criterion
  families, so original/revised MAP variants do not behave like
  independent votes. Internally split families remain explicit and are
  not forced into one bar.
- Added convenient `correlation` and `modeling_types` fields alongside
  the existing internal-detail names for easier inspection of automatic
  choices.
- Surface EKC’s non-Pearson approximation directly in criterion status
  and summary output rather than leaving that qualification only in the
  decision log.
- Polished evidence/concordance plots for longer criterion sets and
  wrapped captions to remain readable at ordinary RStudio plot-device
  sizes.
- Expanded
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  from a two-criterion workflow into configurable retention bundles:
  `minimal`, `core`, `extended`, and `all`.
- Added revised Velicer MAP (TR4) alongside original MAP (TR2), with
  both minima and criterion curves retained as sensitivity evidence.
- Added the empirical Kaiser criterion (EKC) to the default `core`
  bundle.
- Added optional NEST and Hull (CAF) criteria for supported
  continuous/Pearson analyses, with explicit skip reasons when their
  reference machinery is not compatible with ordinal, binary, mixed, or
  varying-N pairwise analyses.
- Added optional comparison-data retention and a clearly labeled legacy
  Kaiser-Guttman (\> 1) rule in the `all` bundle; the legacy rule is
  excluded from the evidence synthesis.
- Parallel analysis now reports percentile, mean, and Crawford
  stopping-rule suggestions from the same null simulations while
  preserving one explicit selected rule for the primary recommendation.
- Added criterion-status and concordance tables so unavailable methods
  are never silently substituted and agreement is summarized without
  majority-vote logic.
- Expanded
  [`plot.nomo_factors()`](https://juhalt.github.io/nomologR/reference/plot.nomo_factors.md)
  with parallel-rule sensitivity, MAP curves, multi-method evidence, and
  retention-concordance views.
- Added `EFAtools (>= 0.8.0)` as the runtime engine for modern optional
  retention criteria while preserving `nomologR`’s interpretation and
  decision-log layer.

### Milestone 2A — factor-retention evidence

- Replaced the
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  development stub with a production factor-retention engine.
- Added explicit correlation-model selection for Pearson, polychoric,
  tetrachoric, and mixed indicator sets, with conservative handling of
  numeric-discrete items and user overrides for intended measurement
  level.
- Added reproducible common-factor parallel analysis using independently
  permuted null data and a configurable null-eigenvalue quantile.
- Added Velicer MAP as complementary retention evidence, plus observed
  scree information.
- Added KMO/item-level MSA and Bartlett diagnostics as supporting
  evidence rather than factor-count decision rules.
- Added explicit non-positive-definite matrix handling: no silent
  smoothing; optional smoothing must be user-requested and is recorded
  in the decision log.
- Added
  [`summary.nomo_factors()`](https://juhalt.github.io/nomologR/reference/summary.nomo_factors.md)
  and
  [`plot.nomo_factors()`](https://juhalt.github.io/nomologR/reference/plot.nomo_factors.md)
  views for retention, scree, method-concordance, and KMO evidence.
- Promoted `psych` to a runtime dependency because factor-retention
  methods now use its established factor/correlation engines directly.

### Milestone 1C — integrated review and visualization

- Added
  [`summary.nomo_screen()`](https://juhalt.github.io/nomologR/reference/summary.nomo_screen.md)
  with an integrated item-review table that combines descriptive,
  relationship, response-category, and decision-log evidence.
- Added
  [`plot.nomo_screen()`](https://juhalt.github.io/nomologR/reference/plot.nomo_screen.md)
  with evidence-map, item-rest, inter-item, response-profile, and
  missingness views.
- Added explicit visibility for declared-but-unused ordered response
  categories without silently collapsing or recoding them.
- Added an item-level attention summary (`none`, `review`, `concern`)
  that remains deliberately non-prescriptive about item retention.
- Added `ggplot2` as a core visualization dependency and expanded
  regression tests for presentation behavior.

### Milestone 1B — psychometric screening

- Added corrected item-rest and inter-item relationship diagnostics for
  explicitly scored numeric/logical candidate items.
- Added review guidance for negative and weak item-rest relationships
  without automatic reverse-scoring or deletion.
- Added configurable response-concentration and near-zero-variance
  screening.
- Added descriptive floor/ceiling concentration for ordered and
  numeric-discrete items where those boundaries are meaningful.
- Added descriptive skewness and excess kurtosis for continuous-like
  numeric indicators without normality pass/fail declarations.
- Expanded
  [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)
  printing and tests for the psychometric screening layer.
- Refocused the README on the `contentvalidR` -\> `nomologR` measurement
  workflow and the active v0.1 development path.
- Added a GitHub issue form for roadmap-milestone tracking.

### Milestone 1 — item/data screening

- Implemented the first production slice of
  [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md).
- Added conservative item-type descriptions, item-level missingness and
  response summaries, response distributions, case-level completeness
  diagnostics, and explicit zero-variance/all-missing flags.
- Added an evidence-guided decision log for screening observations
  without automatically deleting items or cases.
- Added a concise
  [`print.nomo_screen()`](https://juhalt.github.io/nomologR/reference/print.nomo_screen.md)
  method.
- Added focused tests for input validation, type classification,
  missingness, response distributions, case completeness, decision
  logging, and the non-destructive workflow.
- Updated GitHub Actions checkout steps to `actions/checkout@v5` for the
  Node 24 runtime.

### Foundation milestone

- Defined `nomologR` as a guided workflow for empirical scale
  development and construct-validity evidence rather than a replacement
  for `psych`, `lavaan`, or `semTools`.
- Clarified the package boundary relative to `contentvalidR` and
  `solomonR`.
- Standardized package naming and the planned public API on the `nomo_*`
  prefix.
- Reframed common numerical cutoffs as teaching/reference values rather
  than automatic pass/fail rules.
- Established the principle that the package flags, explains, and
  documents but never silently deletes items or respecifies models.
- Updated planned reliability methods to current `semTools`
  infrastructure such as `compRelSEM()`.
- Updated planned measurement-invariance methods to current `semTools`
  infrastructure such as `measEq.syntax()`.
- Separated AVE/convergent evidence from reliability.
- Added a testable internal decision-log scaffold.
- Cleaned development and continuous-integration scaffolding for the
  public GitHub repository.
