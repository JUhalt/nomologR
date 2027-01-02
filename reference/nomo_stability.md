# Bootstrap stability of an exploratory factor analysis

`nomo_stability()` asks how much an exploratory analysis depends on the
cases that happened to be in the sample. It draws new samples from your
cases, with replacement, and repeats the analysis on each: the
factor-count criteria, and the EFA with the settings you chose. It
reports how often the number of factors and the structure agree with
those of the full sample, and the standard error of every loading.

## Usage

``` r
nomo_stability(
  data,
  efa,
  counts = NULL,
  resamples = 200,
  seed = NULL,
  workers = 1
)
```

## Arguments

- data:

  The data frame `efa` was fitted to.

- efa:

  The full-sample
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  result. Its settings are used in every resample, and its pattern
  matrix is the one they are compared with.

- counts:

  Optional full-sample
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  result for the same items, whose criteria and settings are used in
  every resample. Without one,
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  is run once with its defaults, and the decision log says so. With
  ordinal items that can take minutes; a result made with a smaller
  `n_iter` shortens it.

- resamples:

  Number of resamples, at least 10. Default 200.

- seed:

  Optional integer seed, for a reproducible result. It is used with R's
  default random-number generators, whatever
  [`RNGkind()`](https://rdrr.io/r/base/Random.html) the session has. The
  session's random-number state is restored afterwards.

- workers:

  Number of processes to divide the resamples among. Default 1. More
  than one starts R processes that load the installed nomologR, and
  shows no progress bar. The result does not depend on it.

## Value

A `nomo_stability` object. The fields to read are:

- `factor_counts`: one row per criterion and number of factors, with the
  `share` of resamples that suggested it, its Monte Carlo standard error
  (`mc_se`), the number of `resamples` for which the criterion gave a
  value, and whether the full sample suggested it (`full_sample`).

- `structure`: structural consistency, with its `mc_se`. In the row
  `"all"` it is the `share` of resamples in which every item kept its
  primary factor. In the row of a factor it is the share in which the
  same items, no more and no fewer, loaded most on that factor, as
  Christensen and Golino (2021) define it.

- `items`: one row per item, with its `primary_factor` in the full
  sample, the share of resamples in which it loaded most on the same
  factor (`same_primary`), and the share in which it had each mark of
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  (`weak_primary`, `cross_loading`, and `low_communality`). Each share
  has a column ending in `_mc_se`, and each mark one ending in `_full`
  that says whether the item has it in the full sample.

- `loadings`: one row per item and factor, with the full-sample
  `loading` and the `mean`, standard deviation (`se`, the bootstrap
  standard error), and 2.5th and 97.5th percentiles (`low` and `high`)
  over the resamples.

- `diagnostics`: what went wrong in any resample, how often, and what it
  was left out of. `"kept"` marks a problem that left it out of nothing.

- `replications`: one row per resample, with the number of factors each
  criterion suggested, whether the structure was kept, and any problem.

`n_cases`, `n_items`, `n_factors`, `resamples`, `seed` (`NA` without
one), `workers`, and `decision_log` record how the result was made.
[`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
returns each table; its default `type` is `"factor_counts"`.
[`print()`](https://rdrr.io/r/base/print.html) shows the shares,
[`summary()`](https://rdrr.io/r/base/summary.html) adds the primary
loadings and any problems, and
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws the item
shares or the factor counts. The other fields may change between
releases and are not part of the stable interface (see
[`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md)).

## Details

**Experimental.** This function is experimental. Its arguments and
output may change during 1.x, without a deprecation period, as it is
tried on more kinds of data. Any change will be described in NEWS; see
the package help page,
[`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md),
for the stability policy.

**What is held fixed.** Every resample has as many cases as the
full-sample analysis and uses its choices: the number of factors, the
extraction and rotation, the type of each item, the type of correlation,
and the handling of missing data. A resample in which nobody chose one
of an item's categories is still analyzed with the full sample's type of
correlation. A correlation matrix that is not positive definite is
smoothed if
[`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
was called with `smooth = TRUE`, even when the full sample's matrix did
not need it. With `missing = "complete"`, the complete cases are
resampled. Every random number is drawn before the work starts,
including the starting positions of each rotation, so the same `seed`
gives the same result with any number of `workers`.

**The number of factors.** Parallel analysis, both forms of MAP, and the
empirical Kaiser criterion are repeated, if the full-sample result has
them, with its settings. Parallel analysis needs null eigenvalues. They
are computed once, from the full sample, and every resample's
eigenvalues are compared with them. Criteria that simulate their own
comparison data, NEST and comparison data, are not repeated, because
that would multiply the run time. The Hull method and the
eigenvalue-greater-than-one rule are not repeated either.

**The criteria disagree more in resamples than in new samples.** A
resample repeats some cases and leaves out others, so its correlations
have the sampling error of your sample and that of the resampling, while
each criterion allows for that of one sample. Parallel analysis and the
empirical Kaiser criterion then tend to suggest more factors, and MAP
fewer. In simulated samples of 250 cases with three factors and loadings
of .45 to .60, parallel analysis suggested three factors in .99 of new
samples but in .69 of resamples, and the empirical Kaiser criterion in
.98 and .59. The difference was small with loadings of .60 to .70 and
200 cases or more. A share below 1 can therefore come from the
resampling, and is not by itself a reason to doubt the number of
factors.

**The structure.** The order and the direction of the factors are
arbitrary in every solution, so each resample's solution is aligned with
the full sample's in two steps:

1.  The factors are paired with the full-sample factors so that the sum
    of Tucker's congruence coefficients, ignoring sign, is as large as
    possible, and turned where a coefficient is negative.

2.  The matched solution is rotated as close to the full-sample pattern
    as possible, by an oblique or an orthogonal target rotation to match
    the kind of rotation you chose.

**The loadings come from step 2.** Zientek and Thompson (2007) show why
a mean or a standard error of a loading needs solutions that were all
rotated to a common target. These standard errors estimate how much a
loading varies from sample to sample. The target rotation also removes
the variation that comes from each sample's own rotation, so for an item
that loads on more than one factor the standard error and the interval
are too small as a description of what
[`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
shows: by about 15% for the item in the simulated samples described
next.

**The shares for items and structure come from step 1**, which is the
solution
[`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
would have shown you for that sample, with its factors put in order. A
target rotation pulls every resample toward the full sample, so shares
taken after it look better than the analysis is. In 12 simulated samples
of 200 cases with an item that loaded equally on two factors, that item
kept its primary factor in .72 of the resamples on average before the
target rotation and in .75 after it. When one factor too many was
extracted from eight more such samples, every item kept its factor in
.17 of the resamples before it and in .47 after it.

**Resamples that fail.** A resample can have an item without variation,
an ordinal item with too few cases in its highest category for a
polychoric correlation, a correlation matrix that is not positive
definite, or an EFA that does not converge. It is left out of the
results it has no value for, and `diagnostics` gives the reason and the
count. Shares are over the resamples that did give a value, so many
failures make them look better than they should. If sparse categories
are the reason, consider merging them before the analysis. If matrices
are not positive definite, look for redundant items and sparse
categories; `smooth = TRUE` in
[`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
keeps those resamples and counts the ones it smoothed. One whose matrix
is only nearly singular is used as it is, as in
[`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md),
and is not counted. A solution with an improper (Heywood) communality is
counted in `diagnostics` but kept. It is a solution you could have met,
and leaving it out would describe only the samples that behaved well.

**Reading the shares.** A share is not the chance that a new sample
would agree with yours. In the simulated samples with three factors,
every item kept its primary factor in .76 of the resamples, but in .97
of pairs of new samples. An item that loads equally on two factors errs
the other way: it kept its primary factor in .72 of the resamples, and
two new samples agreed on it in .53. Use the shares to see which items
and factors hold up less well than the others.

Each share has a Monte Carlo standard error for the number of resamples:
at most .04 with 200. It is 0 for a share of 0 or 1, which does not mean
that the share is certain. No value is marked as stable or unstable. For
a related method, exploratory graph analysis, Christensen and Golino
(2021) found that items become less stable below about .65 to .75. That
range was not derived for factor analysis, and is given here only as
context. With one factor, every item keeps its primary factor by
definition, and only the counts, the marks, and the loadings are
informative.

The bootstrap treats your sample as the population. It cannot show
whether the items or the cases were well chosen, and it does not replace
a new sample.

**Run time.** An EFA with several factors takes a noticeable part of a
second, and polychoric correlations take longer, so 200 resamples can
take minutes. `workers` divides them among processes on your computer. A
long run on one process shows a progress bar counting the resamples;
`options(nomologR.progress = FALSE)` turns bars off. **Progress bars**
in
[nomologR-package](https://juhalt.github.io/nomologR/reference/nomologR-package.md)
says when a bar is shown.

## References

Christensen, A. P., & Golino, H. (2021). Estimating the stability of
psychological dimensions via bootstrap exploratory graph analysis: A
Monte Carlo simulation and tutorial. *Psych, 3*(3), 479-500.
[doi:10.3390/psych3030032](https://doi.org/10.3390/psych3030032)

Zientek, L. R., & Thompson, B. (2007). Applying the bootstrap to the
multivariate case: Bootstrap component/factor analysis. *Behavior
Research Methods, 39*(2), 318-325.
[doi:10.3758/BF03193163](https://doi.org/10.3758/BF03193163)

## See also

[`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
and
[`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
for the full-sample results;
[`nomo_split()`](https://juhalt.github.io/nomologR/reference/nomo_split.md)
to hold out cases for a confirmatory model.

Other item audit and exploratory structure:
[`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md),
[`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md),
[`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)

## Examples

``` r
items <- paste0("a", 1:5)
efa <- nomo_efa(nomo_demo_continuous, items = items, factors = 1)
counts <- nomo_factors(nomo_demo_continuous, items = items, n_iter = 10)
# Ten resamples run quickly and show the result; they are far too few to
# judge an analysis by.
quick <- nomo_stability(nomo_demo_continuous, efa, counts,
                        resamples = 10, seed = 2026)
nomo_table(quick)
#> # A tibble: 4 × 7
#>   criterion    method             n_factors full_sample share mc_se resamples
#>   <chr>        <chr>                  <int> <lgl>       <dbl> <dbl>     <int>
#> 1 parallel     Parallel analysis          1 TRUE          0.6 0.155        10
#> 2 parallel     Parallel analysis          2 FALSE         0.4 0.155        10
#> 3 map_original MAP (original TR2)         1 TRUE          1   0            10
#> 4 map_revised  MAP (revised TR4)          1 TRUE          1   0            10

# \donttest{
# Use 200 resamples, the default, for results you report.
counts <- nomo_factors(nomo_demo_continuous, n_iter = 10)
efa <- nomo_efa(nomo_demo_continuous, factors = counts)
stability <- nomo_stability(nomo_demo_continuous, efa, counts,
                            resamples = 10, seed = 2026)
stability
#> <nomo_stability> Bootstrap stability of an exploratory analysis
#> Cases: 500 | Items: 10 | Factors in the EFA: 2
#> Resamples: 10 | With an EFA solution: 10 | Seed: 2026
#> 
#> Number of factors suggested
#>   Criterion           Full sample     2
#>   Parallel analysis             2  1.00
#>   MAP (original TR2)            2  1.00
#>   MAP (revised TR4)             2  1.00
#>   Share of resamples that suggested each number of factors. Resamples repeat
#>   cases, so their correlations are noisier than a new sample's. Parallel
#>   analysis and the empirical Kaiser criterion tend to suggest more factors in
#>   them, and MAP fewer, so the number of factors can look less certain than it
#>   is.
#> 
#> Structure
#>   Factor       Items  Same items   SE
#>   All factors     10         .90  .09
#>   F1               5         .90  .09
#>   F2               5         .90  .09
#>   Share of resamples in which exactly the same items loaded most on the
#>   factor, with its Monte Carlo standard error.
#> 
#> Items
#>   Item  Factor  Same factor  Weak primary  Cross-loading  Low communality
#>   a1    F1             1.00          .00            .00              .00
#>   a2    F1             1.00          .00            .00              .00
#>   a3    F1             1.00          .00            .00              .10
#>   a4    F1             1.00          .00            .00              .00
#>   a5    F1              .90          .30            .90*             .50
#>   b1    F2             1.00          .00            .00              .00
#>   b2    F2             1.00          .00            .00              .00
#>   b3    F2             1.00          .00            .00              .00
#>   b4    F2             1.00          .00            .00              .80*
#>   b5    F2             1.00         1.00*           .00             1.00*
#>   Share of resamples in which the item loaded most on the same factor, and in
#>   which it had each mark of nomo_efa(). * The item has this mark in the full
#>   sample.
#> 
#> Flagged
#>   - Number of resamples (Review): 10 resamples were drawn, fewer than 200. Use
#>     at least 200 for results you report.
#> 
#> The shares show how often resamples of these cases agree with the full sample,
#> which is not how often a new sample would. No value marks a result as stable,
#> and no item was removed.
#> 
#> See summary(x) for the loadings and their standard errors and plot(x) for the
#> item shares.
summary(stability)
#> <nomo_stability summary> Bootstrap stability of an exploratory analysis
#> Cases: 500 | Items: 10 | Factors in the EFA: 2
#> Resamples: 10 | With an EFA solution: 10 | Seed: 2026
#> 
#> Number of factors suggested
#>   Criterion           Full sample     2
#>   Parallel analysis             2  1.00
#>   MAP (original TR2)            2  1.00
#>   MAP (revised TR4)             2  1.00
#>   Share of resamples that suggested each number of factors. Resamples repeat
#>   cases, so their correlations are noisier than a new sample's. Parallel
#>   analysis and the empirical Kaiser criterion tend to suggest more factors in
#>   them, and MAP fewer, so the number of factors can look less certain than it
#>   is.
#> 
#> Structure
#>   Factor       Items  Same items   SE
#>   All factors     10         .90  .09
#>   F1               5         .90  .09
#>   F2               5         .90  .09
#>   Share of resamples in which exactly the same items loaded most on the
#>   factor, with its Monte Carlo standard error.
#> 
#> Items
#>   Item  Factor  Same factor   SE  Weak primary  Cross-loading  Low communality
#>   a1    F1             1.00  .00          .00            .00              .00
#>   a2    F1             1.00  .00          .00            .00              .00
#>   a3    F1             1.00  .00          .00            .00              .10
#>   a4    F1             1.00  .00          .00            .00              .00
#>   a5    F1              .90  .09          .30            .90*             .50
#>   b1    F2             1.00  .00          .00            .00              .00
#>   b2    F2             1.00  .00          .00            .00              .00
#>   b3    F2             1.00  .00          .00            .00              .00
#>   b4    F2             1.00  .00          .00            .00              .80*
#>   b5    F2             1.00  .00         1.00*           .00             1.00*
#>   Share of resamples in which the item loaded most on the same factor, and in
#>   which it had each mark of nomo_efa(). * The item has this mark in the full
#>   sample.
#> 
#> Primary loadings
#>   Item  Factor  Loading  Mean    SE  95% interval
#>   a1    F1         0.81  0.81  0.04  0.77 to 0.88
#>   a2    F1         0.71  0.70  0.04  0.66 to 0.77
#>   a3    F1         0.67  0.67  0.04  0.61 to 0.73
#>   a4    F1         0.77  0.77  0.02  0.74 to 0.80
#>   a5    F1         0.41  0.41  0.03  0.35 to 0.45
#>   b1    F2         0.78  0.78  0.02  0.74 to 0.80
#>   b2    F2         0.69  0.69  0.03  0.66 to 0.76
#>   b3    F2         0.78  0.78  0.04  0.72 to 0.84
#>   b4    F2         0.64  0.62  0.02  0.59 to 0.66
#>   b5    F2         0.33  0.31  0.04  0.24 to 0.37
#>   nomo_table(x, "loadings") has every loading.
#> 
#> What these columns mean
#>   SE of a share -- Monte Carlo standard error, given the number of resamples.
#>   Mean, SE, 95% interval -- Mean, standard deviation, and 2.5th and 97.5th
#>       percentiles of the loading over the resamples, after rotation toward the
#>       full-sample pattern. For an item that loads on more than one factor, the
#>       SE and the interval are somewhat too small.
#> 
#> Flagged
#>   - Number of resamples (Review): 10 resamples were drawn, fewer than 200. Use
#>     at least 200 for results you report.
#> 
#> The shares show how often resamples of these cases agree with the full sample,
#> which is not how often a new sample would. No value marks a result as stable,
#> and no item was removed.
#> 
#> See plot(x) for the item shares.
# }
```
