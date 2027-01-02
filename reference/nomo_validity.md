# Convergent and discriminant construct-validity evidence

`nomo_validity()` summarizes several complementary forms of measurement
evidence from a fitted first-order CFA. Convergent evidence includes
standardized loadings and average variance extracted (AVE). Discriminant
evidence includes latent-factor correlations and, where appropriate,
HTMT2 as the primary heterotrait-monotrait summary, with the original
HTMT available as a sensitivity/teaching comparison.

## Usage

``` r
nomo_validity(
  fit,
  ave_obs_var = TRUE,
  htmt = c("both", "htmt2", "htmt", "none"),
  htmt_missing = "default",
  fornell_larcker = FALSE,
  guidance = nomo_defaults(),
  ci = c("none", "bootstrap"),
  ci_level = 0.95,
  ci_boot = 1000L,
  ci_seed = NULL,
  ci_ncpus = 1L
)
```

## Arguments

- fit:

  A fitted
  [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
  object or fitted `lavaan` CFA model.

- ave_obs_var:

  Logical passed to
  [`semTools::AVE()`](https://rdrr.io/pkg/semTools/man/AVE.html). `TRUE`
  (default) uses observed variances in the denominator; `FALSE` uses
  model-implied variances. For ordinal indicators, `semTools` calculates
  AVE from the polychoric correlation structure in the model's
  unstandardized metric, so a fit with lavaan's theta parameterization
  gives a different AVE from the delta fit of the same model; the
  decision log then gives the mean squared standardized loading, which
  is the same under either.

- htmt:

  Which heterotrait-monotrait summaries to request: `"both"` (default),
  `"htmt2"`, `"htmt"`, or `"none"`. HTMT2 is prioritized because its
  geometric-mean formulation is designed for congeneric indicators;
  original HTMT assumes tau-equivalence.

- htmt_missing:

  Missing-data handling for the correlations behind HTMT and HTMT2,
  passed to
  [`semTools::htmt()`](https://rdrr.io/pkg/semTools/man/htmt.html). The
  default, `"default"`, follows the fitted model, so HTMT rests on the
  same cases as the CFA: `"fiml"` when the CFA used full-information
  maximum likelihood, `"pairwise"` when it used pairwise deletion, and
  `"listwise"` otherwise. Other supported values are `"listwise"`,
  `"pairwise"`, `"direct"`, `"ml"`, and `"fiml"`. Under all but
  `"listwise"`, a pair of constructs with two items that no case has
  both of gets no value, and the other pairs are computed from the items
  of their own two constructs; see **Items never answered by the same
  person**. The handling used and the number of cases appear in
  `htmt_status` and the decision log.

- fornell_larcker:

  Logical. If `TRUE`, also produce a legacy Fornell-Larcker matrix and
  pairwise comparison where available. It is not used as the primary
  discriminant-validity criterion.

- guidance:

  Guidance settings from
  [`nomo_defaults()`](https://juhalt.github.io/nomologR/reference/nomo_defaults.md).
  A list holding only the settings to change is completed from the
  defaults; a name that is not a setting is an error. The AVE and HTMT
  references are review prompts rather than universal pass/fail cutoffs.

- ci:

  Character. `"none"` (default) returns HTMT2 and HTMT as point
  estimates. `"bootstrap"` adds a percentile confidence interval to
  each; see **Bootstrap intervals for HTMT2 and HTMT**.

- ci_level:

  Confidence level for the bootstrap intervals. Default is `0.95`. The
  intervals of the latent correlations are `lavaan`'s and stay at 95%.

- ci_boot:

  Number of bootstrap resamples when `ci = "bootstrap"`, a whole number
  of at least 20. Default is `1000`.

- ci_seed:

  Optional integer seed for reproducible bootstrap intervals. The
  session's random-number state is restored afterwards.

- ci_ncpus:

  Number of worker processes for the bootstrap. The default, `1`, runs
  serially. The resamples are drawn before the work is shared out, so
  the intervals are the same on any number of workers. More workers are
  not always faster, because each one must start and load its packages.
  Workers must be able to load lavaan and semTools from the library.

## Value

A `nomo_validity` object. The fields to read are:

- `ave`: average variance extracted per construct, as convergent
  evidence. AVE is not defined for a factor with a cross-loaded
  indicator; its row has an `NA` estimate and the attention
  `"unavailable"`.

- `latent_correlations`: construct correlations with intervals, and
  their `reference` and `attention`. A correlation is flagged for review
  when it could exceed the HTMT-family reference: the upper limit of its
  interval (Rönkkö & Cho, 2022), or the estimate when there is no
  interval, is above it. A correlation beyond 1 in absolute value is a
  concern. One between two constructs that no case has items of both of
  is `NA`. A correlation the model fixes, such as the zero correlations
  of a bifactor model or `A ~~ 0*B`, is listed at its fixed value. It is
  a constraint, not an estimate, and so no evidence that two constructs
  are separate: [`print()`](https://rdrr.io/r/base/print.html),
  [`summary()`](https://rdrr.io/r/base/summary.html),
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html),
  [`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md),
  and
  [`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md)
  leave it out, and the summary names the pair as fixed.

- `htmt2` and `htmt`: heterotrait-monotrait ratios per pair. An estimate
  is `NA` for a pair with items that were never answered by the same
  person, `Inf` when a correlation within a construct is exactly zero
  (for HTMT, when all of them are), and `NaN`, undefined, when one
  between the two constructs is zero as well. A correlation below 1e-12
  in absolute value counts as zero.

- `discriminant`: each pair's separation evidence with its reference and
  interpretation. An infinite or undefined value is a concern, and a
  pair without one is for review, because its evidence has to come from
  elsewhere. When `ci = "bootstrap"` gave intervals, this table,
  `htmt2`, and `htmt` end with the columns `ci_lower`, `ci_upper`, and
  `ci_n_success`, the number of resamples that gave a value. `ci_upper`
  can be `Inf`, as **Bootstrap intervals for HTMT2 and HTMT** explains.

- `htmt_status`: which HTMT variants were computed, and why any was not.
  For a computed variant, `missing` is the missing-data handling used
  and `n` the number of cases: the complete cases under listwise
  deletion, the smallest pairwise count behind a value that is given
  under pairwise deletion, and every case with an indicator observed
  otherwise. A variant is not available when every pair has items that
  were never answered by the same person. HTMT is not defined with one
  construct or for a construct with one indicator, which has no
  within-construct correlations; such pairs are left out, and the
  decision log records it as information rather than as missing
  evidence.

- `ci_status`: how the bootstrap intervals were made, one row with the
  columns of the `ci_status` of
  [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md).
  `available` is `TRUE` when every HTMT-family value has an interval,
  and `reason` says why one has none, which pairs have no value to give
  one for, and what happened in resamples that failed, gave an infinite
  value, or gave a warning. Where HTMT itself is not computed, as with
  several groups, one construct, or `htmt = "none"`, there is no
  interval either, and `reason` says why.

- `fornell_larcker_pairs`: the historical comparison, when requested.

- `standardized_loadings`, `references`, and `decision_log`.

`attention` in `standardized_loadings` is `"KEEP"`, `"REVIEW"`, or
`"STRONG REVIEW"`, as in
[`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md).
`attention` in `ave`, `latent_correlations`, and `discriminant`, and
`severity` in `decision_log`, are `"info"`, `"review"`, or `"concern"`.
In `ave` and `latent_correlations`, `attention` is also `"unavailable"`
for a value that was not computed: the AVE of a factor with a
cross-loaded indicator, or a latent correlation with no finite estimate.
`attention` in `fornell_larcker_pairs` is `"info"` or `"review"`, or
`"unavailable"` when the comparison could not be computed, as when an
AVE is missing or negative and so has no square root. See **Conventions
in returned tables** in
[`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md).

In the `"discriminant"` table of
[`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md),
`signal` is the HTMT-family flag (HTMT2, or HTMT when HTMT2 was not
computed). Where neither was computed, as with several groups, a
cross-loading, items never answered by the same person, or
`htmt = "none"`, it is the latent correlation's `attention`, so the pair
is still evaluated; a latent correlation beyond 1 is a concern either
way. Beside an HTMT-family value, a latent correlation flagged for
review is recorded in the decision log as information, and the summary
names the pair.

Other fields record the call, the settings used, and intermediate engine
results. They may change between releases and are not part of the stable
interface (see
[`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md)).

[`print()`](https://rdrr.io/r/base/print.html) gives the cases the model
analyzed, counts the convergent and construct-separation flags, and
names each flagged construct or pair;
[`summary()`](https://rdrr.io/r/base/summary.html) adds the AVE and
loading summary for each construct, the latent correlation and
HTMT-family values for each pair, and the full reason for each flag.

## Details

The function deliberately avoids a binary declaration that a construct
is "valid" or "invalid". Numerical references trigger inspection and
explanation. HTMT-family results are considered together with theory,
indicator content, CFA fit, and latent-factor overlap. The
Fornell-Larcker comparison is available only by explicit request and is
labeled legacy/ supporting evidence because simulation work has shown
that it can miss discriminant-validity problems that HTMT detects.

An indicator that loads on its factor with the opposite sign to the
factor's other indicators, as a reverse-keyed item does until it is
recoded, is flagged for review in `standardized_loadings` and recorded
as a concern: AVE and HTMT do not depend on the signs, but a
unit-weighted score does. When most of a factor's loadings are negative,
the concern adds that the factor's correlations with other factors
change sign.

## Items never answered by the same person

In a planned-missing design, two items can be on different forms, so
that no case has both. Nothing is then known of their correlation, but
lavaan fills in a value the data do not support: exactly 0 under
pairwise deletion, and 0 or another arbitrary value under full
information. With a 0, HTMT2 would be 0 for two constructs the items
belong to, which looks like clear separation, and infinite when the
items belong to the same construct. So **no HTMT2 or HTMT is given** for
a pair of constructs when two of their items, from either construct or
one from each, have no case in common. The pair's row stays, with `NA`
and the items by name, and its flag in
[`summary()`](https://rdrr.io/r/base/summary.html) and
[`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
rests on the latent correlation. Listwise deletion uses complete cases
only, where this cannot happen.

**Every other pair** is then computed from the items of its own two
constructs, in the estimate and in every resample. With all items at
once, the value lavaan fills in can change the other correlations too:
under full information and with strong loadings, the other pairs' HTMT2
and HTMT came out too low. When every two items have cases in common,
all items are used at once, as
[`semTools::htmt()`](https://rdrr.io/pkg/semTools/man/htmt.html) does.

The latent correlation is good evidence here when the CFA was fitted
with `missing = "fiml"`, which uses the items each case has. A CFA with
pairwise deletion takes the unknown correlation as 0 too, so its latent
correlations can be off. When no case has items of both constructs, the
latent correlation is unknown as well. It is then `NA` in
`latent_correlations` and left out of the other tables, whatever `htmt`
is, and for a construct with one item too. The output says when either
is so.
[`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
still lists the value lavaan gives.

## Bootstrap intervals for HTMT2 and HTMT

HTMT2 and HTMT are point estimates. With `ci = "bootstrap"`, each one
also gets a percentile interval: whole cases are resampled, and the
correlations and both ratios are computed again in every resample, for
the same model and with the same missing-data handling and ordered
indicators as the estimate. Cases are taken to be independent, so a
model fitted with lavaan's `cluster` argument gets no intervals, and
`ci_status` says so.

**The interval does not change a flag.** A pair is flagged when its
estimate is above `htmt_reference` in `guidance`, as it is without
intervals. The interval is shown beside it, and the pair's
`interpretation`, [`print()`](https://rdrr.io/r/base/print.html), and
[`summary()`](https://rdrr.io/r/base/summary.html) say whether the
interval's upper limit is below the reference. An upper limit below it
is stronger evidence that two constructs are separate than an estimate
below it, because it allows for sampling error. An estimate below the
reference whose upper limit is not is worth reporting as such, although
nothing flags it. (A latent correlation is read by its interval, as
Rönkkö and Cho, 2022, recommend.)

**Henseler et al. (2015)** use such an interval as a test of whether
HTMT is below 1. They take a 90% interval, because the test has one side
and a 5% error rate, and adjust it for the number of pairs (Bonferroni).
For *k* pairs that is `ci_level = 1 - 0.10 / k`. Two things differ here:
the limits are percentiles of the resamples, where their simulation used
a normal approximation, and they are compared with the review reference,
.85 by default, which asks more of the data than a limit below 1. No
adjustment is made for the number of pairs.

**Correlations near zero.** Both ratios use absolute correlations, so
they cannot fall below zero, and resampling raises the correlations that
are near it. Between two constructs that are almost unrelated this
raises the ratio, and the interval lies too high, which does not make
the constructs look more separate than they are. When a correlation
*within* a construct is near zero it lowers the ratio, and **the
interval can lie too low**: its upper limit can then be below the
reference too often. Either way the interval may leave out the estimate,
which the `interpretation` points out. HTMT2 uses geometric means, so a
single correlation near zero pulls it towards 0 (between constructs) or
makes it very large (within a construct), and its interval can be wide
for items with two categories.

**Infinite values.** HTMT2 is infinite in a resample in which a
correlation within a construct is exactly zero, as happens with items of
two categories, and HTMT when all of a construct's correlations are.
Such a value counts as the largest there is. When there are enough of
them to reach the upper limit, `ci_upper` is `Inf`, and it is not below
the reference.

**Failed resamples.** A resample gives no value when, for example, an
indicator has no variance in it, or no case in it has both of two
indicators that an HTMT2 or HTMT in the results rests on. A pair of
constructs without a value, because it has items that were never
observed together in the data, has no interval either, and does not make
resamples fail. `ci_n_success` counts the resamples each interval rests
on, and `ci_status` says how many were left out and why. An interval is
given only when at least half of the resamples gave a value. The ones
that fail are not a random part of them, so once they are the majority,
the rest no longer show how the value varies from sample to sample.

**Time.** The correlations take most of it, and full information and
ordered indicators can be slow. Measured as processor time on one
computer that was busy with other work, 1,000 resamples of nine items
and 301 cases took about 20 seconds for complete continuous items, 2 to
5 minutes under full information with 5% of the values missing, and 5 to
7 minutes for ordered items with five categories. With 18 items and 600
cases, the last two took 8 to 12 and 11 to 20 minutes. `ci_ncpus` shares
the work among processes. In this session, a progress bar counts the
resamples; `options(nomologR.progress = FALSE)` turns bars off, and
**Progress bars** in
[nomologR-package](https://juhalt.github.io/nomologR/reference/nomologR-package.md)
says when a bar is shown.

## References

Historical context:

Campbell, D. T., & Fiske, D. W. (1959). Convergent and discriminant
validation by the multitrait-multimethod matrix. *Psychological
Bulletin, 56*(2), 81-105.
[doi:10.1037/h0046016](https://doi.org/10.1037/h0046016)

Fornell, C., & Larcker, D. F. (1981). Evaluating structural equation
models with unobservable variables and measurement error. *Journal of
Marketing Research, 18*(1), 39-50.
[doi:10.2307/3151312](https://doi.org/10.2307/3151312)

Contemporary construct-separation evidence:

Henseler, J., Ringle, C. M., & Sarstedt, M. (2015). A new criterion for
assessing discriminant validity in variance-based structural equation
modeling. *Journal of the Academy of Marketing Science, 43*(1), 115-135.
[doi:10.1007/s11747-014-0403-8](https://doi.org/10.1007/s11747-014-0403-8)

Roemer, E., Schuberth, F., & Henseler, J. (2021). HTMT2–An improved
criterion for assessing discriminant validity in structural equation
modeling. *Industrial Management & Data Systems, 121*(12), 2637-2650.
[doi:10.1108/IMDS-02-2021-0082](https://doi.org/10.1108/IMDS-02-2021-0082)

Rönkkö, M., & Cho, E. (2022). An updated guideline for assessing
discriminant validity. *Organizational Research Methods, 25*(1), 6-47.
[doi:10.1177/1094428120968614](https://doi.org/10.1177/1094428120968614)

Voorhees, C. M., Brady, M. K., Calantone, R., & Ramirez, E. (2016).
Discriminant validity testing in marketing: An analysis, causes for
concern, and proposed remedies. *Journal of the Academy of Marketing
Science, 44*(1), 119-134.
[doi:10.1007/s11747-015-0455-4](https://doi.org/10.1007/s11747-015-0455-4)

## See also

Other reliability and construct-validity evidence:
[`nomo_hierarchical()`](https://juhalt.github.io/nomologR/reference/nomo_hierarchical.md),
[`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md),
[`nomo_retest()`](https://juhalt.github.io/nomologR/reference/nomo_retest.md),
[`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md)

## Examples

``` r
model <- '
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
  speed   =~ x7 + x8 + x9
'
cfa <- nomo_cfa(model, data = lavaan::HolzingerSwineford1939)
val <- nomo_validity(cfa)
summary(val)
#> <nomo_validity summary> Convergent and discriminant evidence
#> Cases: 301 | Constructs: 3
#> AVE reference: .50 | HTMT reference: 0.85
#> Convergent flags: 0 concern, 2 review (3 constructs)
#> Separation flags: none (3 pairs)
#> 
#> Convergent evidence by construct
#>   Construct  AVE  Min |loading|  Median |loading|  Loadings flagged  Flag
#>   visual     .37           0.42              0.58                 1  Review
#>   textual    .72           0.84              0.85                 0
#>   speed      .42           0.57              0.67                 0  Review
#> 
#> Construct separation
#>   Construct 1  Construct 2  Latent r      95% CI  HTMT2  HTMT
#>   visual       textual           .46  [.33, .58]   0.38  0.42
#>   visual       speed             .47  [.33, .61]   0.39  0.47
#>   textual      speed             .28  [.15, .42]   0.28  0.29
#> 
#> Flagged
#>   - x2 (Review): Standardized loading 0.42 is below the review reference 0.50
#>     in absolute value; inspect item content, precision, and model
#>     specification.
#>   - visual (Review): AVE .37 is below the review reference .50. Inspect
#>     standardized loadings, indicator-specific error, and content coverage; do
#>     not automatically delete items.
#>   - speed (Review): AVE .42 is below the review reference .50. Inspect
#>     standardized loadings, indicator-specific error, and content coverage; do
#>     not automatically delete items.
#> 
#> What these columns mean
#>   AVE -- Average variance extracted, the mean share of its indicators'
#>       variance a construct explains.
#>   |loading| -- Absolute standardized loading.
#>   Latent r -- Correlation between two constructs in the CFA.
#>   CI -- Confidence interval, as lavaan computes it.
#>   HTMT2 -- Heterotrait-monotrait ratio with geometric means (Roemer et al.,
#>       2021).
#>   HTMT -- Heterotrait-monotrait ratio (Henseler et al., 2015).
#> 
#> Standardized loadings and AVE address convergent evidence; latent correlations
#> and HTMT-family statistics address construct separation. These are
#> complementary questions, not interchangeable pass/fail tests.
#> 
#> See nomo_table(x, "discriminant") for every value and
#> nomo_table(x, "decision_log") for the reasoning behind each flag.
val$decision_log
#> # A tibble: 12 × 10
#>    stage    object  metric   value reference severity observation recommendation
#>    <chr>    <chr>   <chr>    <dbl> <chr>     <chr>    <chr>       <chr>         
#>  1 validity measur… evide…  NA     Fornell … info     "Convergen… Interpret num…
#>  2 validity x2      stand…   0.424 configur… review   "Standardi… Inspect item …
#>  3 validity visual  AVE      0.371 configur… review   "AVE .37 i… Inspect stand…
#>  4 validity textual AVE      0.721 configur… info     "AVE .72 i… Carry AVE for…
#>  5 validity speed   AVE      0.424 configur… review   "AVE .42 i… Inspect stand…
#>  6 validity textua… HTMT2    0.280 configur… info     "HTMT2 (0.… Interpret thi…
#>  7 validity visual… HTMT2    0.387 configur… info     "HTMT2 (0.… Interpret thi…
#>  8 validity visual… HTMT2    0.384 configur… info     "HTMT2 (0.… Interpret thi…
#>  9 validity textua… HTMT     0.290 configur… info     "HTMT (0.2… Interpret thi…
#> 10 validity visual… HTMT     0.467 configur… info     "HTMT (0.4… Interpret thi…
#> 11 validity visual… HTMT     0.424 configur… info     "HTMT (0.4… Interpret thi…
#> 12 validity measur… htmt_… 301     semTools… info     "HTMT-fami… No action nee…
#> # ℹ 2 more variables: decision <chr>, rationale <chr>

# \donttest{
# Bootstrap intervals for HTMT2 and HTMT; use many more resamples (such as
# 1000) for final reporting.
val_ci <- nomo_validity(cfa, ci = "bootstrap", ci_boot = 20, ci_seed = 2026)
nomo_table(val_ci, "discriminant")
#> # A tibble: 3 × 15
#>   construct_1 construct_2 block   latent_r latent_r_ci_lower latent_r_ci_upper
#>   <chr>       <chr>       <chr>      <dbl>             <dbl>             <dbl>
#> 1 visual      textual     overall    0.459             0.334             0.584
#> 2 visual      speed       overall    0.471             0.328             0.613
#> 3 textual     speed       overall    0.283             0.148             0.418
#> # ℹ 9 more variables: HTMT2 <dbl>, HTMT <dbl>, signal <chr>,
#> #   HTMT2_ci_lower <dbl>, HTMT2_ci_upper <dbl>, HTMT2_ci_n_success <int>,
#> #   HTMT_ci_lower <dbl>, HTMT_ci_upper <dbl>, HTMT_ci_n_success <int>
val_ci$discriminant$interpretation
#> [1] "HTMT2 (0.28) does not exceed the configured review reference (0.85). This contributes evidence of empirical separation but is not a declaration that discriminant validity has been established. Its 95% percentile bootstrap interval is [0.11, 0.41]; the upper limit (0.41) is below the reference (0.85)."
#> [2] "HTMT2 (0.39) does not exceed the configured review reference (0.85). This contributes evidence of empirical separation but is not a declaration that discriminant validity has been established. Its 95% percentile bootstrap interval is [0.27, 0.48]; the upper limit (0.48) is below the reference (0.85)."
#> [3] "HTMT2 (0.38) does not exceed the configured review reference (0.85). This contributes evidence of empirical separation but is not a declaration that discriminant validity has been established. Its 95% percentile bootstrap interval is [0.25, 0.48]; the upper limit (0.48) is below the reference (0.85)."
#> [4] "HTMT (0.29) does not exceed the configured review reference (0.85). This contributes evidence of empirical separation but is not a declaration that discriminant validity has been established. Its 95% percentile bootstrap interval is [0.17, 0.42]; the upper limit (0.42) is below the reference (0.85)." 
#> [5] "HTMT (0.47) does not exceed the configured review reference (0.85). This contributes evidence of empirical separation but is not a declaration that discriminant validity has been established. Its 95% percentile bootstrap interval is [0.40, 0.61]; the upper limit (0.61) is below the reference (0.85)." 
#> [6] "HTMT (0.42) does not exceed the configured review reference (0.85). This contributes evidence of empirical separation but is not a declaration that discriminant validity has been established. Its 95% percentile bootstrap interval is [0.34, 0.51]; the upper limit (0.51) is below the reference (0.85)." 
# }
```
