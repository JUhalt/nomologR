# Default guidance settings for nomologR

The numerical values returned by this function are teaching/reference
points, not universal pass/fail criteria. They are intended to trigger
inspection and explanation in downstream `nomologR` functions.

## Usage

``` r
nomo_defaults(profile = "teaching")
```

## Arguments

- profile:

  Guidance profile. `"teaching"`, the only profile, holds reference
  values commonly taught in measurement courses.

## Value

A named list of guidance settings. Each is listed below with its
default, its unit, and the function and flag it controls. Most settings
change only which evidence is flagged. `factor_parallel_iterations`,
`factor_parallel_quantile`, `factor_cd_population`, `factor_cd_samples`,
and `factor_cd_alpha` change how
[`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
computes parallel analysis, NEST, Hull, and comparison data, and so the
factor counts those criteria suggest. No setting changes an estimate of
a fitted model.

- `profile`:

  `"teaching"`, the name of the profile. No flag reads it.

- `item_total_reference`:

  .30, a correlation.
  [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)
  flags an item for review when its corrected item-rest correlation is
  below it (metric `corrected_item_rest` in the decision log). A
  negative item-rest correlation is flagged whatever this value is.

- `response_concentration_reference`:

  .80, a proportion of an item's observed responses.
  [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)
  flags an item for review when at least this share falls in one
  category (metric `response_concentration`, or `floor_concentration` or
  `ceiling_concentration` at an end of the scale).

- `nzv_frequency_ratio_reference`:

  19, a ratio: the count of the most common response over the count of
  the second most common.
  [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)
  flags an item for near-zero variance (metric `near_zero_variance`)
  when its ratio is at or above this value and its `percent_unique` is
  at or below `nzv_percent_unique_reference`.

- `nzv_percent_unique_reference`:

  10, a percentage from 0 to 100: distinct responses as a percentage of
  the observed responses, the scale of `percent_unique` in the item
  summary of
  [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md).
  See `nzv_frequency_ratio_reference`.

- `long_string_min_items`:

  20, a number of items.
  [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)
  with `effort = TRUE` flags a case on long-string only when at least
  this many items are screened; see Details.

- `factor_small_n_reference`:

  100, a number of cases.
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  (metric `small_sample_prompt`) and
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  (metric `sample_size`) flag for review a smallest number of cases
  observed jointly on an item pair below it, and
  [`nomo_split()`](https://juhalt.github.io/nomologR/reference/nomo_split.md)
  (metric `split_sample_size`) a calibration or validation sample below
  it.

- `factor_kmo_review_reference`:

  .60, an overall KMO, from 0 to 1.
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  and
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  flag an overall KMO below it for review (metric `kmo`).

- `factor_kmo_concern_reference`:

  .50, an overall KMO. Below it, the `kmo` row of
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
  and
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  is a concern instead.

- `factor_parallel_iterations`:

  100, a number of simulated data sets. It is the default `n_iter` of
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md):
  the null-data iterations of parallel analysis and the simulated data
  sets of NEST and Hull. It must be at least 10.

- `factor_parallel_quantile`:

  .95, a quantile between 0 and 1. It is the default `quantile` of
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md):
  the quantile of the null eigenvalues an observed eigenvalue must
  exceed under the `"percentile"` and `"crawford"` rules. Hull uses the
  same quantile in the parallel analysis that sets the most factors it
  considers.

- `factor_cd_population`:

  5000, a number of cases: the size of each population that comparison
  data (`criterion_set = "all"` in
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md))
  simulates. It is raised to the number of cases analyzed when that is
  larger.

- `factor_cd_samples`:

  100, the number of samples comparison data draws from each simulated
  population.

- `factor_cd_alpha`:

  .30, a significance level. Comparison data stops adding factors when
  one more factor does not improve the fit at this level.

- `efa_loading_reference`:

  .40, an absolute pattern loading.
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  marks a primary loading below it as weak (`weak_primary`), and
  [`nomo_esem()`](https://juhalt.github.io/nomologR/reference/nomo_esem.md)
  flags a main loading below it for review.

- `efa_crossloading_reference`:

  .30, an absolute pattern loading.
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  marks a secondary loading at or above it as a cross-loading
  (`cross_loading`), and
  [`nomo_esem()`](https://juhalt.github.io/nomologR/reference/nomo_esem.md)
  flags a cross-loading at or above it for review.

- `efa_communality_reference`:

  .40, a communality, the proportion of an item's variance the factors
  explain.
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md)
  marks a communality below it as low (`low_communality`). How the three
  marks set `attention` is stated in
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md).

- `cfa_loading_reference`:

  .50, an absolute standardized loading.
  [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
  and
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
  mark a loading below it `"REVIEW"` in `standardized_loadings`, and
  [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
  flags a measurement loading below it for review in the `loadings`
  table of `measurement_context`.

- `fit_reference`:

  A list of four fit-index references: `cfi` .95 and `tli` .95, below
  which an index is flagged, and `rmsea` .06 and `srmr` .08, above which
  it is.
  [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
  marks such an index `"review"` in `fit_evidence`.
  [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md)
  then records that the model shows strain (`model_strain`).
  [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
  flags the indices beyond them for the fitted network and for its
  measurement model.

- `reliability_reference`:

  .70, a reliability coefficient.
  [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md)
  flags an omega or alpha below it for review.

- `ave_reference`:

  .50, an average variance extracted, a proportion.
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
  flags an AVE below it for review.

- `htmt_reference`:

  .85, a heterotrait-monotrait ratio.
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)
  flags for review an HTMT2 or HTMT above it, and a latent correlation
  whose interval limit farthest from zero, or whose estimate when there
  is no interval, is above it.

- `auto_delete`, `auto_respecify`:

  `FALSE`. Neither can be `TRUE`; see Details.

- `interpretation`:

  A sentence saying that the references prompt discussion and decide
  nothing. It is kept with the settings; no function reads it.

## Details

Each value is a commonly taught reference point from the literature
cited in the corresponding analysis function (for example,
[`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md),
[`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md),
[`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md),
and
[`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md)).
Changing a reference changes which evidence is flagged for review; it
never deletes items, respecifies models, or declares validity.

Every function that takes `guidance` completes the list it is given from
`nomo_defaults()`, so a list can hold only the settings to change, such
as `guidance = list(efa_loading_reference = 0.60)`. `fit_reference` is
completed the same way: `list(fit_reference = list(cfi = 0.90))` keeps
the other three fit references. A name that is not a setting is an
error, so a misspelled setting stops the call instead of changing
nothing. Starting from `nomo_defaults()` and changing the settings you
need, as the example does, gives the same result.

`long_string_min_items` is a count of items, not a reference value for a
statistic:
[`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)
flags a case on long-string only when at least that many items are
screened, because half the length of a shorter item set is a run that
attentive respondents give often.

`factor_cd_population`, `factor_cd_samples`, and `factor_cd_alpha` are
the simulation settings for the comparison-data criterion of
[`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md):
the size of each simulated population, the number of samples drawn per
candidate structure, and the significance level of the test that stops
adding factors. The defaults (5000 cases, 100 samples, .30) are smaller
than those of
[`EFAtools::efa_cd()`](https://mdsteiner.github.io/EFAtools/reference/efa_cd.html)
(10000 cases, 500 samples) to keep the run short; raise them for a final
analysis.

`auto_delete` and `auto_respecify` are always `FALSE`. They record a
design rule rather than switch a feature: nomologR never deletes an item
or respecifies a model on its own. Every function that takes `guidance`
stops with an explanation when either is set to `TRUE`:
[`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md),
[`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md),
[`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md),
[`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md),
[`nomo_esem()`](https://juhalt.github.io/nomologR/reference/nomo_esem.md),
[`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md),
[`nomo_split()`](https://juhalt.github.io/nomologR/reference/nomo_split.md),
[`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md),
[`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md),
[`nomo_hierarchical()`](https://juhalt.github.io/nomologR/reference/nomo_hierarchical.md),
[`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md),
[`nomo_invariance()`](https://juhalt.github.io/nomologR/reference/nomo_invariance.md),
[`nomo_invariance_longitudinal()`](https://juhalt.github.io/nomologR/reference/nomo_invariance_longitudinal.md),
[`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md),
and
[`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md).

## See also

Other guided workflow and reporting:
[`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md),
[`nomo_methods()`](https://juhalt.github.io/nomologR/reference/nomo_methods.md),
[`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md),
[`nomo_revise()`](https://juhalt.github.io/nomologR/reference/nomo_revise.md),
[`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md),
[`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)

## Examples

``` r
guidance <- nomo_defaults()
guidance$efa_loading_reference
#> [1] 0.4
guidance$fit_reference
#> $cfi
#> [1] 0.95
#> 
#> $tli
#> [1] 0.95
#> 
#> $rmsea
#> [1] 0.06
#> 
#> $srmr
#> [1] 0.08
#> 

# A deliberately stricter loading reference flags more items for review.
stricter <- nomo_defaults()
stricter$efa_loading_reference <- 0.60
efa <- nomo_efa(nomo_demo_continuous, factors = 2, guidance = stricter)
efa$item_summary[, c("item", "primary_loading", "attention")]
#> # A tibble: 10 × 3
#>    item  primary_loading attention    
#>    <chr>           <dbl> <chr>        
#>  1 a1              0.808 KEEP         
#>  2 a2              0.709 KEEP         
#>  3 a3              0.667 KEEP         
#>  4 a4              0.770 KEEP         
#>  5 a5              0.414 STRONG REVIEW
#>  6 b1              0.783 KEEP         
#>  7 b2              0.693 KEEP         
#>  8 b3              0.783 KEEP         
#>  9 b4              0.637 REVIEW       
#> 10 b5              0.332 STRONG REVIEW
```
