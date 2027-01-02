# Fit cutoffs simulated for your own model

`nomo_fit_cutoffs()` asks what SRMR, RMSEA, and CFI would look like for
a fitted confirmatory factor model if the model were correct, and if it
left out something of a known size. It simulates both cases at the
model's own sample size, loadings, and factor correlations, and reports
the values that tell them apart. These are the dynamic fit index cutoffs
of McNeish and Wolf (2023a, 2023b).

## Usage

``` r
nomo_fit_cutoffs(fit, reps = 500, seed = NULL)
```

## Arguments

- fit:

  A
  [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
  object, or a `lavaan` fit.

- reps:

  Samples to simulate from the correct model and from each level, at
  least 20. Default 500, the number the authors of the method use.

- seed:

  Optional integer seed, for a reproducible simulation. The session's
  random-number state is restored afterwards.

## Value

A `nomo_fit_cutoffs` object. The fields to read are:

- `cutoffs`: one row per level and index, with the `cutoff`, the
  `criterion` it meets (`"95/5"`, `"90/10"`, or `"none"`), an
  approximate 95% interval for the simulation error of the cutoff
  (`mc_low`, `mc_high`), and the proportions of misspecified and correct
  samples it flags (`misspecified_flagged`, `correct_flagged`).

- `observed`: each index as computed for the fitted model, and `level`,
  the lowest level whose cutoff it is no worse than. `level` is one more
  than the number of levels when the misfit is beyond them all, and `NA`
  when a level without a cutoff leaves the place open.

- `misspecifications`: what each level adds, and its standardized size.

- `convergence`: the samples drawn from each model and those whose fit
  converged. Only those are used.

- `replications`: the three indices in every sample.

`n`, `df`, `reps`, `seed` (`NA` without one), and `decision_log` record
how the result was made.
[`nomo_table()`](https://juhalt.github.io/nomologR/reference/nomo_table.md)
returns each table; its default `type` is `"cutoffs"`.
[`print()`](https://rdrr.io/r/base/print.html) shows the cutoffs beside
the observed values, [`summary()`](https://rdrr.io/r/base/summary.html)
adds the simulation error and the misspecifications, and
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws the
simulated distributions. The other fields may change between releases
and are not part of the stable interface (see
[`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md)).

## Details

**Experimental.** This function is experimental. Its arguments and
output may change during 1.x, without a deprecation period, as it is
extended beyond continuous items. Any change will be described in NEWS;
see the package help page,
[`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md),
for the stability policy.

Fixed cutoffs such as an RMSEA of .06 come from a simulation of one kind
of model (Hu & Bentler, 1999): three factors with five items each and
strong loadings. Fit indices also respond to the number of items and
factors, the size of the loadings, and the sample size, so the same
value can mean different things for different models.

**The misspecifications.** Each level leaves more out of the model than
the one before it, and keeps what the earlier levels left out.

- *One factor:* residual correlations of .30 between pairs of items,
  taken from the weakest loading upwards, with no item in two pairs.
  Levels 1, 2, and 3 involve about a third, two thirds, and all of the
  items.

- *Several factors:* level 1 leaves out one cross-loading, level 2 two,
  and so on, up to one fewer than the number of factors. Each goes to
  the item with the weakest loading not yet used, from the factor with
  the highest reliability (coefficient H) that is not already paired
  with the item's own factor. Its size is the item's own loading, or 95%
  of the largest value that leaves the item a residual variance, if that
  is smaller.

Small models can have fewer levels, because a level that would leave no
degrees of freedom is not simulated.

**The cutoffs.** For each level and index, the cutoff is the value that
flags at least 95% of the samples from the misspecified model and at
most 5% of those from the correct one. If no value does both, 90% and
10% are tried. If no value does that either, the cutoff is `NA`, printed
as "none": at this sample size the index cannot tell that
misspecification from sampling error.

**Reading them.** The levels are yardsticks, not a diagnosis. An RMSEA
between the level 1 and level 2 cutoffs means the misfit is about as
large as those misspecifications would cause. It does not mean the model
leaves out those cross-loadings or residual correlations, and no level
is a pass mark. When the indices disagree, look at where the model
misfits, with the residuals and modification indices of
[`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md),
before changing it.

**What it covers.** Models for continuous items, fitted by maximum
likelihood (`"ML"`, with lavaan's default normal likelihood) to one
group with complete data, in which every factor has at least one item
that loads on no other factor. Samples are drawn from a multivariate
normal distribution, so skewed items or items with few categories are
not represented. Other models are refused with the reason.

A long run shows a progress bar counting the samples, over every level.
`options(nomologR.progress = FALSE)` turns bars off; **Progress bars**
in
[nomologR-package](https://juhalt.github.io/nomologR/reference/nomologR-package.md)
says when a bar is shown.

## References

Hu, L.-T., & Bentler, P. M. (1999). Cutoff criteria for fit indexes in
covariance structure analysis: Conventional criteria versus new
alternatives. *Structural Equation Modeling, 6*(1), 1-55.
[doi:10.1080/10705519909540118](https://doi.org/10.1080/10705519909540118)

McNeish, D., & Wolf, M. G. (2023a). Dynamic fit index cutoffs for
confirmatory factor analysis models. *Psychological Methods, 28*(1),
61-88. [doi:10.1037/met0000425](https://doi.org/10.1037/met0000425)

McNeish, D., & Wolf, M. G. (2023b). Dynamic fit index cutoffs for
one-factor models. *Behavior Research Methods, 55*(3), 1157-1174.
[doi:10.3758/s13428-022-01847-y](https://doi.org/10.3758/s13428-022-01847-y)

## See also

[`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
for the fitted model and where it misfits;
[`nomo_power_rmsea()`](https://juhalt.github.io/nomologR/reference/nomo_power_rmsea.md)
for the power of the RMSEA tests.

Other confirmatory measurement model:
[`nomo_bayes_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_bayes_cfa.md),
[`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md),
[`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md),
[`nomo_esem()`](https://juhalt.github.io/nomologR/reference/nomo_esem.md),
[`nomo_method_variance()`](https://juhalt.github.io/nomologR/reference/nomo_method_variance.md),
[`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md),
[`nomo_model()`](https://juhalt.github.io/nomologR/reference/nomo_model.md),
[`nomo_power_rmsea()`](https://juhalt.github.io/nomologR/reference/nomo_power_rmsea.md),
[`nomo_power_simulate()`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md),
[`nomo_split()`](https://juhalt.github.io/nomologR/reference/nomo_split.md)

## Examples

``` r
model <- nomo_model(list(A = paste0("a", 1:4), B = paste0("b", 1:4)))
fit <- nomo_cfa(model, nomo_demo_continuous)

# \donttest{
# Twenty samples show the result in a second or two; they are far too few to
# judge a model by.
quick <- nomo_fit_cutoffs(fit, reps = 20, seed = 2026)
nomo_table(quick)
#> # A tibble: 3 × 8
#>   level index cutoff criterion mc_low mc_high misspecified_flagged
#>   <int> <chr>  <dbl> <chr>      <dbl>   <dbl>                <dbl>
#> 1     1 srmr  0.0769 95/5      0.0760  0.0780                 0.95
#> 2     1 rmsea 0.117  95/5      0.115   0.129                  0.95
#> 3     1 cfi   0.935  95/5      0.925   0.940                  0.95
#> # ℹ 1 more variable: correct_flagged <dbl>

# Use 500 samples, the default, for results you report.
cutoffs <- nomo_fit_cutoffs(fit, reps = 100, seed = 2026)
cutoffs
#> <nomo_fit_cutoffs> Fit cutoffs simulated for this model
#> McNeish and Wolf (2023).
#> N: 473 | df: 19 | Samples per level: 100 | Seed: 2026
#> 
#> This model and the cutoffs
#>   Model        SRMR  RMSEA    CFI
#>   This model  0.021  0.000  1.000
#>   Level 1     0.074  0.121   .935
#> 
#> Size of the misfit
#>   - SRMR: no worse than level 1.
#>   - RMSEA: no worse than level 1.
#>   - CFI: no worse than level 1.
#> 
#> What each level leaves out
#>   - Level 1: 1 cross-loading.
#> 
#> Flagged
#>   - Number of samples (Review): 100 samples per level were drawn, fewer than
#>     500. Use at least 500 for cutoffs you report.
#> 
#> The levels are yardsticks for the size of misfit. They do not say what is
#> wrong with the model, and none is a pass mark.
#> 
#> See summary(x) for how precise the cutoffs are and plot(x) for the simulated
#> distributions.
# }
```
