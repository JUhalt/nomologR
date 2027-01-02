# Extract report-ready evidence tables

`nomo_table()` returns compact tibbles intended for manuscripts, audit
appendices, teaching materials, and
[`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md).
It never rounds away the underlying object: full engine results remain
stored in the original `nomologR` object.

## Usage

``` r
nomo_table(x, ...)
```

## Arguments

- x:

  A supported `nomologR` result object. An object of any other class is
  refused with the list of supported classes.

- ...:

  Additional arguments passed to methods, usually `type`.

## Value

A tibble. A table the object has no rows for, such as `"partial"` for an
invariance analysis without releases or `"replication"` for a network
without validation data, has no rows and the table's usual columns. A
table that was not computed is an error, with a message that names the
argument to set: `"effort"` for a `nomo_screen` object run without
`effort = TRUE`, `"reliability"` for a `nomo_missing` object whose
reliability comparison was not made, because `reliability = FALSE` was
given or the fit is not a `nomo_cfa` object, and `"imputation"` or
`"imputation_variables"` for one without multiple imputation.

## Details

Supported objects and `type` values. The first value listed is the
default.

- `nomo_screen`: `"items"`, `"distribution"`, `"cases"`,
  `"relationships"`, `"effort"`, `"decision_log"`; see
  [`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md).

- `nomo_factors`: `"evidence"`, `"criteria"`, `"adequacy"`,
  `"concordance"`, `"decision_log"`; see
  [`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md).

- `nomo_efa`: `"items"`, `"pattern"`, `"factor_correlations"`,
  `"residuals"`, `"decision_log"`. The pattern and factor-correlation
  matrices are returned as tables with the item or factor in the first
  column; see
  [`nomo_efa()`](https://juhalt.github.io/nomologR/reference/nomo_efa.md).

- `nomo_stability`: `"factor_counts"` (default), `"structure"`,
  `"items"`, `"loadings"`, `"diagnostics"`, `"replications"`,
  `"decision_log"`; see
  [`nomo_stability()`](https://juhalt.github.io/nomologR/reference/nomo_stability.md).

- `nomo_cfa`: `"fit"`, `"loadings"`, `"factor_correlations"`,
  `"heywood"`, `"residuals"`, `"modification_indices"`,
  `"decision_log"`; see
  [`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md).

- `nomo_reliability`: `"coefficients"`, `"alpha_status"`, `"ci_status"`,
  `"decision_log"`; see
  [`nomo_reliability()`](https://juhalt.github.io/nomologR/reference/nomo_reliability.md).

- `nomo_validity`: `"convergent"`, `"discriminant"`, `"htmt_status"`,
  `"decision_log"`, `"ci_status"`. `"discriminant"` has one row per
  construct pair, with the latent correlation and the HTMT-family values
  together. With `ci = "bootstrap"` its last columns hold the limits of
  each HTMT-family interval and the number of resamples it rests on:
  `HTMT2_ci_lower`, `HTMT2_ci_upper`, `HTMT2_ci_n_success`, and the same
  for `HTMT`. `"ci_status"` describes those intervals; see
  [`nomo_validity()`](https://juhalt.github.io/nomologR/reference/nomo_validity.md).

- `nomo_scores`: `"scores"`, `"diagnostics"`, `"unit_weighting"`,
  `"notes"`; see
  [`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md).

- `nomo_power`: `"power"` from
  [`nomo_power_rmsea()`](https://juhalt.github.io/nomologR/reference/nomo_power_rmsea.md);
  `"summary"` (default) and `"parameters"` from
  [`nomo_power_simulate()`](https://juhalt.github.io/nomologR/reference/nomo_power_simulate.md).

- `nomo_fit_cutoffs`: `"cutoffs"` (default), `"observed"`,
  `"misspecifications"`, `"convergence"`, `"replications"`,
  `"decision_log"`; see
  [`nomo_fit_cutoffs()`](https://juhalt.github.io/nomologR/reference/nomo_fit_cutoffs.md).

- `nomo_bayes_cfa`: `"estimates"` (default), `"sensitivity"`,
  `"diagnostics"`, `"priors"`, `"hypotheses"`, `"decision_log"`; see
  [`nomo_bayes_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_bayes_cfa.md).

- `nomo_hypotheses`: the machine-readable hypothesis table (no `type`;
  any `type` given is an error).

- `nomo_network`: `"hypotheses"` (default), `"fit"`, `"measurement"`,
  `"relations"`, `"replication"`, `"single_indicators"`,
  `"sensitivity"`, `"decision_log"`. `"single_indicators"` and
  `"sensitivity"` describe the composites modeled as single indicators;
  see
  [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md).

- `nomo_retest`: `"icc"` (default), `"reliable_change"`,
  `"decision_log"`; see
  [`nomo_retest()`](https://juhalt.github.io/nomologR/reference/nomo_retest.md).

- `nomo_esem`: `"loadings"` (default), `"factor_correlations"`,
  `"models"`, `"comparisons"`, `"decision_log"`; see
  [`nomo_esem()`](https://juhalt.github.io/nomologR/reference/nomo_esem.md).

- `nomo_method_variance`: `"comparisons"` (default), `"models"`,
  `"loadings"`, `"reliability"`, `"correlations"`, `"decision_log"`; see
  [`nomo_method_variance()`](https://juhalt.github.io/nomologR/reference/nomo_method_variance.md).

- `nomo_invariance` and `nomo_invariance_longitudinal`: `"fit"`
  (default), `"categories"`, `"partial"`, `"local_strain"`,
  `"latent_means"`, `"decision_log"`. The local-strain table keeps
  lavaan's internal `constraint` label and adds a human-readable
  `constraint_display` column (for example,
  `Intercept: ag3 (online vs. paper)`).

- `nomo_compare`: `"comparisons"` (default), `"models"`, `"loadings"`,
  `"evidence"`, `"decision_log"`; see
  [`nomo_compare()`](https://juhalt.github.io/nomologR/reference/nomo_compare.md).

- `nomo_missing`: `"strategies"` (default), `"estimates"`, `"fit"`,
  `"reliability"`, `"pattern"`, `"variables"`, `"decision_log"`, and,
  when multiple imputation was carried out, `"imputation"` and
  `"imputation_variables"`; see
  [`nomo_missing()`](https://juhalt.github.io/nomologR/reference/nomo_missing.md).

- `nomo_hierarchical`: `"indices"` (default), `"subscales"`,
  `"factors"`, `"loadings"`, `"notes"`, `"decision_log"`; see
  [`nomo_hierarchical()`](https://juhalt.github.io/nomologR/reference/nomo_hierarchical.md).

- `nomo_run`: `"stages"` (default), `"requests"`, `"decisions"`,
  `"component_log"`, `"scales"`, `"recipe"`, `"settings"`, `"lineage"`,
  `"methods"`; see
  [`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)
  and
  [`nomo_revise()`](https://juhalt.github.io/nomologR/reference/nomo_revise.md).
  `"lineage"` returns one row per revision, or no rows for a workflow
  that was never revised. `"methods"` returns the registry entries for
  the methods the run actually used, and is equivalent to
  `nomo_methods(x)`; see
  [`nomo_methods()`](https://juhalt.github.io/nomologR/reference/nomo_methods.md).

## Fit tables

Fit tables name their indices in one of two ways, a known difference
that is kept as it is (see **Conventions in returned tables** in
[`?nomologR`](https://juhalt.github.io/nomologR/reference/nomologR-package.md)).
The `nomo_cfa` and `nomo_missing` tables spell them `chi_square`,
`p_value`, `CFI`, and so on. The others use the names of
[`lavaan::fitMeasures()`](https://rdrr.io/pkg/lavaan/man/fitMeasures.html):
`chisq`, `pvalue`, `cfi`, and so on.

- `nomo_cfa`, `"fit"`: long by design, one row per index, named in
  `metric` (`chi_square`, `df`, `p_value`, `CFI`, `TLI`, `RMSEA`,
  `RMSEA_CI_lower`, `RMSEA_CI_upper`, `SRMR`), with its `value`,
  `reference`, and `attention` flag.

- `nomo_missing`, `"fit"`: one row per `strategy`, with `chi_square`,
  `df`, `p_value`, `CFI`, `TLI`, `RMSEA`, and `SRMR`.

- `nomo_esem`, `"models"`: one row per `model`, with `chisq`, `df`,
  `pvalue`, `cfi`, `tli`, `rmsea`, `srmr`, `aic`, and `bic`.

- `nomo_method_variance`, `"models"`: one row per `model`, with `chisq`,
  `df`, `pvalue`, `cfi`, `tli`, `rmsea`, and `srmr`.

- `nomo_compare`, `"models"`: one row per `model`, with `npar`, `df`,
  `chisq`, `cfi`, `tli`, `rmsea`, `srmr`, `aic`, and `bic`. The
  difference tests and their p values are in `"comparisons"`.

- `nomo_invariance`, `"fit"`: one row per `level`, with `chisq`, `df`,
  `pvalue`, `cfi`, `rmsea`, and `srmr`, the changes from the level
  before (`delta_cfi`, `delta_rmsea`, `delta_srmr`), and the
  likelihood-ratio test against it (`lrt_chisq`, `lrt_df`, `lrt_p`).

- `nomo_network`, `"fit"`: one row, with `chisq`, `df`, `pvalue`, `cfi`,
  `tli`, `rmsea`, and `srmr`.

## See also

Other guided workflow and reporting:
[`nomo_apa_table()`](https://juhalt.github.io/nomologR/reference/nomo_apa_table.md),
[`nomo_defaults()`](https://juhalt.github.io/nomologR/reference/nomo_defaults.md),
[`nomo_methods()`](https://juhalt.github.io/nomologR/reference/nomo_methods.md),
[`nomo_report()`](https://juhalt.github.io/nomologR/reference/nomo_report.md),
[`nomo_revise()`](https://juhalt.github.io/nomologR/reference/nomo_revise.md),
[`nomo_run()`](https://juhalt.github.io/nomologR/reference/nomo_run.md)

## Examples

``` r
h <- nomo_hypotheses(
  "Agency -> Persistence" = positive(min = .20),
  "Agency <-> SocialDesirability" = negligible(within = c(-.15, .15))
)
nomo_table(h)
#> # A tibble: 2 × 16
#>   id    relation    source target operator relation_type prediction lower  upper
#>   <chr> <chr>       <chr>  <chr>  <chr>    <chr>         <chr>      <dbl>  <dbl>
#> 1 H1    Agency -> … Agency Persi… ->       directed      positive    0.2  Inf   
#> 2 H2    Agency <->… Agency Socia… <->      association   negligible -0.15   0.15
#> # ℹ 7 more variables: lower_inclusive <lgl>, upper_inclusive <lgl>,
#> #   region <chr>, scale <chr>, origin <chr>, magnitude_specified <lgl>,
#> #   confirmable <lgl>

inv <- nomo_invariance(
  "Agency =~ ag1 + ag2 + ag3 + ag4",
  data = nomo_demo_network,
  group = "group",
  levels = c("configural", "metric", "scalar")
)
nomo_table(inv, "fit")
#> # A tibble: 3 × 19
#>   level     constraints partial_requested status converged  chisq    df   pvalue
#>   <chr>     <chr>       <chr>             <chr>  <lgl>      <dbl> <dbl>    <dbl>
#> 1 configur… none        ""                estim… TRUE       0.327     4 9.88e- 1
#> 2 metric    loadings    ""                estim… TRUE       5.71      7 5.75e- 1
#> 3 scalar    loadings, … ""                estim… TRUE      68.9      10 7.12e-11
#> # ℹ 11 more variables: cfi <dbl>, rmsea <dbl>, srmr <dbl>, delta_cfi <dbl>,
#> #   delta_rmsea <dbl>, delta_srmr <dbl>, lrt_chisq <dbl>, lrt_df <dbl>,
#> #   lrt_p <dbl>, warnings <chr>, error <chr>
head(nomo_table(inv, "local_strain"))
#> # A tibble: 6 × 8
#>   level  constraint_index constraint    score_x2    df  p_value diagnostic_only
#>   <chr>             <int> <chr>            <dbl> <dbl>    <dbl> <lgl>          
#> 1 metric                3 .p3. == .p17.   4.92       1 2.66e- 2 TRUE           
#> 2 metric                2 .p2. == .p16.   1.03       1 3.10e- 1 TRUE           
#> 3 metric                4 .p4. == .p18.   0.690      1 4.06e- 1 TRUE           
#> 4 metric                1 .p1. == .p15.   0.0273     1 8.69e- 1 TRUE           
#> 5 scalar                7 .p7. == .p21.  61.1        1 5.33e-15 TRUE           
#> 6 scalar                5 .p5. == .p19.  11.3        1 7.68e- 4 TRUE           
#> # ℹ 1 more variable: constraint_display <chr>
```
