# Print a result or its summary

Every result prints with [`print()`](https://rdrr.io/r/base/print.html),
and so does its [`summary()`](https://rdrr.io/r/base/summary.html).
[`print()`](https://rdrr.io/r/base/print.html) shows a result's main
evidence and any flags and ends with a pointer to where to look next;
[`summary()`](https://rdrr.io/r/base/summary.html) shows the full
evidence, with the reason for every flag. Printing changes nothing in
the object.

## Usage

``` r
# S3 method for class 'nomo_apa_table'
print(x, digits = NULL, ...)

# S3 method for class 'nomo_bayes_cfa'
print(x, digits = NULL, ...)

# S3 method for class 'summary_nomo_bayes_cfa'
print(x, digits = NULL, ...)

# S3 method for class 'nomo_cfa'
print(x, digits = NULL, ...)

# S3 method for class 'summary_nomo_cfa'
print(x, digits = NULL, ...)

# S3 method for class 'nomo_compare'
print(x, digits = NULL, ...)

# S3 method for class 'summary_nomo_compare'
print(x, digits = NULL, ...)

# S3 method for class 'nomo_efa'
print(x, digits = NULL, ...)

# S3 method for class 'summary_nomo_efa'
print(x, digits = NULL, ...)

# S3 method for class 'nomo_esem'
print(x, digits = NULL, ...)

# S3 method for class 'summary_nomo_esem'
print(x, digits = NULL, ...)

# S3 method for class 'nomo_fit_cutoffs'
print(x, digits = NULL, ...)

# S3 method for class 'summary_nomo_fit_cutoffs'
print(x, digits = NULL, ...)

# S3 method for class 'nomo_hierarchical'
print(x, digits = NULL, ...)

# S3 method for class 'summary_nomo_hierarchical'
print(x, digits = NULL, ...)

# S3 method for class 'nomo_hypotheses'
print(x, digits = NULL, ...)

# S3 method for class 'summary_nomo_hypotheses'
print(x, digits = NULL, ...)

# S3 method for class 'nomo_invariance'
print(x, digits = NULL, ...)

# S3 method for class 'summary_nomo_invariance'
print(x, digits = NULL, ...)

# S3 method for class 'nomo_method_variance'
print(x, digits = NULL, ...)

# S3 method for class 'summary_nomo_method_variance'
print(x, digits = NULL, ...)

# S3 method for class 'nomo_missing'
print(x, digits = NULL, ...)

# S3 method for class 'summary_nomo_missing'
print(x, digits = NULL, ...)

# S3 method for class 'nomo_model'
print(x, digits = NULL, ...)

# S3 method for class 'nomo_network'
print(x, digits = NULL, ...)

# S3 method for class 'summary_nomo_network'
print(x, digits = NULL, ...)

# S3 method for class 'nomo_partial'
print(x, digits = NULL, ...)

# S3 method for class 'nomo_power'
print(x, digits = NULL, ...)

# S3 method for class 'summary_nomo_power'
print(x, digits = NULL, ...)

# S3 method for class 'nomo_reliability'
print(x, digits = NULL, ...)

# S3 method for class 'summary_nomo_reliability'
print(x, digits = NULL, ...)

# S3 method for class 'nomo_retest'
print(x, digits = NULL, ...)

# S3 method for class 'summary_nomo_retest'
print(x, digits = NULL, ...)

# S3 method for class 'nomo_run'
print(x, digits = NULL, ...)

# S3 method for class 'summary_nomo_run'
print(x, digits = NULL, ...)

# S3 method for class 'nomo_scores'
print(x, digits = NULL, ...)

# S3 method for class 'summary_nomo_scores'
print(x, digits = NULL, ...)

# S3 method for class 'nomo_single_indicator'
print(x, digits = NULL, ...)

# S3 method for class 'nomo_split'
print(x, digits = NULL, ...)

# S3 method for class 'nomo_stability'
print(x, digits = NULL, ...)

# S3 method for class 'summary_nomo_stability'
print(x, digits = NULL, ...)

# S3 method for class 'nomo_validity'
print(x, digits = NULL, ...)

# S3 method for class 'summary_nomo_validity'
print(x, digits = NULL, ...)
```

## Arguments

- x:

  A result, or the summary of one.

- digits:

  `NULL` (default) for the decimals of each kind of statistic, or one
  whole number from 0 to 10 for the decimals of every statistic shown.
  See **Decimals**.

- ...:

  Unused.

## Value

`x`, invisibly.

## Details

**Decimals.** Each statistic prints with the decimals of its kind: three
for a *p* value, and two for most others, such as a correlation, a
reliability, a loading, or a fit index such as CFI or RMSEA. A few
quantities have three because values often agree to two, such as a
change in a fit index, a cutoff from
[`nomo_fit_cutoffs()`](https://juhalt.github.io/nomologR/reference/nomo_fit_cutoffs.md),
or a residual correlation. A number given as `digits` replaces these
decimals for every statistic shown, interval bounds included. It leaves
alone:

- *p* values, degrees of freedom, significance levels, power targets,
  counts, and percentages, which keep their own format;

- references and values you gave, such as a review reference, a
  requested validation proportion, a reliability given to
  [`nomo_single_indicator()`](https://juhalt.github.io/nomologR/reference/nomo_single_indicator.md),
  or a bound of a predicted region. `digits` can give them more decimals
  but never fewer, so a reference of .95 never prints as "1.0";

- the decimals of a value beside its reference. A value that differs
  from the reference but would print as it takes extra decimals, so a
  flag never reads ".40 is below .40"; a value equal to it prints as the
  reference does;

- text written when the analysis ran, such as a flag's explanation from
  the decision log, which keeps the decimals it was written with.

Rounding is for display only, half away from zero. Returned values are
not rounded.

Some printouts show no statistic for `digits` to change: a `nomo_model`
and a `nomo_partial` print syntax,
[`print()`](https://rdrr.io/r/base/print.html) of a `nomo_screen` shows
counts, the summary of a `nomo_run` shows what its stages recorded, and
the cells of a `nomo_apa_table` are formatted by APA rules when the
table is built. Given `digits`, these say so in a message and print as
usual.

The results of
[`nomo_screen()`](https://juhalt.github.io/nomologR/reference/nomo_screen.md)
and
[`nomo_factors()`](https://juhalt.github.io/nomologR/reference/nomo_factors.md)
also have print pages of their own:
[`print.nomo_screen()`](https://juhalt.github.io/nomologR/reference/print.nomo_screen.md),
[`print.summary_nomo_screen()`](https://juhalt.github.io/nomologR/reference/print.summary_nomo_screen.md),
[`print.nomo_factors()`](https://juhalt.github.io/nomologR/reference/print.nomo_factors.md),
and
[`print.summary_nomo_factors()`](https://juhalt.github.io/nomologR/reference/print.summary_nomo_factors.md).

## Examples

``` r
model <- '
  visual  =~ x1 + x2 + x3
  textual =~ x4 + x5 + x6
  speed   =~ x7 + x8 + x9
'
cfa <- nomo_cfa(model, data = lavaan::HolzingerSwineford1939)
cfa
#> <nomo_cfa> Confirmatory factor analysis
#> Cases: 301 | Estimator: ML | Converged: yes
#> Fit: CFI .93 | TLI 0.90 | RMSEA 0.09 | SRMR 0.07
#> Loadings: 9 | Flags: 0 concern, 4 review
#> No parameter was freed and no model was refit automatically.
#> 
#> ML = maximum likelihood; CFI = comparative fit index; TLI = Tucker-Lewis
#> index; RMSEA = root mean square error of approximation; SRMR = standardized
#> root mean square residual.
#> 
#> See summary(x) for the evidence and each flag and nomo_table(x, "fit") for
#> every fit index.
print(cfa, digits = 3)
#> <nomo_cfa> Confirmatory factor analysis
#> Cases: 301 | Estimator: ML | Converged: yes
#> Fit: CFI .931 | TLI 0.896 | RMSEA 0.092 | SRMR 0.065
#> Loadings: 9 | Flags: 0 concern, 4 review
#> No parameter was freed and no model was refit automatically.
#> 
#> ML = maximum likelihood; CFI = comparative fit index; TLI = Tucker-Lewis
#> index; RMSEA = root mean square error of approximation; SRMR = standardized
#> root mean square residual.
#> 
#> See summary(x) for the evidence and each flag and nomo_table(x, "fit") for
#> every fit index.
print(summary(cfa), digits = 3)
#> <nomo_cfa summary> Confirmatory factor analysis
#> Cases: 301 | Estimator: ML | Converged: yes
#> 
#> Global fit
#>   chi-square(24) = 85.306, p < .001
#>   Index  Value  Reference          90% CI  Flag
#>   CFI     .931       .950                  Review
#>   TLI    0.896      0.950                  Review
#>   RMSEA  0.092      0.060  [0.071, 0.114]  Review
#>   SRMR   0.065      0.080
#>   References are review values, not cutoffs.
#> 
#> Standardized loadings
#>   Factor   Indicator  Loading     SE          95% CI  Flag
#>   visual   x1           0.772  0.055  [0.664, 0.880]
#>   visual   x2           0.424  0.060  [0.307, 0.540]  Review
#>   visual   x3           0.581  0.055  [0.473, 0.689]
#>   textual  x4           0.852  0.023  [0.807, 0.896]
#>   textual  x5           0.855  0.022  [0.811, 0.899]
#>   textual  x6           0.838  0.023  [0.792, 0.884]
#>   speed    x7           0.570  0.053  [0.465, 0.674]
#>   speed    x8           0.723  0.051  [0.624, 0.822]
#>   speed    x9           0.665  0.051  [0.565, 0.765]
#> 
#> Factor correlations
#>   Factor 1  Factor 2     r        95% CI
#>   visual    textual   .459  [.334, .584]
#>   visual    speed     .471  [.328, .613]
#>   textual   speed     .283  [.148, .418]
#> 
#> Improper solutions
#>   No improper-solution signal, such as a negative residual variance, was
#>   detected.
#> 
#> Largest residual correlations
#>   Item 1  Item 2  Residual
#>   x7      x2         -.189
#>   x5      x3         -.151
#>   x9      x1          .149
#>   x9      x3          .147
#>   x7      x1         -.140
#> 
#> Modification indices (diagnostic only)
#>   Parameter          MI     EPC  Std. EPC
#>   visual =~ x9   36.411   0.577     0.515
#>   x7 ~~ x8       34.145   0.536     0.859
#>   visual =~ x7   18.631  -0.422    -0.349
#>   x8 ~~ x9       14.946  -0.423    -0.805
#>   textual =~ x3   9.151  -0.272    -0.238
#>   Modification indices locate strain. They do not authorize freeing a
#>   parameter, and nomologR never does so automatically.
#> 
#> Flagged
#>   - CFI (Review): The value, .931, is below the review reference .950; inspect
#>     global and localized model strain.
#>   - TLI (Review): The value, 0.896, is below the review reference 0.950;
#>     inspect global and localized model strain.
#>   - RMSEA (Review): The value, 0.092, is above the review reference 0.060;
#>     inspect global and localized model strain.
#>   - x2 on visual (Review): Standardized loading 0.42 is below the review
#>     reference 0.50 in absolute value; inspect item content, precision, and
#>     model specification.
#> 
#> What these columns mean
#>   ML -- Maximum likelihood.
#>   CFI -- Comparative fit index.
#>   TLI -- Tucker-Lewis index.
#>   RMSEA -- Root mean square error of approximation.
#>   SRMR -- Standardized root mean square residual.
#>   CI -- Confidence interval.
#>   SE -- Standard error.
#>   MI -- Modification index, the expected drop in the chi-square if the
#>       parameter were freed.
#>   EPC -- Expected parameter change if the parameter were freed.
#>   Std. EPC -- The expected parameter change with all variables standardized.
#> 
#> Global fit, local strain, and parameter estimates are evidence to interpret
#> together; no single cutoff establishes model validity.
#> 
#> See nomo_table(x, "decision_log") for the decision log and x$fit for lavaan's
#> full output.
```
