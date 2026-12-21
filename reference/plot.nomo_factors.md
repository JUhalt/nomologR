# Plot factor-retention evidence

Plot factor-retention evidence

## Usage

``` r
# S3 method for class 'nomo_factors'
plot(
  x,
  y = NULL,
  type = c("retention", "parallel_rules", "scree", "map", "evidence", "concordance",
    "kmo"),
  show_values = TRUE,
  ...
)
```

## Arguments

- x:

  A `nomo_factors` object.

- y:

  Unused; included for the base
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) generic.

- type:

  Plot type. `"retention"` compares observed common-factor eigenvalues
  with the selected parallel-analysis reference; `"parallel_rules"`
  compares PA factor counts under mean, percentile, and Crawford rules;
  `"scree"` displays component and common-factor eigenvalues; `"map"`
  displays the original TR2 MAP curve, and the revised TR4 curve when
  the criterion set includes revised MAP; `"evidence"` compares
  available retention criteria; `"concordance"` groups related variants
  into criterion families before showing support for each factor count;
  and `"kmo"` displays item-level KMO/MSA values.

- show_values:

  Logical; label values where useful.

- ...:

  Additional arguments, currently ignored.

## Value

A `ggplot` object.

## Examples

``` r
# 20 null-data iterations keep the example short; use the default or more
# for an analysis.
fac <- nomo_factors(nomo_demo_continuous, n_iter = 20, seed = 2026)
p <- plot(fac, type = "retention")
p <- plot(fac, type = "parallel_rules")
p <- plot(fac, type = "scree")
p <- plot(fac, type = "map")
p <- plot(fac, type = "evidence")
p <- plot(fac, type = "concordance")
p <- plot(fac, type = "kmo")
```
