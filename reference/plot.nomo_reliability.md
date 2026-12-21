# Plot model-based reliability evidence

Plot model-based reliability evidence

## Usage

``` r
# S3 method for class 'nomo_reliability'
plot(x, type = "coefficients", ...)
```

## Arguments

- x:

  A `nomo_reliability` object.

- type:

  Plot type. `"coefficients"`, the only one, shows omega and alpha for
  each construct.

- ...:

  Unused.

## Value

A `ggplot2` object with one row per construct and coefficient, omega
drawn larger than alpha. Each point's shape and color show its flag,
with a legend whenever a coefficient is flagged. The conceptual 0-to-1
reliability range is shown by default and expands only if an estimate or
interval lies outside it.

## Examples

``` r
fit <- nomo_cfa(
  "Agency =~ ag1 + ag2 + ag3 + ag4\nPersistence =~ pe1 + pe2 + pe3 + pe4",
  data = nomo_demo_network, modification_indices = FALSE
)
rel <- nomo_reliability(fit)
p <- plot(rel, type = "coefficients")
```
