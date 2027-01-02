# Plot bootstrap stability

Plot bootstrap stability

## Usage

``` r
# S3 method for class 'nomo_stability'
plot(x, type = c("items", "factor_counts"), ...)
```

## Arguments

- x:

  A `nomo_stability` object from
  [`nomo_stability()`](https://juhalt.github.io/nomologR/reference/nomo_stability.md).

- type:

  Plot type. `"items"` shows, for each item, the share of resamples in
  which it kept its primary factor. `"factor_counts"` shows how often
  each criterion suggested each number of factors.

- ...:

  Unused.

## Value

A `ggplot2` object. In `"items"`, a line spans one Monte Carlo standard
error on each side of the share, and the panels are the full-sample
factors. In `"factor_counts"`, the number suggested in the full sample
is darker, and the panels are the criteria; the panel of a criterion
that gave no value in any resample is empty. No threshold is drawn.

## Examples

``` r
items <- paste0("a", 1:5)
efa <- nomo_efa(nomo_demo_continuous, items = items, factors = 1)
counts <- nomo_factors(nomo_demo_continuous, items = items, n_iter = 10)
stability <- nomo_stability(nomo_demo_continuous, efa, counts,
                            resamples = 10, seed = 2026)
p <- plot(stability)
p <- plot(stability, type = "factor_counts")
```
