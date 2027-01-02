# Plot simulated fit cutoffs

Plot simulated fit cutoffs

## Usage

``` r
# S3 method for class 'nomo_fit_cutoffs'
plot(x, type = c("distributions"), ...)
```

## Arguments

- x:

  A `nomo_fit_cutoffs` object from
  [`nomo_fit_cutoffs()`](https://juhalt.github.io/nomologR/reference/nomo_fit_cutoffs.md).

- type:

  Plot type. `"distributions"`, the only one, draws the simulated values
  of each fit index.

- ...:

  Unused.

## Value

A `ggplot2` object with one panel per fit index. Each row is the correct
model or a level of misspecification, with a box from the 5th to the
95th percentile of its samples and a line at the median. A cross marks a
level's cutoff, and the dashed line is the value of the fitted model.

## Examples

``` r
model <- nomo_model(list(A = paste0("a", 1:4), B = paste0("b", 1:4)))
fit <- nomo_cfa(model, nomo_demo_continuous)
# \donttest{
p <- plot(nomo_fit_cutoffs(fit, reps = 20, seed = 2026))
# }
```
