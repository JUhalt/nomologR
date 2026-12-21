# Plot missing-data sensitivity

Plot missing-data sensitivity

## Usage

``` r
# S3 method for class 'nomo_missing'
plot(x, type = c("differences"), ...)
```

## Arguments

- x:

  A `nomo_missing` object.

- type:

  Plot type. `"differences"`, the only one, draws each standardized
  estimate's difference from the reference strategy, in reference
  standard errors, with a panel for each strategy compared when there
  are several.

- ...:

  Unused.

## Value

A `ggplot2` object. Dashed lines mark half a reference standard error on
either side of zero. A difference beyond them is drawn with the review
shape, as the decision log flags it. With nothing compared with the
reference, as when no modeled variable has a missing value, there is
nothing to draw, and
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) stops and says
so.

## Examples

``` r
# \donttest{
fit <- nomo_cfa("A =~ a1 + a2 + a3 + a4 + a5", data = nomo_demo_continuous)
sensitivity <- nomo_missing(fit, data = nomo_demo_continuous, reliability = FALSE)
p <- plot(sensitivity, type = "differences")
# }
```
