# Plot a measurement-model comparison

Plot a measurement-model comparison

## Usage

``` r
# S3 method for class 'nomo_compare'
plot(x, type = c("fit", "loadings"), ...)
```

## Arguments

- x:

  A `nomo_compare` object.

- type:

  `"fit"` shows CFI, TLI, RMSEA, and SRMR for each model with the
  configured review references; `"loadings"` shows standardized loadings
  for each model side by side.

- ...:

  Unused.

## Value

A `ggplot2` object. The fit plot draws each model as a row and flags a
value beyond its reference with the package's status shapes, as
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) of a
[`nomo_cfa()`](https://juhalt.github.io/nomologR/reference/nomo_cfa.md)
fit does. In the loadings plot, models are told apart by color and by
shapes that the package does not use for a status.

## Examples

``` r
congeneric <- nomo_cfa("Agency =~ ag1 + ag2 + ag3 + ag4",
                       data = nomo_demo_network, modification_indices = FALSE)
# Equal loadings: the tau-equivalent model nested in the congeneric one
equal <- nomo_cfa("Agency =~ l*ag1 + l*ag2 + l*ag3 + l*ag4",
                  data = nomo_demo_network, modification_indices = FALSE)
cmp <- nomo_compare(
  congeneric = congeneric,
  tau_equivalent = equal,
  rationale = "Test whether the four Agency items load equally.",
  evidence = FALSE
)
p <- plot(cmp, type = "fit")
p <- plot(cmp, type = "loadings")
```
