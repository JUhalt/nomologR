# Plot measurement-invariance evidence

Plot measurement-invariance evidence

## Usage

``` r
# S3 method for class 'nomo_invariance'
plot(x, type = c("fit", "change", "local_strain"), ...)
```

## Arguments

- x:

  A `nomo_invariance` object.

- type:

  Plot type: `"fit"`, `"change"`, or `"local_strain"`.

- ...:

  Unused.

## Value

A `ggplot2` object. `"fit"` shows CFI, RMSEA, and SRMR at each level,
`"change"` each one's change from the level before, and `"local_strain"`
the 20 largest score diagnostics for the equality constraints, one panel
per level.

## Examples

``` r
inv <- nomo_invariance(
  "Agency =~ ag1 + ag2 + ag3 + ag4",
  data = nomo_demo_network,
  group = "group",
  levels = c("configural", "metric")
)
p <- plot(inv, type = "fit")
p <- plot(inv, type = "change")
p <- plot(inv, type = "local_strain")
```
