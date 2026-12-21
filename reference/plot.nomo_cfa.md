# Plot confirmatory factor-analysis evidence

Plot confirmatory factor-analysis evidence

## Usage

``` r
# S3 method for class 'nomo_cfa'
plot(x, type = c("loadings", "fit", "residuals", "modification_indices"), ...)
```

## Arguments

- x:

  A `nomo_cfa` object.

- type:

  Plot type: `"loadings"`, `"fit"`, `"residuals"`, or
  `"modification_indices"`.

- ...:

  Unused.

## Value

A `ggplot2` object. Flags are drawn with the package's status shapes and
colors (filled circle for no flag, open circle for review, filled square
for concern), with a legend whenever a flag is drawn.

## Examples

``` r
fit <- nomo_cfa("Agency =~ ag1 + ag2 + ag3 + ag4", data = nomo_demo_network)
p <- plot(fit, type = "loadings")
p <- plot(fit, type = "fit")
p <- plot(fit, type = "residuals")
p <- plot(fit, type = "modification_indices")
```
