# Plot hierarchical measurement evidence

Plot hierarchical measurement evidence

## Usage

``` r
# S3 method for class 'nomo_hierarchical'
plot(x, type = c("variance", "loadings"), ...)
```

## Arguments

- x:

  A `nomo_hierarchical` object.

- type:

  `"variance"` (default) shows, for the total score and each subscale
  composite, how its variance divides among the general factor, the
  group factor, and everything else. `"loadings"` shows each item's
  standardized general and group loadings.

- ...:

  Unused.

## Value

A `ggplot` object. A composite whose shares rest on a negative variance
estimate is left out of the variance plot, and a loading that rests on
one is left out of the loadings plot; the caption names what was left
out.

## Examples

``` r
# Nine items with a general factor and three group factors, as in
# ?nomo_hierarchical
set.seed(2026)
n <- 500
g <- rnorm(n)
s <- matrix(rnorm(n * 3), n, 3)
dat <- as.data.frame(sapply(1:9, function(i) {
  .6 * g + .45 * s[, ceiling(i / 3)] + rnorm(n, sd = .65)
}))
names(dat) <- paste0("x", 1:9)
factors <- list(A = c("x1", "x2", "x3"), B = c("x4", "x5", "x6"),
                C = c("x7", "x8", "x9"))
bf <- nomo_cfa(nomo_model(factors, structure = "bifactor"), data = dat,
               modification_indices = FALSE)
h <- nomo_hierarchical(bf)
p <- plot(h, type = "variance")
p <- plot(h, type = "loadings")
```
