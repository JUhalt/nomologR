# Plot the validity of scores

Plot the validity of scores

## Usage

``` r
# S3 method for class 'nomo_scores'
plot(x, type = c("validity"), ...)
```

## Arguments

- x:

  A `nomo_scores` object.

- type:

  Plot type. `"validity"`, the only one, draws each score's validity,
  its correlation with its own factor (Grice, 2001).

- ...:

  Unused.

## Value

A `ggplot2` object. Dashed lines mark .80 and .90. Gorsuch (1983, p.
260) judged a validity of about .80 adequate for most scientific
purposes, and Grice (2001) gives above .90 for scores that stand in for
the factors.
[`nomo_scores()`](https://juhalt.github.io/nomologR/reference/nomo_scores.md)
describes them. A validity below .90 is drawn with the review shape, as
its note in `notes` is a review. The references are reported, not
applied as rules.

## References

Gorsuch, R. L. (1983). *Factor analysis* (2nd ed.). Lawrence Erlbaum.

Grice, J. W. (2001). Computing and evaluating factor scores.
*Psychological Methods, 6*(4), 430-450.
[doi:10.1037/1082-989X.6.4.430](https://doi.org/10.1037/1082-989X.6.4.430)

## Examples

``` r
fit <- nomo_cfa(
  "Agency =~ ag1 + ag2 + ag3 + ag4\nPersistence =~ pe1 + pe2 + pe3 + pe4",
  data = nomo_demo_network, modification_indices = FALSE
)
scores <- nomo_scores(fit, method = "regression")
p <- plot(scores, type = "validity")
```
