# Specify directional or negligible theoretical expectations

These helpers create machine-readable theoretical expectations for use
with
[`nomo_hypotheses()`](https://juhalt.github.io/nomologR/reference/nomo_hypotheses.md).
They describe what theory predicts before the empirical network is
evaluated.

## Usage

``` r
positive(
  min = NULL,
  max = NULL,
  scale = c("standardized", "unstandardized"),
  origin = c("a_priori", "post_hoc")
)

negative(
  max = NULL,
  min = NULL,
  scale = c("standardized", "unstandardized"),
  origin = c("a_priori", "post_hoc")
)

negligible(
  within = NULL,
  scale = c("standardized", "unstandardized"),
  origin = c("a_priori", "post_hoc")
)
```

## Arguments

- min:

  Optional finite lower bound. For `positive()` it must be greater than
  zero. For `negative()` it must be less than zero.

- max:

  Optional finite upper bound. For `positive()` it must be greater than
  zero. For `negative()` it must be less than zero.

- scale:

  Scale on which the expectation is defined. Standardized coefficients
  are the default because magnitude expectations such as `.20` are
  otherwise not portable across arbitrary raw units. For an observed
  variable, `"unstandardized"` is its raw units. A latent variable has
  no raw units: its metric is set by the identification
  [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
  fits with. With the default `std.lv = TRUE`, an exogenous factor has
  variance 1 and an endogenous factor has residual variance 1, so the
  same unstandardized bound can be met under `std.lv = TRUE` and missed
  under `std.lv = FALSE`, which scales each factor by its first
  indicator.

- origin:

  Whether the expectation was specified `a_priori` or added `post_hoc`.
  Post hoc expectations remain machine-readable but are never presented
  as confirmatory evidence:
  [`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md)
  marks them "(post hoc)" wherever their concordance is printed or
  plotted, and its interpretation calls them exploratory.

- within:

  Optional length-two finite numeric vector defining the
  negligible-effect region. The interval must contain zero.

## Value

An object of class `nomo_expectation`, a list with these fields:

- `prediction`: `"positive"`, `"negative"`, or `"negligible"`.

- `lower` and `upper`: the bounds of the predicted region. Without
  `min`, `positive()` has `lower` 0, and without `max`, `upper` `Inf`;
  without `max`, `negative()` has `upper` 0, and without `min`, `lower`
  `-Inf`. A `negligible()` without `within` has `NA` for both.

- `lower_inclusive` and `upper_inclusive`: whether the region includes
  each bound: `TRUE` for a bound given in `min`, `max`, or `within`,
  `FALSE` for a bound of 0 or infinity filled in, and `NA` for a
  `negligible()` without `within`.

- `scale` and `origin`, as given.

- `magnitude_specified`: `TRUE` when `min`, `max`, or `within` was
  given.

- `confirmable`: `FALSE` only for a `negligible()` without `within`,
  which data cannot confirm.

[`print()`](https://rdrr.io/r/base/print.html) shows the prediction, its
region in words, the scale, the origin, and whether the prediction can
be confirmed. A bound prints with the decimals it was given, from two to
four, and with its leading zero, because the relation is not known yet;
the table of
[`nomo_hypotheses()`](https://juhalt.github.io/nomologR/reference/nomo_hypotheses.md)
drops the zero for a standardized association, which cannot exceed 1.
Expectations become a theory specification when
[`nomo_hypotheses()`](https://juhalt.github.io/nomologR/reference/nomo_hypotheses.md)
names the relation each predicts.

## Details

`positive()` and `negative()` can express direction alone or add a
researcher-specified magnitude boundary. `negligible()` deliberately
distinguishes an unquantified null-like expectation from a quantitative
smallest effect size of interest (SESOI) region.

A bare `negligible()` expectation is **not confirmable as negligible**
from a non-significant p value. Supply `within = c(lower, upper)` when
theory or the study design provides a defensible negligible-effect
region.

## See also

Other theory-specified nomological network:
[`nomo_hypotheses()`](https://juhalt.github.io/nomologR/reference/nomo_hypotheses.md),
[`nomo_network()`](https://juhalt.github.io/nomologR/reference/nomo_network.md),
[`nomo_single_indicator()`](https://juhalt.github.io/nomologR/reference/nomo_single_indicator.md)

## Examples

``` r
positive()
#> <nomo_expectation> Positive relation
#> Region: > 0 | Scale: standardized | Origin: a priori | Confirmable: yes
#> 
#> See nomo_hypotheses("A -> B" = x) for a relation with this prediction.
positive(min = .20)
#> <nomo_expectation> Positive relation
#> Region: >= 0.20 | Scale: standardized | Origin: a priori | Confirmable: yes
#> 
#> See nomo_hypotheses("A -> B" = x) for a relation with this prediction.
negative(max = -.20)
#> <nomo_expectation> Negative relation
#> Region: <= -0.20 | Scale: standardized | Origin: a priori | Confirmable: yes
#> 
#> See nomo_hypotheses("A -> B" = x) for a relation with this prediction.
negligible()
#> <nomo_expectation> Negligible relation
#> Region: not specified | Scale: standardized | Origin: a priori
#> Confirmable: no
#> A negligible() prediction without a region cannot be confirmed merely because
#> p > .05; give `within` to make it confirmable.
#> 
#> See nomo_hypotheses("A -> B" = x) for a relation with this prediction.
negligible(within = c(-.10, .10))
#> <nomo_expectation> Negligible relation
#> Region: [-0.10, 0.10] | Scale: standardized | Origin: a priori
#> Confirmable: yes
#> 
#> See nomo_hypotheses("A -> B" = x) for a relation with this prediction.
```
