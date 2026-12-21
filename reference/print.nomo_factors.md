# Print factor-retention evidence

[`print()`](https://rdrr.io/r/base/print.html) shows the count each main
criterion suggests, the sampling adequacy, and the synthesis;
[`summary()`](https://rdrr.io/r/base/summary.html) adds the evidence by
method, the parallel-analysis rule sensitivity, the criteria that did
not run and why, and the concordance across criterion families.

## Usage

``` r
# S3 method for class 'nomo_factors'
print(x, digits = NULL, ...)
```

## Arguments

- x:

  A `nomo_factors` object.

- digits:

  `NULL` (default) for the decimals of each kind of statistic, or one
  whole number from 0 to 10 for the decimals of every statistic shown.
  See
  [printing](https://juhalt.github.io/nomologR/reference/printing.md).

- ...:

  Additional arguments, currently ignored.

## Value

`x`, invisibly.
