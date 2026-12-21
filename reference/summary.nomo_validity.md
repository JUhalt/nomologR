# Summarize convergent and discriminant measurement evidence

Summarize convergent and discriminant measurement evidence

## Usage

``` r
# S3 method for class 'nomo_validity'
summary(object, ...)
```

## Arguments

- object:

  A `nomo_validity` object.

- ...:

  Unused.

## Value

An object of class `summary_nomo_validity`. `$convergent` combines AVE
with a compact loading summary, while `$discriminant` aligns latent
correlations, HTMT2, and original HTMT without repeating the full CFA
loading table. `$n_used` and `$data_n` are the cases the model analyzed
and the rows of the data it was given. Printed, it shows those cases,
both tables, the legacy Fornell-Larcker comparison when it was
requested, and the full reason for each flag.
